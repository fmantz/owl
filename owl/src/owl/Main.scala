// Created by Claude Code
// Checked by Florian Mantz
package owl

import java.util.concurrent.LinkedBlockingQueue

import scala.util.Try

import owl.app.{App, EventLoop, FeatureModule, Features, Inbound, JobRunner, NativeTerminalIO, TerminalSession}
import owl.files.{DeleteScript, FilesFeature, OsFileSource, OsScriptSink}
import owl.net.{InetResolver, NetFeature, ProcNetSource, ProcTrafficSource, SocketProber}
import owl.processes.{ProcFeature, ProcFsSource}
import owl.rest.{RestFeature, SttpHttpClient}
import owl.sys.Posix
import owl.ui.ColorMode
import owl.util.DateTime

/** Entry point: parses the command line and runs the terminal UI until the user quits. */
object Main:
  def main(args: Array[String]): Unit =
    CliOptions.parse(args.toSeq) match
      case Left(error) =>
        System.err.println(s"owl: $error")
        System.err.println(CliOptions.usage)
        scala.sys.exit(2)
      case Right(opts) if opts.help =>
        println(CliOptions.usage)
      case Right(opts) =>
        scala.sys.exit(run(opts))

  /** The feature modules over the real data sources. Files starts in `--path`, resolved against `cwd`, or in `cwd`, and
    * writes its delete script, named after the time of this call on `clock` (the session start), into `cwd` or else
    * into `$HOME` of `env`; Network scans `--subnet` on `--ports`; Processes filters to the real uid of owl; REST
    * searches `--host` for specs and exports into `cwd`.
    */
  private[owl] def modules(
      opts: CliOptions,
      cwd: os.Path,
      env: Map[String, String] = scala.sys.env,
      clock: () => DateTime = () => Posix.localDateTime(System.currentTimeMillis())
  ): Vector[FeatureModule[?]] =
    val (start, note) = FilesFeature.startDir(opts.path, cwd)
    val home = env.get("HOME").filter(_.startsWith("/")).flatMap(h => Try(os.Path(h)).toOption)
    val script = DeleteScript.Config(clock(), cwd, home, OsScriptSink, clock)
    Features.modules(
      files = FilesFeature(OsFileSource, start, note, Some(script)),
      net = NetFeature(ProcNetSource(), ProcTrafficSource(), SocketProber, InetResolver, opts.subnet, opts.ports),
      proc = ProcFeature(ProcFsSource(), Posix.getuid(), Posix.getpid(), Posix.kill, Posix.pageSize()),
      rest = RestFeature(SttpHttpClient, SocketProber, ProcTrafficSource(), opts.host, cwd)
    )

  /** Runs the UI and returns the exit code, 128 plus the signal number if a signal such as SIGTERM or SIGINT ended it.
    * The terminal is restored before an error is printed.
    */
  private def run(opts: CliOptions): Int =
    if !Posix.isTerminal(0) || !Posix.isTerminal(1) then
      System.err.println("owl: standard input and output must be a terminal")
      1
    else
      val features = modules(opts, os.pwd)
      val colorMode = ColorMode.detect(scala.sys.env)
      Posix.installResizeHandler()
      Posix.installTerminationHandlers()
      Posix.installStopHandlers()
      // before JobRunner starts the threads that send requests
      SttpHttpClient.init()
      val inbox = LinkedBlockingQueue[Inbound]()
      val jobs = JobRunner(out => inbox.put(Inbound.Job(out)))
      val loop = EventLoop(
        NativeTerminalIO,
        jobs,
        inbox,
        colorMode,
        () => Posix.localNow(),
        // after a stop the shell may have written over the screen, so a resume redraws it like a window change
        () => Posix.takeResize() | Posix.takeResume(),
        () => Posix.terminationSignal() != 0
      )
      val failure =
        try
          TerminalSession.run: () =>
            val (cols, rows) = NativeTerminalIO.size()
            val (state, cmds) = App.init(features, cols, rows, opts.feature)
            loop.run(state, cmds)
          None
        catch case e: Throwable => Some(e)
        finally jobs.shutdown()
      failure match
        case None if Posix.terminationSignal() != 0 => 128 + Posix.terminationSignal()
        case None                                   => 0
        case Some(e)                                =>
          System.err.println(s"owl: ${Option(e.getMessage).getOrElse(e.toString)}")
          e.printStackTrace()
          1
