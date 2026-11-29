// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import java.util.concurrent.{BlockingQueue, TimeUnit}

import scala.util.control.NonFatal

import owl.ui.{Ansi, ColorMode, Key, KeyDecoder, ScreenBuffer}

/** What the main loop waits for: input bytes from the input thread and the output of jobs. */
enum Inbound:
  /** An input byte, 0–255. */
  case Data(byte: Int)

  /** The input ended or failed, e.g. because the terminal is gone; the loop quits. */
  case Closed

  case Job(out: JobRunner.Output)

/** The state of the main loop around the [[AppState]]: the key decoder, what the terminal shows (None forces a full
  * redraw), whether the app must be drawn again, the time of the next tick, of the last input byte and of the last
  * draw, whether the loop keeps running, whether keys are dropped until the next draw because a confirmation opened
  * since the last one, and until when a drawn confirmation only takes keys that cancel it.
  */
final case class LoopState(
    app: AppState,
    decoder: KeyDecoder = KeyDecoder(),
    screen: Option[ScreenBuffer] = None,
    redraw: Boolean = true,
    nextTick: Long = 0L,
    lastInput: Long = 0L,
    lastDraw: Long = 0L,
    running: Boolean = true,
    muted: Boolean = false,
    guardUntil: Long = 0L
)

/** The main loop of owl. An input thread reads bytes from `term` into `inbox`, where the jobs of `jobs` post their
  * output too. The loop takes everything that has arrived and passes it to [[step]], which decodes keys, applies the
  * events to [[App.update]], runs the resulting commands, sends a tick every second (read from `clock`) and writes the
  * changed part of the screen.
  *
  * The screen is drawn right after input, but after a batch of only job output at most once per
  * [[EventLoop.FrameMillis]], so a job that reports fast cannot keep the UI thread busy with drawing.
  *
  * A confirmation (the [[UiContext.Dialog]] context) only takes keys read after it was drawn: the keys of the same
  * batch, typed ahead or pasted before the user could see it, are dropped. For [[EventLoop.ConfirmGuardMillis]] after
  * the draw it only takes Esc and `c`, so input that arrives in the next batch cannot answer it with OK either.
  *
  * `takeResize` reports a window-change signal or a resume after a stop; the loop also polls the terminal size on every
  * step, at least every [[EventLoop.IdlePollMillis]], so a resize is noticed without the signal too. Once `terminated`
  * is true, e.g. after SIGTERM, the loop stops like on [[AppCmd.Quit]], so the terminal is restored on the normal path.
  */
final class EventLoop(
    term: TerminalIO,
    jobs: JobRunner,
    inbox: BlockingQueue[Inbound],
    colorMode: ColorMode,
    clock: () => WallClock,
    takeResize: () => Boolean = () => false,
    terminated: () => Boolean = () => false
):
  import EventLoop.*

  /** Runs the app from `app` and its init commands `cmds` until it quits or the input ends. Returns the final state. */
  def run(app: AppState, cmds: List[AppCmd]): AppState =
    startInputThread()
    var s = start(app, cmds)
    while s.running do s = step(s, await(timeout(s)))
    s.app

  /** The first step: runs the init commands `cmds`, sends the first tick and draws the whole screen. */
  def start(app: AppState, cmds: List[AppCmd]): LoopState =
    step(cmds.foldLeft(LoopState(app))(execute), Nil)

  /** Applies a resize, handles `inputs` (none after a timeout), resolves a lone ESC whose timeout passed, sends a due
    * tick and draws the screen if anything changed, unless `inputs` are only job output and the last draw was less than
    * [[EventLoop.FrameMillis]] ago. Stops early once the app quits or the process is told to end.
    */
  def step(s: LoopState, inputs: Seq[Inbound]): LoopState =
    val now = clock()
    var next = if terminated() then s.copy(running = false) else resize(s)
    for input <- inputs if next.running do next = handle(next, input, now.epochMillis)
    if next.running && next.decoder.waiting && now.epochMillis - next.lastInput >= flushDelay(next.decoder) then
      val (decoder, keys) = next.decoder.flush
      next = keys.foldLeft(next.copy(decoder = decoder))(key(now.epochMillis))
    if next.running && tickDue(next, now.epochMillis) then
      next = update(next, Event.Tick(now)).copy(nextTick = (now.epochMillis / 1000 + 1) * 1000)
    val jobsOnly = inputs.nonEmpty && inputs.forall(_.isInstanceOf[Inbound.Job])
    if !next.running || (jobsOnly && next.screen.isDefined && !frameDue(next, now.epochMillis)) then next
    else draw(next, now.epochMillis)

  /** How long to wait for input before the next [[step]]: until the next tick, but at most
    * [[EventLoop.IdlePollMillis]], only until the ESC, paste or drain timeout while the decoder holds an incomplete
    * key, and only until the next frame while a draw is held back.
    */
  def timeout(s: LoopState): Long =
    val now = clock().epochMillis
    val limit =
      if s.decoder.waiting then
        val delay = flushDelay(s.decoder)
        (delay - (now - s.lastInput)).max(1L).min(delay).min(IdlePollMillis)
      else IdlePollMillis
    val frame = if s.redraw then (FrameMillis - (now - s.lastDraw)).max(0L).min(FrameMillis) else limit
    (s.nextTick - now).max(0L).min(limit).min(frame)

  /** Waits up to `millis` for input, then takes everything else that has arrived, up to [[EventLoop.MaxBatch]]. */
  private def await(millis: Long): List[Inbound] =
    val first = inbox.poll(millis, TimeUnit.MILLISECONDS)
    val batch = List.newBuilder[Inbound]
    var item = first
    var n = 0
    while item != null do
      batch += item
      n += 1
      item = if n < MaxBatch then inbox.poll() else null
    batch.result()

  private def startInputThread(): Unit =
    val t = Thread(() => readInput(), "owl-input")
    t.setDaemon(true)
    t.start()

  private def readInput(): Unit =
    var open = true
    while open do
      val b = try term.readByte()
      catch case NonFatal(_) => -1
      if b < 0 then
        inbox.put(Inbound.Closed)
        open = false
      else inbox.put(Inbound.Data(b & 0xff))

  private def handle(s: LoopState, input: Inbound, now: Long): LoopState = input match
    case Inbound.Data(b) =>
      val (decoder, keys) = s.decoder.feed(b)
      keys.foldLeft(s.copy(decoder = decoder, lastInput = now))(key(now))
    case Inbound.Closed   => s.copy(running = false)
    case Inbound.Job(out) => jobs.receive(out).fold(s)(update(s, _))

  private def key(now: Long)(s: LoopState, k: Key): LoopState =
    val dropped = s.muted || (guarded(s, now) && !CancelKeys.contains(k))
    if s.running && (!dropped || k == App.QuitNow) then update(s, Event.Input(k)) else s

  // a clock that went back by more than the guard ends it
  private def guarded(s: LoopState, now: Long): Boolean =
    confirming(s.app) && now < s.guardUntil && s.guardUntil - now <= ConfirmGuardMillis

  /** Applies a size change, and forces a full redraw after a window-change signal or a resume. */
  private def resize(s: LoopState): LoopState =
    val signalled = takeResize()
    val (cols, rows) = term.size()
    if cols > 0 && rows > 0 && (cols != s.app.cols || rows != s.app.rows) then
      update(s, Event.Resize(cols, rows)).copy(screen = None)
    else if signalled then s.copy(screen = None, redraw = true)
    else s

  // a clock that went back by more than a tick restarts the ticks
  private def tickDue(s: LoopState, now: Long): Boolean = now >= s.nextTick || s.nextTick - now > 1000

  // likewise a clock that went back allows the next frame
  private def frameDue(s: LoopState, now: Long): Boolean = now - s.lastDraw >= FrameMillis || now < s.lastDraw

  private def update(s: LoopState, event: Event): LoopState =
    val (app, cmds) = App.update(s.app, event)
    val opened = confirming(app) && !confirming(s.app)
    cmds.foldLeft(s.copy(app = app, redraw = true, muted = s.muted || opened))(execute)

  private def confirming(app: AppState): Boolean = app.activeSlot.context == UiContext.Dialog

  private def execute(s: LoopState, cmd: AppCmd): LoopState = cmd match
    case AppCmd.Start(feature, key, job) =>
      jobs.start(feature, key, job)
      s
    case AppCmd.Cancel(feature, key) =>
      jobs.cancel(feature, key)
      s
    case AppCmd.Quit => s.copy(running = false)

  /** Renders the app and writes the difference to what the terminal shows, if there is any. */
  private def draw(s: LoopState, now: Long): LoopState =
    if !s.redraw then s
    else
      val screen = App.render(s.app)
      val out = Ansi.frame(s.screen, screen, colorMode)
      if out.nonEmpty then
        term.write(out)
        term.flush()
      val guardUntil = if s.muted && confirming(s.app) then now + ConfirmGuardMillis else s.guardUntil
      s.copy(screen = Some(screen), redraw = false, lastDraw = now, muted = false, guardUntil = guardUntil)

object EventLoop:
  /** How long the decoder waits for the rest of an escape sequence before a lone ESC counts as the Esc key. */
  val EscTimeoutMillis = 30L

  /** How long the decoder waits for the end of a bracketed paste before it takes the text so far. */
  val PasteTimeoutMillis = 500L

  /** How long the input must be idle before the decoder stops dropping the rest of a paste that timed out. */
  val DrainTimeoutMillis = 2000L

  /** How long the decoder may wait for more bytes of `d` before [[KeyDecoder.flush]]. */
  private def flushDelay(d: KeyDecoder): Long =
    if d.draining then DrainTimeoutMillis else if d.paste.isDefined then PasteTimeoutMillis else EscTimeoutMillis

  /** The longest wait for input, so resizes are noticed quickly. */
  val IdlePollMillis = 100L

  /** The shortest time between two draws after only job output, about 30 frames per second. */
  val FrameMillis = 33L

  /** How long after a confirmation was first drawn it only takes [[CancelKeys]]: less than anyone needs to read it. */
  val ConfirmGuardMillis = 200L

  /** The keys that cancel every confirmation (`[c] Cancel`, Esc). */
  private val CancelKeys = Set[Key](Key.Ch('c'), Key.Esc)

  /** The most inputs handled before the screen is drawn again. */
  val MaxBatch = 512
