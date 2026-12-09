// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import java.util.concurrent.{
  ExecutionException,
  ExecutorCompletionService,
  Executors,
  Semaphore,
  ThreadFactory,
  TimeUnit
}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import owl.app.{FeatureMsg, JobContext}
import owl.net.{Ipv4, PortProber, ProbeResult, TrafficSource}
import owl.rest.openapi.{ApiSpec, OpenApiParser, SpecLoader}
import owl.sys.{Posix, ProcNet, Proto}
import owl.util.Units

/** A spec found by discovery: where it is served and what it describes. */
final case class DiscoveredSpec(host: String, port: Int, url: String, title: String, version: String, spec: ApiSpec):
  /** `host:port – <title> <version>`, e.g. `localhost:8080 – Swagger Petstore 1.0.7`. */
  def label: String =
    val name = Vector(title, version).map(_.trim).filter(_.nonEmpty).mkString(" ")
    s"${Target.authority(host, Some(port))} – ${if name.isEmpty then "(untitled)" else name}"

  /** The rows of the endpoint tree of `spec`, grouped once when first needed (see [[RestView.treeRows]]). */
  lazy val treeRows: Vector[TreeRow] = RestView.treeRows(spec)

/** The messages of the discovery job: progress from `DiscoveryProgress(0, total)` on, `SpecFound` as each spec is
  * found, and `DiscoveryDone` last.
  */
enum DiscoveryMsg extends FeatureMsg:
  case SpecFound(spec: DiscoveredSpec)

  /** `done` of the `total` candidate ports (or the one spec URL) are checked. */
  case DiscoveryProgress(done: Int, total: Int)

  /** Discovery is over with `found` specs; without any, `error` says why, e.g. that no port is open. */
  case DiscoveryDone(found: Int, error: Option[String])

/** Finds OpenAPI specs on a [[Target]]. */
object Discovery:
  /** The job key: a new discovery supersedes one that still runs. */
  val JobKey = "discovery"

  /** The ports tried on a host other than localhost. */
  val DefaultPorts: Vector[Int] = Vector(80, 443, 3000, 5000) ++ (8000 to 8090)

  /** The paths tried on every port, in order. */
  val Paths: Vector[String] = Vector(
    "/openapi.json",
    "/openapi.yaml",
    "/v3/api-docs",
    "/swagger.json",
    "/v2/api-docs",
    "/docs/openapi.json",
    "/api-docs"
  )

  /** The most ports checked at the same time. */
  val Concurrency = 16

  /** The timeout of the TCP pre-check of a port, in milliseconds. */
  val ProbeTimeoutMs = 400

  /** The timeout of one spec download. */
  val FetchTimeout: FiniteDuration = 5.seconds

  /** The most bytes of a candidate URL's body read at first. A larger 2xx body is fetched again in full, one URL at a
    * time (see [[fullBodies]]), so that the ports checked at once don't each hold a body of up to
    * [[HttpResponse.MaxBodyBytes]] that is mostly no spec.
    */
  val ProbeBytes: Int = 256 * 1024

  /** Allows one body fetched in full at a time, from its download to the end of its parse, across all jobs: superseded
    * jobs can't stack up parses, and those that wait see that they are cancelled before they start.
    */
  private val fullBodies = Semaphore(1)

  /** How often the job looks at cancellation while it waits for results, in milliseconds. */
  private val PollMillis = 20L

  /** Resolves a host name: Left if it can't be resolved, else its first IPv4 address, None if it has only IPv6 ones. */
  type Lookup = String => Either[String, Option[Ipv4]]

  /** The ports to look for specs on: an explicit port alone; on localhost or a loopback address the `listening` TCP
    * ports (see [[ProcNet.listeningTcpPorts]]); on any other host the [[DefaultPorts]]. A spec URL has its own port.
    */
  def candidatePorts(target: Target, listening: Vector[Int]): Vector[Int] = target match
    case Target.Host(_, Some(port))                         => Vector(port)
    case Target.Host(host, None) if Target.isLoopback(host) => listening
    case Target.Host(_, None)                               => DefaultPorts
    case Target.SpecUrl(url)                                => Target.origin(url).map(_._2).toVector

  /** The URLs tried on `host:port`: every path of [[Paths]] over HTTP, then every one over HTTPS. */
  def candidateUrls(host: String, port: Int): Vector[String] =
    val authority = Target.authority(host, Some(port))
    for
      scheme <- Vector("http", "https")
      path <- Paths
    yield s"$scheme://$authority$path"

  /** The discovery of `target` as a job.
    *
    * A [[Target.SpecUrl]] is fetched directly. On a [[Target.Host]] each candidate port is checked, at most
    * [[Concurrency]] at once:
    *   1. on a host other than localhost, a TCP connect with `prober` must find the port open first (skipped for a host
    *      with only IPv6 addresses);
    *   1. the [[candidateUrls]] are fetched in order until one answers 2xx with a spec that [[SpecLoader]] and
    *      [[OpenApiParser]] read, so a port gives at most one spec. A failure without any HTTP response, e.g. a TLS
    *      port that drops plain HTTP, skips the other paths of that scheme on that port. Only the first [[ProbeBytes]]
    *      of a body are read at first; a larger one is fetched again in full and read, one at a time.
    *
    * The listening ports of localhost come from the TCP tables of `traffic`; `lookup` resolves a host name.
    */
  def discoverJob(
      target: Target,
      http: HttpClient,
      prober: PortProber,
      traffic: TrafficSource,
      lookup: Lookup = systemLookup
  ): JobContext => Unit = ctx =>
    target match
      case Target.SpecUrl(url) => fetchUrl(url, http, ctx)
      case h: Target.Host      => discoverHost(h, http, prober, traffic, lookup, ctx)

  /** Resolves `host` with the system resolver. */
  def systemLookup(host: String): Either[String, Option[Ipv4]] =
    Posix.hostAddress(host).left.map(_ => s"Cannot resolve $host").map(_.map(Ipv4(_)))

  /** The spec at `url`, or why there is none; fetched and read while holding [[fullBodies]]. */
  def fetchSpec(http: HttpClient, url: String, ctx: JobContext): Either[String, ApiSpec] =
    holdingFullBodies {
      if ctx.isCancelled then Left(cancelled(url))
      else http.send(HttpRequest.get(url), FetchTimeout).left.map(e => s"$url: $e").flatMap(specIn(_, url, ctx))
    }

  private def holdingFullBodies[A](body: => A): A =
    fullBodies.acquire()
    try body
    finally fullBodies.release()

  private def cancelled(url: String): String = s"$url: cancelled"

  /** The spec in `resp`, the response from `url`: a 2xx that is no HTML page, not truncated, and that [[SpecLoader]]
    * and [[OpenApiParser]] read. A document that makes them fail, e.g. one nested too deeply, is no spec either.
    * Neither of them starts once `ctx` is cancelled.
    */
  private def specIn(resp: HttpResponse, url: String, ctx: JobContext): Either[String, ApiSpec] =
    if !resp.isSuccess then Left(s"$url: HTTP ${resp.status}")
    else if isHtml(resp) then Left(s"$url: an HTML page, not a spec")
    else if resp.truncated then Left(s"$url: larger than ${Units.bytes(HttpResponse.MaxBodyBytes)}, not a spec")
    else
      val json = resp.contentType.exists(_.toLowerCase.contains("json"))
      def unlessCancelled[A](step: => Either[String, A]) = if ctx.isCancelled then Left(cancelled(url)) else step
      try
        unlessCancelled(SpecLoader.load(resp.body, url, json)).flatMap: doc =>
          unlessCancelled(OpenApiParser.parse(doc, Some(url)).left.map(e => s"$url: $e"))
      catch case NonFatal(e) => Left(s"$url: cannot read the spec: $e")

  private def isHtml(resp: HttpResponse): Boolean = resp.contentType.exists(_.toLowerCase.contains("text/html"))

  /** The spec at `url` for discovery, or why there is none: first read up to [[ProbeBytes]]; a 2xx body that is larger
    * and no HTML page is fetched again with the full limit and read while holding [[fullBodies]]. None without any HTTP
    * response.
    */
  private def probe(http: HttpClient, url: String, ctx: JobContext): Option[Either[String, ApiSpec]] =
    http.send(HttpRequest.get(url), FetchTimeout, ProbeBytes).toOption.map { first =>
      if !first.truncated || !first.isSuccess || isHtml(first) then specIn(first, url, ctx)
      else
        holdingFullBodies {
          if ctx.isCancelled then Left(cancelled(url))
          else specIn(http.send(HttpRequest.get(url), FetchTimeout).getOrElse(first), url, ctx)
        }
    }

  private def found(host: String, port: Int, url: String, spec: ApiSpec): DiscoveredSpec =
    DiscoveredSpec(host, port, url, spec.title, spec.version, spec)

  private def fetchUrl(url: String, http: HttpClient, ctx: JobContext): Unit =
    ctx.emit(DiscoveryMsg.DiscoveryProgress(0, 1))
    val result = fetchSpec(http, url, ctx)
    val (host, port) = Target.origin(url).getOrElse((url, 0))
    result.foreach(spec => ctx.emit(DiscoveryMsg.SpecFound(found(host, port, url, spec))))
    ctx.emit(DiscoveryMsg.DiscoveryProgress(1, 1))
    ctx.emit(DiscoveryMsg.DiscoveryDone(if result.isRight then 1 else 0, result.left.toOption))

  private def discoverHost(
      target: Target.Host,
      http: HttpClient,
      prober: PortProber,
      traffic: TrafficSource,
      lookup: Lookup,
      ctx: JobContext
  ): Unit =
    val host = target.host
    val local = Target.isLoopback(host)
    val plan =
      for
        listening <- if local && target.port.isEmpty then listeningPorts(traffic) else Right(Vector.empty)
        ip <-
          if local || host.contains(':') then Right(None)
          else Ipv4.parse(host).fold(_ => lookup(host), a => Right(Some(a)))
      yield (candidatePorts(target, listening), ip)
    plan match
      case Left(error)        => ctx.emit(DiscoveryMsg.DiscoveryDone(0, Some(error)))
      case Right((ports, ip)) =>
        val open = AtomicInteger(0)
        def check(port: Int): Option[DiscoveredSpec] =
          if ip.exists(a => prober.probe(a, port, ProbeTimeoutMs) != ProbeResult.Open) then None
          else
            open.incrementAndGet()
            firstSpec(host, port, http, ctx)
        val found = checkAll(ports, check, ctx)
        val error = Option.when(found == 0) {
          if ports.isEmpty then s"No listening TCP ports on $host"
          else if open.get == 0 then s"No open port on $host (${count(ports.size, "port")} tried)"
          else s"No OpenAPI spec on $host (${count(open.get, "port")} tried)"
        }
        ctx.emit(DiscoveryMsg.DiscoveryDone(found, error))

  private def count(n: Int, noun: String): String = if n == 1 then s"1 $noun" else s"$n ${noun}s"

  /** The TCP ports listening on localhost; `tcp6` is missing without IPv6. */
  private def listeningPorts(traffic: TrafficSource): Either[String, Vector[Int]] =
    traffic.sockets(Proto.Tcp).map(tcp => ProcNet.listeningTcpPorts(tcp, traffic.sockets(Proto.Tcp6).getOrElse("")))

  /** The first spec among the [[candidateUrls]] of `host:port`. */
  private def firstSpec(host: String, port: Int, http: HttpClient, ctx: JobContext): Option[DiscoveredSpec] =
    candidateUrls(host, port).grouped(Paths.size).foldLeft(Option.empty[DiscoveredSpec]) { (result, urls) =>
      result.orElse {
        val attempts = urls.iterator.takeWhile(_ => !ctx.isCancelled).map { url =>
          probe(http, url, ctx) match
            case None       => Left(()) // no HTTP response: this scheme doesn't work here
            case Some(spec) => Right(spec.toOption.map(found(host, port, url, _)))
        }
        attempts.takeWhile(_.isRight).collectFirst { case Right(Some(s)) => s }
      }
    }

  /** Runs `check` on every port on a pool of at most [[Concurrency]] threads and emits each spec as it is found, with
    * the progress after each port. A check that fails counts as a port without a spec. Returns the number of specs
    * found; stops early once `ctx` is cancelled.
    */
  private def checkAll(ports: Vector[Int], check: Int => Option[DiscoveredSpec], ctx: JobContext): Int =
    val total = ports.size
    ctx.emit(DiscoveryMsg.DiscoveryProgress(0, total))
    if total == 0 then 0
    else
      val pool = Executors.newFixedThreadPool(total.min(Concurrency), DaemonThreads)
      val results = ExecutorCompletionService[Option[DiscoveredSpec]](pool)
      val stopping = AtomicBoolean(false)
      ports.foreach(p => results.submit(() => if stopping.get || ctx.isCancelled then None else check(p)))
      var done = 0
      var found = 0
      try
        while done < total && !ctx.isCancelled do
          val next = results.poll(PollMillis, TimeUnit.MILLISECONDS)
          if next != null then
            done += 1
            val spec =
              try next.get()
              catch case _: ExecutionException => None
            spec.foreach { s =>
              found += 1
              ctx.emit(DiscoveryMsg.SpecFound(s))
            }
            ctx.emit(DiscoveryMsg.DiscoveryProgress(done, total))
      finally
        stopping.set(true)
        // no shutdownNow: interrupting a thread that wakes from Thread.sleep can kill a Scala Native process with
        // SIGPIPE; the queued checks see `stopping` and end at once
        pool.shutdown()
      found

  private object DaemonThreads extends ThreadFactory:
    private val count = AtomicInteger(0)

    def newThread(r: Runnable): Thread =
      val t = Thread(r, s"owl-discovery-${count.incrementAndGet()}")
      t.setDaemon(true)
      t
