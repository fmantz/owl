// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.app.{FeatureMsg, JobContext}
import owl.sys.{Conn, IfCounters, ProcNet, Proto}

/** The kernel's traffic tables as the traffic panel reads them. Nothing here throws. */
trait TrafficSource:
  /** The text of `/proc/net/dev`, the byte counters per interface. */
  def dev(): Either[String, String]

  /** The text of the socket table of `p`, e.g. `/proc/net/tcp6`. */
  def sockets(p: Proto): Either[String, String]

/** The real tables, read from `dir` (normally `/proc/net`). */
final class ProcTrafficSource(dir: os.Path = os.root / "proc" / "net") extends TrafficSource:
  def dev(): Either[String, String] = ProcNetSource.read(dir / "dev")

  def sockets(p: Proto): Either[String, String] = ProcNetSource.read(dir / p.table)

/** The traffic of one interface: its byte counters, the rates in bytes per second over the last interval (None until
  * its second sample), and the rates of the last [[TrafficModel.HistorySize]] intervals, oldest first.
  */
final case class IfTraffic(
    name: String,
    rxBytes: Long,
    txBytes: Long,
    rxRate: Option[Double] = None,
    txRate: Option[Double] = None,
    rxHistory: Vector[Double] = Vector.empty,
    txHistory: Vector[Double] = Vector.empty
)

/** The traffic of every interface in the kernel's order, as of the sample taken at `sampledAt`, in milliseconds of a
  * monotonic clock.
  */
final case class TrafficModel(ifaces: Vector[IfTraffic], sampledAt: Option[Long]):
  def iface(name: String): Option[IfTraffic] = ifaces.find(_.name == name)

object TrafficModel:
  /** The number of rates the histories keep: a minute at one sample per second. */
  val HistorySize = 60

  val empty: TrafficModel = TrafficModel(Vector.empty, None)

  /** `prev` updated with the `counters` read at `nowMillis`.
    *   - The rates are the counter deltas per second since `prev`; a counter that went down was reset in between, so
    *     all of its current value is new.
    *   - An interface new in `counters` gets its first sample, without rates; one missing from them is dropped.
    *   - A sample not later than `prev` only updates the counters; the rates and histories stay.
    */
  def sample(prev: TrafficModel, counters: Vector[IfCounters], nowMillis: Long): TrafficModel =
    val elapsed = prev.sampledAt.map(nowMillis - _).filter(_ > 0)
    val before = prev.ifaces.map(i => i.name -> i).toMap
    val ifaces = counters.map { c =>
      (before.get(c.name), elapsed) match
        case (Some(p), Some(ms)) =>
          val rx = rate(p.rxBytes, c.rxBytes, ms)
          val tx = rate(p.txBytes, c.txBytes, ms)
          IfTraffic(
            c.name,
            c.rxBytes,
            c.txBytes,
            Some(rx),
            Some(tx),
            capped(p.rxHistory :+ rx),
            capped(p.txHistory :+ tx)
          )
        case (Some(p), None) => p.copy(rxBytes = c.rxBytes, txBytes = c.txBytes)
        case (None, _)       => IfTraffic(c.name, c.rxBytes, c.txBytes)
    }
    TrafficModel(ifaces, Some(nowMillis))

  private def rate(before: Long, now: Long, ms: Long): Double =
    val delta = if now >= before then now - before else now
    delta * 1000.0 / ms

  private def capped(history: Vector[Double]): Vector[Double] = history.takeRight(HistorySize)

/** The connections of the traffic panel, grouped by protocol. */
object ConnGroups:
  /** Listening sockets first, then by local port and address, by remote address and port and by state, so the rows keep
    * their order from sample to sample. Compared field by field, without a key per comparison, as a busy host has many
    * sockets; those of a table share their address strings, so most address comparisons end at the reference check.
    */
  private val rowOrder: Ordering[Conn] = new Ordering[Conn]:
    def compare(a: Conn, b: Conn): Int =
      var c = java.lang.Boolean.compare(b.isListening, a.isListening)
      if c == 0 then c = Integer.compare(a.local.port, b.local.port)
      if c == 0 && (a.local.ip ne b.local.ip) then c = a.local.ip.compareTo(b.local.ip)
      if c == 0 && (a.remote.ip ne b.remote.ip) then c = a.remote.ip.compareTo(b.remote.ip)
      if c == 0 then c = Integer.compare(a.remote.port, b.remote.port)
      if c == 0 then c = a.state.compareTo(b.state)
      c

  /** The connections per protocol, in the order TCP, TCP6, UDP, UDP6; a protocol without any is left out. The size of a
    * group is its count.
    */
  def group(conns: Seq[Conn]): Vector[(Proto, Vector[Conn])] =
    val byProto = conns.groupBy(_.proto)
    Proto.values.toVector.flatMap(p => byProto.get(p).map(rows => p -> rows.sorted(using rowOrder).toVector))

/** The messages of the traffic job. */
enum TrafficMsg extends FeatureMsg:
  /** The counters of every interface, read at `nowMillis` of a monotonic clock, and the sockets of every table as
    * [[ConnGroups.group]]s them; None if the sockets weren't read, so the previous ones stay.
    */
  case TrafficSample(counters: Vector[IfCounters], groups: Option[Vector[(Proto, Vector[Conn])]], nowMillis: Long)

  /** `/proc/net/dev` can't be read. */
  case TrafficFailed(error: String)

/** The traffic sampling job, run once a second by the Network feature. */
object Traffic:
  /** The job key; the Network feature starts no new sample while one still runs. */
  val JobKey = "traffic"

  /** Milliseconds of a monotonic clock, so a change of the wall clock doesn't distort the rates. */
  def monotonicMillis(): Long = System.nanoTime() / 1000000L

  /** Reads one sample from `src`: emits [[TrafficMsg.TrafficSample]], with the time from `clock` taken right after the
    * counters, or [[TrafficMsg.TrafficFailed]] if they can't be read. A socket table that can't be read adds no
    * connections, as `tcp6` and `udp6` are missing without IPv6. The connections are grouped and sorted here, once per
    * sample and off the UI thread. Without `withSockets` only the counters are read, for the sparklines of a hidden
    * feature.
    */
  def trafficJob(
      src: TrafficSource,
      clock: () => Long = () => monotonicMillis(),
      withSockets: Boolean = true
  ): JobContext => Unit = ctx =>
    src.dev() match
      case Left(error) => ctx.emit(TrafficMsg.TrafficFailed(error))
      case Right(text) =>
        val counters = ProcNet.parseDev(text)
        val now = clock()
        val groups = Option.when(withSockets):
          ConnGroups.group(
            Proto.values.toVector.flatMap(p => src.sockets(p).fold(_ => Vector.empty, ProcNet.parseSockets(_, p)))
          )
        ctx.emit(TrafficMsg.TrafficSample(counters, groups, now))
