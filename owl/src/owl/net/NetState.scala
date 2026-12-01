// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.sys.{Conn, Proto}
import owl.ui.Rect
import owl.ui.widgets.ListCursor

/** Where the subnet to scan comes from. */
enum SubnetSetting:
  /** The auto-detection job has not reported yet. */
  case Detecting

  /** Auto-detected as the subnet of the primary interface `iface`. */
  case Detected(subnet: Cidr, iface: String)

  /** Given with `--subnet` or in the settings dialog. */
  case Chosen(subnet: Cidr)

  /** Auto-detection failed with `error`; the subnet must be set with `[p]`. */
  case Failed(error: String)

  /** The subnet to scan, once known. */
  def cidr: Option[Cidr] = this match
    case Detected(c, _) => Some(c)
    case Chosen(c)      => Some(c)
    case _              => None

/** The state of the scan: never started, running, stopped by the user or after an error, or done. */
enum ScanPhase:
  case Idle, Running, Stopped, Done

/** What a scan covers: this machine only (`[s]`), or every device of the subnet (`[S]`). */
enum ScanMode(val label: String):
  case ThisHost extends ScanMode("this host")
  case Network extends ScanMode("network")

/** This machine's own address as a scan of this host looks it up: not reported yet, found, or not found. */
enum OwnAddress:
  case Pending
  case Found(ip: Ipv4)

  /** Not found, for the reason `error`; only `127.0.0.1` is scanned. */
  case Failed(error: String)

/** The results of a scan of this host: `own`, this machine's address, and `found`, every host the scan reported. */
final case class HostScan(own: OwnAddress = OwnAddress.Pending, found: HostTable = HostTable.empty):
  def merge(info: HostInfo): HostScan = copy(found = found.merge(info))

  /** The rows to show: the own address, and `127.0.0.1` unless the own address is found and has all its open ports. */
  lazy val table: HostTable =
    val loopback = found.get(Ipv4.Loopback)
    own match
      case OwnAddress.Found(ip) =>
        val ownHost = found.get(ip)
        val ownPorts = ownHost.fold(Set.empty[Int])(_.openPorts.toSet)
        HostTable.of(ownHost.toVector ++ loopback.filterNot(_.openPorts.forall(ownPorts)))
      case _ => HostTable.of(loopback.toVector)

/** The results of the running or the last scan, by its mode. */
enum ScanResults(val mode: ScanMode):
  /** The devices of the subnet. */
  case Network(hosts: HostTable) extends ScanResults(ScanMode.Network)

  /** This machine, with its rows from [[HostScan.table]]. */
  case ThisHost(scan: HostScan) extends ScanResults(ScanMode.ThisHost)

  /** The hosts to list. */
  def table: HostTable = this match
    case Network(hosts) => hosts
    case ThisHost(scan) => scan.table

  /** Adds what `info` tells about its host. */
  def merge(info: HostInfo): ScanResults = this match
    case Network(hosts) => Network(hosts.merge(info))
    case ThisHost(scan) => ThisHost(scan.merge(info))

object ScanResults:
  /** The results of a scan in `mode` before anything is found. */
  def empty(mode: ScanMode): ScanResults = mode match
    case ScanMode.Network  => Network(HostTable.empty)
    case ScanMode.ThisHost => ThisHost(HostScan())

/** The state of the Network feature.
  *
  * `subnet` and `ports` are the scan settings, and `results` those of the running or the last scan, none before the
  * first or after a changed subnet; `hosts` lists them, with `cursor` on the selected one (`offset` is the host shown
  * at the top), and `portScroll` is the first line shown of the ports of the selected host, if they are too long for
  * the list. `scanned` of `total` addresses are scanned. `traffic` and `connGroups` (the connections per protocol, see
  * [[ConnGroups.group]]) are the latest traffic sample; `trafficScroll` is the first line of the traffic panel shown.
  * `dialog` is the open settings dialog. `customPorts` is the `--ports` text unless it is `common` or `all`, valid or
  * not, which the dialog shows as typed until settings are applied. `inputErrors` are the errors of invalid `--subnet`
  * and `--ports` values, kept until settings are applied; `scanError` and `trafficError` are the errors of the latest
  * scan and traffic sample. `sampling` is true while a traffic job runs. `area` is the content area, and `tick` counts
  * the clock ticks for the spinner.
  */
final case class NetState(
    subnet: SubnetSetting,
    ports: PortSpec = PortSpec.Common,
    results: Option[ScanResults] = None,
    cursor: ListCursor = ListCursor(),
    portScroll: Int = 0,
    phase: ScanPhase = ScanPhase.Idle,
    scanned: Long = 0,
    total: Long = 0,
    traffic: TrafficModel = TrafficModel.empty,
    connGroups: Vector[(Proto, Vector[Conn])] = Vector.empty,
    trafficScroll: Int = 0,
    dialog: Option[ScanSettingsDialog] = None,
    customPorts: Option[String] = None,
    inputErrors: Vector[String] = Vector.empty,
    scanError: Option[String] = None,
    trafficError: Option[String] = None,
    sampling: Boolean = false,
    area: Rect = NetState.DefaultArea,
    tick: Int = 0
):
  def running: Boolean = phase == ScanPhase.Running

  /** The mode of the running or the last scan. */
  def mode: Option[ScanMode] = results.map(_.mode)

  /** The mode `[r]` repeats: the last one, or the network if no scan ran yet. */
  def repeatMode: ScanMode = mode.getOrElse(ScanMode.Network)

  /** The hosts found so far. */
  def hosts: HostTable = results.fold(HostTable.empty)(_.table)

  /** The hosts in list order, by IP. */
  def rows: Vector[HostInfo] = hosts.rows

  def selected: Option[HostInfo] = hosts.at(cursor.selected)

  /** All errors to show, oldest cause first. */
  def errors: Vector[String] =
    val detect = subnet match
      case SubnetSetting.Failed(error) => Vector(error)
      case _                           => Vector.empty
    inputErrors ++ detect ++ scanError ++ trafficError

  /** The state with `r` as the results, the same host still selected if it is in them, and the cursor fitted to the
    * list.
    */
  def withResults(r: ScanResults): NetState =
    val index = selected.flatMap(h => r.table.indexOf(h.ip))
    copy(results = Some(r))
      .fitted(cursor.copy(selected = index.getOrElse(cursor.selected)), index.fold(0)(_ => portScroll))

  /** `c` fitted to the host list as it is drawn in `area`, see [[NetView.fitTall]]; another selected host shows its
    * ports from the first line.
    */
  def withCursor(c: ListCursor): NetState = fitted(c, if c.selected == cursor.selected then portScroll else 0)

  private def fitted(c: ListCursor, scroll: Int): NetState =
    val list = NetView.listRect(area)
    val height = NetView.hostHeights(hosts, list.w, c.selected.min(hosts.size - 1).max(0))
    val next = copy(cursor = NetView.fitTall(c, hosts.size, height, list.h - 1))
    next.copy(portScroll = scroll.min(NetView.maxPortScroll(next)).max(0))

object NetState:
  /** The content area until the first resize tells the real one: that of an 80×24 terminal. */
  val DefaultArea: Rect = Rect(1, 1, 78, 13)
