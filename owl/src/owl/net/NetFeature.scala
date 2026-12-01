// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.app.{Binding, Cmd, FeatureId, FeatureModule, FeatureMsg, JobContext, JobFailed, MenuRow, UiContext, Update}
import owl.app.WallClock
import owl.ui.{Key, Rect, Role, ScreenBuffer, Span, Theme}
import owl.ui.widgets.{ListCursor, StatusLine, StatusView}
import owl.util.Units

/** The messages of the subnet detection job, and those a scan of this host sends before its [[ScanMsg]]s. */
enum NetMsg extends FeatureMsg:
  /** The primary interface `iface` is connected to `cidr`. */
  case SubnetDetected(cidr: Cidr, iface: String)

  /** No subnet could be detected, for the reason `error`. */
  case DetectFailed(error: String)

  /** This machine's own address on the primary interface is `ip`. */
  case OwnAddressFound(ip: Ipv4)

  /** This machine's own address could not be found, for the reason `error`; only `127.0.0.1` is scanned. */
  case OwnAddressFailed(error: String)

/** Feature 2, hosts, ports and traffic (spec §3): the hosts a TCP connect scan finds on the left, and the traffic per
  * interface and the open connections on the right.
  *
  * A scan only runs when started: `[s]` scans this machine, its own address on the primary interface and `127.0.0.1`;
  * `[S]` the subnet of `--subnet` (`subnetArg`) or else the auto-detected one. Either key stops a running scan, and
  * `[r]` repeats the last one. Both probe the ports of `--ports` (`portsArg`) or the common ones, and `[p]` changes the
  * subnet and the ports. Every scan replaces the results of the last. Invalid arguments keep the defaults and show
  * their errors, and `[p]` offers an invalid `--ports` text for correction. The traffic is sampled once a second, also
  * while another feature is shown, so the sparklines have no gaps. All IO goes through `net`, `traffic`, `prober` and
  * `resolver`, in jobs; `clock` is the monotonic clock of the traffic samples.
  */
final class NetFeature(
    net: NetSource,
    traffic: TrafficSource,
    prober: PortProber,
    resolver: Resolver,
    subnetArg: Option[String] = None,
    portsArg: Option[String] = None,
    clock: () => Long = () => Traffic.monotonicMillis()
) extends FeatureModule[NetState]:
  import NetFeature.*

  val id: FeatureId = FeatureId.Network

  /** The settings from the arguments, the detection job if `--subnet` gave no valid subnet, and the first traffic
    * sample.
    */
  def init: Update[NetState] =
    val subnet = subnetArg.map(Cidr.parse)
    val ports = portsArg.map(PortSpec.parse)
    val spec = ports.flatMap(_.toOption)
    val errors = subnet.flatMap(_.left.toOption).map(e => s"--subnet: $e").toVector ++
      ports.flatMap(_.left.toOption).map(e => s"--ports: $e")
    val setting = subnet.flatMap(_.toOption).fold(SubnetSetting.Detecting)(SubnetSetting.Chosen(_))
    val s = NetState(
      setting,
      spec.getOrElse(PortSpec.Common),
      customPorts = portsArg.filter(_ => spec.forall(PortsChoice.of(_) == PortsChoice.Custom)),
      inputErrors = errors,
      sampling = true
    )
    val detect = if setting == SubnetSetting.Detecting then List(Cmd.Start(DetectJob, detectJob(net))) else Nil
    (s, detect :+ sample(withSockets = true))

  def context(s: NetState): UiContext = if s.dialog.isDefined then UiContext.TextField else UiContext.List

  def bindings(s: NetState): List[Binding[NetState]] = s.dialog.fold(listBindings(s))(d => dialogBindings(d.focus))

  /** Keys without a binding go to the focused part of the settings dialog. */
  override def onKey(s: NetState, k: Key): Update[NetState] = edit(k)(s)

  def onMsg(s: NetState, m: FeatureMsg): Update[NetState] = m match
    case NetMsg.SubnetDetected(cidr, iface) if s.subnet == SubnetSetting.Detecting =>
      (s.copy(subnet = SubnetSetting.Detected(cidr, iface)), Nil)
    case NetMsg.DetectFailed(error) if s.subnet == SubnetSetting.Detecting =>
      (s.copy(subnet = SubnetSetting.Failed(error)), Nil)
    case NetMsg.OwnAddressFound(ip)              => (withOwnAddress(s, OwnAddress.Found(ip)), Nil)
    case NetMsg.OwnAddressFailed(error)          => (withOwnAddress(s, OwnAddress.Failed(error)), Nil)
    case ScanMsg.ScanStarted(total) if s.running => (s.copy(total = total), Nil)
    case ScanMsg.HostFound(host) if s.running    =>
      (s.results.fold(s)(r => s.withResults(r.merge(host))), Nil)
    case ScanMsg.ScanProgress(done, total) if s.running => (s.copy(scanned = done, total = total), Nil)
    case ScanMsg.ScanFinished(stopped) if s.running     =>
      (s.copy(phase = if stopped then ScanPhase.Stopped else ScanPhase.Done), Nil)
    case TrafficMsg.TrafficSample(counters, groups, now) =>
      val conns = groups.getOrElse(s.connGroups)
      val traffic = TrafficModel.sample(s.traffic, counters, now)
      (s.copy(traffic = traffic, connGroups = conns, trafficError = None, sampling = false), Nil)
    case TrafficMsg.TrafficFailed(error)          => (s.copy(trafficError = Some(error), sampling = false), Nil)
    case JobFailed(ScanJob, message) if s.running =>
      (s.copy(phase = ScanPhase.Stopped, scanError = Some(s"Scan failed: $message")), Nil)
    case JobFailed(Traffic.JobKey, message) => (s.copy(trafficError = Some(message), sampling = false), Nil)
    case JobFailed(DetectJob, message) if s.subnet == SubnetSetting.Detecting =>
      (s.copy(subnet = SubnetSetting.Failed(message)), Nil)
    case _ => (s, Nil)

  /** Samples the traffic on every tick, whether the feature is shown or not, unless the last sample still runs; the
    * connections only while it is shown. A slow sample is not superseded, so it still delivers; the rates use the time
    * measured between the samples.
    */
  override def onTick(s: NetState, now: WallClock, active: Boolean): Update[NetState] =
    if s.sampling then (s.copy(tick = s.tick + 1), Nil)
    else (s.copy(tick = s.tick + 1, sampling = true), List(sample(withSockets = active)))

  override def onResize(s: NetState, area: Rect): NetState = s.copy(area = area).withCursor(s.cursor)

  /** The host list, the separator, the traffic panel, and the settings dialog over them while it is open. */
  def render(s: NetState, buf: ScreenBuffer, area: Rect): Unit =
    buf.fill(area, Theme(Role.Normal))
    val (list, sep, panel) = NetView.split(area)
    NetView.drawHosts(buf, list, s)
    for y <- area.y until area.bottom do buf.put(sep, y, "│", Theme(Role.Border))
    NetView.drawTraffic(buf, panel, s)
    s.dialog.foreach(_.draw(buf, area))

  /** The subnet, the ports, the scan state with the number of hosts found, the errors, and the progress of a running
    * scan.
    */
  def status(s: NetState): StatusView =
    val lines = Vector.newBuilder[StatusLine]
    lines += StatusLine.of(Span(s"Subnet: ${subnetText(s.subnet)}"))
    lines += StatusLine.of(Span(s"Ports: ${s.ports.describe}"))
    lines += StatusLine(scanLine(s))
    s.results match
      case Some(ScanResults.ThisHost(HostScan(OwnAddress.Failed(error), _))) =>
        lines += StatusLine.of(Span(s"! own address not found ($error); scanning 127.0.0.1 only", Role.StatusWarn))
      case _ => ()
    for e <- s.errors do lines += StatusLine.of(Span(s"✗ $e", Role.StatusError))
    StatusView(lines.result(), Option.when(s.running)((s.scanned, s.total, "Scanning")))

  def help: Seq[(String, String)] = Binding.helpRows(
    listBindings(NetState(SubnetSetting.Detecting)) ++ SettingsFocus.values.flatMap(dialogBindings)
  )

  private def listBindings(s: NetState): List[Binding[NetState]] =
    val overflow = NetView.maxTrafficScroll(s, NetView.trafficRect(s.area)) > 0
    def nav(key: Key, keyLabel: String, label: String, short: String, help: String, enabled: Boolean = true)(
        run: NetState => Update[NetState]
    ) = Binding[NetState](List(key), keyLabel, label, short, help, MenuRow.Global, enabled)(run)
    List(
      Binding[NetState](
        List(Key.Ch('s')),
        "s",
        if s.running then "Stop" else "Scan host",
        if s.running then "" else "Host",
        "Scan this host's ports, or stop the running scan"
      )(toggleScan(ScanMode.ThisHost)),
      Binding[NetState](
        List(Key.Ch('S')),
        "S",
        if s.running then "Stop" else "Scan net",
        if s.running then "" else "Net",
        "Scan every device in the subnet, or stop the running scan",
        enabled = s.running || canStart(s, ScanMode.Network)
      )(toggleScan(ScanMode.Network)),
      Binding[NetState](
        List(Key.Ch('r')),
        "r",
        "Rescan",
        "Re",
        "Clear the results and repeat the last scan, or scan the network if none ran yet",
        enabled = canStart(s, s.repeatMode)
      )(rescan),
      Binding[NetState](
        List(Key.Ch('p')),
        "p",
        "Settings",
        "Set",
        "Edit the subnet and the ports to scan (not while a scan runs)",
        enabled = !s.running
      )(openSettings),
      nav(Key.Up, "↑↓", "Move", "", "Select the previous or the next host, or scroll its ports if they don't fit")(
        move(Key.Up)
      ),
      nav(Key.Down, "↑↓", "Move", "", "Select the previous or the next host, or scroll its ports if they don't fit")(
        move(Key.Down)
      ),
      nav(
        Key.PageUp,
        "PgUp/PgDn",
        "Page",
        "Pg",
        "Move the host selection by a page, or scroll its ports if they don't fit"
      )(move(Key.PageUp)),
      nav(
        Key.PageDown,
        "PgUp/PgDn",
        "Page",
        "Pg",
        "Move the host selection by a page, or scroll its ports if they don't fit"
      )(move(Key.PageDown)),
      nav(Key.Home, "Home/End", "Ends", "End", "Select the first or the last host")(move(Key.Home)),
      nav(Key.End, "Home/End", "Ends", "End", "Select the first or the last host")(move(Key.End)),
      Binding[NetState](
        List(Key.Ch('[')),
        "[/]",
        "Traffic",
        "Tr",
        "Scroll the traffic panel up or down by a page, if it is too long",
        enabled = overflow
      )(scrollTraffic(-1)),
      Binding[NetState](
        List(Key.Ch(']')),
        "[/]",
        "Traffic",
        "Tr",
        "Scroll the traffic panel up or down by a page, if it is too long",
        enabled = overflow
      )(scrollTraffic(1))
    )

  /** The keys of the settings dialog with `focus`. In a field, `←`/`→` move the cursor; on the ports options,
    * `←`/`→`/`Space` select another option. Space has no binding, so that it is typed in a field and a pasted one is
    * text, which the options ignore; it reaches the options through [[onKey]].
    */
  private def dialogBindings(focus: SettingsFocus): List[Binding[NetState]] =
    def horizontalBinding(key: Key) =
      if focus == SettingsFocus.Ports then
        Binding[NetState](
          List(key),
          "←→/Space",
          "Option",
          "",
          "Settings: select the previous or the next ports option, also with Space"
        )(
          edit(key)
        )
      else Binding[NetState](List(key), "←→", "Cursor", "", "Settings: move the cursor in the field")(edit(key))
    val enterEsc = List(
      Binding[NetState](List(Key.Enter), "Enter", "Apply", "", "Settings: check and apply the subnet and ports")(apply),
      Binding[NetState](List(Key.Esc), "Esc", "Cancel", "", "Settings: close without changes")(s =>
        (s.copy(dialog = None), Nil)
      )
    )
    val fieldMoves = List(
      Binding[NetState](List(Key.Up, Key.BackTab), "↑↓/Tab", "Field", "", "Settings: go to the previous field")(
        edit(Key.Up)
      ),
      Binding[NetState](List(Key.Down, Key.Tab), "↑↓/Tab", "Field", "", "Settings: go to the next field")(
        edit(Key.Down)
      )
    )
    enterEsc ++ List(Key.Left, Key.Right).map(horizontalBinding) ++ fieldMoves

  /** The traffic sampling job. */
  private def sample(withSockets: Boolean): Cmd =
    Cmd.Start(Traffic.JobKey, Traffic.trafficJob(traffic, clock, withSockets))

  /** Stops the running scan, whatever its mode, or else starts one in `mode`. */
  private def toggleScan(mode: ScanMode)(s: NetState): Update[NetState] =
    if s.running then (s.copy(phase = ScanPhase.Stopped), List(Cmd.Cancel(ScanJob)))
    else start(s, mode)

  /** Starts a scan in `mode` with the current settings, in place of the results so far. Both modes run as [[ScanJob]],
    * so a new scan supersedes a running one and its late messages are dropped.
    */
  private def start(s: NetState, mode: ScanMode): Update[NetState] =
    val target = mode match
      case ScanMode.ThisHost => Some((0L, hostJob(s.ports, net, prober, resolver)))
      case ScanMode.Network  =>
        s.subnet.cidr.map: cidr =>
          (cidr.size, Scanner.job(ScanConfig(ScanTarget.Subnet(cidr), s.ports), net, prober, resolver))
    target match
      case Some((total, job)) =>
        val cleared = s.copy(
          results = Some(ScanResults.empty(mode)),
          cursor = ListCursor(),
          phase = ScanPhase.Running,
          scanned = 0,
          total = total,
          scanError = None
        )
        (cleared, List(Cmd.Start(ScanJob, job)))
      case None => (s, Nil)

  private def rescan(s: NetState): Update[NetState] = start(s, s.repeatMode)

  private def openSettings(s: NetState): Update[NetState] =
    (s.copy(dialog = Some(ScanSettingsDialog.open(s.subnet.cidr.fold("")(_.toString), s.ports, s.customPorts))), Nil)

  /** Checks the subnet and, if custom ports are selected, those; an invalid one gets the focus and its error is shown
    * in the dialog. While no subnet is known, an empty subnet field applies just the ports, for a scan of this host. A
    * changed subnet clears the hosts of a network scan, as they belong to the old one; those of this host stay.
    */
  private def apply(s: NetState): Update[NetState] =
    s.dialog match
      case None    => (s, Nil)
      case Some(d) =>
        val subnet =
          if d.subnet.value.trim.isEmpty && s.subnet.cidr.isEmpty then Right(None)
          else Cidr.parse(d.subnet.value).map(Some(_))
        (subnet, d.portSpec) match
          case (Left(error), _)            => (s.copy(dialog = Some(d.withError(error, SettingsFocus.Subnet))), Nil)
          case (_, Left(error))            => (s.copy(dialog = Some(d.withError(error, SettingsFocus.Custom))), Nil)
          case (Right(cidr), Right(ports)) =>
            val same = cidr.forall(s.subnet.cidr.contains)
            val applied = s.copy(
              subnet = cidr.filterNot(_ => same).fold(s.subnet)(SubnetSetting.Chosen(_)),
              ports = ports,
              customPorts = None,
              dialog = None,
              inputErrors = Vector.empty
            )
            val next = s.results match
              case Some(ScanResults.ThisHost(_)) => applied
              case _ if same                     => applied
              case _                             =>
                applied.copy(results = None, cursor = ListCursor(), phase = ScanPhase.Idle, scanError = None)
            (next, if !same && s.subnet == SubnetSetting.Detecting then List(Cmd.Cancel(DetectJob)) else Nil)

  /** `k` applied to the settings dialog, if it is open. */
  private def edit(k: Key)(s: NetState): Update[NetState] = (s.copy(dialog = s.dialog.map(_.handle(k))), Nil)

  /** Moves the selection, or scrolls the ports of the selected host while lines of them are out of view that way. */
  private def move(k: Key)(s: NetState): Update[NetState] =
    val (c, n) = (s.cursor, s.hosts.size)
    val max = NetView.maxPortScroll(s)
    val page = (NetView.listRect(s.area).h - 2).max(1)
    def scrolled(lines: Int) = s.copy(portScroll = (s.portScroll + lines).max(0).min(max))
    val next = k match
      case Key.Up if s.portScroll > 0         => scrolled(-1)
      case Key.Down if s.portScroll < max     => scrolled(1)
      case Key.PageUp if s.portScroll > 0     => scrolled(-page)
      case Key.PageDown if s.portScroll < max => scrolled(page)
      case Key.Up                             => s.withCursor(c.up)
      case Key.Down                           => s.withCursor(c.down(n))
      case Key.PageUp                         => s.withCursor(c.pageUp(NetView.pageHosts(s)))
      case Key.PageDown                       => s.withCursor(c.pageDown(NetView.pageHosts(s), n))
      case Key.Home                           => s.copy(portScroll = 0).withCursor(c.home)
      case _                                  => s.withCursor(c.end(n))
    (next, Nil)

  /** Scrolls the traffic panel by `pages` pages, within its lines. */
  private def scrollTraffic(pages: Int)(s: NetState): Update[NetState] =
    val rect = NetView.trafficRect(s.area)
    val max = NetView.maxTrafficScroll(s, rect)
    (s.copy(trafficScroll = (s.trafficScroll.min(max) + pages * rect.h.max(1)).max(0).min(max)), Nil)

object NetFeature:
  /** The job keys; the traffic job's is [[Traffic.JobKey]]. */
  val ScanJob = "scan"
  val DetectJob = "detect"

  /** Whether a scan in `mode` can start: this host's always, the network's once the subnet is known. */
  private def canStart(s: NetState, mode: ScanMode): Boolean = mode == ScanMode.ThisHost || s.subnet.cidr.isDefined

  /** `s` with `own` as the own address of the running scan of this host, if one runs. */
  private def withOwnAddress(s: NetState, own: OwnAddress): NetState = s.results match
    case Some(ScanResults.ThisHost(scan)) if s.running => s.withResults(ScanResults.ThisHost(scan.copy(own = own)))
    case _                                             => s

  /** The scan of this host as a job: finds its own address on the primary interface and reports it as a [[NetMsg]],
    * then scans it and `127.0.0.1` (only `127.0.0.1` without it) on `ports`, naming `127.0.0.1` `localhost`.
    */
  def hostJob(ports: PortSpec, net: NetSource, prober: PortProber, resolver: Resolver): JobContext => Unit = ctx =>
    val own = NetSource.ownAddress(net)
    ctx.emit(own.fold(NetMsg.OwnAddressFailed(_), NetMsg.OwnAddressFound(_)))
    val target = ScanTarget.Hosts(own.toOption.toVector :+ Ipv4.Loopback)
    Scanner.job(ScanConfig(target, ports), net, prober, LocalhostResolver(resolver))(ctx)

  /** `resolver`, but `127.0.0.1` is `localhost`. */
  private final class LocalhostResolver(resolver: Resolver) extends Resolver:
    def reverse(ip: Ipv4): Option[String] = if ip == Ipv4.Loopback then Some("localhost") else resolver.reverse(ip)

  /** Detects the subnet to scan from the routing table of `net` and reports it as a [[NetMsg]]. */
  def detectJob(net: NetSource): JobContext => Unit = ctx =>
    ctx.emit(
      NetSource.detectSubnet(net).fold(NetMsg.DetectFailed(_), (iface, cidr) => NetMsg.SubnetDetected(cidr, iface))
    )

  private def subnetText(subnet: SubnetSetting): String = subnet match
    case SubnetSetting.Detecting          => "detecting…"
    case SubnetSetting.Detected(c, iface) => s"$c (detected on $iface)"
    case SubnetSetting.Chosen(c)          => c.toString
    case SubnetSetting.Failed(_)          => "none, press [p] to set one"

  /** `Scan: idle`, `Scan: running (network) · 3 hosts found`, `! Scan: stopped (this host) · …` or
    * `✓ Scan: done (network) · …`.
    */
  private def scanLine(s: NetState): Vector[Span] =
    val n = s.hosts.size
    val found = s"${Units.grouped(n.toLong)} ${if n == 1 then "host" else "hosts"} found"
    val mode = s.mode.fold("")(m => s" (${m.label})")
    s.phase match
      case ScanPhase.Idle    => Vector(Span("Scan: idle"))
      case ScanPhase.Running => Vector(Span(s"Scan: running$mode · $found"))
      case ScanPhase.Stopped => Vector(Span(s"! Scan: stopped$mode · $found", Role.StatusWarn))
      case ScanPhase.Done    => Vector(Span(s"✓ Scan: done$mode · $found", Role.StatusOk))
