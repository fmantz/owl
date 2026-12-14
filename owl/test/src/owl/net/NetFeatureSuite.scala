// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import java.util.concurrent.atomic.AtomicLong

import owl.app.*
import owl.sys.{Conn, IfCounters, Proto, SockAddr}
import owl.testkit.{AppHarness, FakeFeature, FakeNetSource, FakeProber, FakeResolver, FakeTrafficSource, MenuCheck}
import owl.testkit.SyncJobs
import owl.ui.{Key, Role, ScreenBuffer, Span, Theme}
import owl.ui.widgets.StatusView

class NetFeatureSuite extends munit.FunSuite:
  private def ip(s: String): Ipv4 = Ipv4.parse(s).fold(fail(_), identity)
  private def cidr(s: String): Cidr = Cidr.parse(s).fold(fail(_), identity)

  /** A monotonic clock that advances by a second per reading. */
  private def seconds(): () => Long =
    val now = AtomicLong(0)
    () => now.getAndAdd(1000)

  private def module(
      subnet: Option[String] = Some("192.168.1.0/29"),
      ports: Option[String] = Some("22,80,443"),
      net: NetSource = FakeNetSource(),
      traffic: TrafficSource = FakeTrafficSource(),
      prober: PortProber = FakeProber(Map.empty),
      resolver: Resolver = FakeResolver()
  ): NetFeature = NetFeature(net, traffic, prober, resolver, subnet, ports, seconds())

  /** The app at 100×30 with `m` as Network and a fake Files. */
  private def harness(m: NetFeature, runJobs: Boolean = true, active: FeatureId = FeatureId.Network): AppHarness =
    AppHarness.of(Features.modules(FakeFeature(FeatureId.Files), m), 100, 30, active, runJobs)

  private def net(h: AppHarness): NetState = h.featureState[NetState](FeatureId.Network)

  /** The keys of the jobs `cmds` start, and `cancel:key` for each cancel. */
  private def jobs(cmds: Seq[Cmd]): List[String] = cmds.toList.collect {
    case Cmd.Start(key, _) => key
    case Cmd.Cancel(key)   => s"cancel:$key"
  }

  private def press(m: NetFeature, s: NetState, keys: Key*): Update[NetState] =
    keys.foldLeft((s, List.empty[Cmd])) { case ((state, cmds), k) =>
      val (slot, more) = Slot(m, state).onKey(k)
      (slot.state, cmds ++ more)
    }

  private def feed(m: NetFeature, s: NetState, msgs: FeatureMsg*): NetState =
    msgs.foldLeft(s)((state, msg) => m.onMsg(state, msg)._1)

  private def binding(m: NetFeature, s: NetState, key: Key): Binding[NetState] =
    m.bindings(s).find(_.keys.contains(key)).getOrElse(fail(s"no binding for $key"))

  private def statusText(view: StatusView): Vector[String] = view.lines.map(_.text)

  private def host(addr: String, ports: Int*): HostInfo = HostInfo(ip(addr), None, None, ports.toVector)

  /** The text of the menu row at `y` inside the frame, without the padding. */
  private def menuRow(h: AppHarness, y: Int): String = h.lines(y).drop(2).dropRight(1).trim

  private def dialog(h: AppHarness): ScanSettingsDialog = net(h).dialog.getOrElse(fail("the dialog is closed"))

  /** The subnet, the selected ports option, the custom ports, the focus and the error of `d`. */
  private def fields(d: ScanSettingsDialog): (String, PortsChoice, String, SettingsFocus, Option[String]) =
    (d.subnet.value, d.choice, d.custom.value, d.focus, d.error)

  /** `s` after opening the settings, setting `subnet`, selecting `choice` with `custom` as the custom ports, and Enter.
    */
  private def applySettings(m: NetFeature, s: NetState, subnet: String, choice: PortsChoice, custom: String = "") =
    val (open, _) = press(m, s, Key.Ch('p'))
    val d = open.dialog.getOrElse(fail("no dialog"))
    press(m, open.copy(dialog = Some(d.withSettings(subnet, choice, custom))), Key.Enter)._1

  /** Deletes the focused field's text and types `text`. */
  private def retype(h: AppHarness, text: String): Unit =
    h.press((List(Key.End) ++ List.fill(20)(Key.Backspace) ++ text.map(Key.Ch(_)))*)

  test("the scan never starts by itself; [S] starts the network scan and, while it runs, stops it"):
    val m = module()
    val (s0, init) = m.init
    assertEquals(jobs(init), List(Traffic.JobKey))
    assertEquals(jobs(module(subnet = None).init._2), List(NetFeature.DetectJob, Traffic.JobKey))
    assertEquals((s0.phase, binding(m, s0, Key.Ch('S')).label), (ScanPhase.Idle, "Scan net"))
    assertEquals(binding(m, s0, Key.Ch('s')).label, "Scan host")
    val (s1, start) = press(m, s0, Key.Ch('S'))
    assertEquals(jobs(start), List(NetFeature.ScanJob))
    assertEquals((s1.phase, s1.mode, s1.total), (ScanPhase.Running, Some(ScanMode.Network), 6L))
    assertEquals((binding(m, s1, Key.Ch('s')).label, binding(m, s1, Key.Ch('S')).label), ("Stop", "Stop"))
    assert(!binding(m, s1, Key.Ch('p')).enabled, "no settings while a scan runs")
    val (s2, stop) = press(m, s1, Key.Ch('S'))
    assertEquals(jobs(stop), List(s"cancel:${NetFeature.ScanJob}"))
    assertEquals((s2.phase, binding(m, s2, Key.Ch('S')).label), (ScanPhase.Stopped, "Scan net"))
    assertEquals(statusText(m.status(s2))(2), "! Scan: stopped (network) · 0 hosts found")
    val late = feed(m, s2, ScanMsg.HostFound(host("192.168.1.2", 22)), ScanMsg.ScanFinished(false))
    assertEquals((late.hosts.size, late.phase), (0, ScanPhase.Stopped), "messages after the stop are ignored")

  test("a scan through the app takes the ARP neighbours as alive, lists the hosts by IP and ends done"):
    val router = ip("192.168.1.1")
    val nas = ip("192.168.1.6")
    val prober = FakeProber(
      Map((nas, 22) -> ProbeResult.Open, (nas, 443) -> ProbeResult.Open, (ip("192.168.1.3"), 80) -> ProbeResult.Refused)
    )
    val h = harness(module(prober = prober, resolver = FakeResolver(Map(router -> "router.lan"))))
    assertEquals(net(h).phase, ScanPhase.Idle)
    h.press(Key.Ch('S'))
    val s = net(h)
    assertEquals(
      s.rows,
      Vector(
        HostInfo(router, Some("router.lan"), Some("50:e6:36:28:49:a0"), Vector.empty),
        HostInfo(ip("192.168.1.3"), None, None, Vector.empty),
        HostInfo(nas, None, None, Vector(22, 443))
      )
    )
    assertEquals((s.phase, s.scanned, s.total), (ScanPhase.Done, 6L, 6L))
    assertEquals(prober.probes.filter(_._1 == router).map(_._2).sorted, Vector(22, 80, 443), "no sweep of the router")
    assertEquals(statusText(h.slot(FeatureId.Network).status)(2), "✓ Scan: done (network) · 3 hosts found")
    assertEquals(h.screen.styleAt(33, 23), Theme(Role.StatusOk))

  test("a network scan lists every device with its own open ports, not only this machine's"):
    val (router, printer, nas, desktop) = (ip("192.168.1.1"), ip("192.168.1.23"), ip("192.168.1.3"), ip("192.168.1.5"))
    val prober = FakeProber(
      Map(
        (router, 53) -> ProbeResult.Open,
        (router, 80) -> ProbeResult.Open,
        (router, 443) -> ProbeResult.Open,
        (printer, 631) -> ProbeResult.Open,
        (printer, 9100) -> ProbeResult.Open,
        (nas, 22) -> ProbeResult.Open,
        (nas, 445) -> ProbeResult.Open,
        (nas, 5000) -> ProbeResult.Open,
        (desktop, 3389) -> ProbeResult.Open
      )
    )
    val m = module(subnet = Some("192.168.1.0/27"), ports = Some("common"), prober = prober)
    val h = harness(m)
    h.press(Key.Ch('S'))
    val s = net(h)
    assertEquals(s.phase, ScanPhase.Done)
    assertEquals(
      s.rows.map(r => (r.ip.format, r.openPorts)),
      Vector(
        ("192.168.1.1", Vector(53, 80, 443)),
        ("192.168.1.3", Vector(22, 445, 5000)),
        ("192.168.1.5", Vector(3389)),
        ("192.168.1.23", Vector(631, 9100))
      )
    )

  test("HostFound updates the sorted list and the selection stays on the same IP"):
    val m = module()
    val (running, _) = press(m, m.init._1, Key.Ch('S'))
    val s1 = feed(
      m,
      running,
      ScanMsg.ScanStarted(6),
      ScanMsg.HostFound(host("192.168.1.5", 22)),
      ScanMsg.HostFound(host("192.168.1.3"))
    )
    assertEquals(s1.rows.map(_.ip.format), Vector("192.168.1.3", "192.168.1.5"))
    assertEquals(s1.selected.map(_.ip.format), Some("192.168.1.5"), "the first host got the selection and keeps it")
    val (s2, _) = press(m, s1, Key.Home)
    val s3 = feed(
      m,
      s2,
      ScanMsg.HostFound(host("192.168.1.2", 80)),
      ScanMsg.HostFound(HostInfo(ip("192.168.1.5"), Some("nas"), None, Vector(443))),
      ScanMsg.ScanProgress(4, 6)
    )
    assertEquals(s3.rows.map(_.ip.format), Vector("192.168.1.2", "192.168.1.3", "192.168.1.5"))
    assertEquals((s3.cursor.selected, s3.selected.map(_.ip.format)), (1, Some("192.168.1.3")))
    assertEquals(s3.hosts.get(ip("192.168.1.5")), Some(HostInfo(ip("192.168.1.5"), Some("nas"), None, Vector(22, 443))))
    assertEquals(m.status(s3).progress, Some((4L, 6L, "Scanning")))
    assertEquals(press(m, s3, Key.End)._1.selected.map(_.ip.format), Some("192.168.1.5"))
    val done = feed(m, s3, ScanMsg.ScanFinished(false))
    assertEquals((done.phase, m.status(done).progress), (ScanPhase.Done, None))

  test("[r] clears the results and scans the network again with the current settings"):
    val m = module()
    val (running, _) = press(m, m.init._1, Key.Ch('S'))
    val found = feed(m, running, ScanMsg.HostFound(host("192.168.1.2", 22)), ScanMsg.ScanFinished(false))
    assertEquals(found.hosts.size, 1)
    val (again, cmds) = press(m, found, Key.Ch('r'))
    assertEquals((jobs(cmds), again.hosts.size, again.phase), (List(NetFeature.ScanJob), 0, ScanPhase.Running))

  test("[p] opens the settings with the current ports selected: common, all, or custom with their text"):
    for (arg, option, custom) <- List(
        (None, PortsChoice.Common, ""),
        (Some("common"), PortsChoice.Common, ""),
        (Some("ALL"), PortsChoice.All, ""),
        (Some("22,80,443"), PortsChoice.Custom, "22,80,443"),
        (Some(" Common "), PortsChoice.Common, ""),
        (Some("8000-8100,22"), PortsChoice.Custom, "8000-8100,22"),
        (Some("22,23"), PortsChoice.Custom, "22,23"),
        (Some("99999"), PortsChoice.Custom, "99999"),
        (Some("x-y"), PortsChoice.Custom, "x-y"),
        (Some(""), PortsChoice.Custom, "")
      )
    do
      val m = module(ports = arg)
      val (open, _) = press(m, m.init._1, Key.Ch('p'))
      assertEquals(
        open.dialog.map(fields),
        Some(("192.168.1.0/29", option, custom, SettingsFocus.Subnet, None)),
        arg.toString
      )
      assertEquals(m.context(open), UiContext.TextField)

  test("[p] shows the --ports text as typed until settings are applied, then the applied ports"):
    val h = harness(module(ports = Some("80,22")))
    assertEquals(net(h).ports.text, "22,80", "the scan uses the merged ports")
    h.press(Key.Ch('p'), Key.Esc, Key.Ch('p'))
    assertEquals(dialog(h).custom.value, "80,22", "cancelling keeps the text")
    h.press(Key.Enter, Key.Ch('p'))
    assertEquals(dialog(h).custom.value, "22,80")

  test("↑↓ and Tab move the focus through the subnet, the ports and the custom field, skipped unless selected"):
    def focus(ports: String, keys: Key*): SettingsFocus =
      val m = module(ports = Some(ports))
      press(m, m.init._1, Key.Ch('p') +: keys*)._1.dialog.map(_.focus).getOrElse(fail("the dialog closed"))
    import SettingsFocus.*
    assertEquals(focus("common", Key.Down), Ports)
    assertEquals(focus("common", Key.Down, Key.Down), Subnet, "the custom field is skipped")
    assertEquals(focus("all", Key.Tab, Key.Tab), Subnet)
    assertEquals(focus("common", Key.Up), Ports, "from the first to the last")
    assertEquals(focus("common", Key.Tab, Key.BackTab), Subnet)
    assertEquals(focus("22", Key.Down, Key.Down), Custom)
    assertEquals(focus("22", Key.Tab, Key.Tab, Key.Tab), Subnet)
    assertEquals(focus("22", Key.Up), Custom)
    assertEquals(focus("22", Key.BackTab, Key.BackTab), Ports)

  test("on the ports options ←, → and Space select another one, and selecting custom moves into its field"):
    val m = module(ports = Some("common"))
    val (onPorts, _) = press(m, m.init._1, Key.Ch('p'), Key.Down)
    def after(keys: Key*) = press(m, onPorts, keys*)._1.dialog.map(d => (d.choice, d.focus)).get
    assertEquals(after(Key.Right), (PortsChoice.All, SettingsFocus.Ports))
    assertEquals(after(Key.Ch(' ')), (PortsChoice.All, SettingsFocus.Ports))
    assertEquals(after(Key.Right, Key.Ch(' ')), (PortsChoice.Custom, SettingsFocus.Custom))
    assertEquals(after(Key.Left), (PortsChoice.Custom, SettingsFocus.Custom), "from the first to the last")
    assertEquals(after(Key.Left, Key.Up, Key.Right), (PortsChoice.Common, SettingsFocus.Ports))
    assertEquals(after(Key.Left, Key.Up, Key.Left), (PortsChoice.All, SettingsFocus.Ports))
    assertEquals(
      after(Key.Left, Key.Left),
      (PortsChoice.Custom, SettingsFocus.Custom),
      "← moves the cursor in the field"
    )
    val typed = List(Key.Ch('x'), Key.Ch('q'), Key.Backspace, Key.Home, Key.Paste(List(Key.Ch(' '), Key.Ch('1'))))
    assertEquals(after(typed*), (PortsChoice.Common, SettingsFocus.Ports), "other keys and pastes are ignored")
    assertEquals(press(m, onPorts, typed*)._1.dialog.map(fields), onPorts.dialog.map(fields))

  test("text pasted on the ports options through the app is ignored, also its spaces"):
    for ports <- List("common", "all") do
      val h = harness(module(ports = Some(ports)))
      h.press(Key.Ch('p'), Key.Down)
      val before = fields(dialog(h))
      h.press(Key.Paste("x y".map(Key.Ch(_)).toList))
      h.press(Key.Paste("22,80, 443".map(Key.Ch(_)).toList))
      assertEquals(fields(dialog(h)), before, ports)

  test("the dialog bindings depend on the focus: Option on the ports options, Cursor in a field, Space for neither"):
    val h = harness(module(ports = Some("22")))
    h.press(Key.Ch('p'))
    assertEquals((menuRow(h, 27), menuRow(h, 28)), ("[Enter] Apply  [Esc] Cancel  [←→] Cursor  [↑↓/Tab] Field", ""))
    h.press(Key.Down)
    assertEquals(menuRow(h, 27), "[Enter] Apply  [Esc] Cancel  [←→/Space] Option  [↑↓/Tab] Field")
    val m = module(ports = Some("22"))
    val onSubnet = press(m, m.init._1, Key.Ch('p'))._1
    val onPorts = press(m, onSubnet, Key.Down)._1
    val onCustom = press(m, onPorts, Key.Down)._1
    assertEquals(
      m.bindings(onPorts).filter(_.label == "Option").map(b => (b.keys, b.keyLabel)),
      List(List(Key.Left) -> "←→/Space", List(Key.Right) -> "←→/Space")
    )
    for s <- List(onSubnet, onCustom) do
      assertEquals(m.bindings(s).filter(_.keyLabel == "←→").map(_.label), List("Cursor", "Cursor"))
    for s <- List(onSubnet, onPorts, onCustom) do
      assert(!m.bindings(s).exists(_.keys.contains(Key.Ch(' '))), "Space is typed in a field, or goes to the options")

  test("the custom ports can only be edited while custom is selected"):
    val h = harness(module(ports = Some("22")))
    h.press(Key.Ch('p'), Key.Down, Key.Down)
    h.press(Key.Ch(','), Key.Ch('8'), Key.Ch('0'), Key.Left, Key.Ch(' '))
    assertEquals(dialog(h).custom.value, "22,8 0")
    h.press(Key.Up, Key.Right)
    assertEquals(fields(dialog(h)), ("192.168.1.0/29", PortsChoice.Common, "22,8 0", SettingsFocus.Ports, None))
    h.press(Key.Down, Key.Ch('9'))
    assertEquals(
      (dialog(h).subnet.value, dialog(h).custom.value),
      ("192.168.1.0/299", "22,8 0"),
      "the field is skipped"
    )
    h.press(Key.Down, Key.Left, Key.Ch('3'))
    assertEquals((dialog(h).focus, dialog(h).custom.value), (SettingsFocus.Custom, "22,8 30"))

  test("Enter checks the subnet and the custom ports, and an invalid one gets the focus and its error inline"):
    val h = harness(module())
    h.press(Key.Ch('p'))
    retype(h, "10.0.0.0/33")
    h.press(Key.Down, Key.Down)
    retype(h, "")
    h.press(Key.Enter)
    assertEquals(
      (dialog(h).focus, dialog(h).error),
      (SettingsFocus.Subnet, Some("invalid subnet \"10.0.0.0/33\": prefix /33 is above /32"))
    )
    assert(h.lines.exists(_.contains("✗ invalid subnet \"10.0.0.0/33\"")), h.lines.mkString("\n"))
    retype(h, "10.0.0.0/30")
    h.press(Key.Enter)
    assertEquals(
      (dialog(h).focus, dialog(h).error),
      (SettingsFocus.Custom, Some("no ports given; use e.g. 22,80,8000-8100, common or all"))
    )
    for (text, error) <- List(
        "0" -> "port \"0\" is out of range (1–65535)",
        "22,x" -> "invalid port \"x\"",
        "90-80" -> "port range \"90-80\" starts above its end"
      )
    do
      h.press(Key.Up, Key.Down)
      retype(h, text)
      h.press(Key.Enter)
      assertEquals((dialog(h).focus, dialog(h).error), (SettingsFocus.Custom, Some(error)), text)
      assert(h.lines.exists(_.contains(s"✗ $error")), h.lines.mkString("\n"))
    assertEquals(h.slot(FeatureId.Network).status.lines.size, 3, "the errors stay in the dialog")

  test("an invalid custom value is ignored once common or all is selected"):
    for (keys, ports) <- List(List(Key.Left) -> PortSpec.All, List(Key.Left, Key.Left) -> PortSpec.Common) do
      val h = harness(module())
      h.press(Key.Ch('p'), Key.Down, Key.Down)
      retype(h, "22,x")
      h.press((Key.Up +: keys :+ Key.Enter)*)
      val s = net(h)
      assertEquals((s.dialog, s.subnet, s.ports), (None, SubnetSetting.Chosen(cidr("192.168.1.0/29")), ports))

  test("the custom ports take a single port, a range or a mix of both, and the status line shows them"):
    val m = module()
    for (option, custom, ports) <- List(
        (PortsChoice.Custom, "22", "Ports: 22 (1 port)"),
        (PortsChoice.Custom, "8000-8100", "Ports: 8000-8100 (101 ports)"),
        (PortsChoice.Custom, " 8000-8100, 22,80,443 ", "Ports: 22,80,443,8000-8100 (104 ports)"),
        (PortsChoice.Common, "22", "Ports: common (100 ports)"),
        (PortsChoice.All, "", "Ports: all (1–65535)")
      )
    do
      val s = applySettings(m, m.init._1, "192.168.1.0/29", option, custom)
      assertEquals((s.dialog, statusText(m.status(s))(1)), (None, ports), custom)
    val h = harness(m)
    h.press(Key.Ch('p'), Key.Down, Key.Down)
    retype(h, "22,80,443,8000-8100")
    h.press(Key.Enter)
    assertEquals(net(h).ports.text, "22,80,443,8000-8100")
    assertEquals(
      NetView.hint(net(h)),
      "Press [S] to scan 192.168.1.0/29 or [s] for this host (ports 22,80,443,8000-8100)"
    )
    h.press(Key.Ch('p'))
    assertEquals(
      fields(dialog(h)),
      ("192.168.1.0/29", PortsChoice.Custom, "22,80,443,8000-8100", SettingsFocus.Subnet, None)
    )

  test("in the settings q is typed, and Esc closes them without changes"):
    val h = harness(module())
    h.press(Key.Ch('p'), Key.Ch('q'), Key.Left, Key.Ch('x'), Key.Down, Key.Left, Key.Down, Key.Ch('q'))
    assertEquals(
      (h.quit, dialog(h).subnet.value, dialog(h).choice, dialog(h).custom.value),
      (false, "192.168.1.0/29xqq", PortsChoice.All, "22,80,443"),
      "with all selected, ↓ skips the custom field, so q is typed in the subnet"
    )
    h.press(Key.Esc)
    assertEquals(
      (net(h).dialog, net(h).subnet, net(h).ports.text),
      (None, SubnetSetting.Chosen(cidr("192.168.1.0/29")), "22,80,443")
    )
    assertEquals(h.slot(FeatureId.Network).context, UiContext.List)

  test("a newline pasted into the settings neither applies them nor lets the rest of the paste start a scan"):
    val h = harness(module())
    h.press(Key.Ch('p'))
    retype(h, "")
    h.press(Key.Paste("10.0.0.0/30".map(Key.Ch(_)).toList ++ List(Key.Enter, Key.Ch('s'), Key.Enter)))
    assertEquals(dialog(h).subnet.value, "10.0.0.0/30s")
    assertEquals((net(h).phase, net(h).subnet), (ScanPhase.Idle, SubnetSetting.Chosen(cidr("192.168.1.0/29"))))

  test("an applied subnet clears the hosts of a network scan, not those of this host; changed ports keep them"):
    val m = module()
    val (running, _) = press(m, m.init._1, Key.Ch('S'))
    val done = feed(m, running, ScanMsg.HostFound(host("192.168.1.2", 22)), ScanMsg.ScanFinished(false))
    val samePorts = applySettings(m, done, "192.168.1.0/29", PortsChoice.Common)
    assertEquals((samePorts.hosts.size, samePorts.phase, samePorts.ports), (1, ScanPhase.Done, PortSpec.Common))
    val other = applySettings(m, done, "10.0.0.0/24", PortsChoice.Custom, "22")
    assertEquals((other.hosts.size, other.phase), (0, ScanPhase.Idle))
    val (scanning, _) = press(m, m.init._1, Key.Ch('s'))
    val local = feed(m, scanning, ScanMsg.HostFound(host("127.0.0.1", 22)), ScanMsg.ScanFinished(false))
    val kept = applySettings(m, local, "10.0.0.0/24", PortsChoice.Custom, "22")
    assertEquals(
      (kept.hosts.size, kept.phase, kept.subnet),
      (1, ScanPhase.Done, SubnetSetting.Chosen(cidr("10.0.0.0/24")))
    )

  test("invalid --subnet and --ports keep the defaults and show their errors until settings are applied"):
    val m = module(subnet = Some("300.1.1.0/24"), ports = Some("0"))
    val h = harness(m)
    val s = net(h)
    assertEquals((s.subnet, s.ports), (SubnetSetting.Detected(cidr("192.168.1.0/24"), "eth0"), PortSpec.Common))
    assertEquals(
      statusText(m.status(s)),
      Vector(
        "Subnet: 192.168.1.0/24 (detected on eth0)",
        s"Ports: ${PortSpec.Common.describe}",
        "Scan: idle",
        "✗ --subnet: invalid IPv4 address \"300.1.1.0\": 300 is above 255",
        "✗ --ports: port \"0\" is out of range (1–65535)"
      )
    )
    assert(h.lines(25).contains("│ ✗ --ports: port \"0\" is out of range"), h.lines(25))
    assertEquals(h.screen.styleAt(34, 25), Theme(Role.StatusError))
    assert(h.lines.exists(_.contains("Press [S] to scan 192.168.1.0/24 or [s] for")), h.lines.mkString("\n"))
    h.press(Key.Ch('p'))
    assertEquals(
      fields(dialog(h)),
      ("192.168.1.0/24", PortsChoice.Custom, "0", SettingsFocus.Subnet, None),
      "the invalid --ports text can be corrected"
    )
    h.press(Key.Enter)
    assertEquals(
      fields(dialog(h)),
      ("192.168.1.0/24", PortsChoice.Custom, "0", SettingsFocus.Custom, Some("port \"0\" is out of range (1–65535)"))
    )
    assertEquals((net(h).ports, net(h).inputErrors.size), (PortSpec.Common, 2), "nothing is applied yet")
    h.press(Key.Esc, Key.Ch('p'))
    assertEquals(dialog(h).custom.value, "0", "cancelling keeps the text")
    h.press(Key.Down, Key.Down)
    retype(h, "22")
    h.press(Key.Enter)
    assertEquals((net(h).dialog, net(h).ports.text), (None, "22"))
    assertEquals((net(h).inputErrors, net(h).customPorts, net(h).subnet), (Vector.empty, None, s.subnet))

  test("without a subnet the detection error is shown, [S] and [r] stay dimmed until [p] sets one, and [s] works"):
    val m = module(subnet = None, net = FakeNetSource(route = Right("Iface\tDestination\tGateway\n")))
    val h = harness(m)
    val s = net(h)
    assertEquals(s.subnet, SubnetSetting.Failed("no default route, so no subnet to scan"))
    assertEquals(
      statusText(m.status(s)),
      Vector(
        "Subnet: none, press [p] to set one",
        "Ports: 22,80,443 (3 ports)",
        "Scan: idle",
        "✗ no default route, so no subnet to scan"
      )
    )
    assert(!binding(m, s, Key.Ch('S')).enabled && !binding(m, s, Key.Ch('r')).enabled)
    assert(binding(m, s, Key.Ch('s')).enabled)
    for key <- List("[S]", "[r]") do
      assertEquals(h.screen.styleAt(h.lines(27).indexOf(key) + key.length, 27), Theme(Role.MenuLabelDim), key)
    assertEquals(h.screen.styleAt(h.lines(27).indexOf("[s]") + 3, 27), Theme(Role.MenuLabel))
    h.press(Key.Ch('S'), Key.Ch('r'))
    assertEquals((net(h).phase, h.commands), (ScanPhase.Idle, Nil))
    assertEquals(NetView.hint(net(h)), "No subnet to scan: press [p] to set one, or [s] to scan this host")
    assert(h.lines.exists(_.contains("No subnet to scan: press [p] to set one,")), h.lines.mkString("\n"))
    h.press(Key.Ch('s'))
    assertEquals(
      (net(h).mode, net(h).phase, net(h).rows),
      (Some(ScanMode.ThisHost), ScanPhase.Done, Vector(HostInfo(Ipv4.Loopback, Some("localhost"), None, Vector.empty)))
    )
    assertEquals(
      statusText(h.slot(FeatureId.Network).status).slice(2, 4),
      Vector(
        "✓ Scan: done (this host) · 1 host found",
        "! own address not found (no default route, so no subnet to scan); scanning 127.0.0.1 only"
      )
    )
    assert(binding(m, net(h), Key.Ch('r')).enabled, "[r] repeats the scan of this host")
    h.press(Key.Ch('p'))
    assertEquals(net(h).dialog.map(d => (d.subnet.value, d.custom.value)), Some(("", "22,80,443")))
    h.press("10.1.2.0/24".map(Key.Ch(_))*)
    h.press(Key.Enter)
    assertEquals((net(h).subnet, net(h).errors), (SubnetSetting.Chosen(cidr("10.1.2.0/24")), Vector.empty))
    assert(binding(m, net(h), Key.Ch('S')).enabled, "[S] works once a subnet is set")
    h.press(Key.Ch('S'))
    assertEquals(
      statusText(h.slot(FeatureId.Network).status).drop(2),
      Vector("✓ Scan: done (network) · 0 hosts found"),
      "the warning of the scan of this host is gone"
    )

  test("an applied subnet ends a detection that still runs"):
    val m = module(subnet = None)
    val (detecting, _) = m.init
    val (open, _) = press(m, detecting, Key.Ch('p'))
    val (applied, cmds) = press(m, open, "10.0.0.0/24".map(Key.Ch(_))*)
    val (done, cancel) = press(m, applied, Key.Enter)
    assertEquals((cmds, jobs(cancel)), (Nil, List(s"cancel:${NetFeature.DetectJob}")))
    val late = feed(m, done, NetMsg.SubnetDetected(cidr("192.168.1.0/24"), "eth0"))
    assertEquals(late.subnet, SubnetSetting.Chosen(cidr("10.0.0.0/24")))

  test("without a known subnet an empty subnet field applies just the ports, and [s] probes them"):
    val prober = FakeProber(Map.empty)
    val m = module(subnet = None, net = FakeNetSource(route = Right("Iface\tDestination\tGateway\n")), prober = prober)
    val h = harness(m)
    h.press(Key.Ch('p'), Key.Down, Key.Down)
    retype(h, "8080")
    h.press(Key.Enter)
    val s = net(h)
    assertEquals(
      (s.dialog, s.subnet, s.ports),
      (None, SubnetSetting.Failed("no default route, so no subnet to scan"), PortSpec.parse("8080").toOption.get)
    )
    h.press(Key.Ch('s'))
    assertEquals(prober.probes, Vector((Ipv4.Loopback, 8080)))
    val detectingModule = module(subnet = None)
    val (detecting, _) = detectingModule.init
    val (open, _) = press(detectingModule, detecting, Key.Ch('p'), Key.Down, Key.Left)
    val (applied, cmds) = press(detectingModule, open, Key.Enter)
    assertEquals(
      (applied.dialog, applied.subnet, applied.ports, cmds),
      (None, SubnetSetting.Detecting, PortSpec.All, Nil)
    )

  test("traffic samples give the rates and build the sparklines of the last minute"):
    val m = module()
    // eth0 receives 1024 * k bytes in second k
    val samples = (0 to 8).map: k =>
      TrafficMsg.TrafficSample(Vector(IfCounters("eth0", 512L * k * (k + 1), 4096L)), Some(Vector.empty), 1000L * k)
    val s = feed(m, m.init._1, samples*)
    assertEquals(s.traffic.iface("eth0").map(_.rxHistory), Some((1 to 8).map(_ * 1024.0).toVector))
    assertEquals(
      NetView.trafficLines(s, 38).map(_.map(_.text).mkString),
      Vector(
        "eth0  RX 36.0 KiB · TX 4.0 KiB",
        " RX    8.0 KiB/s " + " " * 18 + "▃▅█",
        " TX        0 B/s " + " " * 18 + "▁▁▁",
        "",
        "No connections"
      )
    )
    val wide = NetView.trafficLines(
      s.copy(traffic =
        s.traffic.copy(ifaces = s.traffic.ifaces.map(i => i.copy(rxHistory = Vector.tabulate(70)(_.toDouble))))
      ),
      100
    )
    assertEquals(wide(1).last.text.length, TrafficModel.HistorySize, "at most a minute is shown")
    val minute = s.traffic.copy(ifaces = s.traffic.ifaces.map(i => i.copy(rxHistory = 8.0 +: Vector.fill(59)(0.0))))
    assertEquals(
      NetView.trafficLines(s.copy(traffic = minute), 30)(1).last.text,
      " " + "█" + "▁" * 11,
      "a narrow panel still shows the whole minute"
    )

  test("the traffic is sampled on every tick, also while another feature is shown"):
    val m = module()
    val idle = SyncJobs.settle(m, m.init)._1
    val (_, cmds) = m.onTick(idle, WallClock(0L, 14, 2), active = false)
    assertEquals(jobs(cmds), List(Traffic.JobKey))
    val h = harness(m, active = FeatureId.Files)
    h.tick(14, 2).tick(14, 3).tick(14, 4)
    assertEquals(h.active, FeatureId.Files)
    assertEquals(net(h).traffic.iface("eth0").map(_.rxHistory.size), Some(3))
    val old = Vector(Proto.Udp -> Vector(Conn(Proto.Udp, SockAddr("0.0.0.0", 53), SockAddr("0.0.0.0", 0), "UNCONN")))
    val hidden = SyncJobs.settle(m, m.onTick(idle.copy(connGroups = old), WallClock(0L, 14, 5), active = false))
    assertEquals(hidden._1.connGroups, old, "the connections are only read while the feature is shown")
    assertEquals(hidden._1.traffic.iface("eth0").map(_.rxBytes), Some(1306163376L))
    val shown = SyncJobs.settle(m, m.onTick(hidden._1, WallClock(0L, 14, 6), active = true))
    assertEquals(shown._1.connGroups.map(_._2.size).sum, 22)
    val failing = harness(module(traffic = FakeTrafficSource(devText = Left("cannot read /proc/net/dev"))))
    assertEquals(net(failing).trafficError, Some("cannot read /proc/net/dev"))
    assert(failing.lines(1).contains("│ ✗ cannot read /proc/net/dev"), failing.lines(1))

  test("a tick starts no sample while the last one still runs, so a slow sample is not superseded and delivers"):
    val m = module()
    val (first, initCmds) = m.init
    assertEquals(jobs(initCmds), List(Traffic.JobKey))
    val (busy, cmds) = m.onTick(first, WallClock(0L, 14, 2), active = true)
    assertEquals(jobs(cmds), Nil, "the sample of init still runs")
    val sample = TrafficMsg.TrafficSample(Vector(IfCounters("eth0", 1L, 2L)), Some(Vector.empty), 1000L)
    for done <- List(sample, TrafficMsg.TrafficFailed("gone"), JobFailed(Traffic.JobKey, "boom")) do
      val (next, more) = m.onTick(m.onMsg(busy, done)._1, WallClock(0L, 14, 3), active = true)
      assertEquals(jobs(more), List(Traffic.JobKey), s"after $done")
      assertEquals(jobs(m.onTick(next, WallClock(0L, 14, 4), active = true)._2), Nil, s"after $done")

  test("[ and ] scroll the traffic panel by a page, and only when it overflows"):
    val m = module()
    val h = harness(m)
    val max = NetView.maxTrafficScroll(net(h), NetView.trafficRect(net(h).area))
    assert(max > 0, "the fixture connections overflow the panel")
    assert(binding(m, net(h), Key.Ch(']')).enabled)
    h.press(Key.Ch(']'))
    assertEquals(net(h).trafficScroll, 19.min(max))
    assert(h.lines(1).endsWith("▲│"), h.lines(1))
    h.press(Key.Ch(']'), Key.Ch(']'))
    assertEquals(net(h).trafficScroll, max)
    assert(!h.lines(19).endsWith("▼│"), h.lines(19))
    h.press(Key.Ch('['), Key.Ch('['), Key.Ch('['))
    assertEquals(net(h).trafficScroll, 0)
    assert(h.lines(19).endsWith("▼│"), h.lines(19))
    val quiet = module(traffic =
      FakeTrafficSource(devText = Right("h1\nh2\n    lo: 1 1 0 0 0 0 0 0 1 1 0 0 0 0 0 0\n"), tables = Map.empty)
    )
    val small = harness(quiet)
    assert(!binding(quiet, net(small), Key.Ch(']')).enabled)
    small.press(Key.Ch(']'))
    assertEquals(net(small).trafficScroll, 0)

  test("PgUp and PgDn move the host selection by the hosts a page shows, and leave the traffic panel alone"):
    val h = harness(module(subnet = Some("192.168.1.0/24")), runJobs = false)
    h.press(Key.Ch('S'))
    h.send((1 to 40).map(i => Event.Msg(FeatureId.Network, ScanMsg.HostFound(host(s"192.168.1.$i"))))*)
    h.press(Key.Home)
    // a page of the list shows 18 one-line hosts below the header
    def at = (net(h).cursor.selected, net(h).cursor.offset)
    h.press(Key.PageDown)
    assertEquals(at, (18, 18))
    assert(h.lines(2).startsWith("│192.168.1.19 "), h.lines(2))
    h.press(Key.PageDown)
    assertEquals(at, (36, 22), "the view does not scroll past the last host")
    h.press(Key.PageDown)
    assertEquals(at, (39, 22))
    h.press(Key.PageUp)
    assertEquals(at, (21, 4))
    h.press(Key.PageUp, Key.PageUp)
    assertEquals(at, (0, 0))
    assertEquals(net(h).trafficScroll, 0)
    // hosts with wrapped ports: a page is the hosts fully shown, the selected one of 7 lines and 3 of 3 lines each
    val tall = harness(module(subnet = Some("192.168.1.0/24")), runJobs = false)
    tall.press(Key.Ch('S'))
    tall.send(
      (1 to 20).map(i => Event.Msg(FeatureId.Network, ScanMsg.HostFound(host(s"192.168.1.$i", (1 to 40)*))))*
    )
    tall.press(Key.Home)
    assertEquals(NetView.listRect(net(tall).area).h - 1, 18)
    assertEquals(NetView.hostHeights(net(tall).hosts, NetView.listRect(net(tall).area).w)(0), 3)
    assertEquals(NetView.hostHeights(net(tall).hosts, NetView.listRect(net(tall).area).w, 0)(0), 7)
    tall.press(Key.PageDown)
    assertEquals((net(tall).cursor.selected, net(tall).cursor.offset), (4, 4))

  test("the ports of a host too long for the list are scrolled through before the selection moves on"):
    val h = harness(module(subnet = Some("192.168.1.0/24")), runJobs = false)
    def send(hosts: HostInfo*) = h.send(hosts.map(i => Event.Msg(FeatureId.Network, ScanMsg.HostFound(i)))*)
    val ports = (1 to 1000).toVector
    h.press(Key.Ch('S'))
    send(host("192.168.1.5", ports*), host("192.168.1.6", 22))
    h.press(Key.Home)
    val list = NetView.listRect(net(h).area)
    val cols = NetView.columns(net(h).hosts, list.w)
    val x = list.right - cols.ports
    val max = NetView.maxPortScroll(net(h))
    assert(max > 0)
    assert(h.lines(list.y + 1).startsWith("│192.168.1.5 "), h.lines(list.y + 1))
    val shown = Set.newBuilder[String]
    for scroll <- 0 to max do
      assertEquals((net(h).cursor.selected, net(h).portScroll), (0, scroll))
      assert(h.lines(list.y + 1).startsWith("│192.168.1.5 "), "the host stays in view")
      shown ++= h.lines.slice(list.y + 1, list.bottom).map(_.substring(x, list.right).trim)
      if scroll < max then h.press(Key.Down)
    val missing = NetView.allPortLines(ports, cols.ports).filterNot(shown.result())
    assertEquals(missing, Vector.empty, "no line of ports is out of reach")
    h.press(Key.Home)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (0, 0), "back to the first line of the first host")
    for _ <- 1 to max do h.press(Key.Down)
    send(host("192.168.1.4"))
    assertEquals((net(h).cursor.selected, net(h).portScroll), (1, max), "the same host stays scrolled")
    h.press(Key.Up)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (1, max - 1))
    h.press(Key.PageUp)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (1, max - 18))
    h.press(Key.PageDown, Key.PageDown)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (1, max))
    h.press(Key.Down)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (2, 0), "another host starts at its first line")
    h.press(Key.Up)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (1, 0))
    h.press(Key.Up)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (0, 0), "at its first line the selection moves")
    h.press(Key.Down, Key.PageDown)
    assertEquals((net(h).cursor.selected, net(h).portScroll), (1, 17), "a page of ports")

  test("the traffic panel counts its lines without building them, and draws only the lines it shows"):
    val s = net(harness(module()))
    val rect = NetView.trafficRect(s.area)
    val all = NetView.trafficLines(s, rect.w)
    assert(all.size > rect.h, "the fixture connections overflow the panel")
    val veths = Vector.tabulate(12)(i => IfTraffic(s"veth$i", 1024L * i, 0L, Some(512.0), Some(0.0), Vector(1, 2, 3)))
    val many = s.copy(traffic = TrafficModel(veths, Some(0L)), trafficError = Some("boom"))
    for state <- List(
        s,
        s.copy(connGroups = Vector.empty),
        s.copy(trafficError = Some("boom")),
        NetState(s.subnet),
        many
      )
    do assertEquals(NetView.trafficLineCount(state, rect.w), NetView.trafficLines(state, rect.w).size)
    assertEquals(NetView.maxTrafficScroll(s, rect), all.size - rect.h)
    // the lines left of the ▲▼ column, as drawn from `offset` and as cut from all lines, also from inside an interface
    def panel(buf: ScreenBuffer) = buf.lines.slice(rect.y, rect.bottom).map(_.substring(rect.x, rect.right - 1))
    for
      state <- List(s, many)
      all = NetView.trafficLines(state, rect.w)
      offset <- 0 to all.size - rect.h
    do
      val drawn = ScreenBuffer(rect.right, rect.bottom)
      NetView.drawTraffic(drawn, rect, state.copy(trafficScroll = offset))
      val expected = ScreenBuffer(rect.right, rect.bottom)
      for (line, i) <- all.slice(offset, offset + rect.h).zipWithIndex do
        Span.draw(expected, rect.x, rect.y + i, Span.fit(line, rect.w))
      assertEquals(panel(drawn), panel(expected), s"${state.traffic.ifaces.size} interfaces, offset $offset")

  test("at 80×24 a connection that doesn't fit shows its state and service, and its remote address, on own lines"):
    val h = AppHarness.of(Features.modules(FakeFeature(FeatureId.Files), module()), 80, 24, FeatureId.Network)
    val rect = NetView.trafficRect(net(h).area)
    assertEquals(rect.w, 30)
    val s = net(h).copy(connGroups =
      Vector(
        Proto.Tcp -> Vector(
          Conn(Proto.Tcp, SockAddr("127.0.0.1", 631), SockAddr("0.0.0.0", 0), "LISTEN"),
          Conn(Proto.Tcp, SockAddr("192.168.1.10", 51234), SockAddr("140.82.112.4", 443), "ESTABLISHED")
        ),
        Proto.Tcp6 -> Vector(
          Conn(Proto.Tcp6, SockAddr("::", 22), SockAddr("::", 0), "LISTEN"),
          Conn(Proto.Tcp6, SockAddr("2001:db8::10", 51234), SockAddr("2606:4700::1111", 443), "ESTABLISHED")
        )
      )
    )
    val all = NetView.trafficLines(s, rect.w)
    val texts = all.map(_.map(_.text).mkString)
    assertEquals(
      texts.drop(texts.indexOf("TCP (2)")),
      Vector(
        "TCP (2)",
        " 127.0.0.1:631 → 0.0.0.0:*",
        "   LISTEN ipp",
        " 192.168.1.10:51234",
        "   → 140.82.112.4:443",
        "   ESTABLISHED https",
        "TCP6 (2)",
        " [::]:22 → [::]:* LISTEN ssh",
        " [2001:db8::10]:51234",
        "   → [2606:4700::1111]:443",
        "   ESTABLISHED https"
      )
    )
    assertEquals(NetView.trafficLineCount(s, rect.w), all.size)
    // drawn from any offset, also one inside a connection, the panel shows the same lines as cut from all lines
    val low = rect.copy(h = 4)
    def panel(buf: ScreenBuffer) = buf.lines.slice(low.y, low.bottom).map(_.substring(low.x, low.right - 1))
    for offset <- 0 to all.size - low.h do
      val drawn = ScreenBuffer(low.right, low.bottom)
      NetView.drawTraffic(drawn, low, s.copy(trafficScroll = offset))
      val expected = ScreenBuffer(low.right, low.bottom)
      for (line, i) <- all.slice(offset, offset + low.h).zipWithIndex do
        Span.draw(expected, low.x, low.y + i, Span.fit(line, low.w))
      assertEquals(panel(drawn), panel(expected), s"offset $offset")

  test("snapshot at 100×30: hosts with wrapped ports, the traffic panel and a running scan"):
    val conns = Vector(
      Conn(Proto.Tcp, SockAddr("0.0.0.0", 22), SockAddr("0.0.0.0", 0), "LISTEN"),
      Conn(Proto.Tcp, SockAddr("192.168.1.10", 51234), SockAddr("140.82.112.4", 443), "ESTABLISHED"),
      Conn(Proto.Tcp6, SockAddr("::", 80), SockAddr("::", 0), "LISTEN"),
      Conn(Proto.Udp, SockAddr("0.0.0.0", 5353), SockAddr("0.0.0.0", 0), "UNCONN")
    )
    def sample(k: Int) = TrafficMsg.TrafficSample(
      Vector(
        IfCounters("lo", 2048L * k, 2048L * k),
        IfCounters("eth0", 1306163376L + 150000L * k * k, 68892852L + 20000L * k)
      ),
      Some(ConnGroups.group(conns)),
      1000L * k
    )
    def mac(s: String) = Some(s)
    val h = harness(module(subnet = None, ports = None), runJobs = false)
    def send(msgs: FeatureMsg*) = h.send(msgs.map(Event.Msg(FeatureId.Network, _))*)
    send(NetMsg.SubnetDetected(cidr("192.168.1.0/24"), "eth0"))
    send((0 to 6).map(sample)*)
    h.press(Key.Ch('S'))
    send(
      ScanMsg.ScanStarted(254),
      ScanMsg.HostFound(HostInfo(ip("192.168.1.1"), Some("router.lan"), mac("50:e6:36:28:49:a0"), Vector(53, 80, 443))),
      ScanMsg.HostFound(HostInfo(ip("192.168.1.23"), Some("laptop"), mac("d0:cd:bf:24:92:2b"), Vector(22))),
      ScanMsg.HostFound(
        HostInfo(ip("192.168.1.200"), Some("nas.lan"), mac("90:1b:0e:de:49:7f"), Vector(22, 80, 139, 443, 445, 5000))
      ),
      ScanMsg.HostFound(host("192.168.1.42")),
      ScanMsg.ScanProgress(100, 254)
    )
    h.press(Key.Down)
    h.tick(14, 2)
    assertEquals(
      h.lines,
      Vector(
        "┌─ owl ─ [2] Network ────────────────────────────────────────────────────────────────────── 14:02 ─┐",
        "│IP            Hostname MAC               Ports            │ lo  RX 12.0 KiB · TX 12.0 KiB         │",
        "│192.168.1.1   router.… 50:e6:36:28:49:a0 53/domain,       │  RX    2.0 KiB/s                    ██│",
        "│                                         80/http,         │  TX    2.0 KiB/s                    ██│",
        "│                                         443/https        │ eth0  RX 1.2 GiB · TX 65.8 MiB        │",
        "│192.168.1.23  laptop   d0:cd:bf:24:92:2b 22/ssh           │  RX    1.6 MiB/s                    ▄█│",
        "│192.168.1.42                             none             │  TX   19.5 KiB/s                    ██│",
        "│192.168.1.200 nas.lan  90:1b:0e:de:49:7f 22/ssh, 80/http, │                                       │",
        "│                                         139/netbios-ssn, │ TCP (2)                               │",
        "│                                         +3 more          │  0.0.0.0:22 → 0.0.0.0:* LISTEN ssh    │",
        "│                                                          │  192.168.1.10:51234 → 140.82.112.4:443│",
        "│                                                          │    ESTABLISHED https                  │",
        "│                                                          │ TCP6 (1)                              │",
        "│                                                          │  [::]:80 → [::]:* LISTEN http         │",
        "│                                                          │ UDP (1)                               │",
        "│                                                          │  0.0.0.0:5353 → 0.0.0.0:* UNCONN mdns │",
        "│                                                          │                                       │",
        "│                                                          │                                       │",
        "│                                                          │                                       │",
        "│                                                          │                                       │",
        "├──────────────────────────────┬───────────────────────────────────────────────────────────────────┤",
        "│ Legend                       │ Subnet: 192.168.1.0/24 (detected on eth0)                         │",
        "│   [Alt+1] Files              │ Ports: common (100 ports)                                         │",
        "│ → [Alt+2] Network            │ Scan: running (network) · 4 hosts found                           │",
        "│   [Alt+3] Processes          │                                                                   │",
        "│   [Alt+4] REST               │ Scanning [██████████████████▏                            100/254] │",
        "├──────────────────────────────┴───────────────────────────────────────────────────────────────────┤",
        "│ [s] Stop  [S] Stop  [r] Rescan  [p] Settings  [[/]] Traffic                                      │",
        "│ [↑↓] Move  [PgUp/PgDn] Page  [Home/End] Ends  [Alt+1-4] Feature  [Tab] Next  [F1] Help  [q] Quit │",
        "└──────────────────────────────────────────────────────────────────────────────────────────────────┘"
      )
    )
    val screen = h.screen
    assertEquals(screen.styleAt(1, 1), Theme(Role.Heading), "the header")
    assertEquals(screen.styleAt(1, 2), Theme(Role.Normal), "the router")
    assertEquals(screen.styleAt(1, 5), Theme(Role.Selection), "the selected laptop")
    assertEquals(screen.styleAt(59, 10), Theme(Role.Border), "the separator")
    assertEquals(screen.styleAt(98, 5), Theme(Role.MeterLow), "a sparkline")
    assertEquals(screen.styleAt(61, 8), Theme(Role.Heading), "a protocol group")
    val menu = h.lines(27)
    assertEquals(screen.styleAt(menu.indexOf("[s]") + 3, 27), Theme(Role.MenuLabel), "[s] Stop")
    assertEquals(screen.styleAt(menu.indexOf("[p]") + 3, 27), Theme(Role.MenuLabelDim), "[p] while scanning")

  private val own = ip("192.168.1.10")

  test("[s] probes only this host's own address and 127.0.0.1, named localhost, without a sweep"):
    val prober = FakeProber(
      Map(
        (own, 22) -> ProbeResult.Open,
        (own, 80) -> ProbeResult.Open,
        (Ipv4.Loopback, 22) -> ProbeResult.Open,
        (Ipv4.Loopback, 443) -> ProbeResult.Open,
        (ip("192.168.1.1"), 80) -> ProbeResult.Open
      )
    )
    val resolver = FakeResolver(Map(own -> "desk.lan"))
    val m = module(prober = prober, resolver = resolver)
    val h = harness(m)
    h.press(Key.Ch('s'))
    val s = net(h)
    assertEquals(prober.probes.map(_._1).distinct.sorted, Vector(Ipv4.Loopback, own))
    assertEquals(prober.probes.size, 6, "each on the 3 ports, nothing swept")
    assertEquals(
      s.rows,
      Vector(
        HostInfo(Ipv4.Loopback, Some("localhost"), None, Vector(22, 443)),
        HostInfo(own, Some("desk.lan"), None, Vector(22, 80))
      ),
      "127.0.0.1 has a port the own address has not"
    )
    assertEquals((s.phase, s.mode), (ScanPhase.Done, Some(ScanMode.ThisHost)))
    assertEquals(
      statusText(h.slot(FeatureId.Network).status).drop(2),
      Vector("✓ Scan: done (this host) · 2 hosts found"),
      "no warning: the own address was found"
    )

  test("the 127.0.0.1 row comes and goes as the ports of a running scan of this host come in"):
    val m = module()
    val (running, cmds) = press(m, m.init._1, Key.Ch('s'))
    assertEquals(
      (jobs(cmds), running.mode, running.phase),
      (List(NetFeature.ScanJob), Some(ScanMode.ThisHost), ScanPhase.Running)
    )
    val found = feed(
      m,
      running,
      NetMsg.OwnAddressFound(own),
      ScanMsg.ScanStarted(2),
      ScanMsg.HostFound(host("192.168.1.10")),
      ScanMsg.HostFound(host("127.0.0.1"))
    )
    assertEquals(found.rows.map(_.ip), Vector(own))
    val extra = feed(m, found, ScanMsg.HostFound(host("127.0.0.1", 631)))
    assertEquals(extra.rows.map(r => (r.ip, r.openPorts)), Vector(Ipv4.Loopback -> Vector(631), own -> Vector.empty))
    val covered = feed(m, extra, ScanMsg.HostFound(host("192.168.1.10", 631, 8080)))
    assertEquals(covered.rows.map(r => (r.ip, r.openPorts)), Vector(own -> Vector(631, 8080)))
    assertEquals(statusText(m.status(covered))(2), "Scan: running (this host) · 1 host found")

  test("without its own address a scan of this host shows 127.0.0.1 and a warning"):
    val m = module()
    val (running, _) = press(m, m.init._1, Key.Ch('s'))
    val failed = feed(m, running, NetMsg.OwnAddressFailed("no route"), ScanMsg.HostFound(host("127.0.0.1")))
    assertEquals(failed.rows.map(_.ip), Vector(Ipv4.Loopback), "without the own address 127.0.0.1 is shown")
    assertEquals(
      m.status(failed).lines(3).spans,
      Vector(Span("! own address not found (no route); scanning 127.0.0.1 only", Role.StatusWarn))
    )

  test("HostScan before the own address's row is in: 127.0.0.1 is shown only with open ports"):
    val found = OwnAddress.Found(own)
    val withPorts = HostTable.of(Vector(host("127.0.0.1", 22, 631)))
    assertEquals(HostScan(found, withPorts).table.rows.map(_.ip), Vector(Ipv4.Loopback))
    assertEquals(HostScan(found, HostTable.of(Vector(host("127.0.0.1")))).table.size, 0)
    assertEquals(HostScan().table.size, 0)

  test("[s] and [S] each stop a running scan of either mode, and the messages after it are ignored"):
    val m = module()
    val idle = m.init._1
    for start <- List('s', 'S'); stop <- List('s', 'S') do
      val (running, _) = press(m, idle, Key.Ch(start))
      val (stopped, cmds) = press(m, running, Key.Ch(stop))
      assertEquals(
        (jobs(cmds), stopped.phase),
        (List(s"cancel:${NetFeature.ScanJob}"), ScanPhase.Stopped),
        s"$start $stop"
      )
      val late = feed(m, stopped, ScanMsg.HostFound(host("127.0.0.1", 22)), ScanMsg.ScanFinished(false))
      assertEquals((late.hosts.size, late.phase), (0, ScanPhase.Stopped))
    val (local, _) = press(m, idle, Key.Ch('s'))
    assertEquals(
      statusText(m.status(press(m, local, Key.Ch('S'))._1))(2),
      "! Scan: stopped (this host) · 0 hosts found"
    )
    val (noNet, _) = press(m, idle.copy(subnet = SubnetSetting.Failed("no route")), Key.Ch('s'))
    assert(binding(m, noNet, Key.Ch('S')).enabled, "[S] stops a scan of this host without a subnet")
    val (stopped, cmds) = press(m, noNet, Key.Ch('S'))
    assertEquals((jobs(cmds), stopped.phase), (List(s"cancel:${NetFeature.ScanJob}"), ScanPhase.Stopped))

  test("[r] repeats the last mode, the network if none ran yet, and every scan replaces the rows of the last"):
    val prober = FakeProber(
      Map((own, 22) -> ProbeResult.Open, (ip("192.168.1.3"), 80) -> ProbeResult.Open)
    )
    val h = harness(module(prober = prober))
    h.press(Key.Ch('r'))
    assertEquals(net(h).mode, Some(ScanMode.Network))
    val network = net(h).rows.map(_.ip.format)
    assertEquals(network, Vector("192.168.1.1", "192.168.1.3"))
    h.press(Key.Ch('s'))
    assertEquals((net(h).mode, net(h).rows.map(_.ip)), (Some(ScanMode.ThisHost), Vector(own)), "no network rows")
    h.press(Key.Ch('r'))
    assertEquals((net(h).mode, net(h).rows.map(_.ip)), (Some(ScanMode.ThisHost), Vector(own)))
    assertEquals(prober.probes.count(_._1 == own), 6, "this host scanned twice")
    h.press(Key.Ch('S'))
    assertEquals((net(h).mode, net(h).rows.map(_.ip.format)), (Some(ScanMode.Network), network), "no host rows")
    h.press(Key.Ch('r'))
    assertEquals((net(h).mode, net(h).rows.map(_.ip.format)), (Some(ScanMode.Network), network))
    assertEquals(statusText(h.slot(FeatureId.Network).status)(2), "✓ Scan: done (network) · 2 hosts found")

  test("a new scan in the same mode replaces the rows of the last, not merges with them"):
    val m = module()
    val (network, _) = press(m, m.init._1, Key.Ch('S'))
    val first = feed(m, network, ScanMsg.HostFound(host("192.168.1.2", 22)), ScanMsg.ScanFinished(false))
    assertEquals(first.rows.map(_.ip), Vector(ip("192.168.1.2")))
    val (again, _) = press(m, first, Key.Ch('S'))
    assertEquals((again.hosts.size, again.phase), (0, ScanPhase.Running), "[S] after a network scan")
    val second = feed(m, again, ScanMsg.HostFound(host("192.168.1.3", 80)))
    assertEquals(second.rows.map(_.ip), Vector(ip("192.168.1.3")))

    val (local, _) = press(m, m.init._1, Key.Ch('s'))
    val firstLocal = feed(
      m,
      local,
      NetMsg.OwnAddressFailed("no route"),
      ScanMsg.HostFound(host("127.0.0.1", 22)),
      ScanMsg.ScanFinished(false)
    )
    assertEquals(firstLocal.rows.map(r => (r.ip, r.openPorts)), Vector(Ipv4.Loopback -> Vector(22)))
    val (againLocal, _) = press(m, firstLocal, Key.Ch('s'))
    assertEquals((againLocal.hosts.size, againLocal.phase), (0, ScanPhase.Running), "[s] after a scan of this host")
    val secondLocal =
      feed(m, againLocal, NetMsg.OwnAddressFailed("no route"), ScanMsg.HostFound(host("127.0.0.1", 631)))
    assertEquals(secondLocal.rows.map(r => (r.ip, r.openPorts)), Vector(Ipv4.Loopback -> Vector(631)))

  test("the menu is complete in the list, running, no-subnet, overflowing and settings states, on every part"):
    val m = module()
    val idle = m.init._1
    val running = press(m, idle, Key.Ch('S'))._1
    val hostRunning = press(m, idle, Key.Ch('s'))._1
    val hostDone = feed(m, hostRunning, ScanMsg.HostFound(host("127.0.0.1", 22)), ScanMsg.ScanFinished(false))
    val settings = press(m, idle, Key.Ch('p'))._1
    val onPorts = press(m, settings, Key.Down)._1
    val onCustom = press(m, onPorts, Key.Down)._1
    val failed = idle.copy(subnet = SubnetSetting.Failed("no default route"))
    val overflowing = net(harness(m))
    assertEquals(
      List(settings, onPorts, onCustom).flatMap(_.dialog.map(_.focus)),
      List(SettingsFocus.Subnet, SettingsFocus.Ports, SettingsFocus.Custom)
    )
    for
      s <- List(idle, running, hostRunning, hostDone, settings, onPorts, onCustom, failed, overflowing)
      width <- List(80, 100, 120)
    do MenuCheck.assertComplete(m, s, width)
    for s <- List(settings, onPorts, onCustom) do assertEquals(m.context(s), UiContext.TextField)

  test("the help lists every key of the list and of the settings dialog"):
    assertEquals(
      module().help.map(_._1),
      List("s", "S", "r", "p", "↑ ↓", "PgUp PgDn", "Home End", "[ ]") ++
        List("Enter", "Esc", "← →", "↑ Shift+Tab", "↓ Tab", "← →")
    )

  test("snapshot at 80×24: the settings dialog with the focused option, the dimmed custom field and an error"):
    val m = module(ports = Some("all"))
    val h = AppHarness.of(Features.modules(FakeFeature(FeatureId.Files), m), 80, 24, FeatureId.Network)

    // The dialog box, columns 10 to 69, in the screen rows `from` until `until`.
    def box(from: Int, until: Int): Vector[String] = h.lines.slice(from, until).map(_.slice(10, 70))
    def style(x: Int, y: Int) = h.screen.styleAt(x, y)
    h.press(Key.Ch('p'), Key.Down)
    assertEquals(
      box(3, 12),
      Vector(
        "┌─ Scan settings ──────────────────────────────────────────┐",
        "│                                                          │",
        "│ Subnet  192.168.1.0/29                                   │",
        "│                                                          │",
        "│ Ports   ( ) common   100 well-known ports                │",
        "│         (•) all      1–65535                             │",
        "│         ( ) custom                                       │",
        "│                                                          │",
        "└──────────────────────────────────────────────────────────┘"
      )
    )
    assertEquals(h.lines(21), "│ [Enter] Apply  [Esc] Cancel  [←→/Space] Option  [↑↓/Tab] Field               │")
    assertEquals((style(20, 8), style(24, 8)), (Theme(Role.Input), Theme(Role.Input)), "the focused option")
    assertEquals((style(20, 7), style(33, 8)), (Theme(Role.Dialog), Theme(Role.Dialog)), "the others and the hints")
    assertEquals((style(33, 9), style(67, 9)), (Theme(Role.Disabled), Theme(Role.Disabled)), "the dimmed custom field")
    assertEquals(style(20, 5), Theme(Role.Input), "the subnet field")

    h.press(Key.Right, Key.Ch('0'), Key.Enter)
    assertEquals(
      box(2, 12),
      Vector(
        "┌─ Scan settings ──────────────────────────────────────────┐",
        "│                                                          │",
        "│ Subnet  192.168.1.0/29                                   │",
        "│                                                          │",
        "│ Ports   ( ) common   100 well-known ports                │",
        "│         ( ) all      1–65535                             │",
        "│         (•) custom   0                                   │",
        "│                                                          │",
        "│ ✗ port \"0\" is out of range (1–65535)                     │",
        "└──────────────────────────────────────────────────────────┘"
      )
    )
    assertEquals(h.lines(21), "│ [Enter] Apply  [Esc] Cancel  [←→] Cursor  [↑↓/Tab] Field                     │")
    assertEquals(style(20, 8), Theme(Role.Dialog), "no highlight while the custom field has the focus")
    assertEquals((style(33, 8), style(35, 8)), (Theme(Role.Input), Theme(Role.Input)), "the custom field")
    assertEquals(style(34, 8), Theme(Role.Input).inverted, "the cursor after the 0")
    assertEquals((style(12, 10), style(14, 10)), (Theme(Role.StatusError), Theme(Role.StatusError)), "the error")

    h.press(Key.Backspace, Key.Enter)
    assertEquals(
      box(2, 13),
      Vector(
        "┌─ Scan settings ──────────────────────────────────────────┐",
        "│                                                          │",
        "│ Subnet  192.168.1.0/29                                   │",
        "│                                                          │",
        "│ Ports   ( ) common   100 well-known ports                │",
        "│         ( ) all      1–65535                             │",
        "│         (•) custom                                       │",
        "│                                                          │",
        "│ ✗ no ports given; use e.g. 22,80,8000-8100, common or    │",
        "│ all                                                      │",
        "└──────────────────────────────────────────────────────────┘"
      ),
      "the longest error wraps to two lines, and the box still fits in the 13 rows of the content area"
    )
    assertEquals((style(12, 11), style(12, 10)), (Theme(Role.StatusError), Theme(Role.StatusError)))
