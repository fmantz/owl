// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import scala.collection.mutable

import owl.app.FeatureId.{Files, Network}
import owl.testkit.{FakeFeature, FakeMsg, FakeState, FakeTerminalIO}
import owl.ui.{Ansi, ColorMode, Key}

class EventLoopSuite extends munit.FunSuite:
  /** 14:02:00.000 UTC on 1 January 1970. */
  private val Start = (14 * 60 + 2) * 60000L

  private val FullRedraw = Ansi.Reset + Ansi.ClearScreen

  /** An event loop over a [[FakeTerminalIO]] and one [[FakeFeature]] per feature, with a clock that only moves on
    * [[advance]], driven step by step. It starts with the first step done.
    */
  final class Rig:
    val term = FakeTerminalIO()
    val inbox = LinkedBlockingQueue[Inbound]()
    val jobs = JobRunner(out => inbox.put(Inbound.Job(out)))
    var millis: Long = Start
    var signalled = false
    var terminated = false

    val loop = EventLoop(term, jobs, inbox, ColorMode.Ansi16, () => clock, () => takeSignal(), () => terminated)
    val (app, cmds) = App.init(FeatureId.values.toVector.map(FakeFeature(_)), 80, 24)
    var s: LoopState = loop.start(app, cmds)

    def clock: WallClock =
      val minutes = millis / 60000
      WallClock(millis, ((minutes / 60) % 24).toInt, (minutes % 60).toInt)

    def advance(ms: Long): this.type =
      millis += ms
      this

    def step(inputs: Inbound*): this.type =
      s = loop.step(s, inputs)
      this

    def keys(bytes: Int*): this.type = step(bytes.map(Inbound.Data(_))*)
    def text(t: String): this.type = keys(t.map(_.toInt)*)

    def fake(id: FeatureId): FakeState = s.app.slots.find(_.id == id).get.state.asInstanceOf[FakeState]
    def lines: Vector[String] = s.screen.get.lines

    /** Waits for `n` inputs from jobs, without stepping. */
    def awaitInbox(n: Int): List[Inbound] =
      val items = mutable.ListBuffer.empty[Inbound]
      while items.size < n do
        val item = inbox.poll(5, TimeUnit.SECONDS)
        assert(item != null, s"only ${items.size} of $n job outputs within 5 s")
        items += item
      items.toList

    private def takeSignal(): Boolean =
      val was = signalled
      signalled = false
      was

  val rig = FunFixture[Rig](_ => Rig(), _.jobs.shutdown())

  rig.test("the first step ticks and draws the whole screen"): r =>
    assertEquals(r.term.frames.size, 1)
    assert(r.term.frames.head.startsWith(FullRedraw))
    assertEquals(r.s.app.clock, "14:02")
    assert(r.lines.head.contains("[1] Files"), r.lines.head)
    assert(r.lines.head.contains("14:02"), r.lines.head)
    assertEquals(r.fake(Files).ticks, Vector(true))
    assertEquals(r.fake(Network).ticks, Vector(false))
    assert(r.s.running)

  rig.test("key bytes change the state and write only the changed cells"): r =>
    r.text("\t")
    assertEquals(r.s.app.activeId, Network)
    assertEquals(r.term.frames.size, 2)
    assert(r.term.frames(1).nonEmpty)
    assert(!r.term.frames(1).contains(Ansi.ClearScreen))
    assert(r.lines.head.contains("[2] Network"), r.lines.head)
    r.keys(0x1b, '['.toInt, 'B'.toInt) // Down
    assertEquals(r.fake(Network).selected, 1)
    assertEquals(r.term.frames.size, 3)

  rig.test("nothing is written while the screen stays the same"): r =>
    r.step().step()
    assertEquals(r.term.frames.size, 1)
    r.text("x") // recorded by the feature, but not drawn
    assertEquals(r.fake(Files).keys, Vector(Key.Ch('x')))
    assertEquals(r.term.frames.size, 1)

  rig.test("a lone ESC becomes the Esc key after the timeout"): r =>
    r.text("\r")
    assertEquals(r.fake(Files).context, UiContext.Detail)
    r.keys(0x1b)
    assert(r.s.decoder.pending.nonEmpty)
    assert(r.loop.timeout(r.s) <= EventLoop.EscTimeoutMillis)
    r.advance(10).step()
    assertEquals(r.fake(Files).context, UiContext.Detail)
    r.advance(EventLoop.EscTimeoutMillis - 10).step()
    assertEquals(r.fake(Files).context, UiContext.List)
    assertEquals(r.fake(Files).actions, Vector("open", "back"))
    assert(r.s.decoder.pending.isEmpty)

  rig.test("an escape sequence split over several steps is one key"): r =>
    r.keys(0x1b).advance(5).keys('['.toInt).advance(5).keys('B'.toInt)
    assertEquals(r.fake(Files).selected, 1)
    assertEquals(r.fake(Files).context, UiContext.List)

  rig.test("q stops the loop"): r =>
    val frames = r.term.frames.size
    r.text("q")
    assert(!r.s.running)
    assertEquals(r.term.frames.size, frames)

  rig.test("a termination signal stops the loop without drawing, even in a text field"): r =>
    r.text("e")
    assertEquals(r.fake(Files).context, UiContext.TextField)
    val frames = r.term.frames.size
    r.terminated = true
    r.text("x")
    assert(!r.s.running)
    assertEquals(r.fake(Files).keys, Vector.empty)
    assertEquals(r.term.frames.size, frames)

  rig.test("in a text field q is typed and Ctrl+C stops the loop"): r =>
    r.text("eq")
    assertEquals(r.fake(Files).context, UiContext.TextField)
    assertEquals(r.fake(Files).keys, Vector(Key.Ch('q')))
    assert(r.s.running)
    r.keys(0x03)
    assert(!r.s.running)

  rig.test("keys after q in the same batch are ignored"): r =>
    r.text("q\t")
    assert(!r.s.running)
    assertEquals(r.s.app.activeId, Files)

  rig.test("a confirmation drops the keys typed ahead in the batch that opened it"): r =>
    r.keys(0x1b, '['.toInt, 'B'.toInt) // Down, so Delete is enabled
    r.text("dox")
    assertEquals(r.fake(Files).context, UiContext.Dialog)
    assertEquals(r.fake(Files).actions, Vector("delete"))
    assert(r.lines.exists(_.contains("Dialog")), r.lines.mkString("\n"))
    r.advance(EventLoop.ConfirmGuardMillis).text("o")
    assertEquals(r.fake(Files).actions, Vector("delete", "ok"))
    assertEquals(r.fake(Files).keys, Vector.empty)

  rig.test("a drawn confirmation takes only Esc and c until the guard time has passed"): r =>
    r.keys(0x1b, '['.toInt, 'B'.toInt)
    r.text("d")
    assertEquals(r.fake(Files).context, UiContext.Dialog)
    r.text("o")
    r.advance(EventLoop.ConfirmGuardMillis - 1).text("o")
    assertEquals(r.fake(Files).actions, Vector("delete"))
    r.advance(1).text("o")
    assertEquals(r.fake(Files).actions, Vector("delete", "ok"))

  rig.test("a confirmation can be cancelled right after it was drawn"): r =>
    r.keys(0x1b, '['.toInt, 'B'.toInt)
    r.text("d")
    r.text("c")
    assertEquals(r.fake(Files).actions, Vector("delete", "cancel"))
    r.text("d")
    r.keys(0x1b).advance(EventLoop.EscTimeoutMillis).step()
    assertEquals(r.fake(Files).actions, Vector("delete", "cancel", "delete", "cancel"))

  rig.test("Ctrl+C still quits in the batch that opened a confirmation"): r =>
    r.keys(0x1b, '['.toInt, 'B'.toInt, 'd'.toInt, 0x03)
    assertEquals(r.fake(Files).context, UiContext.Dialog)
    assert(!r.s.running)

  rig.test("pasted text never answers a confirmation"): r =>
    r.keys(0x1b, '['.toInt, 'B'.toInt).step()
    r.text("\u001b[200~xdo\u001b[201~")
    assertNotEquals(r.fake(Files).context, UiContext.Dialog)
    assertEquals(r.fake(Files).keys, Vector.empty)
    assertEquals(r.fake(Files).actions, Vector.empty)
    r.text("d")
    assertEquals(r.fake(Files).context, UiContext.Dialog)
    r.advance(EventLoop.ConfirmGuardMillis).text("\u001b[200~o\u001b[201~")
    assertEquals(r.fake(Files).actions, Vector("delete"))
    r.advance(EventLoop.ConfirmGuardMillis).text("o")
    assertEquals(r.fake(Files).actions, Vector("delete", "ok"))

  rig.test("the rest of a paste that stalled never runs as keys"): r =>
    r.keys(0x1b, '['.toInt, 'B'.toInt).step()
    r.text("\u001b[200~x").advance(EventLoop.PasteTimeoutMillis).step()
    r.advance(EventLoop.PasteTimeoutMillis).text("qd").advance(EventLoop.ConfirmGuardMillis).text("o\u001b[201~")
    assert(r.s.running)
    assertNotEquals(r.fake(Files).context, UiContext.Dialog)
    assertEquals(r.fake(Files).keys, Vector.empty)
    r.text("d")
    assertEquals(r.fake(Files).context, UiContext.Dialog)

  rig.test("a stalled paste stops draining once the input is idle"): r =>
    r.text("\u001b[200~x").advance(EventLoop.PasteTimeoutMillis).step()
    r.text("x").advance(EventLoop.DrainTimeoutMillis).step()
    r.text("q")
    assert(!r.s.running)

  rig.test("the end of the input stops the loop"): r =>
    r.step(Inbound.Closed)
    assert(!r.s.running)

  rig.test("a resize redraws the whole screen"): r =>
    r.term.resize(100, 30)
    r.step()
    assertEquals((r.s.app.cols, r.s.app.rows), (100, 30))
    assertEquals(r.term.frames.size, 2)
    assert(r.term.frames(1).startsWith(FullRedraw))
    assertEquals(r.fake(Files).area, Some(Layout(100, 30).content))
    assertEquals(r.lines.size, 30)
    assertEquals(r.lines.head.length, 100)

  rig.test("a window-change signal redraws the whole screen at the same size"): r =>
    r.signalled = true
    r.step()
    assertEquals(r.term.frames.size, 2)
    assert(r.term.frames(1).startsWith(FullRedraw))
    r.step()
    assertEquals(r.term.frames.size, 2)

  rig.test("an unknown size is ignored"): r =>
    r.term.resize(0, 0)
    r.step()
    assertEquals((r.s.app.cols, r.s.app.rows), (80, 24))

  rig.test("below the minimum size the message is shown"): r =>
    r.term.resize(60, 20)
    r.step()
    assert(r.lines.exists(_.contains("Terminal too small")), r.lines.mkString("\n"))

  rig.test("a tick every second, and the clock follows the minute"): r =>
    assert(r.loop.timeout(r.s) <= EventLoop.IdlePollMillis)
    r.advance(999).step()
    assertEquals(r.fake(Files).ticks.size, 1)
    assertEquals(r.loop.timeout(r.s), 1L)
    r.advance(1).step()
    assertEquals(r.fake(Files).ticks, Vector(true, true))
    assertEquals(r.fake(Network).ticks, Vector(false, false))
    r.advance(59000).step()
    assertEquals(r.s.app.clock, "14:03")
    assert(r.lines.head.contains("14:03"), r.lines.head)

  rig.test("a clock that goes back restarts the ticks"): r =>
    r.advance(-5000).step()
    assertEquals(r.fake(Files).ticks.size, 2)

  rig.test("job messages reach the feature that started the job"): r =>
    r.text("r")
    assertEquals(r.fake(Files).actions, Vector("rescan"))
    r.step(r.awaitInbox(3)*) // two messages and the end of the job
    assertEquals(r.fake(Files).msgs, Vector(FakeMsg.Ping(1), FakeMsg.Ping(2)))
    assertEquals(r.fake(Network).msgs, Vector.empty)

  rig.test("messages of a restarted job are dropped"): r =>
    r.text("r")
    val stale = r.awaitInbox(3)
    r.text("r")
    r.step(stale*)
    assertEquals(r.fake(Files).msgs, Vector.empty)
    r.step(r.awaitInbox(3)*)
    assertEquals(r.fake(Files).msgs, Vector(FakeMsg.Ping(1), FakeMsg.Ping(2)))

  rig.test("after only job output the screen is drawn at most once per frame, after input at once"): r =>
    r.text("r")
    assertEquals(r.s.lastDraw, Start)
    val out = r.awaitInbox(3) // two messages and the end of the job
    r.step(out.head)
    assert(r.s.redraw)
    assertEquals(r.s.lastDraw, Start)
    assertEquals(r.loop.timeout(r.s), EventLoop.FrameMillis)
    r.advance(10).step(out(1))
    assert(r.s.redraw)
    assertEquals(r.loop.timeout(r.s), EventLoop.FrameMillis - 10)
    r.advance(EventLoop.FrameMillis - 10).step(out(2))
    assert(!r.s.redraw)
    assertEquals(r.s.lastDraw, Start + EventLoop.FrameMillis)
    assertEquals(r.fake(Files).msgs, Vector(FakeMsg.Ping(1), FakeMsg.Ping(2)))
    r.text("r")
    r.step(r.awaitInbox(3).take(1)*)
    assert(r.s.redraw)
    r.text("\t")
    assert(!r.s.redraw)
    assert(r.lines.head.contains("[2] Network"), r.lines.head)

  rig.test("a held-back frame is drawn when the wait for input times out"): r =>
    r.text("r")
    r.step(r.awaitInbox(1)*)
    assert(r.s.redraw)
    r.advance(EventLoop.FrameMillis).step()
    assert(!r.s.redraw)

  /** Runs `loop` on its own thread and returns its final state, failing if it does not end within 5 s. */
  private def runToEnd(loop: EventLoop, app: AppState): AppState =
    var result: Option[AppState] = None
    val t = Thread(() => result = Some(loop.run(app, Nil)))
    t.setDaemon(true)
    t.start()
    t.join(5000)
    assert(!t.isAlive, "the loop did not end within 5 s")
    result.get

  private def runRig(term: FakeTerminalIO): (EventLoop, AppState, JobRunner) =
    val inbox = LinkedBlockingQueue[Inbound]()
    val jobs = JobRunner(out => inbox.put(Inbound.Job(out)))
    val loop = EventLoop(term, jobs, inbox, ColorMode.TrueColor, () => WallClock(Start, 14, 2))
    val (app, _) = App.init(FeatureId.values.toVector.map(FakeFeature(_)), 80, 24)
    (loop, app, jobs)

  test("run reads the terminal on its own thread until q"):
    val term = FakeTerminalIO()
    val (loop, app, jobs) = runRig(term)
    try
      term.sendText("\t\u001b[B")
      term.sendText("q")
      val end = runToEnd(loop, app)
      assertEquals(end.activeId, Network)
      assertEquals(end.slots(1).state.asInstanceOf[FakeState].selected, 1)
      assert(term.frames.nonEmpty)
      assert(term.frames.head.startsWith(FullRedraw))
      assertEquals(term.unflushed, "")
    finally jobs.shutdown()

  test("run ends when the input ends"):
    val term = FakeTerminalIO()
    val (loop, app, jobs) = runRig(term)
    try
      term.close()
      assertEquals(runToEnd(loop, app).activeId, Files)
    finally jobs.shutdown()
