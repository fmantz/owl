// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import owl.app.*
import owl.testkit.FakeMsg.Ping
import owl.ui.{Rect, ScreenBuffer}
import owl.ui.widgets.StatusView

class SyncJobsSuite extends munit.FunSuite:
  /** A module that records its messages and answers each with the commands of `react`. */
  private final class Relay(react: FeatureMsg => List[Cmd]) extends FeatureModule[Vector[FeatureMsg]]:
    val id: FeatureId = FeatureId.Files
    def init: Update[Vector[FeatureMsg]] = (Vector.empty, Nil)
    def context(s: Vector[FeatureMsg]): UiContext = UiContext.List
    def bindings(s: Vector[FeatureMsg]): List[Binding[Vector[FeatureMsg]]] = Nil
    def onMsg(s: Vector[FeatureMsg], m: FeatureMsg): Update[Vector[FeatureMsg]] = (s :+ m, react(m))
    def render(s: Vector[FeatureMsg], buf: ScreenBuffer, area: Rect): Unit = ()
    def status(s: Vector[FeatureMsg]): StatusView = StatusView.empty
    def help: Seq[(String, String)] = Nil

  private def emitting(ns: Int*): JobContext => Unit = ctx => ns.foreach(n => ctx.emit(Ping(n)))

  test("run returns the emitted messages in order"):
    assertEquals(SyncJobs.run("k", emitting(1, 2, 3)), List(Ping(1), Ping(2), Ping(3)))
    assertEquals(SyncJobs.run("k", _ => ()), Nil)

  test("an exception ends the messages with a JobFailed"):
    val failing: JobContext => Unit = ctx =>
      ctx.emit(Ping(1))
      throw java.io.IOException("disk on fire")
    assertEquals(SyncJobs.run("load", failing), List(Ping(1), JobFailed("load", "disk on fire")))

  test("settle runs the jobs, feeds their messages back and returns the other commands"):
    val module = Relay(_ => Nil)
    val (msgs, rest) =
      SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("a", emitting(1)), Cmd.Cancel("b"), Cmd.Quit)))
    assertEquals(msgs, Vector(Ping(1)))
    assertEquals(rest, List(Cmd.Cancel("b"), Cmd.Quit))

  test("jobs started by messages run too"):
    val module = Relay {
      case Ping(n) if n < 3 => List(Cmd.Start(s"step$n", emitting(n + 1)))
      case _                => Nil
    }
    assertEquals(
      SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("step0", emitting(1)))))._1.toList,
      (1 to 3).map(Ping(_)).toList
    )

  test("a job superseded or cancelled in the same batch never runs"):
    val module = Relay(_ => Nil)
    val superseded =
      SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("k", emitting(1)), Cmd.Start("k", emitting(2)))))
    assertEquals(superseded, (Vector(Ping(2)), Nil))
    val cancelled = SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("k", emitting(1)), Cmd.Cancel("k"))))
    assertEquals(cancelled, (Vector.empty, List(Cmd.Cancel("k"))))
    val other = SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("k", emitting(1)), Cmd.Start("j", emitting(2)))))
    assertEquals(other._1, Vector(Ping(1), Ping(2)))

  test("messages after a restart of the same key are dropped as stale"):
    val module = Relay {
      case Ping(1) => List(Cmd.Start("k", emitting(10)))
      case _       => Nil
    }
    val (msgs, _) = SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("k", emitting(1, 2, 3)))))
    assertEquals(msgs, Vector(Ping(1), Ping(10)))

  test("a restart loop fails instead of hanging"):
    val module = Relay(_ => List(Cmd.Start("again", emitting(1))))
    intercept[IllegalStateException](SyncJobs.settle(module, (Vector.empty, List(Cmd.Start("again", emitting(1))))))

  test("settleApp delivers the messages to the feature that started the job"):
    val (state, _) = App.init(FeatureId.values.toVector.map(FakeFeature(_)), 80, 24)
    val (settled, rest) =
      SyncJobs.settleApp(state, List(AppCmd.Start(FeatureId.Processes, "scan", emitting(5)), AppCmd.Quit))
    assertEquals(rest, List(AppCmd.Quit))
    val msgs = settled.slots.map(s => s.id -> s.state.asInstanceOf[FakeState].msgs).toMap
    assertEquals(msgs(FeatureId.Processes), Vector(Ping(5)))
    assertEquals(msgs(FeatureId.Files), Vector.empty)
