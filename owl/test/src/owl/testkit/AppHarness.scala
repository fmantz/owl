// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import scala.collection.mutable

import owl.app.*
import owl.ui.{Key, ScreenBuffer}

/** Drives [[App]] the way the event loop does, but synchronously: each event goes through [[App.update]], and with
  * `runJobs` the started jobs run on the spot ([[SyncJobs.settleApp]]) and their messages are fed back.
  */
final class AppHarness private (start: AppState, runJobs: Boolean):
  private var current: AppState = start
  private val issued = mutable.ListBuffer.empty[AppCmd]

  def state: AppState = current

  /** Every command so far that the harness did not run itself, in order. With `runJobs` that leaves cancels and quit.
    */
  def commands: List[AppCmd] = issued.toList

  def quit: Boolean = issued.contains(AppCmd.Quit)

  def clearCommands(): this.type =
    issued.clear()
    this

  def send(events: Event*): this.type =
    for e <- events do
      val (next, cmds) = App.update(current, e)
      settle(next, cmds)
    this

  def press(keys: Key*): this.type = send(keys.map(Event.Input(_))*)
  def resize(cols: Int, rows: Int): this.type = send(Event.Resize(cols, rows))
  def tick(hour: Int, minute: Int): this.type = send(Event.Tick(WallClock(0L, hour, minute)))

  def screen: ScreenBuffer = App.render(current)
  def lines: Vector[String] = screen.lines

  def active: FeatureId = current.activeId

  def slot(id: FeatureId): Slot[?] =
    current.slots.find(_.id == id).getOrElse(throw IllegalArgumentException(s"no slot for $id"))

  /** The state of feature `id`, which the test knows to be an `S`. */
  def featureState[S](id: FeatureId): S = slot(id).state.asInstanceOf[S]

  private def settle(next: AppState, cmds: List[AppCmd]): Unit =
    val (settled, rest) = if runJobs then SyncJobs.settleApp(next, cmds) else (next, cmds)
    current = settled
    issued ++= rest

object AppHarness:
  /** A harness over `slots`, resized to `cols` × `rows`, so every slot got its content area. */
  def apply(slots: Vector[Slot[?]], cols: Int = 80, rows: Int = 24, runJobs: Boolean = true): AppHarness =
    new AppHarness(AppState(slots), runJobs).resize(cols, rows)

  /** A harness over freshly initialised `modules` ([[App.init]]), with their init commands applied. */
  def of(
      modules: Seq[FeatureModule[?]],
      cols: Int = 80,
      rows: Int = 24,
      active: FeatureId = FeatureId.Files,
      runJobs: Boolean = true
  ): AppHarness =
    val (state, cmds) = App.init(modules, cols, rows, active)
    val h = new AppHarness(state, runJobs)
    h.settle(state, cmds)
    h

  /** The four placeholder features. */
  def placeholders(cols: Int = 80, rows: Int = 24): AppHarness = apply(Features.placeholders, cols, rows)

  /** One [[FakeFeature]] per feature. */
  def fakes(cols: Int = 80, rows: Int = 24, runJobs: Boolean = true): AppHarness =
    of(FeatureId.values.toVector.map(FakeFeature(_)), cols, rows, runJobs = runJobs)
