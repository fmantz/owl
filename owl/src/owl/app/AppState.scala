// Created by Claude Code
// Checked by Florian Mantz
package owl.app

/** A command of the app to the runtime. Job commands carry the feature that issued them: job keys are scoped per
  * feature, and the runtime delivers each emit as `Event.Msg(feature, msg)`.
  */
enum AppCmd:
  case Start(feature: FeatureId, key: String, job: JobContext => Unit)
  case Cancel(feature: FeatureId, key: String)
  case Quit

object AppCmd:
  /** `cmd` of the feature `id`. */
  def of(id: FeatureId, cmd: Cmd): AppCmd = cmd match
    case Cmd.Start(key, job) => Start(id, key, job)
    case Cmd.Cancel(key)     => Cancel(id, key)
    case Cmd.Quit            => Quit

/** The whole UI state: the feature slots in menu order, the index of the active one, the terminal size, the clock text
  * of the title bar and, while the help overlay is open, its scroll offset. Feature state lives only in the slots.
  */
final case class AppState(
    slots: Vector[Slot[?]],
    active: Int = 0,
    cols: Int = App.MinCols,
    rows: Int = App.MinRows,
    clock: String = "--:--",
    help: Option[Int] = None
):
  require(slots.nonEmpty, "the app needs at least one feature")
  require(slots.indices.contains(active), s"active slot $active out of range")

  def activeSlot: Slot[?] = slots(active)
  def activeId: FeatureId = activeSlot.id

  /** True below the minimum size of 80×24, where only a message is shown. */
  def tooSmall: Boolean = cols < App.MinCols || rows < App.MinRows

  def layout: Layout = Layout(cols, rows)

  /** The index of the slot of feature `id`. */
  def indexOf(id: FeatureId): Option[Int] = Some(slots.indexWhere(_.id == id)).filter(_ >= 0)

  def withSlot(i: Int, slot: Slot[?]): AppState = copy(slots = slots.updated(i, slot))
