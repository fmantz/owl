// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.ui.{Key, Rect, ScreenBuffer}
import owl.ui.widgets.StatusView

/** The result of a state change: the new state and the commands for the runtime. */
type Update[S] = (S, List[Cmd])

/** What has the focus inside a feature. It decides which keys are global: in the modal contexts `Dialog` and
  * `TextField` the feature receives every key except Ctrl+C.
  */
enum UiContext:
  case List, Detail, Dialog, TextField

  /** True for `Dialog` and `TextField`. */
  def isModal: Boolean = this == Dialog || this == TextField

/** One feature of owl: its state `S` and the pure functions that change and draw it. IO happens only in jobs started
  * with [[Cmd.Start]]; a module takes its data sources through its constructor, so tests can pass fakes.
  */
trait FeatureModule[S]:
  def id: FeatureId

  /** The start state and the jobs to start right away. */
  def init: Update[S]

  def context(s: S): UiContext

  /** The bindings of the current context, the single source of key dispatch, the menu bar and the help. Key dispatch
    * tries them in order before [[onKey]].
    */
  def bindings(s: S): List[Binding[S]]

  /** A key no binding matched, e.g. typing in a text field. */
  def onKey(s: S, k: Key): Update[S] = (s, Nil)

  def onMsg(s: S, m: FeatureMsg): Update[S]

  /** A clock tick, about once a second, also while another feature is `active`. */
  def onTick(s: S, now: WallClock, active: Boolean): Update[S] = (s, Nil)

  /** The content `area` changed size, and once at start, e.g. so PgUp and PgDn can move by a page. */
  def onResize(s: S, area: Rect): S = s

  /** Draws the content area. */
  def render(s: S, buf: ScreenBuffer, area: Rect): Unit

  /** What the status panel shows. */
  def status(s: S): StatusView

  /** The help overlay rows `(keys, description)` for every key of the feature, in all contexts. */
  def help: Seq[(String, String)]

  /** [[init]] as a slot, with the init commands. */
  final def initSlot: (Slot[S], List[Cmd]) =
    val (s, cmds) = init
    (Slot(this, s), cmds)

/** A feature module together with its state. The methods hide `S`, so the app keeps all features in one
  * `Vector[Slot[?]]`.
  */
final case class Slot[S](module: FeatureModule[S], state: S):
  def id: FeatureId = module.id
  def context: UiContext = module.context(state)
  def bindings: List[Binding[S]] = module.bindings(state)

  /** Runs the first binding for `k` if it is enabled (a disabled one swallows the key); without a binding the key goes
    * to [[FeatureModule.onKey]].
    */
  def onKey(k: Key): (Slot[S], List[Cmd]) =
    bindings.find(_.keys.contains(k)) match
      case Some(b) => if b.enabled then lift(b.run(state)) else (this, Nil)
      case None    => lift(module.onKey(state, k))

  def onMsg(m: FeatureMsg): (Slot[S], List[Cmd]) = lift(module.onMsg(state, m))
  def onTick(now: WallClock, active: Boolean): (Slot[S], List[Cmd]) = lift(module.onTick(state, now, active))
  def onResize(area: Rect): Slot[S] = copy(state = module.onResize(state, area))
  def render(buf: ScreenBuffer, area: Rect): Unit = module.render(state, buf, area)
  def status: StatusView = module.status(state)
  def help: Seq[(String, String)] = module.help

  private def lift(u: Update[S]): (Slot[S], List[Cmd]) = (copy(state = u._1), u._2)
