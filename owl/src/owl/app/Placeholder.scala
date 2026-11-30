// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.ui.{Rect, Role, ScreenBuffer, Theme}
import owl.ui.widgets.StatusView
import owl.util.Text

/** Stands in for a feature that is not implemented yet: a message in the content area, and list navigation that has
  * nothing to move.
  */
final class PlaceholderFeature(val id: FeatureId) extends FeatureModule[Unit]:
  private val navigation = Binding.navigation[Unit]((s, _) => (s, Nil))

  def init: Update[Unit] = ((), Nil)
  def context(s: Unit): UiContext = UiContext.List
  def bindings(s: Unit): List[Binding[Unit]] = navigation
  def onMsg(s: Unit, m: FeatureMsg): Update[Unit] = (s, Nil)

  def render(s: Unit, buf: ScreenBuffer, area: Rect): Unit =
    val text = Text.fit(s"${id.title} is not implemented yet", area.w)
    buf.put(area.x + (area.w - Text.width(text)) / 2, area.y + (area.h - 1) / 2, text, Theme(Role.Normal))

  def status(s: Unit): StatusView = StatusView.text("Nothing to show yet")
  def help: Seq[(String, String)] = Binding.helpRows(navigation)

/** The registry of the features, in menu order. */
object Features:
  /** One module per feature: `files` for Files, `net` for Network, `proc` for Processes and `rest` for REST. Tests may
    * leave out the modules after Files, which then are [[PlaceholderFeature]]s.
    */
  def modules(
      files: FeatureModule[?],
      net: FeatureModule[?] = PlaceholderFeature(FeatureId.Network),
      proc: FeatureModule[?] = PlaceholderFeature(FeatureId.Processes),
      rest: FeatureModule[?] = PlaceholderFeature(FeatureId.Rest)
  ): Vector[FeatureModule[?]] =
    require(files.id == FeatureId.Files, s"the Files module has the id ${files.id}")
    require(net.id == FeatureId.Network, s"the Network module has the id ${net.id}")
    require(proc.id == FeatureId.Processes, s"the Processes module has the id ${proc.id}")
    require(rest.id == FeatureId.Rest, s"the REST module has the id ${rest.id}")
    FeatureId.values.toVector.map:
      case FeatureId.Files     => files
      case FeatureId.Network   => net
      case FeatureId.Processes => proc
      case FeatureId.Rest      => rest

  /** A [[PlaceholderFeature]] for every feature, as slots in their init state. */
  def placeholders: Vector[Slot[?]] = FeatureId.values.toVector.map(PlaceholderFeature(_).initSlot._1)
