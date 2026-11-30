// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.ui.Rect

/** Where the parts of the screen (spec §1.1) go in a `cols` × `rows` terminal: the title in the top border, the feature
  * content, a divider, the legend next to the status panel, a divider, the two menu rows and the bottom border. Panels
  * and menu rows keep a blank column after the left border. Meant for 80×24 and up; smaller sizes give clamped,
  * possibly empty, rects.
  */
final case class Layout(cols: Int, rows: Int):
  /** The row of the divider above the legend and the status panel. */
  val panelTop: Int = rows - 5 - Layout.PanelRows

  /** The row of the divider above the menu bar. */
  val menuTop: Int = rows - 4

  /** The column of the divider between the legend and the status panel. */
  val legendRight: Int = Layout.LegendWidth + 1

  /** The area of the active feature, inside the frame. */
  val content: Rect = Rect(1, 1, (cols - 2).max(0), (panelTop - 1).max(0))

  val legend: Rect = Rect(2, panelTop + 1, Layout.LegendWidth - 2, Layout.PanelRows)
  val status: Rect = Rect(legendRight + 2, panelTop + 1, (cols - legendRight - 4).max(0), Layout.PanelRows)

  /** Menu row 1, the feature actions. */
  val menuFeature: Rect = Rect(2, rows - 3, (cols - 3).max(0), 1)

  /** Menu row 2, navigation and the global keys. */
  val menuGlobal: Rect = Rect(2, rows - 2, (cols - 3).max(0), 1)

  /** The area the help overlay is centred in: everything inside the frame above the menu bar. */
  val help: Rect = Rect(1, 1, (cols - 2).max(0), (menuTop - 1).max(0))

  def menu(row: MenuRow): Rect = row match
    case MenuRow.Feature => menuFeature
    case MenuRow.Global  => menuGlobal

object Layout:
  /** The width of the legend box inside its borders. */
  val LegendWidth = 30

  /** The height of the legend and the status panel: the legend heading and one row per feature. */
  val PanelRows = 5
