// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}
import owl.util.Text

/** One menu bar entry, shown as `[keyLabel] label`. `short` is the abbreviation for narrow rows (empty means `label`);
  * a disabled entry stays in the row, dimmed.
  */
final case class MenuEntry(keyLabel: String, label: String, short: String = "", enabled: Boolean = true):
  /** The abbreviated label. */
  def shortLabel: String = if short.isEmpty then label else short

/** An MC-style menu bar row of `[key] label` entries.
  *
  * Entries are separated by two spaces, with a space between key and label: `[o] OK  [c] Cancel`. If that is too wide,
  * the row goes compact: one space between entries and none after the key, `[D]Delete [r]Rescan`. If the full labels
  * don't fit even then, the short labels are used, and then the short labels cut to fewer and fewer characters, down to
  * one. Entries are never dropped and keys never cut; a row that is still too wide is clipped at the right edge.
  */
object MenuBar:
  /** The labels to show in a row `width` cells wide: `(keyLabel, label, enabled)` for each entry, in order. */
  def layout(entries: Seq[MenuEntry], width: Int): List[(String, String, Boolean)] =
    val shorts = entries.map(_.shortLabel)
    val longest = shorts.map(Text.width).maxOption.getOrElse(0)
    val candidates = Iterator(entries.map(_.label), shorts) ++
      Iterator.range(longest - 1, 0, -1).map(n => shorts.map(Text.take(_, n)))
    val labels = candidates
      .find(ls => rowWidth(entries.map(_.keyLabel).zip(ls), loose = false) <= width)
      .getOrElse(shorts.map(Text.take(_, 1)))
    entries.lazyZip(labels).map((e, l) => (e.keyLabel, l, e.enabled)).toList

  /** The plain text of the row as [[draw]] draws it in `width` cells, without the trailing blanks. */
  def text(entries: Seq[MenuEntry], width: Int): String = Text.take(pieces(entries, width).map(_._1).mkString, width)

  /** Draws the row at `(x, y)` in `width` cells: keys in [[Role.MenuKey]], labels in [[Role.MenuLabel]] or, when
    * disabled, [[Role.MenuLabelDim]]. The rest of the row is blank.
    */
  def draw(buf: ScreenBuffer, x: Int, y: Int, width: Int, entries: Seq[MenuEntry]): Unit =
    if width > 0 then
      buf.fill(Rect(x, y, width, 1), Theme(Role.MenuLabel))
      var col = x
      for (t, role) <- pieces(entries, width) do
        val shown = Text.take(t, x + width - col)
        buf.put(col, y, shown, Theme(role))
        col += Text.width(shown)

  /** The row as `(text, role)` pieces in drawing order, unclipped. */
  private def pieces(entries: Seq[MenuEntry], width: Int): List[(String, Role)] =
    val items = layout(entries, width)
    val loose = rowWidth(items.map((k, l, _) => (k, l)), loose = true) <= width
    val gap = if loose then "  " else " "
    items.zipWithIndex.flatMap { case ((key, label, enabled), i) =>
      val sep = if i > 0 then List(gap -> Role.MenuLabel) else Nil
      val shown = if loose && label.nonEmpty then " " + label else label
      val labelPiece =
        if shown.isEmpty then Nil else List(shown -> (if enabled then Role.MenuLabel else Role.MenuLabelDim))
      sep ++ ((s"[$key]" -> Role.MenuKey) :: labelPiece)
    }

  /** The width of a row of `(keyLabel, label)` entries, loose or compact. */
  private def rowWidth(items: Seq[(String, String)], loose: Boolean): Int =
    val entries = items.map((k, l) => Text.width(k) + 2 + Text.width(l) + (if loose && l.nonEmpty then 1 else 0)).sum
    entries + (items.size - 1).max(0) * (if loose then 2 else 1)
