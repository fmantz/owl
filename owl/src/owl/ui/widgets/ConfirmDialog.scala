// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span}
import owl.util.Text

/** A confirmation: `message` above the answer line `[o] OK  [c] Cancel`. A destructive action gets a red frame. */
final case class ConfirmDialog(message: String, destructive: Boolean = false):
  /** The box the dialog takes when drawn centred in `area`. */
  def rect(area: Rect): Rect =
    val (lines, w) = layout(area)
    DialogBox.centred(area, w + 4, lines.size + 4)

  /** Draws the dialog centred in `area`: the message wrapped to the dialog width and left-aligned, a blank line, then
    * the centred answer line. Messages too long for `area` are cut with `…`.
    */
  def draw(buf: ScreenBuffer, area: Rect): Unit =
    val (lines, w) = layout(area)
    val box = DialogBox.centred(area, w + 4, lines.size + 4)
    if box.w >= 2 && box.h >= 2 then
      DialogBox.draw(buf, box, Role.Dialog, if destructive then Role.DialogDangerFrame else Role.DialogFrame)
      val inner = box.inset(2, 1)
      val shown = lines.take((inner.h - 2).max(1))
      for (line, i) <- shown.zipWithIndex if i < inner.h do
        val cut =
          if i == shown.size - 1 && shown.size < lines.size then Text.take(line, inner.w - 1) + Text.Ellipsis else line
        DialogBox.line(buf, inner.x, inner.y + i, inner.w, List(Span(cut, Role.Dialog)))
      if inner.h >= 2 then
        val answers = ConfirmDialog.answers
        val x = inner.x + ((inner.w - Span.width(answers)) / 2).max(0)
        DialogBox.line(buf, x, inner.bottom - 1, inner.right - x, answers)

  /** The wrapped message and the text width, which is at most [[ConfirmDialog.MaxWidth]] and leaves a margin in `area`.
    */
  private def layout(area: Rect): (Vector[String], Int) =
    val room = (area.w - 6).min(ConfirmDialog.MaxWidth).max(1)
    val lines = Text.wrap(message, room, keepSpaces = true)
    val w = (lines.map(Text.width) :+ Text.width(ConfirmDialog.Answers)).max.min(room)
    (lines, w)

object ConfirmDialog:
  /** The answer line of every confirmation. */
  val Answers = "[o] OK  [c] Cancel"

  /** The widest message line before wrapping. */
  val MaxWidth = 56

  private val answers: List[Span] =
    List(Span("[o]", Role.MenuKey), Span(" OK  ", Role.Dialog), Span("[c]", Role.MenuKey), Span(" Cancel", Role.Dialog))
