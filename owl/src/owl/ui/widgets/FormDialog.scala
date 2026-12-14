// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Rect, Role, ScreenBuffer, Span}
import owl.util.Text

/** A labelled text field of a [[FormDialog]]. */
final case class FormField(label: String, input: TextInput)

object FormField:
  /** A field holding `value`, with the cursor at its end. */
  def of(label: String, value: String): FormField = FormField(label, TextInput.of(value))

/** A titled dialog of text fields with an inline error message, e.g. the scan settings or a file name prompt. `focus`
  * is the index of the field being edited; an out-of-range focus is treated as clamped.
  */
final case class FormDialog(title: String, fields: Vector[FormField], focus: Int = 0, error: Option[String] = None):
  /** The focus clamped to the fields. */
  def focusIndex: Int = focus.min(fields.size - 1).max(0)

  /** The current value of each field. */
  def values: Vector[String] = fields.map(_.input.value)

  def withError(message: String): FormDialog = copy(error = Some(message))
  def clearError: FormDialog = copy(error = None)

  /** Moves the focus to the next field, from the last back to the first. */
  def next: FormDialog = if fields.isEmpty then this else copy(focus = (focusIndex + 1) % fields.size)

  /** Moves the focus to the previous field, from the first to the last. */
  def previous: FormDialog = if fields.isEmpty then this else copy(focus = (focusIndex - 1 + fields.size) % fields.size)

  /** `↓` and `Tab` move to the next field, `↑` and `Shift+Tab` to the previous one; every other key goes to the focused
    * field ([[TextInput.handle]]). Enter and Esc are for the caller. The error is kept.
    */
  def handle(key: Key): FormDialog = key match
    case Key.Down | Key.Tab   => next
    case Key.Up | Key.BackTab => previous
    case k if fields.nonEmpty =>
      val f = fields(focusIndex)
      copy(fields = fields.updated(focusIndex, f.copy(input = f.input.handle(k))))
    case _ => this

  /** The box the dialog takes when drawn centred in `area`. */
  def rect(area: Rect): Rect =
    val w = DialogBox.formWidth(area)
    DialogBox.centred(area, w, fields.size + 4 + DialogBox.errorLines(error, DialogBox.innerWidth(w)).size)

  /** Draws the dialog centred in `area`: the title in the frame, one row per field with the labels aligned in a column
    * and the focused field showing its cursor, and the error (marked `✗`) in [[Role.StatusError]] under the fields.
    */
  def draw(buf: ScreenBuffer, area: Rect): Unit =
    val box = rect(area)
    if box.w >= 2 && box.h >= 2 then
      DialogBox.draw(buf, box, Role.Dialog, Role.DialogFrame, Some(title))
      val inner = DialogBox.inner(box)
      val labelWidth = fields.map(f => Text.width(Text.sanitize(f.label))).maxOption.getOrElse(0).min(inner.w / 2)
      val fieldX = inner.x + labelWidth + (if labelWidth > 0 then 1 else 0)
      val fieldWidth = inner.right - fieldX
      for (f, i) <- fields.zipWithIndex do
        val y = inner.y + 1 + i
        if y < inner.bottom then
          if labelWidth > 0 then
            DialogBox.line(buf, inner.x, y, labelWidth, List(Span(Text.sanitize(f.label), Role.Dialog)))
          f.input.draw(buf, fieldX, y, fieldWidth, focused = i == focusIndex)
      for (line, i) <- DialogBox.errorLines(error, inner.w).zipWithIndex do
        val y = inner.y + fields.size + 2 + i
        if y < inner.bottom then DialogBox.line(buf, inner.x, y, inner.w, List(Span(line, Role.StatusError)))

object FormDialog:
  /** The dialog width, including the frame. */
  val Width = 60

  /** A single-field prompt, e.g. for a file name. */
  def prompt(title: String, label: String, value: String): FormDialog =
    FormDialog(title, Vector(FormField.of(label, value)))
