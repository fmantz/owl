// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Rect, Role, ScreenBuffer, Span, Theme}
import owl.util.Text

/** An option of a [[RadioGroup]]: its `label` and an optional `hint` shown after it, e.g. `common` and
  * `100 well-known ports`.
  */
final case class RadioOption(label: String, hint: Option[String] = None)

object RadioOption:
  def apply(label: String, hint: String): RadioOption = RadioOption(label, Some(hint))

/** A group of options of which exactly one is selected, drawn one option per row as `(•) label   hint`. `selected` is
  * the index of the selected option, always within the options: [[RadioGroup.apply]] clamps it (to 0 for no options).
  * Moving wraps at the ends, from the last option to the first and back, so that `Space` alone cycles through all
  * options.
  */
final case class RadioGroup private (options: Vector[RadioOption], selected: Int):
  /** The selected option, if there is any. */
  def current: Option[RadioOption] = options.lift(selected)

  /** Selects option `i`, clamped to the options. */
  def select(i: Int): RadioGroup = RadioGroup(options, i)

  /** Selects the next option, from the last back to the first. */
  def next: RadioGroup = if options.isEmpty then this else RadioGroup(options, (selected + 1) % options.size)

  /** Selects the previous option, from the first to the last. */
  def previous: RadioGroup =
    if options.isEmpty then this else RadioGroup(options, (selected - 1 + options.size) % options.size)

  /** `←` selects the previous option, `→` and `Space` the next one. Every other key leaves the group unchanged; Enter
    * and Esc are for the caller.
    */
  def handle(key: Key): RadioGroup = key match
    case Key.Left    => previous
    case Key.Right   => next
    case Key.Ch(' ') => next
    case _           => this

  /** The rows the group takes: one per option. */
  def height: Int = options.size

  /** The width of the label column: the widest label. */
  def labelWidth: Int = options.map(o => Text.width(Text.sanitize(o.label))).maxOption.getOrElse(0)

  /** The offset from the group's `x` at which the hints start, after the marker, the label column and a gap. A caller
    * can put a field there after an option without a hint, e.g. a text field for a custom value.
    */
  def hintOffset: Int = RadioGroup.Marker + labelWidth + RadioGroup.Gap

  /** Draws the group at `(x, y)`, one option per row in `width` cells, cut with `…` if they do not fit. Rows are drawn
    * in [[Role.Dialog]]; with `focused`, the marker and label of the selected option are drawn in [[Role.Input]], like
    * a focused text field.
    */
  def draw(buf: ScreenBuffer, x: Int, y: Int, width: Int, focused: Boolean = true): Unit =
    if width > 0 then
      for (o, i) <- options.zipWithIndex do
        val row = y + i
        val mark = if i == selected then RadioGroup.On else RadioGroup.Off
        val role = if focused && i == selected then Role.Input else Role.Dialog
        val label = Span(mark + RadioGroup.Separator + Text.padRight(Text.sanitize(o.label), labelWidth), role)
        val hint = o.hint.map(h => Span(" " * RadioGroup.Gap + Text.sanitize(h), Role.Dialog))
        buf.fill(Rect(x, row, width, 1), Theme(Role.Dialog))
        DialogBox.line(buf, x, row, width, label :: hint.toList)

object RadioGroup:
  /** The marker of the selected option and of the others. */
  val On: String = "(•)"
  val Off: String = "( )"

  /** What separates a marker from its label. */
  private val Separator = " "

  /** The cells of a marker and the separator after it. */
  private val Marker = Text.width(On) + Text.width(Separator)

  /** The cells between the label column and the hints. */
  private val Gap = 3

  /** A group of `options` with option `selected`, clamped to the options. */
  def apply(options: Vector[RadioOption], selected: Int = 0): RadioGroup =
    new RadioGroup(options, selected.min(options.size - 1).max(0))

  /** A group of `options`, with the first one selected. */
  def of(options: RadioOption*): RadioGroup = RadioGroup(options.toVector)
