// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

/** The selection in a scrolling list: `selected` is the selected index, `offset` the index shown in the top row.
  *
  * Moves keep `selected` inside the list; `pageUp` and `pageDown` also scroll the view by a page. After a move or a
  * change of the list size, call [[fit]] with the view height to scroll the selection into view:
  * `cursor.down(size).fit(size, height)`. The view scrolls as little as possible, so it stays put while the selection
  * moves inside it.
  */
final case class ListCursor(selected: Int = 0, offset: Int = 0):
  def up: ListCursor = copy(selected = (selected - 1).max(0))

  def down(size: Int): ListCursor = copy(selected = (selected + 1).min(size - 1).max(0))

  /** Moves the selection and the view up by `h` rows, the view height. */
  def pageUp(h: Int): ListCursor =
    val step = h.max(1)
    ListCursor((selected - step).max(0), (offset - step).max(0))

  /** Moves the selection and the view down by `h` rows, the view height, without scrolling past the end. */
  def pageDown(h: Int, size: Int): ListCursor =
    val step = h.max(1)
    ListCursor((selected + step).min(size - 1).max(0), (offset + step).min(size - step).max(0))

  def home: ListCursor = ListCursor(0, 0)

  def end(size: Int): ListCursor = copy(selected = (size - 1).max(0))

  /** Keeps the cursor valid for a list of `size` items: the selection moves to the last item if the list shrank below
    * it (index 0 for an empty list), and the view never starts below the selection.
    */
  def clamp(size: Int): ListCursor =
    val sel = selected.min(size - 1).max(0)
    ListCursor(sel, offset.min(sel).max(0))

  /** Scrolls as little as possible so the selection is one of the `viewHeight` visible rows. */
  def visible(viewHeight: Int): ListCursor =
    val h = viewHeight.max(1)
    val off =
      if selected < offset then selected
      else if selected >= offset + h then selected - h + 1
      else offset
    copy(offset = off.max(0))

  /** [[clamp]] and [[visible]] together; the view also never leaves rows empty at the bottom while items are scrolled
    * out at the top.
    */
  def fit(size: Int, viewHeight: Int): ListCursor =
    val c = clamp(size).visible(viewHeight)
    c.copy(offset = c.offset.min(size - viewHeight.max(1)).max(0))
