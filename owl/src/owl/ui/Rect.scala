// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** A screen rectangle: top-left corner `(x, y)`, width `w` and height `h` in cells. Helpers never return negative
  * sizes; splits clamp to the available space.
  */
final case class Rect(x: Int, y: Int, w: Int, h: Int):
  /** The column just right of the rectangle. */
  def right: Int = x + w

  /** The row just below the rectangle. */
  def bottom: Int = y + h

  def isEmpty: Boolean = w <= 0 || h <= 0

  def contains(px: Int, py: Int): Boolean = px >= x && px < right && py >= y && py < bottom

  /** Shrinks the rectangle by `n` cells on every side, e.g. to get the inside of a frame. */
  def inset(n: Int): Rect = inset(n, n)

  /** Shrinks the rectangle by `dx` cells left and right and `dy` cells top and bottom. */
  def inset(dx: Int, dy: Int): Rect = Rect(x + dx, y + dy, (w - 2 * dx).max(0), (h - 2 * dy).max(0))

  /** The overlap of both rectangles; empty (size 0) when they don't overlap. */
  def intersect(o: Rect): Rect =
    val nx = x.max(o.x)
    val ny = y.max(o.y)
    Rect(nx, ny, (right.min(o.right) - nx).max(0), (bottom.min(o.bottom) - ny).max(0))

  /** Row `i` of the rectangle as a rectangle of height 1. */
  def row(i: Int): Rect = Rect(x, y + i, w.max(0), 1)

  /** Splits off the top `n` rows: `(top, rest)`. */
  def splitTop(n: Int): (Rect, Rect) =
    val k = clamp(n, h)
    (Rect(x, y, w.max(0), k), Rect(x, y + k, w.max(0), h.max(0) - k))

  /** Splits off the bottom `n` rows: `(rest, bottom)`. */
  def splitBottom(n: Int): (Rect, Rect) = splitTop(h.max(0) - clamp(n, h))

  /** Splits off the left `n` columns: `(left, rest)`. */
  def splitLeft(n: Int): (Rect, Rect) =
    val k = clamp(n, w)
    (Rect(x, y, k, h.max(0)), Rect(x + k, y, w.max(0) - k, h.max(0)))

  /** Splits off the right `n` columns: `(rest, right)`. */
  def splitRight(n: Int): (Rect, Rect) = splitLeft(w.max(0) - clamp(n, w))

  /** Consecutive bands of the given heights from the top. Bands beyond the bottom are clamped, possibly to height 0. */
  def rows(heights: Seq[Int]): Vector[Rect] =
    slices(heights, h).map((off, len) => Rect(x, y + off, w.max(0), len))

  /** Consecutive bands of the given widths from the left. Bands beyond the right edge are clamped, possibly to width 0.
    */
  def columns(widths: Seq[Int]): Vector[Rect] =
    slices(widths, w).map((off, len) => Rect(x + off, y, len, h.max(0)))

  private def clamp(n: Int, size: Int): Int = n.max(0).min(size.max(0))

  private def slices(sizes: Seq[Int], total: Int): Vector[(Int, Int)] =
    val offsets = sizes.scanLeft(0)((off, size) => off + clamp(size, total - off))
    offsets.zip(offsets.drop(1)).map((start, end) => (start, end - start)).toVector
