// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** One colour in all three terminal colour modes: `rgb` (0xRRGGBB) for true colour, an xterm 256-colour index and a
  * 16-colour ANSI index (0–7 normal, 8–15 bright).
  */
final case class Colour(rgb: Int, ansi256: Int, ansi16: Int):
  def red: Int = (rgb >> 16) & 0xff
  def green: Int = (rgb >> 8) & 0xff
  def blue: Int = rgb & 0xff

/** The palette of the classic MC blue theme. Each `rgb` is exactly the xterm colour of its 256-colour index. */
object Colour:
  val Black: Colour = Colour(0x000000, 16, 0)
  val Blue: Colour = Colour(0x0000af, 19, 4)
  val White: Colour = Colour(0xd0d0d0, 252, 7)
  val BrightWhite: Colour = Colour(0xffffff, 231, 15)
  val LightGrey: Colour = Colour(0xbcbcbc, 250, 7)
  val Grey: Colour = Colour(0x8a8a8a, 245, 8)
  val Cyan: Colour = Colour(0x00afaf, 37, 6)
  val BlueCyan: Colour = Colour(0x5fafff, 75, 14)
  val Green: Colour = Colour(0x5fff5f, 83, 10)
  val Yellow: Colour = Colour(0xffff00, 226, 11)
  val Red: Colour = Colour(0xff5f5f, 203, 9)
  val DarkRed: Colour = Colour(0xaf0000, 124, 1)
  val Magenta: Colour = Colour(0xff5fff, 207, 13)

/** Foreground, background and attributes of a cell. */
final case class Style(fg: Colour, bg: Colour, bold: Boolean = false, dim: Boolean = false):
  /** The style with foreground and background swapped, e.g. for a text cursor. */
  def inverted: Style = copy(fg = bg, bg = fg)
