// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** A key press, decoded from terminal input by [[KeyDecoder]]. */
enum Key:
  /** A printable character, as its code point, including non-ASCII ones and ones beyond the BMP such as emoji. */
  case Ch(cp: Int)

  /** A character typed with Alt held; terminals send ESC followed by the character. Alt with a character beyond the BMP
    * is no key.
    */
  case Alt(c: Char)

  /** Ctrl with a letter; `c` is the lower-case letter, e.g. `Ctrl('c')`. */
  case Ctrl(c: Char)

  /** Function key `n`, e.g. `F(1)` for F1. */
  case F(n: Int)

  /** Text pasted with bracketed paste, as the keys it decodes to. Only a text field takes it, a run of its characters
    * as one `Paste`; elsewhere it is dropped, see [[owl.app.App]].
    */
  case Paste(keys: List[Key])

  case Enter, Esc, Tab, BackTab, Backspace, Delete, Insert, Up, Down, Left, Right, Home, End, PageUp, PageDown

object Key:
  /** The characters of the [[Ch]] keys among `keys`, e.g. of a [[Paste]], with each [[Enter]] as a `\n`. */
  def text(keys: List[Key]): String =
    keys.collect { case Ch(cp) => Character.toString(cp); case Enter => "\n" }.mkString

  /** The label of `k` in the menu bar and the help overlay, e.g. `Alt+1`, `Ctrl+S`, `↑`, `PgDn` or `Shift+Tab`. */
  def label(k: Key): String = k match
    case Ch(cp)    => Character.toString(cp)
    case Alt(c)    => s"Alt+$c"
    case Ctrl(c)   => s"Ctrl+${c.toUpper}"
    case F(n)      => s"F$n"
    case Enter     => "Enter"
    case Esc       => "Esc"
    case Tab       => "Tab"
    case BackTab   => "Shift+Tab"
    case Backspace => "Bksp"
    case Delete    => "Del"
    case Insert    => "Ins"
    case Up        => "↑"
    case Down      => "↓"
    case Left      => "←"
    case Right     => "→"
    case Home      => "Home"
    case End       => "End"
    case PageUp    => "PgUp"
    case PageDown  => "PgDn"
    case Paste(_)  => "Paste"
