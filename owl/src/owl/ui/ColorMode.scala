// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** How many colours the terminal can show. */
enum ColorMode:
  case TrueColor, Ansi256, Ansi16

object ColorMode:
  /** `COLORTERM=truecolor|24bit` means true colour, a `TERM` containing `256color` means 256 colours, anything else
    * falls back to the 16 ANSI colours.
    */
  def detect(env: Map[String, String]): ColorMode =
    val colorTerm = env.getOrElse("COLORTERM", "").trim.toLowerCase
    val term = env.getOrElse("TERM", "").toLowerCase
    if colorTerm == "truecolor" || colorTerm == "24bit" then TrueColor
    else if term.contains("256color") then Ansi256
    else Ansi16
