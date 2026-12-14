// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** The semantic colour roles of spec §1.4. UI code picks a role; only [[Theme]] knows the colours. */
enum Role:
  case Normal
  case Heading // directories and headings
  case Selection
  case Border
  case Title
  case TitleActive
  case LegendActive
  case LegendNormal
  case MenuKey
  case MenuLabel
  case MenuLabelDim
  case Dialog
  case DialogFrame
  case DialogDangerFrame
  case Input
  case MeterLow
  case MeterMid
  case MeterHigh
  case StatusOk
  case StatusWarn
  case StatusError
  case Disabled
  case MethodGet
  case MethodPost
  case MethodPut
  case MethodPatch
  case MethodDelete
  case MethodOther
  case Http2xx
  case Http3xx
  case Http4xx
  case Http5xx

/** Severity of a status message. `symbol` carries the meaning without colour. */
enum StatusLevel(val symbol: String):
  case Info extends StatusLevel("")
  case Ok extends StatusLevel("✓")
  case Warn extends StatusLevel("!")
  case Error extends StatusLevel("✗")

/** The classic Midnight Commander blue colour scheme. */
object Theme:
  import Colour.*

  /** The screen background. */
  val background: Colour = Blue

  private def onBlue(fg: Colour, bold: Boolean = false): Style = Style(fg, Blue, bold = bold)

  /** The style of `role`. */
  def apply(role: Role): Style = role match
    case Role.Normal            => onBlue(White)
    case Role.Heading           => onBlue(BrightWhite, bold = true)
    case Role.Selection         => Style(Black, Cyan)
    case Role.Border            => onBlue(Cyan)
    case Role.Title             => Style(Black, Cyan)
    case Role.TitleActive       => Style(Black, Cyan, bold = true)
    case Role.LegendActive      => onBlue(Yellow, bold = true)
    case Role.LegendNormal      => onBlue(White)
    case Role.MenuKey           => Style(Black, Cyan)
    case Role.MenuLabel         => onBlue(White)
    case Role.MenuLabelDim      => onBlue(Grey)
    case Role.Dialog            => Style(Black, LightGrey)
    case Role.DialogFrame       => Style(Black, LightGrey)
    case Role.DialogDangerFrame => Style(DarkRed, LightGrey, bold = true)
    case Role.Input             => Style(Black, Cyan)
    case Role.MeterLow          => onBlue(Green)
    case Role.MeterMid          => onBlue(Yellow)
    case Role.MeterHigh         => onBlue(Red)
    case Role.StatusOk          => onBlue(Green, bold = true)
    case Role.StatusWarn        => onBlue(Yellow, bold = true)
    case Role.StatusError       => onBlue(Red, bold = true)
    case Role.Disabled          => onBlue(Grey)
    case Role.MethodGet         => onBlue(Green, bold = true)
    case Role.MethodPost        => onBlue(Yellow, bold = true)
    case Role.MethodPut         => onBlue(BlueCyan, bold = true)
    case Role.MethodPatch       => onBlue(Magenta, bold = true)
    case Role.MethodDelete      => onBlue(Red, bold = true)
    case Role.MethodOther       => onBlue(BrightWhite, bold = true)
    case Role.Http2xx           => onBlue(Green, bold = true)
    case Role.Http3xx           => onBlue(Cyan, bold = true)
    case Role.Http4xx           => onBlue(Yellow, bold = true)
    case Role.Http5xx           => onBlue(Red, bold = true)

  /** Meter role for a usage percentage: below 50 low, 50 to 80 mid, above 80 high. */
  def meter(percent: Double): Role =
    if percent.isNaN || percent < 50 then Role.MeterLow
    else if percent <= 80 then Role.MeterMid
    else Role.MeterHigh

  /** Badge role of an HTTP method, case-insensitive. Unknown methods get [[Role.MethodOther]]. */
  def method(m: String): Role = m.trim.toUpperCase match
    case "GET"    => Role.MethodGet
    case "POST"   => Role.MethodPost
    case "PUT"    => Role.MethodPut
    case "PATCH"  => Role.MethodPatch
    case "DELETE" => Role.MethodDelete
    case _        => Role.MethodOther

  /** Role of an HTTP status code; codes outside 200–599 are shown as [[Role.Normal]]. */
  def httpStatus(code: Int): Role =
    if code >= 200 && code < 300 then Role.Http2xx
    else if code >= 300 && code < 400 then Role.Http3xx
    else if code >= 400 && code < 500 then Role.Http4xx
    else if code >= 500 && code < 600 then Role.Http5xx
    else Role.Normal

  /** Role of a status message of the given severity. */
  def status(level: StatusLevel): Role = level match
    case StatusLevel.Info  => Role.Normal
    case StatusLevel.Ok    => Role.StatusOk
    case StatusLevel.Warn  => Role.StatusWarn
    case StatusLevel.Error => Role.StatusError
