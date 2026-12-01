// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.ui.{Key, Rect, Role, ScreenBuffer, Span}
import owl.ui.widgets.{DialogBox, RadioGroup, RadioOption, TextInput}
import owl.util.Text

/** The part of the [[ScanSettingsDialog]] that keys go to: the subnet field, the ports options, or the field of the
  * custom ports.
  */
enum SettingsFocus:
  case Subnet, Ports, Custom

/** The ports options of the [[ScanSettingsDialog]], in their order in the dialog: a `fixed` spec, named by its
  * [[PortSpec.text]], or the custom ports of the text field.
  */
enum PortsChoice(val fixed: Option[PortSpec]):
  case Common extends PortsChoice(Some(PortSpec.Common))
  case All extends PortsChoice(Some(PortSpec.All))
  case Custom extends PortsChoice(None)

  /** The option as the dialog shows it, e.g. `common` and `100 well-known ports`. */
  def option: RadioOption = this match
    case Common => RadioOption(PortSpec.Common.text, s"${PortSpec.Common.count} well-known ports")
    case All    => RadioOption(PortSpec.All.text, s"${PortSpec.MinPort}–${PortSpec.MaxPort}")
    case Custom => RadioOption("custom")

object PortsChoice:
  /** The option of `ports`: its fixed one, or else custom. */
  def of(ports: PortSpec): PortsChoice = values.find(_.fixed.contains(ports)).getOrElse(Custom)

/** The scan settings dialog of `[p]` (spec §3.1): the `subnet` field, the `ports` options common, all and custom (the
  * [[PortsChoice]]s in order), and the `custom` ports field, which can only be edited while custom is selected. `focus`
  * is where keys go, on the custom field only while custom is selected. `error` is shown under the rows.
  */
final case class ScanSettingsDialog private (
    subnet: TextInput,
    ports: RadioGroup,
    custom: TextInput,
    focus: SettingsFocus,
    error: Option[String]
):
  import ScanSettingsDialog.*

  /** The selected ports option. */
  def choice: PortsChoice = PortsChoice.fromOrdinal(ports.selected)

  /** Whether the custom ports are selected, so that their field can be edited. */
  def customSelected: Boolean = choice == PortsChoice.Custom

  /** The ports chosen: common, all, or the custom ones as [[PortSpec.parse]] reads them, or its error. */
  def portSpec: Either[String, PortSpec] = choice.fixed.map(Right(_)).getOrElse(PortSpec.parse(custom.value))

  /** The dialog showing `message`, with the focus on `at`, the part it is about. */
  def withError(message: String, at: SettingsFocus): ScanSettingsDialog = copy(error = Some(message)).focusOn(at)

  /** The dialog with `subnet` and `custom` as the texts of the fields and `choice` selected. */
  def withSettings(subnet: String, choice: PortsChoice, custom: String): ScanSettingsDialog =
    copy(subnet = TextInput.of(subnet), ports = ports.select(choice.ordinal), custom = TextInput.of(custom))
      .focusOn(focus)

  /** The dialog with the focus on `at`, on the options instead of the custom field unless custom is selected. */
  private def focusOn(at: SettingsFocus): ScanSettingsDialog =
    copy(focus = if at == SettingsFocus.Custom && !customSelected then SettingsFocus.Ports else at)

  /** The parts the focus moves through: the custom field only while custom is selected. */
  private def stops: Vector[SettingsFocus] =
    if customSelected then SettingsFocus.values.toVector else Vector(SettingsFocus.Subnet, SettingsFocus.Ports)

  private def moveFocus(by: Int): ScanSettingsDialog =
    copy(focus = stops((stops.indexOf(focus) + by + stops.size) % stops.size))

  /** Moves the focus to the next part, from the last back to the first. */
  def next: ScanSettingsDialog = moveFocus(1)

  /** Moves the focus to the previous part, from the first to the last. */
  def previous: ScanSettingsDialog = moveFocus(-1)

  /** `↓` and `Tab` move to the next part, `↑` and `Shift+Tab` to the previous one. On the options, `←`, `→` and `Space`
    * select another one ([[RadioGroup.handle]]), and selecting custom moves the focus into its field; on a field, the
    * keys edit it ([[TextInput.handle]]). Enter and Esc are for the caller. The error is kept.
    */
  def handle(key: Key): ScanSettingsDialog = key match
    case Key.Down | Key.Tab   => next
    case Key.Up | Key.BackTab => previous
    case k                    =>
      focus match
        case SettingsFocus.Subnet => copy(subnet = subnet.handle(k))
        case SettingsFocus.Custom => copy(custom = custom.handle(k))
        case SettingsFocus.Ports  =>
          val chosen = copy(ports = ports.handle(k))
          if chosen.customSelected && !customSelected then chosen.copy(focus = SettingsFocus.Custom) else chosen

  /** The box the dialog takes when drawn centred in `area`. */
  def rect(area: Rect): Rect =
    val w = DialogBox.formWidth(area)
    DialogBox.centred(area, w, Rows + 2 + DialogBox.errorLines(error, DialogBox.innerWidth(w)).size)

  /** Draws the dialog centred in `area`: the title in the frame, the subnet field, the ports options under it with the
    * custom field after the custom option, dimmed unless custom is selected, and the error (marked `✗`) in
    * [[Role.StatusError]] under them. The focused field shows its cursor, and the focused options their selected one
    * highlighted.
    */
  def draw(buf: ScreenBuffer, area: Rect): Unit =
    val box = rect(area)
    if box.w >= 2 && box.h >= 2 then
      DialogBox.draw(buf, box, Role.Dialog, Role.DialogFrame, Some(Title))
      val inner = DialogBox.inner(box)
      val fieldX = inner.x + LabelWidth + 2
      val fieldWidth = inner.right - fieldX
      def label(y: Int, text: String): Unit = DialogBox.line(buf, inner.x, y, LabelWidth, List(Span(text, Role.Dialog)))
      val subnetY = inner.y + 1
      val portsY = subnetY + 2
      if subnetY < inner.bottom then
        label(subnetY, SubnetLabel)
        subnet.draw(buf, fieldX, subnetY, fieldWidth, focused = focus == SettingsFocus.Subnet)
      if portsY + ports.height <= inner.bottom then
        label(portsY, PortsLabel)
        ports.draw(buf, fieldX, portsY, fieldWidth, focused = focus == SettingsFocus.Ports)
        val customX = fieldX + ports.hintOffset
        val customY = portsY + PortsChoice.Custom.ordinal // RadioGroup draws option i on row y + i
        val role = if customSelected then Role.Input else Role.Disabled
        custom.draw(buf, customX, customY, inner.right - customX, focus == SettingsFocus.Custom, role)
      for (line, i) <- DialogBox.errorLines(error, inner.w).zipWithIndex do
        val y = inner.y + Rows + i
        if y < inner.bottom then DialogBox.line(buf, inner.x, y, inner.w, List(Span(line, Role.StatusError)))

object ScanSettingsDialog:
  val Title: String = "Scan settings"

  /** The ports options, one per [[PortsChoice]], with common selected. */
  val Options: RadioGroup = RadioGroup(PortsChoice.values.toVector.map(_.option))

  private val SubnetLabel = "Subnet"
  private val PortsLabel = "Ports"

  /** The width of the label column. */
  private val LabelWidth = List(SubnetLabel, PortsLabel).map(Text.width).max

  /** The rows inside the frame without the error: a blank one, the subnet, a blank one, the options and a blank one. */
  private val Rows = 3 + Options.height + 1

  /** The dialog for the settings `subnet` and `ports`, with the focus on the subnet. `customPorts`, if given, selects
    * custom with that text, whatever `ports` are. Otherwise the custom ports start empty unless `ports` are custom
    * ones.
    */
  def open(subnet: String, ports: PortSpec, customPorts: Option[String]): ScanSettingsDialog =
    val choice = if customPorts.isDefined then PortsChoice.Custom else PortsChoice.of(ports)
    val custom = customPorts.getOrElse(if choice == PortsChoice.Custom then ports.text else "")
    ScanSettingsDialog(
      TextInput.of(subnet),
      Options.select(choice.ordinal),
      TextInput.of(custom),
      SettingsFocus.Subnet,
      None
    )
