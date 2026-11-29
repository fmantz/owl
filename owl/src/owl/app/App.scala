// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.ui.{Key, Role, ScreenBuffer, Span, Theme}
import owl.ui.widgets.{Align, Frame, HelpOverlay, Legend, MenuBar, StatusPanel}
import owl.util.Text

import scala.annotation.tailrec

/** The pure core of owl: `update` applies an event to the [[AppState]], `render` draws it. Global keys (spec §1.2) are
  * handled here; everything else goes to the active feature.
  */
object App:
  val MinCols = 80
  val MinRows = 24

  /** Quits from anywhere, also in dialogs and text fields and below the minimum size. */
  val QuitNow: Key = Key.Ctrl('c')

  /** The start state over freshly initialised `modules`, in menu order, with `active` selected (the first module if it
    * is missing), and their init commands.
    */
  def init(
      modules: Seq[FeatureModule[?]],
      cols: Int,
      rows: Int,
      active: FeatureId = FeatureId.Files
  ): (AppState, List[AppCmd]) =
    val started = modules.toVector.map(_.initSlot)
    val slots = started.map(_._1)
    val state = AppState(slots, slots.indexWhere(_.id == active).max(0))
    (resized(state, cols, rows), started.toList.flatMap((slot, cmds) => cmds.map(AppCmd.of(slot.id, _))))

  def update(state: AppState, event: Event): (AppState, List[AppCmd]) = event match
    case Event.Input(key)         => onKey(state, key)
    case Event.Resize(cols, rows) => (resized(state, cols, rows), Nil)
    case Event.Tick(now)          =>
      val ticked = state.slots.zipWithIndex.map((slot, i) => slot.onTick(now, i == state.active))
      (state.copy(slots = ticked.map(_._1), clock = now.hhmm), ticked.toList.flatMap((slot, cmds) => tag(slot, cmds)))
    case Event.Msg(target, msg) =>
      state.indexOf(target) match
        case Some(i) =>
          val (slot, cmds) = state.slots(i).onMsg(msg)
          (state.withSlot(i, slot), tag(slot, cmds))
        case None => (state, Nil)

  // The bindings are vals declared before `globalKeys`, which reads them when the object is initialised.
  private val QuitKeys: List[Key] = List(Key.Ch('q'), Key.F(10))

  private def switchKey(id: FeatureId): Key = Key.Alt(('0' + id.number).toChar)

  private val quitBinding: Binding[AppState] =
    Binding[AppState](QuitKeys, "q", "Quit", "", "Quit (not while a text field has focus)", MenuRow.Global)(s =>
      (s, List(Cmd.Quit))
    )

  private val globalBindings: List[Binding[AppState]] =
    val switches = FeatureId.values.toList.map: id =>
      Binding[AppState](
        List(switchKey(id), Key.F(id.number + 1)),
        "Alt+1-4",
        "Feature",
        "Feat",
        s"Switch to ${id.title}",
        MenuRow.Global
      )(s => (s.indexOf(id).fold(s)(i => s.copy(active = i)), Nil))
    switches ++ List(
      Binding[AppState](List(Key.Tab), "Tab", "Next", "", "Next feature", MenuRow.Global)(s =>
        (s.copy(active = (s.active + 1) % s.slots.size), Nil)
      ),
      Binding[AppState](List(Key.BackTab), "Tab", "Next", "", "Previous feature", MenuRow.Global)(s =>
        (s.copy(active = (s.active - 1 + s.slots.size) % s.slots.size), Nil)
      ),
      Binding[AppState](List(Key.F(1), Key.Ch('?')), "F1", "Help", "", "Show or hide this help", MenuRow.Global)(s =>
        (s.copy(help = Some(0)), Nil)
      ),
      quitBinding
    )

  private val globalHelp: List[(String, String)] =
    Binding.helpRows(globalBindings) ++ List(
      Key.label(QuitNow) -> "Quit immediately, also in dialogs and text fields",
      Key.label(Key.Esc) -> "Close a dialog or this help, cancel input, go back"
    )

  private val helpBindings: List[Binding[AppState]] =
    def scroll(key: Key, keyLabel: String, label: String, short: String, help: String)(
        to: (Int, Int, Int) => Int
    ) =
      Binding[AppState](List(key), keyLabel, label, short, help, MenuRow.Global): s =>
        val layout = s.layout
        val max = HelpOverlay.maxOffset(layout.help, helpTitle(s), helpSections(s))
        val page = (layout.help.h - 4).max(1)
        (s.copy(help = s.help.map(o => to(o, page, max).max(0).min(max))), Nil)
    List(
      Binding[AppState](List(Key.Esc, Key.F(1), Key.Ch('?')), "Esc", "Close", "", "Close the help")(s =>
        (s.copy(help = None), Nil)
      ),
      scroll(Key.Up, "↑↓", "Scroll", "", "Scroll the help")((o, _, _) => o - 1),
      scroll(Key.Down, "↑↓", "Scroll", "", "Scroll the help")((o, _, _) => o + 1),
      scroll(Key.PageUp, "PgUp/PgDn", "Page", "Pg", "Scroll the help by a page")((o, page, _) => o - page),
      scroll(Key.PageDown, "PgUp/PgDn", "Page", "Pg", "Scroll the help by a page")((o, page, _) => o + page),
      scroll(Key.Home, "Home/End", "Ends", "End", "Go to the start or the end of the help")((_, _, _) => 0),
      scroll(Key.End, "Home/End", "Ends", "End", "Go to the start or the end of the help")((_, _, max) => max),
      quitBinding
    )

  /** The keys of the app in the current state, matched before the feature's: the help keys while the help is open, none
    * in modal contexts, otherwise switching features, help and quit.
    */
  def bindings(state: AppState): List[Binding[AppState]] =
    if state.help.isDefined then helpBindings
    else if state.activeSlot.context.isModal then Nil
    else globalBindings

  /** Every key that is global outside modal contexts, for checks that features don't bind them there. */
  val globalKeys: Set[Key] = globalBindings.flatMap(_.keys).toSet

  /** The help overlay sections of the active feature: its own keys, then the global ones. */
  def helpSections(state: AppState): Seq[(String, Seq[(String, String)])] =
    Seq(state.activeId.title -> state.activeSlot.help, "Global" -> globalHelp)

  /** Draws the whole screen; below 80×24 only a "terminal too small" message. */
  def render(state: AppState): ScreenBuffer =
    val buf = ScreenBuffer(state.cols, state.rows)
    if state.tooSmall then drawTooSmall(buf, state)
    else
      val layout = state.layout
      val slot = state.activeSlot
      slot.render(buf, layout.content)
      drawFrame(buf, state, layout)
      Legend.draw(buf, layout.legend, state.active, state.slots.map(s => (Key.label(switchKey(s.id)), s.id.title)))
      StatusPanel.draw(buf, layout.status, slot.status)
      val shown = (if state.help.isDefined then Nil else slot.bindings) ++ bindings(state)
      for row <- MenuRow.values do
        val r = layout.menu(row)
        MenuBar.draw(buf, r.x, r.y, r.w, Binding.menuEntries(shown, row))
      for offset <- state.help do HelpOverlay.draw(buf, layout.help, helpTitle(state), helpSections(state), offset)
    buf

  private def helpTitle(state: AppState): String = s"Help: ${state.activeId.title}"

  private def onKey(state: AppState, key: Key): (AppState, List[AppCmd]) =
    key match
      case QuitNow         => (state, List(AppCmd.Quit))
      case Key.Paste(keys) => pasted(state, keys)
      case _               => typed(state, key)

  private def typed(state: AppState, key: Key): (AppState, List[AppCmd]) =
    if state.tooSmall then
      val quit = QuitKeys.contains(key) && !state.activeSlot.context.isModal
      (state, if quit then List(AppCmd.Quit) else Nil)
    else
      bindings(state).find(_.keys.contains(key)) match
        case Some(b) =>
          if b.enabled then
            val (next, cmds) = b.run(state)
            (next, cmds.map(AppCmd.of(state.activeId, _)))
          else (state, Nil)
        case None if state.help.isDefined => (state, Nil)
        case None                         =>
          val (slot, cmds) = state.activeSlot.onKey(key)
          (state.withSlot(state.active, slot), tag(slot, cmds))

  /** Pasted `keys`, which are text and never commands: a text field gets them, see [[pastedText]]; anywhere else, e.g.
    * in a list, a detail view, a confirmation or the help, they are dropped, so a stray paste cannot quit, start a
    * scan, send a request or answer a dialog.
    */
  private def pasted(state: AppState, keys: List[Key]): (AppState, List[AppCmd]) =
    if inTextField(state) then pastedText(state, keys.filterNot(isCommandKey), Nil) else (state, Nil)

  /** Pasted `keys` in a text field, which never run a command: a key that would close the field is dropped, and the
    * keys after it stay in the field. A run of characters without a binding and of newlines goes to the feature as one
    * [[Key.Paste]], so the field inserts it in one edit: a multi-line field keeps the lines as they are, without the
    * indentation a typed Enter adds, and a one-line field leaves the newlines out.
    */
  @tailrec
  private def pastedText(state: AppState, keys: List[Key], cmds: List[AppCmd]): (AppState, List[AppCmd]) =
    keys match
      case Nil       => (state, cmds)
      case k :: rest =>
        val (text, others) = keys.span(typedText(state))
        if text.size > 1 || text.contains(Key.Enter) then
          val (next, more) = typed(state, Key.Paste(text))
          pastedText(next, others, cmds ++ more)
        else
          val (next, more) = onKey(state, k)
          if inTextField(next) then pastedText(next, rest, cmds ++ more) else pastedText(state, rest, cmds)

  /** True if typed keys go to the text field of the active feature. */
  private def inTextField(state: AppState): Boolean =
    state.activeSlot.context == UiContext.TextField && !state.tooSmall && state.help.isEmpty

  /** True for a key that is no text and only runs commands, e.g. a Ctrl+S or an F9 in pasted text; a text field drops
    * it from a paste.
    */
  private def isCommandKey(k: Key): Boolean = k match
    case Key.Ctrl(_) | Key.Alt(_) | Key.F(_) | Key.Esc | Key.Paste(_) => true
    case _                                                            => false

  /** True for a key the text field of the active feature takes as pasted text: a character no binding has, or Enter. */
  private def typedText(state: AppState): Key => Boolean =
    val field = inTextField(state)
    val bound = if field then state.activeSlot.bindings.flatMap(_.keys).toSet else Set.empty[Key]
    {
      case k: Key.Ch => field && !bound.contains(k)
      case Key.Enter => field
      case _         => false
    }

  private def resized(state: AppState, cols: Int, rows: Int): AppState =
    val area = Layout(cols, rows).content
    state.copy(cols = cols, rows = rows, slots = state.slots.map(_.onResize(area)))

  private def tag(slot: Slot[?], cmds: List[Cmd]): List[AppCmd] = cmds.map(AppCmd.of(slot.id, _))

  /** The frame with both dividers, and the title bar `┌─ owl ─ [n] Name ──── 14:02 ─┐`. */
  private def drawFrame(buf: ScreenBuffer, state: AppState, layout: Layout): Unit =
    Frame.draw(buf, buf.rect, Role.Border)
    Frame.horizontalDivider(buf, buf.rect, layout.panelTop, Role.Border)
    Frame.horizontalDivider(buf, buf.rect, layout.menuTop, Role.Border)
    Frame.verticalDivider(buf, layout.legendRight, layout.panelTop, layout.menuTop, Role.Border)
    val id = state.activeId
    Span.draw(
      buf,
      2,
      0,
      List(Span(" owl ", Role.Title), Span("─", Role.Border), Span(s" [${id.number}] ${id.title} ", Role.TitleActive))
    )
    Frame.title(buf, buf.rect, state.clock, Role.Title, Align.Right)

  private def drawTooSmall(buf: ScreenBuffer, state: AppState): Unit =
    val message = s"Terminal too small (need $MinCols×$MinRows, have ${state.cols}×${state.rows})"
    val lines = Text.wrap(message, buf.width)
    val top = (buf.height - lines.size) / 2
    for (line, i) <- lines.zipWithIndex do
      buf.put((buf.width - Text.width(line)) / 2, top + i, line, Theme(Role.StatusWarn))
