// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import terminus.NativeTerminal

import owl.sys.Posix
import owl.ui.Ansi

/** The terminal modes owl runs in. */
object TerminalSession:
  /** Runs `body` in raw mode, on the alternate screen, with the cursor hidden and bracketed paste on. However `body`
    * ends, normally or with an exception, the terminal is restored before `run` returns: attributes reset, cursor
    * shown, bracketed paste off, alternate screen left and the original terminal settings back. Ctrl+C is a key in raw
    * mode, so quitting with it is a normal return; SIGTERM, SIGINT, SIGHUP, SIGQUIT and the like end the event loop
    * too, see [[owl.sys.Posix.installTerminationHandlers]]. A SIGTSTP restores the terminal while owl is stopped, see
    * [[owl.sys.Posix.installStopHandlers]]. A crash, or a runtime that calls `exit`, skips all this, so for those
    * [[owl.sys.Posix.armCrashRestore]] is in effect meanwhile.
    */
  def run[A](body: () => A): A =
    Posix.armCrashRestore()
    try
      NativeTerminal.raw: () =>
        NativeTerminal.alternateScreen: () =>
          NativeTerminal.cursor.hidden: () =>
            try
              NativeTerminal.write(Ansi.EnablePaste)
              body()
            finally
              NativeTerminal.write(Ansi.Reset + Ansi.ShowCursor + Ansi.DisablePaste)
              NativeTerminal.flush()
    finally
      NativeTerminal.flush()
      Posix.disarmCrashRestore()
