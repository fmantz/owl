// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import terminus.{Eof, NativeTerminal}

/** The terminal as the event loop uses it. Tests replace it with a scripted fake. */
trait TerminalIO:
  /** The size as `(columns, rows)`; `(0, 0)` if it is unknown. */
  def size(): (Int, Int)

  /** Queues `s` for output; [[flush]] sends it. */
  def write(s: String): Unit

  def flush(): Unit

  /** Blocks until the next input byte arrives and returns it as 0–255, or -1 at the end of the input. */
  def readByte(): Int

/** The real terminal on stdin and stdout, through Terminus. */
object NativeTerminalIO extends TerminalIO:
  def size(): (Int, Int) =
    val d = NativeTerminal.getDimensions
    (d.columns, d.rows)

  def write(s: String): Unit = NativeTerminal.write(s)

  def flush(): Unit = NativeTerminal.flush()

  // Terminus returns the byte sign-extended, so mask it.
  def readByte(): Int = NativeTerminal.read() match
    case c: Char => c & 0xff
    case Eof     => -1
