// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

/** JSON text of bounded length. [[Refs.resolve]] shares one value between all uses of a ref, so a value of a resolved
  * spec can be small in memory but exponentially long as text.
  */
object JsonText:
  /** The length at which [[write]] stops by default: 64 KiB. */
  val MaxChars: Int = 64 * 1024

  /** `v` as `ujson.write` gives it, but cut after `max` characters with `…` appended; the writing stops there. */
  def write(v: ujson.Value, indent: Int = -1, max: Int = MaxChars): String = bounded(max)(ujson.writeTo(v, _, indent))

  /** What `write` writes, cut after `max` characters with `…` appended; `write` is stopped there. */
  def bounded(max: Int = MaxChars)(write: java.io.Writer => Unit): String =
    val out = Bounded(max)
    try write(out)
    catch case Bounded.Full => out.cut()
    out.toString

  /** A writer that keeps the first `max` characters and then stops with [[Bounded.Full]]. */
  private final class Bounded(max: Int) extends java.io.Writer:
    private val text = java.lang.StringBuilder()

    override def write(c: Int): Unit = write(c.toChar.toString, 0, 1)
    override def write(s: String, off: Int, len: Int): Unit =
      val room = max - text.length
      text.append(s, off, off + len.min(room))
      if len > room then throw Bounded.Full
    def write(cs: Array[Char], off: Int, len: Int): Unit = write(String(cs, off, len), 0, len)
    def flush(): Unit = ()
    def close(): Unit = ()

    def cut(): Unit = text.append('…')
    override def toString: String = text.toString

  private object Bounded:
    object Full extends scala.util.control.ControlThrowable
