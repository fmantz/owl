// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import java.nio.charset.StandardCharsets
import java.util.concurrent.LinkedBlockingQueue

import scala.collection.mutable

import owl.app.TerminalIO

/** A scripted terminal for event loop tests: input comes from [[send]], output is recorded per [[flush]] as a frame,
  * and the size can be changed with [[resize]]. `readByte` blocks until input is sent.
  */
final class FakeTerminalIO(cols: Int = 80, rows: Int = 24) extends TerminalIO:
  private val input = LinkedBlockingQueue[Int]()
  private val pending = StringBuilder()
  private val written = mutable.ArrayBuffer.empty[String]
  private var dims = (cols, rows)

  def size(): (Int, Int) = synchronized(dims)
  def write(s: String): Unit = synchronized(pending.append(s))

  def flush(): Unit = synchronized:
    written += pending.toString
    pending.clear()

  def readByte(): Int = input.take()

  /** Queues raw input bytes. */
  def send(bytes: Int*): Unit = bytes.foreach(b => input.put(b & 0xff))

  /** Queues `s` as UTF-8 input. */
  def sendText(s: String): Unit = send(s.getBytes(StandardCharsets.UTF_8).map(_.toInt)*)

  /** Ends the input after the bytes sent so far: the next `readByte` after them returns -1. */
  def close(): Unit = input.put(-1)

  def resize(c: Int, r: Int): Unit = synchronized:
    dims = (c, r)

  /** The output of each flush so far, in order. */
  def frames: Vector[String] = synchronized(written.toVector)

  /** Output written but not flushed yet. */
  def unflushed: String = synchronized(pending.toString)
