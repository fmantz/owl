// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import scala.util.control.NonFatal

/** Real temporary directory trees for file system tests. */
object TempDirs:
  /** Runs `body` with a new empty temporary directory and removes it afterwards, also when the test made parts of it
    * unreadable or read-only.
    */
  def withTempDir[A](body: os.Path => A): A =
    val dir = os.temp.dir(prefix = "owl-test", deleteOnExit = false)
    try body(dir)
    finally
      unlock(dir)
      os.remove.all(dir)

  /** A file of `size` bytes at `p`, with its parent directories. */
  def file(p: os.Path, size: Int): os.Path =
    os.write(p, Array.fill[Byte](size)('x'.toByte), createFolders = true)
    p

  /** Makes `p` and every directory below it accessible to its owner again. */
  private def unlock(p: os.Path): Unit =
    try
      if os.isDir(p, followLinks = false) then
        os.perms.set(p, os.PermSet.fromString("rwx------"))
        os.list(p).foreach(unlock)
    catch case NonFatal(_) => ()
