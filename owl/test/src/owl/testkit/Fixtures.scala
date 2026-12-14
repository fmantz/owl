// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import scala.io.Source

/** Loads test fixtures from `owl/test/resources/fixtures/`.
  *
  * The files are embedded into the native test binary (`nativeEmbedResources` in build.mill), so they are read via
  * `getResourceAsStream` and need no file system path at test time.
  */
object Fixtures:
  /** Returns the UTF-8 content of `fixtures/<name>`, e.g. `read("proc/stat")`. Fails the test if it is missing. */
  def read(name: String): String =
    val in = getClass.getResourceAsStream("/fixtures/" + name)
    if in == null then throw IllegalArgumentException(s"fixture not found: fixtures/$name")
    try Source.fromInputStream(in, "UTF-8").mkString
    finally in.close()
