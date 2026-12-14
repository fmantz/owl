// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import scala.collection.mutable

import owl.files.{ScriptError, ScriptSink}

/** An in-memory [[ScriptSink]] with the same errors as the real one. Writing to a path in [[denied]], or below one,
  * fails with `Permission denied`. [[files]] holds the text of each file, and [[creates]] each created path in order.
  */
final class FakeScriptSink(denied: os.Path*) extends ScriptSink:
  /** The files written so far, with their text. */
  val files: mutable.LinkedHashMap[os.Path, String] = mutable.LinkedHashMap.empty

  /** The paths created so far, in order. */
  val creates: mutable.ListBuffer[os.Path] = mutable.ListBuffer.empty

  /** What creating a path in this map fails with. */
  val createErrors: mutable.Map[os.Path, ScriptError] = mutable.Map.empty

  def create(path: os.Path, text: String): Either[ScriptError, Unit] = synchronized:
    if createErrors.contains(path) then Left(createErrors(path))
    else if isDenied(path) then Left(ScriptError.Create(path, "Permission denied"))
    else if files.contains(path) then Left(ScriptError.Exists(path))
    else
      files(path) = text
      creates += path
      Right(())

  def append(path: os.Path, text: String): Either[ScriptError, Unit] = synchronized:
    if isDenied(path) then Left(ScriptError.Write(path, "Permission denied"))
    else
      files.get(path) match
        case Some(old) =>
          files(path) = old + text
          Right(())
        case None => Left(ScriptError.Missing(path))

  def missing(path: os.Path): Boolean = synchronized(!files.contains(path))

  private def isDenied(path: os.Path): Boolean = denied.exists(path.startsWith)
