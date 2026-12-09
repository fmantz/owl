// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import java.io.{BufferedWriter, IOException, OutputStreamWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{FileAlreadyExistsException, FileSystemException, StandardOpenOption}
import java.util.concurrent.atomic.AtomicLong

import scala.util.Using
import scala.util.control.NonFatal

import owl.files.FileSource
import owl.sys.Posix

/** The file system as the Markdown export sees it; tests point it at a temporary directory or a fake. */
trait ExportSink:
  /** True if anything is at `path`: a file, a directory or a symlink, even a dangling one. */
  def exists(path: os.Path): Boolean

  /** Writes what `content` writes as UTF-8 to `path`. If `replace`, it replaces what is there; a symlink at `path` is
    * replaced itself, never followed: the export must not change a file outside the directory of `path`. Else it throws
    * `FileAlreadyExistsException` if anything is at `path` when the file is put there, even if it came after an
    * [[exists]] check. Throws on failure, also when `content` throws.
    */
  def write(path: os.Path, replace: Boolean, content: java.io.Writer => Unit): Unit

/** The real file system, through os-lib. */
object OsExportSink extends ExportSink:
  // Scala Native has no SecureRandom, so no UUID.randomUUID; a counter and the clock make the name unique enough,
  // and os.write fails rather than overwrite should a file with that name exist.
  private val counter = AtomicLong()

  /** Like `os.write`: fail rather than overwrite. */
  private val NewFile = Seq(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)

  def exists(path: os.Path): Boolean = os.exists(path, followLinks = false)

  /** Writes a new file next to `path`, through a buffer, and renames it to `path`: over it if `replace`, where rename
    * replaces a symlink, not its target; else only if nothing is there. Errors name `path`, not the temporary file.
    */
  def write(path: os.Path, replace: Boolean, content: java.io.Writer => Unit): Unit =
    val tmp = path / os.up / s".owl-export-${System.nanoTime()}-${counter.incrementAndGet()}.tmp"
    try
      Using.resource(
        BufferedWriter(OutputStreamWriter(os.write.outputStream(tmp, openOptions = NewFile), StandardCharsets.UTF_8))
      )(content)
      if replace then os.move(tmp, path, replaceExisting = true, atomicMove = true)
      else
        Posix.renameNoReplace(tmp.toString, path.toString) match
          case Right(())                               => ()
          case Left(err) if err == Posix.AlreadyExists => throw FileAlreadyExistsException(path.toString)
          case Left(err) => throw FileSystemException(path.toString, null, Posix.errorText(err))
    catch
      case NonFatal(e) =>
        try os.remove(tmp)
        catch case NonFatal(_) => ()
        e match
          case _: FileAlreadyExistsException if !replace => throw e
          case _ => throw IOException(FileSource.describe(e).replace(tmp.toString, path.toString), e)

/** Writes exports through `sink`. */
final class ExportTarget(sink: ExportSink):
  /** True if writing to `path` would replace something; true also when that can't be checked, so the user is asked. */
  def exists(path: os.Path): Boolean =
    try sink.exists(path)
    catch case NonFatal(_) => true

  /** Writes what `content` writes to `path`; unless `replace`, only if nothing is there when the file is put in place.
    */
  def write(path: os.Path, replace: Boolean, content: java.io.Writer => Unit): ExportTarget.Outcome =
    try
      sink.write(path, replace, content)
      ExportTarget.Outcome.Written(path)
    catch
      case _: FileAlreadyExistsException if !replace => ExportTarget.Outcome.Exists
      case NonFatal(e) => ExportTarget.Outcome.Failed(s"Export failed: ${FileSource.describe(e)}")

object ExportTarget:
  /** What [[ExportTarget.write]] did: wrote the absolute path, found something there it must not replace, or failed
    * with a readable message.
    */
  enum Outcome:
    case Written(path: os.Path)
    case Exists
    case Failed(error: String)

  /** Writes to the real file system. */
  val default: ExportTarget = ExportTarget(OsExportSink)

  private val MaxNameBytes = 255

  /** The file `name` in `cwd`, with `.md` appended when the name has no extension. The name is trimmed and must be a
    * plain file name: not empty, no `/` or `\`, not `.` or `..`, no control characters and at most 255 bytes.
    */
  def resolve(cwd: os.Path, name: String): Either[String, os.Path] =
    val n = name.strip
    if n.isEmpty then Left("File name is empty")
    else if n.exists(c => c == '/' || c == '\\') then Left("File name must not contain / or \\")
    else if n == "." || n == ".." then Left(s"\"$n\" is not a file name")
    else if n.exists(_.isControl) then Left("File name must not contain control characters")
    else
      val file = if hasExtension(n) then n else n + ".md"
      if file.getBytes(StandardCharsets.UTF_8).length > MaxNameBytes then
        Left(s"File name is too long (at most $MaxNameBytes bytes)")
      else Right(cwd / file)

  /** True for `api.md` or `notes.txt`; false for `api`, `.hidden` and `api.`. */
  private def hasExtension(name: String): Boolean =
    val dot = name.lastIndexOf('.')
    dot > 0 && dot < name.length - 1
