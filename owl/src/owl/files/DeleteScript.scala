// Created by Claude Code
// Checked by Florian Mantz
package owl.files

import java.nio.charset.StandardCharsets

import owl.sys.Posix
import owl.util.{DateTime, Text}

/** Where the delete script is written; tests point it at a temporary directory or a fake. */
trait ScriptSink:
  /** Creates the file `path` with `text`, private to the user and executable for them (mode 0744, narrowed by the umask
    * for group and others). Fails if anything is at `path`, even a symlink, so it never writes through a link or into a
    * file it did not create; a failed create leaves no file, unless it says [[ScriptError.Partial]].
    */
  def create(path: os.Path, text: String): Either[ScriptError, Unit]

  /** Appends `text` to the file `path`, which [[create]] made, on a line of its own, and has it written before it
    * returns. It never creates, truncates or rewrites a file, and never writes through a symlink. The user may have
    * edited or replaced the file, but a file that is not private to them is refused, so nobody else can swap in a
    * script of their own. A failed append leaves the file as it was, unless it says [[ScriptError.Damaged]].
    */
  def append(path: os.Path, text: String): Either[ScriptError, Unit]

  /** True if nothing is at `path`, not even a dangling symlink, so that [[append]] would say [[ScriptError.Missing]].
    * False if that can't be told.
    */
  def missing(path: os.Path): Boolean

/** Why the delete script could not be written. */
enum ScriptError:
  /** Something, even a dangling symlink, is at `path`. */
  case Exists(path: os.Path)

  /** The file system of `path` doesn't keep the new file private to the user. */
  case NotKept(path: os.Path)

  /** The file `path` could not be created, for the system's error text `reason`. */
  case Create(path: os.Path, reason: String)

  /** Creating `path` failed, and the file could not be removed again. */
  case Partial(path: os.Path, reason: String)

  /** The file `path` is gone, so there is nothing to append to. */
  case Missing(path: os.Path)

  /** A symlink or anything else but a regular file is at `path`. */
  case NotRegular(path: os.Path)

  /** The file at `path` is not private to the user, so someone else may have put it there. */
  case NotPrivate(path: os.Path)

  /** The file `path` could not be written to, and is as it was. */
  case Write(path: os.Path, reason: String)

  /** A write to `path` failed partway and could not be cut off again, so the script has a cut-off line. */
  case Damaged(path: os.Path, reason: String)

  /** No place worked; `tried` tells why, for each place. */
  case NoPlace(tried: List[ScriptError])

  /** A readable message naming the paths, e.g. `Permission denied: <path>`. */
  def message: String = this match
    case Exists(path)          => s"File exists: $path"
    case NotKept(path)         => s"File system can't keep the file private: $path"
    case Create(path, reason)  => s"$reason: $path"
    case Partial(path, reason) => s"$reason, and a partial file is still there: $path"
    case Missing(path)         => s"No such file or directory: $path"
    case NotRegular(path)      => s"Not a regular file: $path"
    case NotPrivate(path)      => s"Not private to you (another owner, another hard link or writable by others): $path"
    case Write(path, reason)   => s"$reason: $path"
    case Damaged(path, reason) => s"$reason, and a cut-off line is still there: $path"
    case NoPlace(tried)        => s"Delete script not written: ${tried.map(_.message).mkString("; ")}"

/** The lines of one entry in the delete script. */
enum ScriptLines:
  /** A comment and the `rm` command. */
  case Command(text: String)

  /** Only comments: no `rm` command could be written safely, for `reason`. */
  case CommentOnly(text: String, reason: SkipReason)

  def text: String

/** Why an entry got no `rm` command in the delete script. */
enum SkipReason:
  /** Its path was not valid UTF-8 (decoded with U+FFFD), so the command could name another file. */
  case InvalidName

  /** `count` mount points are at or below the directory, and `rm` would empty them. */
  case MountsBelow(count: Int)

  /** It could not be told whether mount points are at or below the directory, for `error`. */
  case MountsUnknown(error: MountLookupError)

/** Why it could not be told which mount points are at or below a directory. */
enum MountLookupError:
  case TableUnreadable
  case TableEmpty

  /** The directory's real path can't be told, for the system's error text `reason`. */
  case PathUnresolved(reason: String)

  /** A readable message, without any path, so that it can go into a comment of the script. */
  def message: String = this match
    case TableUnreadable        => "the mount table can't be read"
    case TableEmpty             => "the mount table lists nothing"
    case PathUnresolved(reason) => s"its path can't be resolved: $reason"

/** What is at or below a directory that matters to its `rm -rf`, which empties any mount point. */
enum BelowDir:
  case NoMounts
  case Mounts(count: Int)

  /** It could not be told, for `error`, which must not be taken for no mount points. */
  case Unknown(error: MountLookupError)

object BelowDir:
  /** From the mount points found, or why they could not be found. */
  def of(found: Either[MountLookupError, Set[String]]): BelowDir = found match
    case Left(error)                     => Unknown(error)
    case Right(mounts) if mounts.isEmpty => NoMounts
    case Right(mounts)                   => Mounts(mounts.size)

/** The real file system, through POSIX calls: create opens with `O_EXCL` and append checks that it opened the regular
  * file at the path and that it is private to the user, so neither writes through a planted symlink or into a planted
  * file; os-lib and `java.nio` can't promise that here.
  */
object OsScriptSink extends ScriptSink:
  /** `rwxr--r--`, as far as the umask lets group and others have it: the user may run the script. */
  private val Mode = Integer.parseInt("744", 8)

  def create(path: os.Path, text: String): Either[ScriptError, Unit] =
    Posix
      .createFile(path.toString, Mode, utf8(text))
      .left
      .map:
        case Posix.CreateError.Exists             => ScriptError.Exists(path)
        case Posix.CreateError.NotKept            => ScriptError.NotKept(path)
        case Posix.CreateError.Failed(reason)     => ScriptError.Create(path, reason)
        case Posix.CreateError.LeftBehind(reason) => ScriptError.Partial(path, reason)

  def append(path: os.Path, text: String): Either[ScriptError, Unit] =
    Posix
      .appendFile(path.toString, utf8(text))
      .left
      .map:
        case Posix.AppendError.Missing         => ScriptError.Missing(path)
        case Posix.AppendError.NotRegular      => ScriptError.NotRegular(path)
        case Posix.AppendError.NotPrivate      => ScriptError.NotPrivate(path)
        case Posix.AppendError.Failed(reason)  => ScriptError.Write(path, reason)
        case Posix.AppendError.Damaged(reason) => ScriptError.Damaged(path, reason)

  def missing(path: os.Path): Boolean = Posix.isMissing(path.toString)

  private def utf8(text: String): Array[Byte] = text.getBytes(StandardCharsets.UTF_8)

/** The text of the session's delete script: a bash script with one commented `rm` command per collected entry, which
  * the user reviews and runs later. Paths are absolute and always quoted, and `--` ends the options of each `rm`.
  */
object DeleteScript:
  /** Where and when the session's delete script is written: the session started at `start`, the script goes into
    * `startDir` or else into `home`, through `sink`, and `now` gives the time of each entry. `home` is shown as `~` in
    * the status area.
    */
  final case class Config(
      start: DateTime,
      startDir: os.Path,
      home: Option[os.Path],
      sink: ScriptSink,
      now: () => DateTime
  )

  /** The script's file name for a session started at `start`, e.g. `delete_files_2026-11-02_10-15-30.sh`. */
  def fileName(start: DateTime): String = s"delete_files_${start.fileStamp}.sh"

  /** Writes `text`, the lines of one entry, to the delete script of the session started at `start`, and gives the
    * script's path. With the session's script `existing`, it appends to it. Else it creates the script with its
    * [[header]] and `text` in `first` (the start directory), or else in the first of `others` (`$HOME`) where that
    * works. [[ScriptError.NoPlace]] says why for each place it tried. It stops at a [[ScriptError.Partial]], which the
    * user should know of even if the next place would work.
    */
  def add(
      sink: ScriptSink,
      first: os.Path,
      others: List[os.Path],
      start: DateTime,
      existing: Option[os.Path],
      text: String
  ): Either[ScriptError, os.Path] =
    existing match
      case Some(path) => sink.append(path, text).map(_ => path)
      case None       =>
        val name = fileName(start)
        def firstOf(remaining: List[os.Path], errors: List[ScriptError]): Either[ScriptError, os.Path] =
          remaining match
            case dir :: rest =>
              sink.create(dir / name, header(start, name) + text) match
                case Left(error: ScriptError.Partial) => Left(error)
                case Left(error)                      => firstOf(rest, error :: errors)
                case Right(())                        => Right(dir / name)
            case Nil => Left(ScriptError.NoPlace(errors.reverse))
        firstOf((first :: others).distinct, Nil)

  /** The lines at the top of the script `fileName` of a session started at `start`, written once with the file. */
  def header(start: DateTime, fileName: String): String =
    s"""#!/usr/bin/env bash
       |# Delete script written by owl, session started ${start.stamp}.
       |# Nothing has been deleted yet. Review the commands, then run:  bash $fileName
       |# Mounts added below a listed directory after it was collected would be emptied: check before running.
       |set -u
       |
       |""".stripMargin

  /** The two lines for entry `e`, collected at `at`: a comment with the time, the type, the size if known and the item
    * count of a directory (from `stats`), then the `rm` command. A directory goes with `rm -rf`, anything else with
    * `rm -f`, which removes a symlink itself and never its target. The command is left out, and a comment names the
    * entry instead, for a path that was not valid UTF-8 (decoded with U+FFFD), which could name another file, and for a
    * directory that may have mount points at or below it (`below`), which `rm -rf` would empty.
    */
  def entry(e: Entry, stats: Option[DirStats], at: DateTime, below: BelowDir): ScriptLines =
    val quoted = quote(e.path.toString)
    val comment = s"# ${at.stamp}  ${FilesLogic.details(e, stats, dirNoun = true)}\n"
    def skipped(why: String, reason: SkipReason) = ScriptLines.CommentOnly(s"$comment# not written: $why\n", reason)
    if e.path.toString.contains('\uFFFD') then
      skipped(s"the name $quoted is not valid UTF-8, so this command could delete another file", SkipReason.InvalidName)
    else if !e.isDir then ScriptLines.Command(s"${comment}rm -f -- $quoted\n")
    else
      below match
        case BelowDir.NoMounts  => ScriptLines.Command(s"${comment}rm -rf -- $quoted\n")
        case BelowDir.Mounts(n) =>
          skipped(s"${FilesLogic.mountPoints(n)} at or below $quoted would be emptied", SkipReason.MountsBelow(n))
        case BelowDir.Unknown(error) =>
          skipped(
            s"can't tell if $quoted has mount points that rm -rf would empty: ${error.message}",
            SkipReason.MountsUnknown(error)
          )

  /** `s` as one bash word: in single quotes, with `'` written as `'\\''`. If `s` has a character that could change how
    * the script looks when it is read (see [[isHidden]]), it uses `$'…'` quoting instead, with such a character written
    * as the octal escapes of its UTF-8 bytes, so that the script keeps one command per line and the word stays the same
    * bytes.
    */
  def quote(s: String): String =
    if !codePoints(s).exists(isHidden) then "'" + s.replace("'", "'\\''") + "'"
    else
      val sb = StringBuilder("$'")
      codePoints(s).foreach:
        case '\\'               => sb ++= "\\\\"
        case '\''               => sb ++= "\\'"
        case cp if isHidden(cp) => String(Character.toChars(cp)).getBytes(StandardCharsets.UTF_8).foreach(octal(sb, _))
        case cp                 => sb.appendAll(Character.toChars(cp))
      sb ++= "'"
      sb.toString

  /** Three digits, so a following digit can't join the escape. */
  private def octal(sb: StringBuilder, b: Byte): Unit =
    sb ++= "\\" ++= Integer.toOctalString(b & 0xff).reverse.padTo(3, '0').reverse

  private def codePoints(s: String): Iterator[Int] =
    Iterator.unfold(0): i =>
      Option.when(i < s.length):
        val cp = s.codePointAt(i)
        (cp, i + Character.charCount(cp))

  /** True for a control character, which a terminal may act on, and for a format character or a line or paragraph
    * separator, which make a line look like something else, e.g. with a bidi override.
    */
  private def isHidden(cp: Int): Boolean =
    val t = Character.getType(cp)
    Text.isControl(cp) || t == Character.FORMAT || t == Character.LINE_SEPARATOR || t == Character.PARAGRAPH_SEPARATOR
