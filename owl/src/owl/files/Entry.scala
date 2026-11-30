// Created by Claude Code
// Checked by Florian Mantz
package owl.files

/** The type of a directory entry as `lstat` sees it, so a symlink is never followed. */
enum EntryKind:
  case Dir, File, Symlink, Other

/** One entry of a directory listing.
  *
  * `size` is the lstat size; for a symlink that is the length of its target path. `readable` is false if the entry
  * can't be read (a directory: listed) or its metadata could not be read. `linkTarget` is the target of a symlink, if
  * it could be read. `id` tells which file the listing saw, so a delete can tell when the path holds another one now.
  * `dir` is the directory it is in, shared by the whole listing: a directory can hold millions of entries, so one only
  * gets a [[path]] of its own when something asks for it.
  */
final case class Entry(
    name: String,
    dir: os.Path,
    kind: EntryKind,
    size: Long,
    readable: Boolean,
    linkTarget: Option[String],
    id: Option[FileId] = None
):
  lazy val path: os.Path = dir / name

  def isDir: Boolean = kind == EntryKind.Dir

/** The device and inode number of a file, which no other file has at the same time. */
final case class FileId(dev: Long, ino: Long)

/** The recursive apparent size of a directory, like `du --apparent-size`: the `bytes` of the directory itself and of
  * everything below it, and the number of `items` below it. `unreadable` counts the entries (the directory itself
  * included) that could not be read; if it is not 0, `bytes` and `items` are lower bounds.
  */
final case class DirStats(bytes: Long, items: Long, unreadable: Long)

/** The outcome of a recursive delete: the entries removed, the entries that are still there, and the first error. */
final case class DeleteResult(deleted: Int, failed: Int, firstError: Option[String])
