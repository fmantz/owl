// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import scala.collection.mutable

import owl.files.{BelowDir, DeleteResult, DirStats, Entry, EntryKind, FileId, FileSource}

/** A node of a [[FakeFileSource]] tree. */
enum FakeNode:
  case Dir(name: String, children: List[FakeNode], readable: Boolean)
  case File(name: String, size: Long, readable: Boolean)
  case Link(name: String, target: String)

  def name: String

object FakeNode:
  def dir(name: String, children: FakeNode*): FakeNode = Dir(name, children.toList, readable = true)

  /** A directory that can't be listed. */
  def locked(name: String, children: FakeNode*): FakeNode = Dir(name, children.toList, readable = false)

  def file(name: String, size: Long): FakeNode = File(name, size, readable = true)
  def link(name: String, target: String): FakeNode = Link(name, target)

/** An in-memory [[FileSource]] over the tree `nodes` in the directory `root`, with the same error messages as the real
  * one. Directories have an lstat size of [[FakeFileSource.DirSize]]; a symlink's size is the length of its target. A
  * locked directory can't be listed, and its walk counts it as unreadable.
  *
  * `delete` removes nodes from the tree, unless the entry to delete has another kind now. The paths in [[stuck]] can't
  * be removed (`Permission denied`), and neither can the directories above them or a locked directory with children.
  * [[walks]] records every walked directory. Only the paths in [[ids]] have an id; a listing that expects one fails
  * unless the directory has that id there.
  */
final class FakeFileSource(root: os.Path, nodes: FakeNode*) extends FileSource:
  import FakeFileSource.DirSize

  private val tree = mutable.Map.empty[os.Path, FakeNode]
  put(root, FakeNode.Dir(root.lastOpt.getOrElse(""), nodes.toList, readable = true))

  /** The directories walked so far, in order. */
  val walks: mutable.ListBuffer[os.Path] = mutable.ListBuffer.empty

  /** Paths that fail to delete. */
  val stuck: mutable.Set[os.Path] = mutable.Set.empty

  /** The mount points [[mountsBelow]] knows. */
  val mounts: mutable.Set[os.Path] = mutable.Set.empty

  /** The ids of the nodes at these paths. */
  val ids: mutable.Map[os.Path, FileId] = mutable.Map.empty

  /** What [[freeSpace]] returns. */
  var free: Option[Long] = Some(10L << 30)

  def exists(p: os.Path): Boolean = tree.contains(p)

  /** Adds `node`, and the tree below it, at `p`. */
  def put(p: os.Path, node: FakeNode): Unit =
    tree(p) = node
    node match
      case FakeNode.Dir(_, kids, _) => kids.foreach(k => put(p / k.name, k))
      case _                        => ()

  def list(
      dir: os.Path,
      cancelled: () => Boolean,
      progress: Int => Unit,
      expected: Option[FileId],
      opened: FileId => Unit
  ): Either[String, Vector[Entry]] =
    tree.get(dir) match
      case Some(FakeNode.Dir(_, _, true)) if expected.exists(!ids.get(dir).contains(_)) =>
        Left(s"Changed since it was listed: $dir")
      case Some(FakeNode.Dir(_, _, true)) =>
        ids.get(dir).foreach(opened)
        val kids = children(dir).iterator
        val entries = Vector.newBuilder[Entry]
        var read = 0
        while !cancelled() && kids.hasNext do
          entries += entry(kids.next())
          read += 1
          progress(read)
        Right(entries.result())
      case Some(FakeNode.Dir(_, _, false)) => Left(s"Permission denied: $dir")
      case Some(_)                         => Left(s"Not a directory: $dir")
      case None                            => Left(s"No such file or directory: $dir")

  def walk(
      dir: os.Path,
      cancelled: () => Boolean,
      onSubdir: (os.Path, DirStats) => Unit,
      progress: Long => Unit,
      known: os.Path => Option[DirStats]
  ): DirStats =
    walks += dir
    var counted = 0L
    stats(dir, onSubdir, known, n => { counted += n; progress(counted) })

  def ownStats(dir: os.Path, entries: Seq[Entry]): Option[DirStats] = tree.get(dir) match
    case Some(FakeNode.Dir(_, _, true)) => Some(DirStats(DirSize, 0L, 0L))
    case _                              => None

  def delete(listed: Entry, progress: Int => Unit, cancelled: () => Boolean): DeleteResult =
    val path = listed.path
    var deleted = 0
    var failed = 0
    var firstError: Option[String] = None
    def remove(p: os.Path): Boolean =
      val (emptied, error) = tree(p) match
        case FakeNode.Dir(_, _, false) if children(p).nonEmpty => (false, s"Permission denied: $p")
        case _: FakeNode.Dir => (children(p).map(remove).forall(identity), s"Directory not empty: $p")
        case _               => (true, "")
      val removed = emptied && !stuck.contains(p)
      if removed then
        tree.remove(p)
        deleted += 1
      else
        failed += 1
        if firstError.isEmpty then firstError = Some(if stuck.contains(p) then s"Permission denied: $p" else error)
      progress(deleted + failed)
      removed
    if !tree.contains(path) then DeleteResult(0, 1, Some(s"No such file or directory: $path"))
    else if entry(path).kind != listed.kind then DeleteResult(0, 1, Some(s"Changed since it was listed: $path"))
    else
      remove(path)
      DeleteResult(deleted, failed, firstError)

  def freeSpace(dir: os.Path): Option[Long] = free

  def mountsBelow(dir: os.Path): BelowDir =
    BelowDir.of(Right(mounts.collect { case m if m.startsWith(dir) => m.toString }.toSet))

  /** The entry of the node at `p`, as [[list]] shows it. */
  def entry(p: os.Path): Entry = tree(p) match
    case FakeNode.Dir(_, _, readable) => Entry(p.last, p / os.up, EntryKind.Dir, DirSize, readable, None, ids.get(p))
    case FakeNode.File(_, size, readable) => Entry(p.last, p / os.up, EntryKind.File, size, readable, None, ids.get(p))
    case FakeNode.Link(_, target)         =>
      Entry(p.last, p / os.up, EntryKind.Symlink, target.length.toLong, true, Some(target), ids.get(p))

  private def children(dir: os.Path): Vector[os.Path] =
    tree.keys.filter(p => p.segmentCount == dir.segmentCount + 1 && p.startsWith(dir)).toVector.sortBy(_.last)

  private def stats(
      dir: os.Path,
      onSubdir: (os.Path, DirStats) => Unit,
      known: os.Path => Option[DirStats],
      counted: Long => Unit
  ): DirStats = tree(dir) match
    case FakeNode.Dir(_, _, false) => DirStats(DirSize, 0L, 1L)
    case _                         =>
      children(dir).foldLeft(DirStats(DirSize, 0L, 0L)): (acc, child) =>
        counted(1L)
        val sub = (tree(child), known(child)) match
          case (_: FakeNode.Dir, Some(s)) =>
            counted(s.items)
            s
          case (_: FakeNode.Dir, None) =>
            val s = stats(child, onSubdir, known, counted)
            onSubdir(child, s)
            s
          case _ => DirStats(entry(child).size, 0L, 0L)
        DirStats(acc.bytes + sub.bytes, acc.items + 1 + sub.items, acc.unreadable + sub.unreadable)

object FakeFileSource:
  /** The lstat size of a directory. */
  val DirSize = 4096L
