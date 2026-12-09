// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import scala.collection.immutable.ArraySeq

/** CPU sets in the kernel's list format, e.g. `0-3,8`, and as `sched_getaffinity(2)` masks. */
object Affinity:
  /** The highest core number accepted, so a corrupt list can't make a huge set. */
  val MaxCore = 65535

  /** The cores of a list such as `0-3,8`: core numbers and inclusive ranges, separated by commas. An empty list is the
    * empty set.
    */
  def parseList(text: String): Either[String, Set[Int]] =
    val list = text.trim
    if list.isEmpty then Right(Set.empty)
    else
      list.split(",").toVector.foldLeft[Either[String, Set[Int]]](Right(Set.empty)) { (acc, part) =>
        acc.flatMap(cores => range(part.trim).map(cores ++ _).toRight(s"bad core list: $list"))
      }

  /** `n` or `a-b` with `a <= b`. */
  private def range(part: String): Option[Range] =
    def core(s: String) = s.toIntOption.filter(n => n >= 0 && n <= MaxCore && s.forall(_.isDigit))
    part.split("-", -1) match
      case Array(n)      => core(n).map(c => c to c)
      case Array(lo, hi) => core(lo).zip(core(hi)).collect { case (a, b) if a <= b => a to b }
      case _             => None

  /** `cores` in the kernel's list format: ascending, with each run of two or more as a range, e.g. `0-7` or `0,2,4-6`.
    * Empty for no cores.
    */
  def format(cores: Set[Int]): String =
    val runs = cores.toVector.sorted.foldLeft(Vector.empty[(Int, Int)]) { (runs, c) =>
      runs.lastOption match
        case Some((lo, hi)) if c == hi + 1 => runs.init :+ ((lo, c))
        case _                             => runs :+ ((c, c))
    }
    runs.map((lo, hi) => if lo == hi then lo.toString else s"$lo-$hi").mkString(",")

  /** The cores of an affinity mask: bit `i` of byte `j` stands for core `8 * j + i`, as on little-endian Linux. */
  def fromMask(mask: Array[Byte]): Set[Int] =
    val cores = Set.newBuilder[Int]
    var j = 0
    while j < mask.length do
      val bits = mask(j)
      var i = 0
      while bits != 0 && i < 8 do
        if (bits >> i & 1) == 1 then cores += 8 * j + i
        i += 1
      j += 1
    cores.result()

  /** How many masks [[cachedFromMask]] remembers before it starts over. */
  private val MaxCachedMasks = 64

  /** The results of [[cachedFromMask]] by mask. */
  @volatile private var masks: Map[ArraySeq[Byte], Set[Int]] = Map.empty

  /** [[fromMask]] for a mask that isn't changed afterwards. Nearly all processes share a few masks and this runs for
    * each of them on every refresh, so the sets are kept. Two threads at once at worst lose an entry.
    */
  def cachedFromMask(mask: Array[Byte]): Set[Int] =
    val key = ArraySeq.unsafeWrapArray(mask)
    val known = masks
    known.getOrElse(
      key, {
        val cores = fromMask(mask)
        masks = (if known.size < MaxCachedMasks then known else Map.empty).updated(key, cores)
        cores
      }
    )
