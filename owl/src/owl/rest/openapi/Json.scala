// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import scala.util.control.NoStackTrace

/** Small read helpers over `ujson.Value` that never throw (ujson's own accessors do). */
private[rest] object Json:
  /** The deepest nesting of objects and arrays a spec may have, counting the levels its inlined refs add. Deeper
    * documents are rejected: they are walked recursively and would overflow the stack.
    */
  val MaxDepth = 1000

  /** Thrown where a document is found nested deeper than [[MaxDepth]]. */
  final class TooDeep extends RuntimeException(s"nested deeper than $MaxDepth levels") with NoStackTrace

  /** Whether no object or array in the JSON `text` lies within more than `max` others, judged by its brackets outside
    * strings. Linear and without allocating, so it can run before a parser that holds every open level in memory.
    */
  def nestingWithin(text: CharSequence, max: Int): Boolean =
    var open = 0
    var quoted = false
    var i = 0
    while i < text.length && open <= max + 1 do
      text.charAt(i) match
        case '\\' if quoted       => i += 1
        case '"'                  => quoted = !quoted
        case '{' | '[' if !quoted => open += 1
        case '}' | ']' if !quoted => open -= 1
        case _                    =>
      i += 1
    open <= max + 1

  extension (v: ujson.Value)
    /** The member `key` when `v` is an object. */
    def at(key: String): Option[ujson.Value] = v match
      case o: ujson.Obj => o.value.get(key)
      case _            => None

    def objAt(key: String): Option[ujson.Obj] = at(key).collect { case o: ujson.Obj => o }

    /** The member `key` as a string; numbers and booleans are written as text (JSON `"version": 1`). */
    def textAt(key: String): Option[String] = at(key).flatMap(scalarText)

    def arrAt(key: String): Vector[ujson.Value] = at(key) match
      case Some(a: ujson.Arr) => a.value.toVector
      case _                  => Vector.empty

    def boolAt(key: String): Option[Boolean] = at(key).flatMap(_.boolOpt)

    /** The members of an object in document order; empty for anything else. */
    def entries: Vector[(String, ujson.Value)] = v match
      case o: ujson.Obj => o.value.toVector
      case _            => Vector.empty

    def flag(key: String): Boolean = boolAt(key).contains(true)

  /** 64-bit hashes of values made of case classes, collections and JSON, each JSON object and array hashed once however
    * often it is shared.
    */
  final class Fingerprint:
    private val memo = java.util.IdentityHashMap[ujson.Value, java.lang.Long]()

    /** How many JSON objects and arrays were hashed: each one once, however often it is reached. */
    def hashed: Int = memo.size

    def of(x: Any): Long = x match
      case o: ujson.Obj =>
        once(o)(o.value.foldLeft(mix(1, o.value.size.toLong)) { case (h, (k, v)) => mix(mix(h, text(k)), of(v)) })
      case a: ujson.Arr   => once(a)(a.value.foldLeft(mix(2, a.value.size.toLong))((h, v) => mix(h, of(v))))
      case ujson.Str(s)   => mix(3, text(s))
      case ujson.Num(d)   => mix(4, java.lang.Double.doubleToLongBits(d))
      case s: String      => mix(5, text(s))
      case p: Product     => p.productIterator.foldLeft(mix(6, text(p.productPrefix)))((h, v) => mix(h, of(v)))
      case i: Iterable[?] => i.foldLeft(mix(7, i.size.toLong))((h, v) => mix(h, of(v)))
      case other          => mix(8, other.hashCode.toLong)

    private def once(v: ujson.Value)(hash: => Long): Long =
      val known = memo.get(v)
      if known != null then known.longValue
      else
        val h = hash
        memo.put(v, h)
        h

    /** FNV-1a over the characters. */
    private def text(s: String): Long =
      var h = 0xcbf29ce484222325L
      var i = 0
      while i < s.length do
        h = (h ^ s.charAt(i)) * 0x100000001b3L
        i += 1
      h

    /** `h` and then `x`, through the SplitMix64 finaliser. */
    private def mix(h: Long, x: Long): Long =
      var z = h * 0x9e3779b97f4a7c15L + x
      z = (z ^ (z >>> 30)) * 0xbf58476d1ce4e5b9L
      z = (z ^ (z >>> 27)) * 0x94d049bb133111ebL
      z ^ (z >>> 31)

  /** The text of a scalar: strings as they are, whole numbers without `.0`, booleans as `true`/`false`. */
  def scalarText(v: ujson.Value): Option[String] = v match
    case ujson.Str(s)                                    => Some(s)
    case ujson.Num(d) if d.isWhole && math.abs(d) < 1e15 => Some(d.toLong.toString)
    case ujson.Num(d)                                    => Some(d.toString)
    case ujson.Bool(b)                                   => Some(b.toString)
    case _                                               => None

  /** A new object with the members of `base`, then `extra` (which wins on equal keys). */
  def merged(base: ujson.Obj, extra: Iterable[(String, ujson.Value)]): ujson.Obj =
    ujson.Obj.from(base.value.iterator ++ extra.iterator)
