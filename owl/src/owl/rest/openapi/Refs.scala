// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import scala.collection.mutable

/** Inlines the internal `$ref`s of a spec document. */
object Refs:
  /** Marks a `$ref` that would recurse into itself. */
  val CyclicKey = "x-owl-cyclic"

  /** Marks a `$ref` that points outside the document or to nothing. */
  val UnresolvedKey = "x-owl-unresolved"

  /** Added to every inlined object: the `$ref` it came from, so a schema keeps its name (`Pet`). */
  val SourceKey = "x-owl-ref"

  /** A copy of `root` with every internal `$ref` (`#/...`) replaced by its target.
    *
    *   - A ref back into an enclosing expansion becomes `{"$ref": ..., "x-owl-cyclic": true}`. Each ref is expanded
    *     once, where it is first met, so a schema of a recursive group keeps that cut wherever it is used.
    *   - An external ref, or one whose target is missing, becomes `{"$ref": ..., "x-owl-unresolved": true}`.
    *   - Keys next to `$ref` (OpenAPI 3.1) are merged over the target.
    *
    * Equal refs share one inlined value, so treat the result as immutable. Throws [[Json.TooDeep]] when the document,
    * with its refs inlined, is nested deeper than [[Json.MaxDepth]].
    */
  def resolve(root: ujson.Value): ujson.Value = Resolver(root).value(root, Nil, 0)._1

  /** The value a JSON pointer fragment (`#/components/schemas/Pet`) points to inside `root`. */
  def lookup(root: ujson.Value, ref: String): Option[ujson.Value] =
    val fragment = ref.stripPrefix("#")
    if !ref.startsWith("#") then None
    else if fragment.isEmpty then Some(root)
    else if !fragment.startsWith("/") then None
    else
      fragment.drop(1).split("/", -1).foldLeft(Option(root)) { (current, token) =>
        current.flatMap(step(_, unescape(token)))
      }

  /** The last pointer token of `ref`, e.g. `Pet` for `#/components/schemas/Pet`; the ref itself if it has none. */
  def name(ref: String): String =
    val fragment = ref.substring(ref.indexOf('#') + 1)
    val last = unescape(fragment.substring(fragment.lastIndexOf('/') + 1))
    if last.isEmpty then ref else last

  /** Decodes a pointer token: `%XX` escapes, then `~1` to `/` and `~0` to `~`. */
  def unescape(token: String): String = percentDecode(token).replace("~1", "/").replace("~0", "~")

  private def step(v: ujson.Value, token: String): Option[ujson.Value] = v match
    case o: ujson.Obj => o.value.get(token)
    case a: ujson.Arr => token.toIntOption.filter(i => i >= 0 && i < a.value.size).map(a.value(_))
    case _            => None

  private def percentDecode(s: String): String =
    if !s.contains('%') then s
    else
      val out = StringBuilder()
      val bytes = java.io.ByteArrayOutputStream()
      def flushBytes(): Unit =
        if bytes.size > 0 then
          out ++= bytes.toString("UTF-8")
          bytes.reset()
      var i = 0
      while i < s.length do
        (if s.charAt(i) == '%' then hexByte(s, i + 1) else None) match
          case Some(b) =>
            bytes.write(b)
            i += 3
          case None =>
            flushBytes()
            out += s.charAt(i)
            i += 1
      flushBytes()
      out.result()

  private def hexByte(s: String, at: Int): Option[Int] =
    if at + 2 > s.length then None
    else
      val hi = Character.digit(s.charAt(at), 16)
      val lo = Character.digit(s.charAt(at + 1), 16)
      if hi < 0 || lo < 0 then None else Some(hi * 16 + lo)

  private def marker(ref: String, key: String): ujson.Obj = ujson.Obj("$ref" -> ujson.Str(ref), key -> ujson.True)

  /** Walks the document. Each ref is expanded once, the first time it is met, and that expansion is shared by all its
    * uses: a ref back into an enclosing expansion is cut there, so the result stays linear in the size of the document
    * even for a group of schemas that all refer to each other. Each expansion is kept with its height, so a shared one
    * is checked against [[Json.MaxDepth]] at every use, not only where it was built.
    */
  private final class Resolver(root: ujson.Value):
    /** A resolved value and its height: the levels of objects, arrays and inlined refs below it. */
    private type Built = (ujson.Value, Int)

    private val cache = mutable.HashMap.empty[String, Built]

    /** `depth` counts the objects and arrays around `v`, and every ref being inlined there. */
    def value(v: ujson.Value, stack: List[String], depth: Int): Built = v match
      case _ if depth > Json.MaxDepth => throw Json.TooDeep()
      case o: ujson.Obj               =>
        o.value.get("$ref") match
          case Some(ujson.Str(ref)) => reference(ref, o, stack, depth)
          case _                    =>
            val (members, height) = all(o.value.toVector, stack, depth)
            (ujson.Obj.from(members), height)
      case a: ujson.Arr =>
        val items = a.value.map(value(_, stack, depth + 1))
        (ujson.Arr(items.map(_._1)), items.map(_._2 + 1).maxOption.getOrElse(0))
      case other => (other, 0)

    private def all(members: Vector[(String, ujson.Value)], stack: List[String], depth: Int) =
      val built = members.map((k, v) => k -> value(v, stack, depth + 1))
      (built.map((k, b) => k -> b._1), built.map(_._2._2 + 1).maxOption.getOrElse(0))

    private def reference(ref: String, o: ujson.Obj, stack: List[String], depth: Int): Built =
      val (siblings, siblingsHeight) = all(o.value.toVector.filter(_._1 != "$ref"), stack, depth)
      val (target, targetHeight) =
        if !ref.startsWith("#") then (marker(ref, UnresolvedKey), 1)
        else if stack.contains(ref) then (marker(ref, CyclicKey), 1)
        else
          cache.get(ref) match
            case Some((_, height)) if depth + 1 + height > Json.MaxDepth => throw Json.TooDeep()
            case Some((done, height))                                    => (done, height + 1)
            case None                                                    =>
              lookup(root, ref) match
                case None      => (marker(ref, UnresolvedKey), 1)
                case Some(raw) =>
                  val named = value(raw, ref :: stack, depth + 1) match
                    case (obj: ujson.Obj, height) =>
                      (Json.merged(obj, List(SourceKey -> ujson.Str(ref))), height.max(1))
                    case other => other
                  cache(ref) = named
                  (named._1, named._2 + 1)
      target match
        case obj: ujson.Obj if siblings.nonEmpty => (Json.merged(obj, siblings), targetHeight.max(siblingsHeight))
        case other                               => (other, targetHeight)
