// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import Json.*

/** Example values for request bodies and parameters, taken from a schema. */
object Examples:
  /** Objects and arrays nested deeper than this become `{}` and `[]`. */
  val MaxDepth = 5

  /** A skeleton visits at most this many schemas; those after it become `null`. Sibling uses of a ref share one value
    * ([[Refs.resolve]]), so without a limit `allOf: [S, S]` nested a few dozen times would take exponential time.
    */
  val MaxNodes = 10000

  /** The schema's own `example`, first of `examples` (3.1), `default`, `const` or first `enum` value; otherwise a
    * skeleton: objects with all their properties, arrays with one item, `"string"`, `0` and `false`. A schema that
    * recurses (cyclic or met again inside itself) or is unresolved gives `null`.
    */
  def forSchema(schema: Schema): ujson.Value = Skeleton().build(schema.json, 0, Set.empty)

  /** Only a value the schema states, as in [[forSchema]], without a skeleton; for an array, a one-item array of what
    * its items state. E.g. the start value of a parameter, which should stay empty rather than be `"string"`.
    */
  def declared(schema: Schema): Option[ujson.Value] = declaredOf(schema.json, 0)

  private def declaredOf(json: ujson.Value, depth: Int): Option[ujson.Value] = json match
    case o: ujson.Obj if o.at("$ref").isEmpty =>
      stated(o).orElse {
        val array = Schema.typeNames(o).contains("array") || (Schema.typeNames(o).isEmpty && o.at("items").isDefined)
        if array && depth < MaxDepth then o.at("items").flatMap(declaredOf(_, depth + 1)).map(ujson.Arr(_))
        else None
      }
    case _ => None

  private def stated(o: ujson.Obj): Option[ujson.Value] =
    o.at("example")
      .orElse(o.arrAt("examples").headOption)
      .orElse(o.at("default"))
      .orElse(o.at("const"))
      .orElse(o.arrAt("enum").headOption)

  /** The skeleton of one schema, with its own count of [[MaxNodes]]. */
  private final class Skeleton:
    private var left = MaxNodes

    def build(json: ujson.Value, depth: Int, seen: Set[String]): ujson.Value =
      left -= 1
      json match
        case o: ujson.Obj if left >= 0 =>
          val ref = o.textAt(Refs.SourceKey)
          if o.at("$ref").isDefined || ref.exists(seen.contains) then ujson.Null
          else stated(o).getOrElse(skeleton(o, depth, seen ++ ref))
        case _ => ujson.Null

    private def skeleton(o: ujson.Obj, depth: Int, seen: Set[String]): ujson.Value =
      // The first `oneOf` or `anyOf` variant that isn't null, merged with all of `allOf` and the own properties.
      // Parts without a type (`{required: [...]}`) or recursive ones give null and add nothing to the merge
      val variant = (o.arrAt("oneOf") ++ o.arrAt("anyOf")).iterator.map(build(_, depth, seen)).find(_ != ujson.Null)
      val parts = variant.toVector ++ o.arrAt("allOf").map(build(_, depth, seen))
      val objects = parts.collect { case p: ujson.Obj => p }
      val composed =
        if objects.nonEmpty then Some(ujson.Obj.from(objects.flatMap(_.obj) ++ properties(o, depth, seen)))
        else parts.find(_ != ujson.Null)
      composed.getOrElse {
        val types = Schema.typeNames(o)
        val tpe = types.find(_ != "null").orElse {
          if o.at("properties").isDefined then Some("object")
          else if o.at("items").isDefined then Some("array")
          else types.headOption
        }
        tpe match
          case Some("object")                     => ujson.Obj.from(properties(o, depth, seen))
          case Some("array") if depth >= MaxDepth => ujson.Arr()
          case Some("array")              => o.at("items").fold(ujson.Arr())(i => ujson.Arr(build(i, depth + 1, seen)))
          case Some("string")             => ujson.Str("string")
          case Some("integer" | "number") => ujson.Num(0)
          case Some("boolean")            => ujson.False
          case _                          => ujson.Null
      }

    private def properties(o: ujson.Obj, depth: Int, seen: Set[String]): Vector[(String, ujson.Value)] =
      if depth >= MaxDepth then Vector.empty
      else o.objAt("properties").fold(Vector.empty)(_.entries.map((k, v) => k -> build(v, depth + 1, seen)))
