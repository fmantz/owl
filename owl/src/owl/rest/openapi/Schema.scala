// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import Json.*

/** A JSON schema with its refs inlined by [[Refs.resolve]]. */
final case class Schema(json: ujson.Value):
  /** True for an external or dangling `$ref`. */
  def isUnresolved: Boolean = json.flag(Refs.UnresolvedKey)

  /** True for a `$ref` that was cut because it recurses. */
  def isCyclic: Boolean = json.flag(Refs.CyclicKey)

  /** The `$ref` this schema stands for if it could not be inlined, being external, dangling or cut because it recurses.
    */
  def unresolvedRef: Option[String] = Option.when(isUnresolved || isCyclic)(json.textAt("$ref").getOrElse("?"))

  /** The name of the component this schema was inlined from, e.g. `Pet`. */
  def refName: Option[String] = json.textAt(Refs.SourceKey).map(Refs.name)

  /** A short type description: `string`, `integer(int64)`, `array<Pet>`, `Pet`, `map<integer>`, `string|null`,
    * `oneOf<Cat|Dog>`, `unresolved: other.yaml#/X`.
    */
  def typeLabel: String = Schema.label(json, 0, Schema.Budget())

object Schema:
  /** The schema that accepts anything. */
  val any: Schema = Schema(ujson.Obj())

  private val MaxDepth = 4

  /** A label is built from at most this many schemas, the others become `…`: sibling uses of a ref share one value
    * ([[Refs.resolve]]), so the members of compositions could otherwise multiply with each level.
    */
  private val MaxParts = 64

  /** The length of a `const` value in a label. */
  private val MaxConst = 256

  /** The schemas a label may still visit, out of [[MaxParts]]. */
  private final class Budget(var left: Int = MaxParts)

  private def label(json: ujson.Value, depth: Int, budget: Budget): String =
    budget.left -= 1
    if !json.isInstanceOf[ujson.Obj] then "any"
    else if depth > MaxDepth || budget.left < 0 then "…"
    else
      val s = Schema(json)
      val ref = json.textAt("$ref").getOrElse("")
      if s.isUnresolved then s"unresolved: $ref"
      else if s.isCyclic then Refs.name(ref)
      else
        val types = typeNames(json)
        val composed = composition(json, depth, budget)
        val objectLike =
          types.contains("object") || (types.isEmpty && (json.at("properties").isDefined || composed.isDefined))
        s.refName.filter(_ => objectLike) match
          case Some(name) => name
          case None       =>
            composed.filter(_ => types.isEmpty).getOrElse {
              val labels =
                if types.nonEmpty then types.map(single(json, _, depth, budget))
                else if json.at("properties").isDefined then Vector("object")
                else if json.at("items").isDefined then Vector(single(json, "array", depth, budget))
                else
                  json
                    .at("const")
                    .map(c => Vector("const " + JsonText.write(c, max = MaxConst)))
                    .getOrElse(Vector("any"))
              val nullable = json.flag("nullable") && !labels.contains("null")
              (if nullable then labels :+ "null" else labels).mkString("|")
            }

  /** `type` as a list: a 3.0 string or a 3.1 array of strings. */
  private[openapi] def typeNames(json: ujson.Value): Vector[String] = json.at("type") match
    case Some(ujson.Str(t)) => Vector(t)
    case Some(a: ujson.Arr) => a.value.toVector.flatMap(_.strOpt)
    case _                  => Vector.empty

  private def single(json: ujson.Value, tpe: String, depth: Int, budget: Budget): String = tpe match
    case "null"   => "null"
    case "array"  => json.at("items").fold("array")(items => s"array<${label(items, depth + 1, budget)}>")
    case "object" =>
      json.at("additionalProperties") match
        case Some(ap: ujson.Obj) if json.at("properties").isEmpty => s"map<${label(ap, depth + 1, budget)}>"
        case _                                                    => "object"
    case other => json.textAt("format").fold(other)(f => s"$other($f)")

  private def composition(json: ujson.Value, depth: Int, budget: Budget): Option[String] =
    def members(key: String) = json.arrAt(key).map(label(_, depth + 1, budget))
    if json.arrAt("oneOf").nonEmpty then Some(s"oneOf<${members("oneOf").mkString("|")}>")
    else if json.arrAt("anyOf").nonEmpty then Some(s"anyOf<${members("anyOf").mkString("|")}>")
    else
      members("allOf") match
        case Vector()    => None
        case Vector(one) => Some(one)
        case several     => Some(s"allOf<${several.mkString("&")}>")
