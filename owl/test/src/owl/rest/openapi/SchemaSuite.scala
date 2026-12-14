// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

class SchemaSuite extends munit.FunSuite:
  private def label(json: String): String = Schema(Refs.resolve(ujson.read(json))).typeLabel

  /** Resolves `#/defs/<name>` inside a small document and labels `use`. */
  private def labelUse(use: String, defs: String): String =
    Schema(Refs.resolve(ujson.read(s"""{"use": $use, "defs": {$defs}}"""))("use")).typeLabel

  test("primitive types, with format"):
    assertEquals(label("""{"type": "string"}"""), "string")
    assertEquals(label("""{"type": "integer", "format": "int64"}"""), "integer(int64)")
    assertEquals(label("""{"type": "string", "format": "date-time"}"""), "string(date-time)")
    assertEquals(label("""{"type": "boolean"}"""), "boolean")
    assertEquals(label("""{"type": "file"}"""), "file")

  test("objects, maps and schemas without a type"):
    assertEquals(label("""{"type": "object", "properties": {"a": {"type": "string"}}}"""), "object")
    assertEquals(label("""{"properties": {"a": {"type": "string"}}}"""), "object")
    assertEquals(label("""{"type": "object", "additionalProperties": {"type": "integer"}}"""), "map<integer>")
    assertEquals(label("""{}"""), "any")
    assertEquals(label("""{"description": "anything"}"""), "any")
    assertEquals(Schema(ujson.True).typeLabel, "any")

  test("arrays show their item type"):
    assertEquals(label("""{"type": "array", "items": {"type": "string"}}"""), "array<string>")
    assertEquals(label("""{"type": "array"}"""), "array")
    assertEquals(label("""{"items": {"type": "number"}}"""), "array<number>")
    assertEquals(
      labelUse("""{"type": "array", "items": {"$ref": "#/defs/Pet"}}""", """"Pet": {"type": "object"}"""),
      "array<Pet>"
    )
    assertEquals(
      label("""{"type": "array", "items": {"type": "array", "items": {"type": "integer"}}}"""),
      "array<array<integer>>"
    )

  test("a referenced object shows its component name, a referenced primitive its type"):
    assertEquals(labelUse("""{"$ref": "#/defs/Pet"}""", """"Pet": {"type": "object"}"""), "Pet")
    assertEquals(labelUse("""{"$ref": "#/defs/Pet"}""", """"Pet": {"properties": {}}"""), "Pet")
    assertEquals(
      labelUse("""{"$ref": "#/defs/Id"}""", """"Id": {"type": "string", "format": "uuid"}"""),
      "string(uuid)"
    )
    assertEquals(
      labelUse(
        """{"$ref": "#/defs/Pets"}""",
        """"Pets": {"type": "array", "items": {"$ref": "#/defs/Pet"}}, "Pet": {"type": "object"}"""
      ),
      "array<Pet>"
    )

  test("3.1 type arrays and 3.0 nullable"):
    assertEquals(label("""{"type": ["string", "null"]}"""), "string|null")
    assertEquals(label("""{"type": ["integer", "null"], "format": "int32"}"""), "integer(int32)|null")
    assertEquals(label("""{"type": "string", "nullable": true}"""), "string|null")
    assertEquals(label("""{"type": ["string", "null"], "nullable": true}"""), "string|null")
    assertEquals(label("""{"type": ["array", "null"], "items": {"type": "string"}}"""), "array<string>|null")

  test("const without a type"):
    assertEquals(label("""{"const": "dog"}"""), "const \"dog\"")
    assertEquals(label("""{"const": 3}"""), "const 3")

  test("compositions"):
    val defs = """"Cat": {"type": "object"}, "Dog": {"type": "object"}"""
    assertEquals(labelUse("""{"oneOf": [{"$ref": "#/defs/Cat"}, {"$ref": "#/defs/Dog"}]}""", defs), "oneOf<Cat|Dog>")
    assertEquals(label("""{"anyOf": [{"type": "string"}, {"type": "integer"}]}"""), "anyOf<string|integer>")
    assertEquals(labelUse("""{"allOf": [{"$ref": "#/defs/Cat"}], "description": "wrapped"}""", defs), "Cat")
    assertEquals(labelUse("""{"allOf": [{"$ref": "#/defs/Cat"}, {"$ref": "#/defs/Dog"}]}""", defs), "allOf<Cat&Dog>")
    assertEquals(
      labelUse("""{"$ref": "#/defs/Pet"}""", s""""Pet": {"oneOf": [{"$$ref": "#/defs/Cat"}]}, $defs"""),
      "Pet"
    )

  test("unresolved and cyclic refs"):
    val ext = Schema(Refs.resolve(ujson.read("""{"$ref": "other.yaml#/X"}""")))
    assertEquals(ext.typeLabel, "unresolved: other.yaml#/X")
    assert(ext.isUnresolved)
    assert(!ext.isCyclic)
    assertEquals(
      label("""{"type": "array", "items": {"$ref": "other.yaml#/components/schemas/Pet"}}"""),
      "array<unresolved: other.yaml#/components/schemas/Pet>"
    )
    val node = Refs.resolve(
      ujson.read(
        """{"use": {"$ref": "#/defs/Node"}, "defs": {"Node": {"type": "object", "properties": {"next": {"$ref": "#/defs/Node"}}}}}"""
      )
    )("use")
    val next = Schema(node("properties")("next"))
    assert(next.isCyclic)
    assert(!next.isUnresolved)
    assertEquals(next.typeLabel, "Node")
    assertEquals(Schema(node).refName, Some("Node"))
    assertEquals(Schema(node).typeLabel, "Node")

  test("deeply nested labels are cut short"):
    val deep = (1 to 8).foldLeft("""{"type": "string"}""")((inner, _) => s"""{"type": "array", "items": $inner}""")
    assertEquals(label(deep), "array<array<array<array<array<…>>>>>")

  test("a label of compositions that each use the one before many times stays short"):
    // L5 = [oneOf L4 x 10], L4 = [oneOf L3 x 10], ...: the shared lists carry no name, so labelling every use would
    // give 10^5 members
    val levels = (1 to 5).map(i =>
      s"\"L$i\": [${Vector.fill(10)(s"{\"oneOf\": {\"$$ref\": \"#/defs/L${i - 1}\"}}").mkString(",")}]"
    )
    val shown =
      labelUse("""{"oneOf": {"$ref": "#/defs/L5"}}""", levels.mkString(",") + """, "L0": [{"type": "string"}]""")
    assert(shown.startsWith("oneOf<oneOf<oneOf<"), shown)
    assert(shown.contains("…"), shown)
    assert(shown.length < 1000, s"${shown.length} chars")
    val const = labelUse("""{"const": {"$ref": "#/defs/C30"}}""", sharedArrays(30))
    assert(const.length < 300, s"${const.length} chars")

  /** `"C0": [1, 2]` and `"C<i>": [C<i-1>, C<i-1>]` up to `n`: small, but exponentially long when written out. */
  private def sharedArrays(n: Int): String =
    ((1 to n).map(i =>
      s"\"C$i\": [{\"$$ref\": \"#/defs/C${i - 1}\"}, {\"$$ref\": \"#/defs/C${i - 1}\"}]"
    ) :+ "\"C0\": [1, 2]")
      .mkString(",")
