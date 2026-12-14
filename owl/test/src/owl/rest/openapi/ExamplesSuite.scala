// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

class ExamplesSuite extends munit.FunSuite:
  private def example(json: String): ujson.Value = Examples.forSchema(Schema(Refs.resolve(ujson.read(json))))

  test("stated values win: example, examples, default, const, first enum value"):
    assertEquals(example("""{"type": "string", "example": "rex", "default": "x"}"""), ujson.Str("rex"))
    assertEquals(example("""{"type": "integer", "examples": [25, 50], "default": 1}"""), ujson.Num(25))
    assertEquals(example("""{"type": "integer", "default": 20}"""), ujson.Num(20))
    assertEquals(example("""{"const": "dog"}"""), ujson.Str("dog"))
    assertEquals(example("""{"type": "string", "enum": ["available", "sold"]}"""), ujson.Str("available"))
    assertEquals(
      example("""{"type": "object", "example": {"a": 1}, "properties": {"b": {"type": "string"}}}"""),
      ujson.read("""{"a": 1}""")
    )

  test("primitive skeletons"):
    assertEquals(example("""{"type": "string", "format": "date-time"}"""), ujson.Str("string"))
    assertEquals(example("""{"type": "integer"}"""), ujson.Num(0))
    assertEquals(example("""{"type": "number"}"""), ujson.Num(0))
    assertEquals(example("""{"type": "boolean"}"""), ujson.False)
    assertEquals(example("""{"type": "null"}"""), ujson.Null)
    assertEquals(example("""{}"""), ujson.Null)
    assertEquals(example("""{"type": ["null", "integer"]}"""), ujson.Num(0))

  test("objects get all their properties in order, arrays one item"):
    val v = example("""{
      "type": "object",
      "properties": {
        "name": {"type": "string"},
        "id": {"type": "integer", "example": 7},
        "tags": {"type": "array", "items": {"type": "string"}},
        "meta": {"properties": {"ok": {"type": "boolean"}}},
        "map": {"type": "object", "additionalProperties": {"type": "integer"}}
      }
    }""")
    assertEquals(v, ujson.read("""{"name": "string", "id": 7, "tags": ["string"], "meta": {"ok": false}, "map": {}}"""))
    assertEquals(v.obj.keys.toList, List("name", "id", "tags", "meta", "map"))
    assertEquals(example("""{"type": "array"}"""), ujson.Arr())

  test("compositions: allOf merges objects, oneOf and anyOf take the first"):
    val v = example("""{"allOf": [
      {"type": "object", "properties": {"a": {"type": "string"}}},
      {"type": "object", "properties": {"b": {"type": "integer"}}}
    ], "properties": {"c": {"type": "boolean"}}}""")
    assertEquals(v, ujson.read("""{"a": "string", "b": 0, "c": false}"""))
    assertEquals(example("""{"oneOf": [{"type": "integer"}, {"type": "string"}]}"""), ujson.Num(0))
    assertEquals(example("""{"anyOf": [{"type": "string"}, {"type": "integer"}]}"""), ujson.Str("string"))

  test("allOf merges the object parts and skips parts without a type"):
    val root = Refs.resolve(ujson.read("""{
      "use": {"allOf": [{"$ref": "#/defs/Base"}, {"$ref": "#/defs/Extra"}, {"required": ["id"]}],
              "properties": {"note": {"type": "string"}}},
      "only": {"allOf": [{"required": ["id"]}], "properties": {"note": {"type": "string"}}},
      "defs": {
        "Base": {"type": "object", "properties": {"id": {"type": "integer"}}},
        "Extra": {"type": "object", "properties": {"tag": {"type": "boolean"}}}
      }
    }"""))
    assertEquals(Examples.forSchema(Schema(root("use"))), ujson.read("""{"id": 0, "tag": false, "note": "string"}"""))
    assertEquals(Examples.forSchema(Schema(root("only"))), ujson.read("""{"note": "string"}"""))

  test("oneOf and anyOf take the first variant that isn't null, merged with the own properties"):
    val root = Refs.resolve(ujson.read("""{
      "either": {"type": "object", "properties": {"a": {"type": "string"}, "b": {"type": "integer"}},
                 "anyOf": [{"required": ["a"]}, {"required": ["b"]}]},
      "shared": {"type": "object", "properties": {"id": {"type": "integer"}},
                 "oneOf": [{"$ref": "#/defs/Pet"}, {"type": "object", "properties": {"x": {"type": "string"}}}]},
      "nullable": {"oneOf": [{"type": "null"}, {"$ref": "#/defs/Pet"}]},
      "defs": {"Pet": {"type": "object", "properties": {"name": {"type": "string"}}}}
    }"""))
    assertEquals(Examples.forSchema(Schema(root("either"))), ujson.read("""{"a": "string", "b": 0}"""))
    assertEquals(Examples.forSchema(Schema(root("shared"))), ujson.read("""{"name": "string", "id": 0}"""))
    assertEquals(Examples.forSchema(Schema(root("nullable"))), ujson.read("""{"name": "string"}"""))

  test("referenced schemas are expanded"):
    val root = Refs.resolve(ujson.read("""{
      "use": {"$ref": "#/defs/Pet"},
      "defs": {
        "Pet": {"type": "object", "properties": {
          "category": {"$ref": "#/defs/Category"},
          "tags": {"type": "array", "items": {"$ref": "#/defs/Tag"}}
        }},
        "Category": {"type": "object", "properties": {"name": {"type": "string", "example": "Dogs"}}},
        "Tag": {"type": "object", "properties": {"id": {"type": "integer"}}}
      }
    }"""))
    assertEquals(
      Examples.forSchema(Schema(root("use"))),
      ujson.read("""{"category": {"name": "Dogs"}, "tags": [{"id": 0}]}""")
    )

  test("objects nest at most five levels deep"):
    val deep =
      (1 to 8).foldLeft("""{"type": "string"}""")((inner, _) => s"""{"type": "object", "properties": {"x": $inner}}""")
    assertEquals(ujson.write(example(deep)), """{"x":{"x":{"x":{"x":{"x":{}}}}}}""")
    val arrays = (1 to 8).foldLeft("""{"type": "integer"}""")((inner, _) => s"""{"type": "array", "items": $inner}""")
    assertEquals(ujson.write(example(arrays)), "[[[[[[]]]]]]")

  test("cycles, unresolved refs and schemas met again inside themselves give null"):
    val root = Refs.resolve(ujson.read("""{
      "use": {"$ref": "#/defs/Node"},
      "ext": {"type": "object", "properties": {"p": {"$ref": "other.yaml#/Pet"}}},
      "defs": {"Node": {"type": "object", "properties": {
        "value": {"type": "string"},
        "next": {"$ref": "#/defs/Node"},
        "kids": {"type": "array", "items": {"$ref": "#/defs/Node"}}
      }}}
    }"""))
    assertEquals(
      Examples.forSchema(Schema(root("use"))),
      ujson.read("""{"value": "string", "next": null, "kids": [null]}""")
    )
    assertEquals(Examples.forSchema(Schema(root("ext"))), ujson.read("""{"p": null}"""))
    // mutual recursion: the resolver expands A once and cuts it at the B inside it, wherever A is used
    val pair = Refs.resolve(ujson.read("""{"defs": {
      "A": {"type": "object", "properties": {"name": {"type": "string"}, "b": {"$ref": "#/defs/B"}}},
      "B": {"type": "object", "properties": {"count": {"type": "integer"}, "a": {"$ref": "#/defs/A"}}}
    }}"""))
    val a = pair("defs")("B")("properties")("a")
    assertEquals(a("properties")("b")(Refs.CyclicKey), ujson.True)
    assertEquals(Examples.forSchema(Schema(a)), ujson.read("""{"name": "string", "b": null}"""))
    // a schema inlined one level further than the cut: the name guard stops at the repeated A
    val nested = ujson.read(s"""{"${Refs.SourceKey}": "#/defs/A", "type": "object", "properties": {
      "name": {"type": "string"},
      "b": {"${Refs.SourceKey}": "#/defs/B", "type": "object", "properties": {
        "count": {"type": "integer"},
        "a": {"${Refs.SourceKey}": "#/defs/A", "type": "object", "properties": {"name": {"type": "string"}}}
      }}
    }}""")
    assertEquals(Examples.forSchema(Schema(nested)), ujson.read("""{"name": "string", "b": {"count": 0, "a": null}}"""))

  test("a skeleton of schemas that each use the one before twice stays bounded"):
    // S40 = allOf [S39, S39], S39 = allOf [S38, S38], ...: building every use would take 2^40 steps
    val levels = (1 to 40).map(i =>
      s"\"S$i\": {\"allOf\": [{\"$$ref\": \"#/defs/S${i - 1}\"}, {\"$$ref\": \"#/defs/S${i - 1}\"}]}"
    )
    val root = Refs.resolve(ujson.read(s"""{"use": {"$$ref": "#/defs/S40"}, "defs": {${levels.mkString(",")},
      "S0": {"type": "object", "properties": {"a": {"type": "string"}}}}}"""))
    assertEquals(Examples.forSchema(Schema(root("use"))), ujson.Obj("a" -> "string"))

  test("declared gives only what a schema states, for an array what its items state, never a skeleton"):
    def declared(json: String) = Examples.declared(Schema(Refs.resolve(ujson.read(json))))
    assertEquals(declared("""{"type": "integer", "default": 20}"""), Some(ujson.Num(20)))
    assertEquals(declared("""{"type": "string", "enum": ["a", "b"]}"""), Some(ujson.Str("a")))
    assertEquals(declared("""{"type": "string"}"""), None)
    assertEquals(
      declared("""{"type": "array", "items": {"type": "string", "default": "available"}}"""),
      Some(ujson.Arr("available"))
    )
    assertEquals(declared("""{"items": {"example": 3}}"""), Some(ujson.Arr(3)))
    assertEquals(declared("""{"type": "array", "items": {"type": "string"}}"""), None)
    assertEquals(declared("""{"type": "object", "properties": {"a": {"type": "string", "example": "x"}}}"""), None)
    assertEquals(declared("""{"$ref": "other.yaml#/X"}"""), None)
