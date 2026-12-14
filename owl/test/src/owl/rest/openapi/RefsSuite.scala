// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

class RefsSuite extends munit.FunSuite:
  private def ref(r: String): ujson.Obj = ujson.Obj("$ref" -> ujson.Str(r))

  test("an internal ref is inlined and remembers where it came from"):
    val root = ujson.read("""{
      "use": {"$ref": "#/components/schemas/Pet"},
      "components": {"schemas": {"Pet": {"type": "object", "properties": {"name": {"type": "string"}}}}}
    }""")
    val out = Refs.resolve(root)
    assertEquals(out("use")("type"), ujson.Str("object"))
    assertEquals(out("use")("properties")("name")("type"), ujson.Str("string"))
    assertEquals(out("use")(Refs.SourceKey), ujson.Str("#/components/schemas/Pet"))
    assertEquals(root("use"), ref("#/components/schemas/Pet"), "the input is not changed")

  test("refs inside the target and chains of refs are resolved"):
    val root = ujson.read("""{
      "use": {"$ref": "#/defs/Alias"},
      "defs": {
        "Alias": {"$ref": "#/defs/List"},
        "List": {"type": "array", "items": {"$ref": "#/defs/Item"}},
        "Item": {"type": "integer"}
      }
    }""")
    val out = Refs.resolve(root)
    assertEquals(out("use")("items")("type"), ujson.Str("integer"))
    assertEquals(out("use")(Refs.SourceKey), ujson.Str("#/defs/Alias"))
    assertEquals(out("use")("items")(Refs.SourceKey), ujson.Str("#/defs/Item"))

  test("JSON pointer tokens are unescaped: ~1, ~0 and percent escapes"):
    val root = ujson.read("""{
      "paths": {"/pets/{id}": {"get": {"summary": "one"}}},
      "odd": {"a~b": 1, "c/d": 2},
      "list": [10, 20, 30]
    }""")
    assertEquals(Refs.lookup(root, "#/paths/~1pets~1{id}/get/summary"), Some(ujson.Str("one")))
    assertEquals(Refs.lookup(root, "#/paths/~1pets~1%7Bid%7D/get/summary"), Some(ujson.Str("one")))
    assertEquals(Refs.lookup(root, "#/odd/a~0b"), Some(ujson.Num(1)))
    assertEquals(Refs.lookup(root, "#/odd/c~1d"), Some(ujson.Num(2)))
    assertEquals(Refs.lookup(root, "#/list/2"), Some(ujson.Num(30)))
    assertEquals(Refs.lookup(root, "#/list/3"), None)
    assertEquals(Refs.lookup(root, "#/nope"), None)
    assertEquals(Refs.lookup(root, "#"), Some(root))
    assertEquals(Refs.lookup(root, "other.json#/odd"), None)
    assertEquals(Refs.unescape("~01%C3%A4~1"), "~1ä/")

  test("ref names are the last pointer token"):
    assertEquals(Refs.name("#/components/schemas/Pet"), "Pet")
    assertEquals(Refs.name("#/definitions/a~1b"), "a/b")
    assertEquals(Refs.name("other.yaml#/X"), "X")
    assertEquals(Refs.name("#"), "#")

  test("sibling keys next to $ref are merged over the target"):
    val root = ujson.read("""{
      "use": {"$ref": "#/defs/Pet", "description": "override", "nullable": true},
      "defs": {"Pet": {"type": "object", "description": "a pet"}}
    }""")
    val out = Refs.resolve(root)
    assertEquals(out("use")("description"), ujson.Str("override"))
    assertEquals(out("use")("nullable"), ujson.True)
    assertEquals(out("use")("type"), ujson.Str("object"))
    assertEquals(out("defs")("Pet")("description"), ujson.Str("a pet"))

  test("external refs are kept and marked unresolved, with their siblings"):
    val root = ujson.read("""{"a": {"$ref": "other.yaml#/X", "description": "d"}, "b": {"$ref": "https://h/s.json"}}""")
    val out = Refs.resolve(root)
    assertEquals(
      out("a"),
      ujson.Obj("$ref" -> ujson.Str("other.yaml#/X"), Refs.UnresolvedKey -> ujson.True, "description" -> ujson.Str("d"))
    )
    assertEquals(out("b"), ujson.Obj("$ref" -> ujson.Str("https://h/s.json"), Refs.UnresolvedKey -> ujson.True))

  test("a dangling internal ref is marked unresolved"):
    val out = Refs.resolve(ujson.Obj("a" -> ref("#/missing/thing")))
    assertEquals(out("a"), ujson.Obj("$ref" -> ujson.Str("#/missing/thing"), Refs.UnresolvedKey -> ujson.True))

  test("a self-referencing schema terminates with a cyclic marker"):
    val root = ujson.read("""{
      "use": {"$ref": "#/defs/Node"},
      "defs": {"Node": {"type": "object", "properties": {
        "next": {"$ref": "#/defs/Node"},
        "kids": {"type": "array", "items": {"$ref": "#/defs/Node"}}
      }}}
    }""")
    val out = Refs.resolve(root)
    val node = out("use")
    assertEquals(
      node("properties")("next"),
      ujson.Obj("$ref" -> ujson.Str("#/defs/Node"), Refs.CyclicKey -> ujson.True)
    )
    assertEquals(node("properties")("kids")("items")(Refs.CyclicKey), ujson.True)

  test("mutually recursive schemas terminate"):
    val root = ujson.read("""{
      "use": {"$ref": "#/defs/A"},
      "defs": {
        "A": {"properties": {"b": {"$ref": "#/defs/B"}}},
        "B": {"properties": {"a": {"$ref": "#/defs/A"}}}
      }
    }""")
    val out = Refs.resolve(root)
    assertEquals(out("use")("properties")("b")(Refs.SourceKey), ujson.Str("#/defs/B"))
    assertEquals(out("use")("properties")("b")("properties")("a")(Refs.CyclicKey), ujson.True)
    // the component definitions themselves are resolved as well and stay finite
    assert(ujson.write(out("defs")).length < 2000)

  test("a ref to the whole document is cut as a cycle"):
    val out = Refs.resolve(ujson.Obj("self" -> ref("#"), "n" -> ujson.Num(1)))
    assertEquals(out("self")("n"), ujson.Num(1))
    assertEquals(out("self")("self")(Refs.CyclicKey), ujson.True)

  test("a $ref member that is not a string is an ordinary property"):
    val root = ujson.read("""{"properties": {"$ref": {"type": "string"}}}""")
    assertEquals(Refs.resolve(root), root)

  test("a schema used many times is resolved once and shared"):
    val uses = (1 to 50).map(i => s"\"u$i\": {\"$$ref\": \"#/defs/P\"}").mkString(",")
    val root = ujson.read(
      s"""{$uses, "defs": {"P": {"type": "object", "properties": {"q": {"$$ref": "#/defs/Q"}}}, "Q": {"type": "string"}}}"""
    )
    val out = Refs.resolve(root)
    assert(out("u1") eq out("u50"))
    assertEquals(out("u7")("properties")("q")("type"), ujson.Str("string"))

  test("a deep DAG of refs is resolved without blowing up"):
    // L0 refers to L1 twice, L1 to L2 twice, ...: without sharing this would inline 2^30 copies
    val levels = (0 until 30).map(i =>
      s"\"L$i\": {\"properties\": {\"a\": {\"$$ref\": \"#/defs/L${i + 1}\"}, \"b\": {\"$$ref\": \"#/defs/L${i + 1}\"}}}"
    )
    val root =
      ujson.read(s"""{"use": {"$$ref": "#/defs/L0"}, "defs": {${levels.mkString(",")}, "L30": {"type": "string"}}}""")
    val out = Refs.resolve(root)
    assertEquals(out("use")("properties")("b")("properties")("a")(Refs.SourceKey), ujson.Str("#/defs/L2"))

  test("a shared expansion counts its full depth at every use, so it can't nest past MaxDepth"):
    // S9 is 300 levels deep, S8 is 300 levels and then S9, ...: each schema alone is shallow where it is first met,
    // but inlined they are 3000 levels deep
    def nested(levels: Int, inner: String): String = "{\"a\": " * levels + inner + "}" * levels
    val defs = (9 to 0 by -1).map { i =>
      val inner = if i == 9 then "{\"type\": \"string\"}" else s"{\"$$ref\": \"#/defs/S${i + 1}\"}"
      s"\"S$i\": ${nested(300, inner)}"
    }
    val root = ujson.read(s"""{"defs": {${defs.mkString(",")}}, "use": {"$$ref": "#/defs/S0"}}""")
    intercept[Json.TooDeep](Refs.resolve(root))
    // within the limit, a shared expansion is still used as it is
    val shallow = ujson.read(s"""{"defs": {${defs.take(3).mkString(",")}}, "use": {"$$ref": "#/defs/S7"}}""")
    val out = Refs.resolve(shallow)
    def s8(s7: ujson.Value) = (1 to 300).foldLeft(s7)((node, _) => node("a"))
    assertEquals(s8(out("use"))(Refs.SourceKey), ujson.Str("#/defs/S8"))
    assert(s8(out("use")) eq s8(out("defs")("S7")))

  test("a group of schemas that all refer to each other is expanded once per schema"):
    // every simple path through the group would be 9! paths: each schema must be expanded once and shared
    val names = (0 until 9).map(i => s"S$i")
    val defs = names.map { n =>
      val props = names.filter(_ != n).map(m => s"\"$m\": {\"$$ref\": \"#/defs/$m\"}").mkString(",")
      s"\"$n\": {\"type\": \"object\", \"properties\": {$props}}"
    }
    val root = ujson.read(s"""{"use": {"$$ref": "#/defs/S0"}, "defs": {${defs.mkString(",")}}}""")
    val out = Refs.resolve(root)
    val s0 = out("use")
    assertEquals(s0("properties")("S1")(Refs.SourceKey), ujson.Str("#/defs/S1"))
    assertEquals(s0("properties")("S1")("properties")("S0")(Refs.CyclicKey), ujson.True)
    // the definitions share the expansions met first, so each ref is the same value wherever it is used
    assert(out("defs")("S0")("properties")("S1") eq s0("properties")("S1"))
    assert(s0("properties")("S2") eq s0("properties")("S1")("properties")("S2"))
