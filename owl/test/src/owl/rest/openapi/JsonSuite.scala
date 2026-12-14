// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import Json.*

class JsonSuite extends munit.FunSuite:
  private val doc = ujson.Obj(
    "name" -> "petstore",
    "version" -> 1,
    "rate" -> 1.5,
    "huge" -> 1e20,
    "beta" -> true,
    "none" -> ujson.Null,
    "info" -> ujson.Obj("title" -> "Pets"),
    "tags" -> ujson.Arr("a", "b")
  )

  test("members are read from objects only"):
    assertEquals(doc.at("name"), Some(ujson.Str("petstore")))
    assertEquals(doc.at("missing"), None)
    assertEquals(ujson.Arr(1, 2).at("name"), None)
    assertEquals(ujson.Str("text").at("name"), None)
    assertEquals(doc.objAt("info"), Some(ujson.Obj("title" -> "Pets")))
    assertEquals(doc.objAt("tags"), None)
    assertEquals(doc.arrAt("tags"), Vector(ujson.Str("a"), ujson.Str("b")))
    assertEquals(doc.arrAt("info"), Vector.empty)
    assertEquals(doc.arrAt("missing"), Vector.empty)

  test("scalars are read as text: whole numbers without .0, others as written, booleans, but not null"):
    assertEquals(doc.textAt("name"), Some("petstore"))
    assertEquals(doc.textAt("version"), Some("1"))
    assertEquals(doc.textAt("rate"), Some("1.5"))
    assertEquals(doc.textAt("huge"), Some(1e20.toString))
    assertEquals(doc.textAt("beta"), Some("true"))
    assertEquals(doc.textAt("none"), None)
    assertEquals(doc.textAt("info"), None)
    assertEquals(scalarText(ujson.Num(-3)), Some("-3"))

  test("booleans and flags"):
    assertEquals(doc.boolAt("beta"), Some(true))
    assertEquals(doc.boolAt("name"), None)
    assert(doc.flag("beta"))
    assert(!doc.flag("name"))
    assert(!doc.flag("missing"))

  test("entries keep document order and are empty for anything but an object"):
    assertEquals(doc.entries.map(_._1).take(3), Vector("name", "version", "rate"))
    assertEquals(ujson.Arr(1).entries, Vector.empty)
    assertEquals(ujson.Null.entries, Vector.empty)

  test("merged keeps the base members and lets the extra ones win"):
    val base = ujson.Obj("type" -> "string", "format" -> "date")
    val result = merged(base, List("format" -> ujson.Str("date-time"), "x-ref" -> ujson.Str("#/a")))
    assertEquals(result, ujson.Obj("type" -> "string", "format" -> "date-time", "x-ref" -> "#/a"))
    assertEquals(base, ujson.Obj("type" -> "string", "format" -> "date"), "the base is unchanged")

  test("nestingWithin counts the objects and arrays around each one, ignoring brackets in strings"):
    assert(nestingWithin("""{"a": [1, {"b": []}]}""", 3))
    assert(!nestingWithin("""{"a": [1, {"b": []}]}""", 2))
    assert(nestingWithin("[[], [], []]", 1))
    assert(nestingWithin("""{"a": "[[[{", "b\\": "\"[[["}""", 0))
    assert(!nestingWithin("""{"a": "\\\\", "b": [[]]}""", 1))
    assert(nestingWithin("plain text", 0))
    assert(!nestingWithin("[" * 1000000, 1000))
