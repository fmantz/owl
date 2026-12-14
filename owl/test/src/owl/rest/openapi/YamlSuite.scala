// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

class YamlSuite extends munit.FunSuite:
  private def yaml(text: String): ujson.Value = Yaml.toJson(text).fold(fail(_), identity)

  test("scalars map by their resolved tag"):
    val v = yaml("""|int: 42
                    |neg: -7
                    |plus: +3
                    |hex: 0x1F
                    |oct: 0o17
                    |float: 1.5
                    |exp: 1e3
                    |yes: true
                    |no: False
                    |nothing: null
                    |tilde: ~
                    |empty:
                    |text: hello world
                    |quoted: "42"
                    |single: 'true'
                    |version: 1.0.7
                    |""".stripMargin)
    assertEquals(
      v,
      ujson.Obj(
        "int" -> ujson.Num(42),
        "neg" -> ujson.Num(-7),
        "plus" -> ujson.Num(3),
        "hex" -> ujson.Num(31),
        "oct" -> ujson.Num(15),
        "float" -> ujson.Num(1.5),
        "exp" -> ujson.Num(1000),
        "yes" -> ujson.True,
        "no" -> ujson.False,
        "nothing" -> ujson.Null,
        "tilde" -> ujson.Null,
        "empty" -> ujson.Null,
        "text" -> ujson.Str("hello world"),
        "quoted" -> ujson.Str("42"),
        "single" -> ujson.Str("true"),
        "version" -> ujson.Str("1.0.7")
      )
    )

  test("ints a Double cannot hold exactly, infinity and NaN stay strings"):
    val v = yaml("big: 123456789012345678901\nedge: 9007199254740993\nsafe: 9007199254740992\ninf: .inf\nnan: .nan\n")
    assertEquals(v("big"), ujson.Str("123456789012345678901"))
    assertEquals(v("edge"), ujson.Str("9007199254740993"))
    assertEquals(v("safe"), ujson.Num(9007199254740992d))
    assertEquals(v("inf"), ujson.Str(".inf"))
    assertEquals(v("nan"), ujson.Str(".nan"))

  test("the spec version, info.title and info.version stay strings as written"):
    val v = yaml("""|openapi: 3.0
                    |swagger: 2.0
                    |info:
                    |  title: 2024
                    |  version: 1.10
                    |  x-n: 1.0
                    |example: {version: 1.0}
                    |list: [{info: {version: 1.0}}]
                    |none: {info: {version: }}
                    |""".stripMargin)
    assertEquals(v("openapi"), ujson.Str("3.0"))
    assertEquals(v("swagger"), ujson.Str("2.0"))
    assertEquals(v("info")("title"), ujson.Str("2024"))
    assertEquals(v("info")("version"), ujson.Str("1.10"))
    assertEquals(v("info")("x-n"), ujson.Num(1.0))
    assertEquals(v("example")("version"), ujson.Num(1.0))
    assertEquals(v("list")(0)("info")("version"), ujson.Num(1.0))
    assertEquals(v("none")("info")("version"), ujson.Null)

  test("int and bool mapping keys become strings"):
    val v = yaml("responses:\n  200:\n    description: OK\n  404: Not found\n  true: yes-key\n")
    assertEquals(v("responses").obj.keys.toList, List("200", "404", "true"))
    assertEquals(v("responses")("200")("description"), ujson.Str("OK"))
    assertEquals(v("responses")("404"), ujson.Str("Not found"))

  test("mapping entries keep document order"):
    val keys = List("zeta", "alpha", "mu", "beta", "omega", "gamma", "delta", "epsilon", "kappa", "lambda")
    val v = yaml(keys.zipWithIndex.map((k, i) => s"$k: $i").mkString("\n"))
    assertEquals(v.obj.keys.toList, keys)
    assertEquals(v.obj.values.toList, keys.indices.map(i => ujson.Num(i)).toList)

  test("sequences, flow collections and nesting"):
    val v = yaml("""|tags: [pet, store]
                    |flow: {a: 1, b: [x, y]}
                    |list:
                    |  - name: one
                    |    n: 1
                    |  - - nested
                    |""".stripMargin)
    assertEquals(v("tags"), ujson.Arr("pet", "store"))
    assertEquals(v("flow"), ujson.Obj("a" -> ujson.Num(1), "b" -> ujson.Arr("x", "y")))
    assertEquals(v("list")(0), ujson.Obj("name" -> ujson.Str("one"), "n" -> ujson.Num(1)))
    assertEquals(v("list")(1), ujson.Arr("nested"))

  test("block scalars"):
    val v = yaml(
      "literal: |\n  line one\n  line two\nfolded: >\n  folded\n  text\n\n  new paragraph\nkeep: |+\n  kept\n\nstrip: >-\n  stripped\n"
    )
    assertEquals(v("literal"), ujson.Str("line one\nline two\n"))
    assertEquals(v("folded"), ujson.Str("folded text\nnew paragraph\n"))
    assertEquals(v("keep"), ujson.Str("kept\n\n"))
    assertEquals(v("strip"), ujson.Str("stripped"))

  test("backslashes and line breaks survive in every scalar style"):
    val v = yaml(
      List(
        """plain: ^\d+\\n$""",
        """multi: first""",
        """  second""",
        "",
        """  third""",
        """single: 'C:\new\path'""",
        """double: "tab\there \u00e9 \"q\" back\\slash\x41\U0001F600 \z"""",
        """literal: |""",
        """  a\nb\\c""",
        """folded: >""",
        """  x\ty""",
        """anchored: &a "1\t2"""",
        """tagged: !!str "3\n4"""",
        """alias: *a""",
        """"quoted\tkey": 1""",
        """plain\key: 2"""
      ).mkString("\n")
    )
    assertEquals(v("plain"), ujson.Str("^\\d+\\\\n$"))
    assertEquals(v("multi"), ujson.Str("first second\nthird"))
    assertEquals(v("single"), ujson.Str("C:\\new\\path"))
    assertEquals(v("double"), ujson.Str("tab\there \u00e9 \"q\" back\\slashA\uD83D\uDE00 \\z"))
    assertEquals(v("literal"), ujson.Str("a\\nb\\\\c\n"))
    assertEquals(v("folded"), ujson.Str("x\\ty\n"))
    assertEquals(v("anchored"), ujson.Str("1\t2"))
    assertEquals(v("tagged"), ujson.Str("3\n4"))
    assertEquals(v("alias"), ujson.Str("1\t2"))
    assertEquals(v("quoted\tkey"), ujson.Num(1))
    assertEquals(v("plain\\key"), ujson.Num(2))

  test("double-quoted scalars know every YAML escape and keep broken ones as written"):
    val v = yaml(
      List(
        """named: "\0\a\b\t\n\v\f\r\e\ \/\\\N\_\L\P"""",
        """broken: "\q \xZZ \u12 \U00110000 end"""",
        """short: "\x4""""
      ).mkString("\n")
    )
    val named = List(0, 7, 8, 9, 10, 11, 12, 13, 27, 32, 47, 92, 0x85, 0xa0, 0x2028, 0x2029).map(_.toChar).mkString
    assertEquals(v("named"), ujson.Str(named))
    assertEquals(v("broken"), ujson.Str("""\q \xZZ \u12 \U00110000 end"""))
    assertEquals(v("short"), ujson.Str("""\x4"""))

  test("a double-quoted scalar may end in an escaped backslash, the lines after it stay"):
    // scala-yaml 0.3.3 alone reads "x\\" as an unterminated scalar that swallows the rest of the document
    val v = yaml(
      List(
        """trailing: "x\\"""",
        """after: 1""",
        """flow: ["\\", "\\\\", "\\\"", z]""",
        """plain: a\\b""",
        """single: 'c\\d'""",
        """"key\\": 2"""
      ).mkString("\n")
    )
    assertEquals(v("trailing"), ujson.Str("x\\"))
    assertEquals(v("after"), ujson.Num(1))
    assertEquals(v("flow"), ujson.Arr("\\", "\\\\", "\\\"", "z"))
    assertEquals(v("plain"), ujson.Str("a\\\\b"))
    assertEquals(v("single"), ujson.Str("c\\\\d"))
    assertEquals(v("key\\"), ujson.Num(2))
    val taken = 0xe000.toChar.toString
    assertEquals(yaml(s"a: \"$taken\\\\\"\nb: 1\n"), ujson.Obj("a" -> (taken + "\\"), "b" -> 1))

  test("anchors and aliases are expanded"):
    val v = yaml("base: &b\n  type: string\ncopy: *b\n")
    assertEquals(v("copy"), ujson.Obj("type" -> ujson.Str("string")))

  private val tooLarge = Left("invalid YAML: too large after expanding aliases")

  /** `levels` lines, each a sequence of nine aliases of the one before. */
  private def laughs(levels: Int): String =
    (1 to levels)
      .map(i => s"l$i: &l$i [${Vector.fill(9)(if i == 1 then "x" else s"*l${i - 1}").mkString(",")}]")
      .mkString("\n")

  test("aliases that expand past the limit are rejected"):
    assertEquals(Yaml.toJson(laughs(30)), tooLarge)

  test("aliases of a long scalar are paid for by its length"):
    val long = "x" * 100000 + "\\ty"
    assertEquals(Yaml.toJson(s"a: &a \"$long\"\nb: [${Vector.fill(100)("*a").mkString(",")}]\n"), tooLarge)

  test("aliases used as keys are paid for by the length of the key"):
    val lines = (1 to 100).map(i => s"k$i: &k$i {*k${i - 1} : 1}")
    assertEquals(Yaml.toJson(("k0: &k0 [x]" +: lines).mkString("\n")), tooLarge)

  test("an alias used as a key counts towards the nesting limit"):
    def nested(n: Int, inner: String) = "[" * n + inner + "]" * n
    val doc = s"a: &a ${nested(900, "")}\nb: ${nested(200, "{*a : 1}")}\n"
    assertEquals(Yaml.toJson(doc), Left("invalid YAML: nested deeper than 1000 levels"))

  test("aliases within the limit are expanded, and a long document without any is not limited"):
    assertEquals(yaml(laughs(5))("l5")(8)(8)(8)(8)(8), ujson.Str("x"))
    val long = "x" * (Yaml.MaxExpansion + 1)
    assertEquals(yaml(s"a: $long\n"), ujson.Obj("a" -> long))

  test("a top-level scalar or sequence is returned as is"):
    assertEquals(yaml("just text"), ujson.Str("just text"))
    assertEquals(yaml("- 1\n- 2\n"), ujson.Arr(ujson.Num(1), ujson.Num(2)))

  test("invalid YAML is a one-line error"):
    val err = Yaml.toJson("a: [1, 2\nb: c: d\n").swap.getOrElse(fail("accepted invalid YAML"))
    assert(err.startsWith("invalid YAML: "), err)
    assert(!err.contains("\n"), err)

  test("a document nested too deeply is rejected"):
    def nested(n: Int) = s"a: ${"[" * n}${"]" * n}\n"
    assertEquals(Yaml.toJson(nested(1100)), Left("invalid YAML: nested deeper than 1000 levels"))
    assert(Yaml.toJson(nested(900)).isRight)
