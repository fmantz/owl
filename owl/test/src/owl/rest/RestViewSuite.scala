// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.openapi.{ApiSpec, Endpoint, SpecVersion}
import owl.ui.Key
import owl.ui.widgets.ListCursor

class RestViewSuite extends munit.FunSuite:
  private def op(method: String, path: String, tags: String*): Endpoint =
    Endpoint(method, path, tags.toVector, Some(s"$method $path"), None, None, Vector.empty, None, Vector.empty)

  private def spec(ops: Endpoint*): ApiSpec =
    ApiSpec(SpecVersion.OpenApi30, "Test", "1", None, Vector.empty, ops.toVector, None)

  private val list = op("GET", "/a", "a")
  private val both = op("POST", "/b", "b", "a")
  private val untagged = op("GET", "/c")
  private val other = op("DELETE", "/d", "b")

  /** Tag a: list, both; tag b: both, other; default: untagged. */
  private val rows = RestView.treeRows(spec(list, both, untagged, other))

  private def show(rows: Vector[TreeRow]): Vector[String] = rows.map:
    case TreeRow.Tag(name) => s"# $name"
    case TreeRow.Op(e)     => s"${e.method} ${e.path}"

  test("the tree groups the endpoints by tag in order of appearance, untagged ones under default"):
    assertEquals(show(rows), Vector("# a", "GET /a", "POST /b", "# b", "POST /b", "DELETE /d", "# default", "GET /c"))
    assertEquals(RestView.treeRows(spec()), Vector.empty)

  test("the tree of the open spec is grouped once, not on every key and frame"):
    val open = DiscoveredSpec("localhost", 8080, "http://localhost:8080/openapi.json", "Test", "1", spec(list, both))
    val s = RestState(Target.default, open = Some(open))
    assert(s.treeRows eq s.treeRows)
    assert(s.copy(tree = ListCursor(2, 0)).treeRows eq s.treeRows, "moving the cursor keeps the rows")
    assertEquals(show(s.treeRows), Vector("# a", "GET /a", "POST /b", "# b", "POST /b"))

  test("the selection skips the tag headings in the direction of the move"):
    def move(c: ListCursor, keys: Key*) = keys.foldLeft(c)((cur, k) => RestView.moveTree(rows, cur, k, 3))
    val first = RestView.firstOp(rows, 3)
    assertEquals(first, ListCursor(1, 0))
    assertEquals(move(first, Key.Up), ListCursor(1, 0), "nothing above the first endpoint")
    assertEquals(move(first, Key.Down).selected, 2)
    assertEquals(move(first, Key.Down, Key.Down), ListCursor(4, 2), "over the heading of b, which stays in view")
    assertEquals(move(first, Key.Down, Key.Down, Key.Up).selected, 2)
    assertEquals(move(first, Key.End), ListCursor(7, 5))
    assertEquals(move(first, Key.End, Key.Home), ListCursor(1, 0))
    assertEquals(move(first, Key.PageDown).selected, 4)
    assertEquals(move(first, Key.End, Key.PageUp).selected, 4)
    assertEquals(
      RestView.moveTree(rows, first, Key.PageDown, 2).selected,
      4,
      "a page down from 1 lands on the heading of b and goes on to its first endpoint"
    )
    assertEquals(RestView.moveTree(Vector.empty, ListCursor(), Key.Down, 3), ListCursor())

  test("the view shows the tag heading above the first endpoint of a tag"):
    assertEquals(RestView.fitTree(ListCursor(4, 4), rows, 3), ListCursor(4, 3))
    assertEquals(RestView.fitTree(ListCursor(5, 5), rows, 3), ListCursor(5, 5), "not the first endpoint of b")
    assertEquals(RestView.fitTree(ListCursor(4, 4), rows, 1), ListCursor(4, 4), "a one-row view shows the endpoint")

  test("snap finds the nearest endpoint, first in the given direction"):
    assertEquals(RestView.snap(rows, 3, 1), 4)
    assertEquals(RestView.snap(rows, 3, -1), 2)
    assertEquals(RestView.snap(rows, 0, -1), 1)
    assertEquals(RestView.snap(rows, 2, 1), 2)

  test("method badges are padded to six cells, longer methods kept whole"):
    assertEquals(RestView.badge("GET"), "GET   ")
    assertEquals(RestView.badge("DELETE"), "DELETE")
    assertEquals(RestView.badge("OPTIONS"), "OPTIONS")
    assertEquals(RestView.endpointSpans(list).map(_.text), Vector("GET   ", " /a", "  GET /a"))
    val noSummary = list.copy(summary = Some("  \n "))
    assertEquals(RestView.endpointSpans(noSummary).map(_.text), Vector("GET   ", " /a"))

  test("oneLine collapses white space and makes at most max chars"):
    assertEquals(RestView.oneLine("  a \n b\t\r\n c  "), "a b c")
    assertEquals(RestView.oneLine(" \n "), "")
    assertEquals(RestView.oneLine("a  b c", 3), "a b")
    assertEquals(RestView.oneLine("{\n  \"k\": \"" + "x" * 5_000_000 + "\"\n}", 9), "{ \"k\": \"x")

  test("the base URL is the first server, with the number of others"):
    assertEquals(RestView.baseUrl(spec()), "none")
    assertEquals(RestView.baseUrl(spec().copy(servers = Vector("http://a/v1"))), "http://a/v1")
    assertEquals(
      RestView.baseUrl(spec().copy(servers = Vector("http://a", "http://b", "http://c"))),
      "http://a (+2 more)"
    )
