// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.ExportTarget.Outcome
import owl.testkit.TempDirs.withTempDir

class ExportTargetSuite extends munit.FunSuite:
  private val cwd = os.root / "home" / "me" / "work"

  private def resolve(name: String) = ExportTarget.resolve(cwd, name)

  /** A sink whose every call fails. */
  private object Broken extends ExportSink:
    def exists(path: os.Path): Boolean = throw RuntimeException("stat failed")
    def write(path: os.Path, replace: Boolean, content: java.io.Writer => Unit): Unit =
      throw RuntimeException("disk on fire")

  test("resolve: a plain name goes into the working directory, with .md appended when it has no extension"):
    assertEquals(resolve("petstore-api.md"), Right(cwd / "petstore-api.md"))
    assertEquals(resolve("petstore"), Right(cwd / "petstore.md"))
    assertEquals(resolve("notes.txt"), Right(cwd / "notes.txt"))
    assertEquals(resolve("v1.2-api.md"), Right(cwd / "v1.2-api.md"))
    assertEquals(resolve(".hidden"), Right(cwd / ".hidden.md"))
    assertEquals(resolve("  spaced name  "), Right(cwd / "spaced name.md"))

  test("resolve: rejects empty names"):
    assertEquals(resolve(""), Left("File name is empty"))
    assertEquals(resolve("   "), Left("File name is empty"))

  test("resolve: rejects path separators and dot names"):
    for name <- Seq("a/b.md", "/etc/passwd", "../up.md", "sub/", "a\\b.md") do
      assertEquals(resolve(name), Left("File name must not contain / or \\"), name)
    assertEquals(resolve(".."), Left("\"..\" is not a file name"))
    assertEquals(resolve("."), Left("\".\" is not a file name"))

  test("resolve: rejects control characters and over-long names"):
    assertEquals(resolve("a\u0000b"), Left("File name must not contain control characters"))
    assertEquals(resolve("a\tb"), Left("File name must not contain control characters"))
    assertEquals(resolve("a" * 252), Right(cwd / ("a" * 252 + ".md")))
    assertEquals(resolve("a" * 253), Left("File name is too long (at most 255 bytes)"))
    assertEquals(resolve("ä" * 128 + ".md"), Left("File name is too long (at most 255 bytes)"))

  test("write: creates the file, reports the absolute path, and exists sees it"):
    withTempDir { dir =>
      val target = ExportTarget(OsExportSink)
      val path = ExportTarget.resolve(dir, "petstore").fold(fail(_), identity)
      assert(!target.exists(path))
      assertEquals(target.write(path, replace = false, _.write("# Petstore\n")), Outcome.Written(dir / "petstore.md"))
      assert(path.toString.startsWith("/"))
      assert(target.exists(path))
      assertEquals(os.read(path), "# Petstore\n")
    }

  test("write: replaces an existing file"):
    withTempDir { dir =>
      val path = dir / "api.md"
      os.write(path, "old content that is longer than the new one")
      assert(ExportTarget.default.exists(path))
      assertEquals(ExportTarget.default.write(path, replace = true, _.write("new ✓\n")), Outcome.Written(path))
      assertEquals(os.read(path), "new ✓\n")
    }

  test("write without replace: a file created after the exists check is kept, and no temporary file is left"):
    withTempDir { dir =>
      val path = dir / "api.md"
      assert(!ExportTarget.default.exists(path))
      val result = ExportTarget.default.write(
        path,
        replace = false,
        out =>
          os.write(path, "theirs\n")
          out.write("# API\n")
      )
      assertEquals(result, Outcome.Exists)
      assertEquals(os.read(path), "theirs\n")
      assertEquals(os.list(dir), IndexedSeq(path))
    }

  test("write without replace: a dangling symlink is not replaced"):
    withTempDir { dir =>
      val link = dir / "api.md"
      os.symlink(link, dir / "missing")
      assertEquals(ExportTarget.default.write(link, replace = false, _.write("# API\n")), Outcome.Exists)
      assert(os.isLink(link))
      assert(!os.exists(dir / "missing"))
      assertEquals(os.list(dir), IndexedSeq(link))
    }

  test("write: replaces a symlink itself and leaves the file it points to unchanged"):
    withTempDir { outside =>
      withTempDir { dir =>
        val victim = outside / ".profile"
        os.write(victim, "keep me\n")
        val link = dir / "api.md"
        os.symlink(link, victim)
        assert(ExportTarget.default.exists(link))
        assertEquals(ExportTarget.default.write(link, replace = true, _.write("# API\n")), Outcome.Written(link))
        assertEquals(os.read(victim), "keep me\n")
        assert(!os.isLink(link))
        assertEquals(os.read(link), "# API\n")
        assertEquals(os.list(dir), IndexedSeq(link))
      }
    }

  test("write: content that fails midway leaves the old file and no temporary file"):
    withTempDir { dir =>
      val path = dir / "api.md"
      os.write(path, "old\n")
      val result =
        ExportTarget.default.write(
          path,
          replace = true,
          out => { out.write("# half"); throw RuntimeException("render failed") }
        )
      assertEquals(result, Outcome.Failed("Export failed: render failed"))
      assertEquals(os.read(path), "old\n")
      assertEquals(os.list(dir), IndexedSeq(path))
    }

  test("exists: a dangling symlink counts"):
    withTempDir { dir =>
      val link = dir / "link.md"
      os.symlink(link, dir / "missing")
      assert(ExportTarget.default.exists(link))
    }

  test("write: failures become readable messages"):
    withTempDir { dir =>
      val missing = dir / "no-such-dir" / "api.md"
      for replace <- Seq(true, false) do
        ExportTarget.default.write(missing, replace, _.write("x")) match
          case Outcome.Failed(error) =>
            assert(error.startsWith("Export failed: "), error)
            assert(error.contains("api.md"), error)
            assert(!error.contains(".owl-export"), error)
          case other => fail(s"expected a failure, got $other")
      assert(!os.exists(dir / "no-such-dir"))
    }

  test("a failing sink gives a failure on write and true on exists, so the user is asked"):
    val target = ExportTarget(Broken)
    assertEquals(
      target.write(cwd / "api.md", replace = false, _.write("x")),
      Outcome.Failed("Export failed: disk on fire")
    )
    assert(target.exists(cwd / "api.md"))
