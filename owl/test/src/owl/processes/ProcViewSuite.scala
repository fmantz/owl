// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import owl.testkit.FakeProcSource.{cpu1, mem, proc}
import owl.ui.{Rect, Role, ScreenBuffer, Theme}

class ProcViewSuite extends munit.FunSuite:
  private val wide = Rect(1, 1, 98, 19)
  private val narrow = Rect(1, 1, 78, 13)

  private def usage(percents: Double*): CpuUsage =
    CpuUsage(0.0, percents.toVector.zipWithIndex.map((p, i) => CoreUsage(i, p)))

  test("the meters take 2 to 4 columns, one more per 4 cores as far as the width allows"):
    assertEquals(ProcView.grid(1, wide), MeterGrid(2, 1))
    assertEquals(ProcView.grid(4, wide), MeterGrid(2, 2))
    assertEquals(ProcView.grid(12, wide), MeterGrid(3, 4))
    assertEquals(ProcView.grid(16, wide), MeterGrid(4, 4))
    assertEquals(ProcView.grid(32, wide), MeterGrid(4, 8))
    assertEquals(ProcView.grid(16, narrow), MeterGrid(3, 6), "78 cells hold 3 meters of 20")
    assertEquals(ProcView.grid(4, Rect(1, 1, 50, 13)), MeterGrid(2, 2), "always 2 columns")

  test("the meter rows leave room for the memory row and the table"):
    assertEquals(ProcView.grid(64, wide), MeterGrid(5, 13))
    assertEquals(ProcView.grid(8, Rect(1, 1, 78, 4)), MeterGrid(8, 1))

  test("many cores get more and narrower columns, so each has its own meter where it fits"):
    assertEquals(ProcView.grid(24, narrow), MeterGrid(4, 6))
    assertEquals(ProcView.grid(32, narrow), MeterGrid(5, 7))
    assertEquals(ProcView.grid(48, narrow), MeterGrid(7, 7))
    assertEquals(ProcView.grid(64, narrow), MeterGrid(8, 7), "56 meters of 8 cells, the rest summed up")
    assertEquals(ProcView.compactWidth(64), 8)
    assertEquals(ProcView.compactWidth(128), 9)
    assertEquals(ProcView.grid(64, Rect(1, 1, 120, 13)), MeterGrid(10, 7))

  test("cores that don't fit are summed up in the last meter with their average"):
    assertEquals(ProcView.coreMeters(usage(10, 20, 30), 4), Vector(("0", 10.0), ("1", 20.0), ("2", 30.0)))
    assertEquals(
      ProcView.coreMeters(usage(10, 20, 30, 40, 50), 3),
      Vector(("0", 10.0), ("1", 20.0), ("+3", 40.0))
    )

  test("a table row shows CPU% with a mini bar, RSS and MEM%, and the command line only if the column is wide"):
    val row =
      ProcRow(
        42,
        1000,
        "alice",
        "java",
        "/usr/bin/java -jar app.jar",
        'S',
        150.0,
        1288490189L,
        15.2,
        87,
        3,
        "0-7",
        100L
      )
    def text(wide: Boolean) = ProcView.tableRow(row, wide).map(_.map(_.text).mkString)
    assertEquals(
      text(wide = true),
      Vector("42", "alice", " 150.0 █████", "   1.2 GiB 15.2%", "87", "3", "0-7", "/usr/bin/java -jar app.jar")
    )
    assertEquals(text(wide = false).last, "java")
    assertEquals(ProcView.tableRow(row, true)(2).last.role, Role.MeterHigh)
    val idle = ProcView.tableRow(row.copy(cpu = 12.5, memPercent = 100.0), true)
    assertEquals(idle(2).map(_.text).mkString, "  12.5 ▋    ")
    assertEquals(idle(3).map(_.text).mkString, "   1.2 GiB  100%")

  test("the header draws the core meters column by column and the Mem and Swap bars"):
    val snap = Snapshot(cpu1, mem, Vector(proc(1, "init")))
    val s = ProcState(1000, snapshot = Some(snap), usage = usage(25, 100, 0, 50), area = narrow)
    val buf = ScreenBuffer(80, 6)
    ProcView.drawHeader(buf, Rect(1, 1, 78, 3), s)
    val lines = buf.lines.slice(1, 4).map(_.drop(1).dropRight(1))
    assert(lines(0).startsWith("0 [███████▎ "), lines(0))
    assert(lines(0).contains(" 25%] 2 ["), lines(0))
    assert(lines(1).startsWith("1 [██████████"), lines(1))
    assert(lines(1).endsWith(" 50%]"), lines(1))
    assert(lines(2).startsWith("Mem  ["), lines(2))
    assert(lines(2).contains("2.0 GiB/7.8 GiB] Swap ["), lines(2))
    assert(lines(2).endsWith("512.0 MiB/2.0 GiB]"), lines(2))
    assertEquals(buf.styleAt(4, 2), Theme(Role.MeterHigh))
    val noSwap = s.copy(snapshot = Some(snap.copy(mem = mem.copy(swapTotal = 0, swapFree = 0))))
    ProcView.drawHeader(buf, Rect(1, 1, 78, 3), noSwap)
    assert(buf.lines(3).trim.endsWith("Swap [" + " " * 28 + "none]"), buf.lines(3))

  test("narrow core meters leave out the percentage"):
    val snap = Snapshot(cpu1, mem, Vector(proc(1, "init")))
    val s = ProcState(1000, snapshot = Some(snap), usage = usage(Vector.fill(48)(50.0)*), area = narrow)
    val buf = ScreenBuffer(80, 9)
    ProcView.drawHeader(buf, Rect(1, 1, 78, 8), s)
    val first = buf.lines(1).drop(1).dropRight(1)
    assert(first.startsWith(" 0 [██▌  ]  7 [██▌  ] 14 ["), first)
    assert(!first.take(65).contains("%"), first)
    assert(buf.lines(7).trim.endsWith("41 [██▌  ]"), buf.lines(7))

  test("the detail view wraps a command line once, not on every call or copy of the detail"):
    val d = Detail(7, "long", "java -cp " + "/opt/lib/a.jar:" * 20000, 100L)
    val first = ProcView.commandLines(d, 50, 13)._1
    assert(first eq ProcView.commandLines(d.copy(commandScroll = 3), 50, 13)._1)
    assert(first eq ProcView.commandLines(d.withThreads(Right(ThreadPage(0, 0, Vector.empty))), 50, 13)._1)
    assertEquals(first.head, "java -cp")
    assertEquals(first.tail.mkString, "/opt/lib/a.jar:" * 20000)

  test("the detail view shows the command line with every space"):
    val d = Detail(7, "sh", "sh -c 'x  y'   --flag", 100L)
    assertEquals(ProcView.commandLines(d, 50, 13)._1, Vector("sh -c 'x  y'   --flag"))
    assertEquals(ProcView.commandLines(d, 13, 13)._1, Vector("sh -c 'x  y' ", " --flag"))

  test("the detail view scrolls a long command line so the thread table keeps its rows"):
    val command = (0 until 50).map(i => f"$i%02d" + "x" * 8).mkString
    val d = Detail(7, "long", command, 100L)
    val s = ProcState(1000, area = Rect(0, 0, 50, 13))
    def text(d: Detail) = ProcView.detailLines(s, d, 50, 13).map(_.map(_.text).mkString)
    val lines = text(d)
    assertEquals(lines.head, "PID 7 · long")
    assertEquals(lines(2), "Command line")
    assertEquals(lines.size, 13 - ProcView.MinThreadRows)
    assertEquals(ProcView.threadsRect(s, d, s.area).h, ProcView.MinThreadRows)
    val room = lines.size - 4
    assertEquals(lines(3), command.take(49))
    assertEquals(lines(2 + room), command.slice(49 * (room - 1), 49 * room) + "▼")
    val max = ProcView.maxCommandScroll(d, s.area)
    assertEquals(max, (command.length + 48) / 49 - room)
    val last = text(d.copy(commandScroll = max + 3))
    assertEquals(last(3), command.slice(49 * max, 49 * (max + 1)) + "▲")
    assert(last(2 + room).startsWith(command.drop(49 * (max + room - 1))), last(2 + room))
    assert(!last(2 + room).endsWith("▼"), last(2 + room))
    val all = (0 to max).flatMap(o =>
      text(d.copy(commandScroll = o)).slice(3, 3 + room).map(_.stripSuffix("▲").stripSuffix("▼").trim)
    )
    assertEquals(all.distinct.mkString, command)
    val short = text(d.copy(command = "/bin/sh -c true"))
    assertEquals(short.slice(3, 5), Vector("/bin/sh -c true", ""))
