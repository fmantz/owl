// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import owl.testkit.FakeProcSource.{cpu1, cpu2}

class CpuCalcSuite extends munit.FunSuite:
  test("per-core usage is the busy share of the jiffies between two samples"):
    val usage = CpuCalc.coreUsage(cpu1, cpu2)
    // core 3 was busy 100 of 200 jiffies: idle and iowait don't count as busy, nice, irq, softirq and steal do
    assertEquals(usage.cores, Vector(CoreUsage(0, 25.0), CoreUsage(1, 100.0), CoreUsage(2, 0.0), CoreUsage(3, 50.0)))
    assertEqualsDouble(usage.total, 350.0 / 800 * 100, 1e-9)

  test("the same sample twice, or no jiffies in between, gives 0"):
    val usage = CpuCalc.coreUsage(cpu2, cpu2)
    assertEquals(usage, CpuUsage(0.0, Vector(0, 1, 2, 3).map(CoreUsage(_, 0.0))))

  test("a core that just came online shows 0, a core gone offline is dropped"):
    val prev = cpu1.copy(cores = cpu1.cores.filter(_.core != 1).filter(_.core != 3) :+ CoreTimes(7, cpu1.all))
    val usage = CpuCalc.coreUsage(prev, cpu2)
    assertEquals(usage.cores.map(_.core), Vector(0, 1, 2, 3))
    assertEquals(usage.cores.map(_.percent), Vector(25.0, 0.0, 0.0, 0.0))

  test("busyPercent stays within 0 to 100 when counters go backwards"):
    val t = CpuTimes(100, 0, 0, 100, 0, 0, 0, 0)
    assertEquals(CpuCalc.busyPercent(t, t.copy(user = 50, idle = 300)), 0.0)
    assertEquals(CpuCalc.busyPercent(t, t.copy(user = 300, idle = 50)), 100.0)
