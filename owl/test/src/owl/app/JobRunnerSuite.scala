// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import java.util.concurrent.{CountDownLatch, LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean

import scala.collection.mutable

import owl.app.FeatureId.{Files, Network}

private enum TestMsg extends FeatureMsg:
  case Value(s: String)

class JobRunnerSuite extends munit.FunSuite:
  import TestMsg.Value

  /** A runner whose output the test thread hands back to `receive`, as the event loop does. */
  final class Rig:
    val outputs = LinkedBlockingQueue[JobRunner.Output]()
    val runner = JobRunner(outputs.put)
    val received = mutable.ListBuffer.empty[Event.Msg]

    /** The next output, without passing it to `receive`. */
    def take(): JobRunner.Output =
      val out = outputs.poll(5, TimeUnit.SECONDS)
      assert(out != null, "no job output within 5 s")
      out

    /** Passes outputs to `receive` until `n` jobs finished. */
    def awaitFinished(n: Int): List[Event.Msg] =
      var finished = 0
      while finished < n do
        val out = take()
        if out.isInstanceOf[JobRunner.Output.Finished] then finished += 1
        received ++= runner.receive(out)
      received.toList

  val rig = FunFixture[Rig](_ => Rig(), _.runner.shutdown())

  /** Waits until `latch` opens, also when the job is interrupted, and records whether the job was cancelled then. */
  private def park(ctx: JobContext, latch: CountDownLatch, cancelled: AtomicBoolean): Unit =
    try latch.await(5, TimeUnit.SECONDS)
    catch case _: InterruptedException => ()
    cancelled.set(ctx.isCancelled)

  /** Waits until `latch` opens, like a blocking call that ignores both interrupts and `isCancelled`. */
  private def stuck(latch: CountDownLatch): Unit =
    val until = System.nanoTime() + 5_000_000_000L
    while latch.getCount > 0 && System.nanoTime() < until do
      try latch.await(10, TimeUnit.MILLISECONDS)
      catch case _: InterruptedException => ()

  rig.test("a job's messages are delivered in order"): r =>
    r.runner.start(Files, "scan", ctx => List("a", "b").foreach(s => ctx.emit(Value(s))))
    assertEquals(r.awaitFinished(1), List(Event.Msg(Files, Value("a")), Event.Msg(Files, Value("b"))))
    assert(!r.runner.isRunning(Files, "scan"))

  rig.test("a restart with the same key drops the messages of the earlier job"): r =>
    val release = CountDownLatch(1)
    val cancelled = AtomicBoolean(false)
    r.runner.start(
      Files,
      "scan",
      ctx =>
        ctx.emit(Value("old"))
        park(ctx, release, cancelled)
        ctx.emit(Value("late"))
    )
    val early = r.take() // posted before the restart, received after it
    r.runner.start(Files, "scan", ctx => ctx.emit(Value("new")))
    assertEquals(r.runner.receive(early), None)
    release.countDown()
    assertEquals(r.awaitFinished(2), List(Event.Msg(Files, Value("new"))))
    assert(cancelled.get, "the superseded job sees isCancelled")
    assert(!r.runner.isRunning(Files, "scan"))

  rig.test("jobs that ignore their cancellation don't keep other jobs from running"): r =>
    val release = CountDownLatch(1)
    // more stuck jobs than the 8 threads the runner once had, superseded and cancelled as a repeated Send would be
    for i <- 1 to 12 do
      r.runner.start(Files, s"stuck $i", _ => stuck(release))
      r.runner.start(Files, s"stuck $i", _ => stuck(release))
      r.runner.cancel(Files, s"stuck $i")
    r.runner.start(Network, "sample", ctx => ctx.emit(Value("sampled")))
    val out = r.take()
    release.countDown()
    assertEquals(r.runner.receive(out).toList, List(Event.Msg(Network, Value("sampled"))))

  rig.test("cancel drops later messages and the job sees isCancelled"): r =>
    val release = CountDownLatch(1)
    val cancelled = AtomicBoolean(false)
    r.runner.start(
      Network,
      "scan",
      ctx =>
        ctx.emit(Value("early"))
        park(ctx, release, cancelled)
        ctx.emit(Value("late"))
    )
    val early = r.take()
    r.runner.cancel(Network, "scan")
    assert(!r.runner.isRunning(Network, "scan"))
    assertEquals(r.runner.receive(early), None)
    release.countDown()
    assertEquals(r.awaitFinished(1), Nil)
    assert(cancelled.get)

  rig.test("cancelling an unknown job does nothing"): r =>
    r.runner.cancel(Files, "nothing")
    r.runner.start(Files, "scan", ctx => ctx.emit(Value("a")))
    r.runner.cancel(Network, "scan")
    assertEquals(r.awaitFinished(1), List(Event.Msg(Files, Value("a"))))

  rig.test("a job that throws ends with JobFailed"): r =>
    r.runner.start(
      Files,
      "scan",
      ctx =>
        ctx.emit(Value("before"))
        throw IllegalStateException("disk on fire")
    )
    assertEquals(
      r.awaitFinished(1),
      List(Event.Msg(Files, Value("before")), Event.Msg(Files, JobFailed("scan", "disk on fire")))
    )

  rig.test("an exception without a message reports its class"): r =>
    r.runner.start(Files, "scan", _ => throw NullPointerException())
    assertEquals(r.awaitFinished(1), List(Event.Msg(Files, JobFailed("scan", "java.lang.NullPointerException"))))

  rig.test("jobs of different features or keys don't affect each other"): r =>
    r.runner.start(Files, "a", ctx => ctx.emit(Value("files a")))
    r.runner.start(Network, "a", ctx => ctx.emit(Value("network a")))
    r.runner.start(Files, "b", ctx => ctx.emit(Value("files b")))
    assertEquals(
      r.awaitFinished(3).toSet,
      Set(
        Event.Msg(Files, Value("files a")),
        Event.Msg(Network, Value("network a")),
        Event.Msg(Files, Value("files b"))
      )
    )

  rig.test("nothing starts after shutdown"): r =>
    r.runner.shutdown()
    r.runner.start(Files, "scan", ctx => ctx.emit(Value("a")))
    assert(!r.runner.isRunning(Files, "scan"))
    assertEquals(Option(r.outputs.poll(50, TimeUnit.MILLISECONDS)), None)
