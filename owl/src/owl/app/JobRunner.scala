// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import java.util.concurrent.{ExecutorService, Executors, Future, RejectedExecutionException, ThreadFactory}
import java.util.concurrent.atomic.AtomicInteger

import scala.collection.mutable
import scala.util.control.NonFatal

/** Runs the background jobs of the features, each on a daemon thread of its own from a pool that grows as needed and
  * lets idle threads go.
  *
  * A job sees its cancellation only when it checks `isCancelled` or is interrupted; one blocked in a call that ignores
  * both, such as an HTTP request, keeps its thread until the call returns. Because the pool has no fixed size, such a
  * job never makes the jobs of other features wait for a thread. The number of threads stays small: each feature and
  * key has at most one live job.
  *
  * Jobs are identified by their feature and key. Starting a job cancels and supersedes the running job with the same
  * feature and key. Everything a job produces goes to `post` as a [[JobRunner.Output]], on the job's thread; the owner
  * hands it back to [[receive]] on its own thread, which drops the messages of superseded and cancelled jobs. Because
  * [[start]], [[cancel]] and [[receive]] run on that one thread, a message posted just before its job was superseded is
  * still dropped. A job that throws ends with a [[JobFailed]] message.
  */
final class JobRunner(post: JobRunner.Output => Unit):
  import JobRunner.*

  private val pool: ExecutorService = Executors.newCachedThreadPool(DaemonThreads)

  // the live job per (feature, key); guarded by `this`
  private val live = mutable.HashMap.empty[(FeatureId, String), Run]
  private var generations = 0L

  /** Starts `job` as job `key` of `feature`, cancelling the earlier one with that key. Does nothing after [[shutdown]].
    */
  def start(feature: FeatureId, key: String, job: JobContext => Unit): Unit = synchronized:
    live.remove((feature, key)).foreach(_.stop())
    generations += 1
    val run = Run(feature, key, generations)
    try
      run.future = Some(pool.submit((() => execute(run, job)): Runnable))
      live((feature, key)) = run
    catch case _: RejectedExecutionException => ()

  /** Cancels job `key` of `feature`, if it runs: its context reports `isCancelled` and its later messages are dropped.
    */
  def cancel(feature: FeatureId, key: String): Unit = synchronized:
    live.remove((feature, key)).foreach(_.stop())

  /** The event for `out` if it comes from a live job, otherwise None. Call it on the thread that starts and cancels.
    */
  def receive(out: Output): Option[Event.Msg] = synchronized:
    out match
      case Output.Emitted(feature, key, generation, msg) =>
        Option.when(isLive(feature, key, generation))(Event.Msg(feature, msg))
      case Output.Finished(feature, key, generation) =>
        if isLive(feature, key, generation) then live.remove((feature, key))
        None

  /** True while job `key` of `feature` has been started and neither finished nor been cancelled. */
  def isRunning(feature: FeatureId, key: String): Boolean = synchronized(live.contains((feature, key)))

  /** Cancels all jobs and stops the threads. */
  def shutdown(): Unit =
    synchronized:
      live.values.foreach(_.stop())
      live.clear()
    pool.shutdownNow()
    ()

  private def isLive(feature: FeatureId, key: String, generation: Long): Boolean =
    live.get((feature, key)).exists(_.generation == generation)

  private def execute(run: Run, job: JobContext => Unit): Unit =
    try job(run)
    catch
      case _: InterruptedException                                           => ()
      case e: Throwable if NonFatal(e) || e.isInstanceOf[StackOverflowError] => run.emit(JobFailed.of(run.key, e))
    finally post(Output.Finished(run.feature, run.key, run.generation))

  private final class Run(val feature: FeatureId, val key: String, val generation: Long) extends JobContext:
    @volatile private var stopped = false
    @volatile var future: Option[Future[?]] = None

    def emit(msg: FeatureMsg): Unit = if !stopped then post(Output.Emitted(feature, key, generation, msg))
    def isCancelled: Boolean = stopped

    /** Marks the job cancelled and interrupts it, so it stops waiting in `sleep` and the like; a job that has not
      * started yet never runs.
      */
    def stop(): Unit =
      stopped = true
      future.foreach(_.cancel(true))

object JobRunner:
  /** What a job hands to the owner of the runner, to pass to [[JobRunner.receive]]. `generation` tells the runs of one
    * key apart.
    */
  enum Output:
    case Emitted(feature: FeatureId, key: String, generation: Long, msg: FeatureMsg)

    /** The job returned or threw; it comes after all its messages. */
    case Finished(feature: FeatureId, key: String, generation: Long)

  private object DaemonThreads extends ThreadFactory:
    private val count = AtomicInteger(0)

    def newThread(r: Runnable): Thread =
      val t = Thread(r, s"owl-job-${count.incrementAndGet()}")
      t.setDaemon(true)
      t
