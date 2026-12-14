// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import scala.collection.mutable
import scala.util.control.NonFatal

import owl.app.*

/** Runs background jobs synchronously on the test thread, with the rules of the real job runner made deterministic:
  *   - a job's messages are delivered in order after it finished;
  *   - a job that a later command of the same batch supersedes or cancels (same key) never runs;
  *   - once a delivered message leads to a new start or a cancel of the same key, the job's remaining messages are
  *     dropped as stale;
  *   - an exception becomes a final [[JobFailed]].
  */
object SyncJobs:
  /** More jobs than this in one settle means that jobs restart each other forever. */
  val MaxJobs = 10000

  /** Runs `job` and returns the messages it emitted, in order; if it throws, a [[JobFailed]] for `key` comes last. */
  def run(key: String, job: JobContext => Unit): List[FeatureMsg] =
    val emitted = mutable.ListBuffer.empty[FeatureMsg]
    val ctx = new JobContext:
      def emit(msg: FeatureMsg): Unit = emitted += msg
      def isCancelled: Boolean = false
    try job(ctx)
    catch case NonFatal(e) => emitted += JobFailed.of(key, e)
    emitted.toList

  /** Runs the jobs `update` starts and feeds their messages to `module.onMsg`, and so on until no job is left. Returns
    * the final state and the commands that were not run (cancels and quit), in order.
    */
  def settle[S](module: FeatureModule[S], update: Update[S]): Update[S] =
    drain[S, Cmd, String](update._1, update._2)(
      {
        case Cmd.Start(key, job) => Some((key, key, job))
        case _                   => None
      },
      {
        case Cmd.Start(key, _) => Some(key)
        case Cmd.Cancel(key)   => Some(key)
        case Cmd.Quit          => None
      },
      (s, _, msg) => module.onMsg(s, msg)
    )

  /** [[settle]] for the whole app: job messages go through [[App.update]] as `Event.Msg` to the feature that started
    * the job.
    */
  def settleApp(state: AppState, cmds: List[AppCmd]): (AppState, List[AppCmd]) =
    drain[AppState, AppCmd, (FeatureId, String)](state, cmds)(
      {
        case AppCmd.Start(id, key, job) => Some(((id, key), key, job))
        case _                          => None
      },
      {
        case AppCmd.Start(id, key, _) => Some((id, key))
        case AppCmd.Cancel(id, key)   => Some((id, key))
        case AppCmd.Quit              => None
      },
      (s, job, msg) => App.update(s, Event.Msg(job._1, msg))
    )

  private def drain[S, C, K](state: S, cmds: List[C])(
      start: C => Option[(K, String, JobContext => Unit)],
      refersTo: C => Option[K],
      deliver: (S, K, FeatureMsg) => (S, List[C])
  ): (S, List[C]) =
    var current = state
    val queue = mutable.Queue.from(cmds)
    val rest = mutable.ListBuffer.empty[C]
    var jobs = 0
    while queue.nonEmpty do
      val cmd = queue.dequeue()
      start(cmd) match
        case None                                                         => rest += cmd
        case Some((job, _, _)) if queue.exists(refersTo(_).contains(job)) => () // superseded before it could report
        case Some((job, key, body))                                       =>
          jobs += 1
          if jobs > MaxJobs then throw IllegalStateException(s"more than $MaxJobs jobs, last $key: a restart loop?")
          val msgs = run(key, body).iterator
          var live = true
          while live && msgs.hasNext do
            val (next, more) = deliver(current, job, msgs.next())
            current = next
            queue ++= more
            live = !more.exists(refersTo(_).contains(job))
    (current, rest.toList)
