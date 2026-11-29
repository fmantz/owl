// Created by Claude Code
// Checked by Florian Mantz
package owl.app

/** A message of a feature, e.g. the result of one of its jobs. Each feature defines `enum XxxMsg extends FeatureMsg`.
  */
trait FeatureMsg

/** The message a job that threw delivers to its feature: the job `key` and a readable error. */
final case class JobFailed(key: String, message: String) extends FeatureMsg

object JobFailed:
  /** The failure of job `key` with exception `e`, using its message, or its class name if it has none. */
  def of(key: String, e: Throwable): JobFailed =
    JobFailed(key, Option(e.getMessage).filter(_.nonEmpty).getOrElse(e.toString))

/** What a running job sees: it reports results with `emit` and stops early once `isCancelled` turns true. */
trait JobContext:
  def emit(msg: FeatureMsg): Unit
  def isCancelled: Boolean

/** A request of a feature to the runtime. */
enum Cmd:
  /** Runs `job` in the background. It cancels and supersedes an earlier job with the same `key`, whose later emits are
    * dropped; each emit reaches the feature as `onMsg`.
    */
  case Start(key: String, job: JobContext => Unit)

  /** Cancels the job with `key`, if one runs; its later emits are dropped. */
  case Cancel(key: String)

  case Quit
