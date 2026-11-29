// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.ui.Key

/** The local time of a tick: milliseconds since the epoch and the local hour and minute. */
final case class WallClock(epochMillis: Long, hour: Int, minute: Int):
  /** The clock text of the title bar, e.g. `09:05`. */
  def hhmm: String = f"$hour%02d:$minute%02d"

/** An input of [[App.update]]. */
enum Event:
  case Input(key: Key)
  case Resize(cols: Int, rows: Int)
  case Tick(now: WallClock)

  /** A message for the feature `target`, e.g. emitted by one of its jobs. */
  case Msg(target: FeatureId, msg: FeatureMsg)
