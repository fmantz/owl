// Created by Claude Code
// Checked by Florian Mantz
package owl.app

/** The four features of owl, in menu order. `number` is the `Alt+n` key, `cliName` the `--feature` value. */
enum FeatureId(val number: Int, val title: String, val cliName: String):
  case Files extends FeatureId(1, "Files", "files")
  case Network extends FeatureId(2, "Network", "net")
  case Processes extends FeatureId(3, "Processes", "proc")
  case Rest extends FeatureId(4, "REST", "rest")

object FeatureId:
  /** Looks up a feature by its command-line name, e.g. `net`. */
  def fromCli(s: String): Option[FeatureId] = values.find(_.cliName == s)
