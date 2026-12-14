// Created by Claude Code
// Checked by Florian Mantz
package owl.app

class FeatureIdSuite extends munit.FunSuite:
  test("features are numbered 1 to 4 in menu order"):
    assertEquals(FeatureId.values.map(_.number).toList, List(1, 2, 3, 4))
    assertEquals(FeatureId.values.map(_.title).toList, List("Files", "Network", "Processes", "REST"))

  test("fromCli maps the command-line names"):
    assertEquals(FeatureId.fromCli("files"), Some(FeatureId.Files))
    assertEquals(FeatureId.fromCli("net"), Some(FeatureId.Network))
    assertEquals(FeatureId.fromCli("proc"), Some(FeatureId.Processes))
    assertEquals(FeatureId.fromCli("rest"), Some(FeatureId.Rest))
    assertEquals(FeatureId.fromCli("network"), None)
    assertEquals(FeatureId.fromCli(""), None)
