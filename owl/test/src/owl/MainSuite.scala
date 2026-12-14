// Created by Claude Code
// Checked by Florian Mantz
package owl

import owl.app.FeatureId
import owl.files.{FilesFeature, OsScriptSink}
import owl.net.{Cidr, NetFeature, PortSpec, SubnetSetting}
import owl.processes.ProcFeature
import owl.rest.{RestFeature, Target}
import owl.testkit.TempDirs.withTempDir
import owl.ui.StatusLevel
import owl.util.DateTime

class MainSuite extends munit.FunSuite:
  test("Main wires the features; Files starts in --path or, if that is invalid, in the working directory"):
    withTempDir: cwd =>
      os.makeDir(cwd / "sub")
      val modules = Main.modules(CliOptions(path = Some("sub")), cwd)
      assertEquals(modules.map(_.id), FeatureId.values.toVector)
      assert(modules(1).isInstanceOf[NetFeature], modules(1))
      assert(modules(2).isInstanceOf[ProcFeature], modules(2))
      assert(modules(3).isInstanceOf[RestFeature], modules(3))
      def start(opts: CliOptions) = Main.modules(opts, cwd).head match
        case files: FilesFeature => files.init._1
        case other               => fail(s"Files is a ${other.getClass.getSimpleName}")
      assertEquals((start(CliOptions(path = Some("sub"))).dir, start(CliOptions()).dir), (cwd / "sub", cwd))
      val invalid = start(CliOptions(path = Some("nope")))
      assertEquals((invalid.dir, invalid.note.map(_.level)), (cwd, Some(StatusLevel.Error)))

  test(
    "Main wires the delete script of Files: the working directory (not --path), then $HOME, the clock, the real sink"
  ):
    withTempDir: cwd =>
      os.makeDir(cwd / "sub")
      var ticks = 0
      val clock = () =>
        ticks += 1
        DateTime(2026, 11, 2, 10, 15, ticks)
      def script(env: Map[String, String]) =
        Main.modules(CliOptions(path = Some("sub")), cwd, env, clock).head match
          case files: FilesFeature => files.scriptConfig.getOrElse(fail("Files has no delete script"))
          case other               => fail(s"Files is a ${other.getClass.getSimpleName}")
      val withHome = script(Map("HOME" -> "/home/me"))
      assertEquals((withHome.startDir, withHome.home), (cwd, Some(os.root / "home" / "me")))
      assert(withHome.sink eq OsScriptSink, withHome.sink)
      assertEquals(withHome.start, DateTime(2026, 11, 2, 10, 15, 1))
      assertEquals(withHome.now(), DateTime(2026, 11, 2, 10, 15, 2))
      for env <- List(Map.empty[String, String], Map("HOME" -> "relative"), Map("HOME" -> "")) do
        assertEquals((script(env).startDir, script(env).home), (cwd, None), env)

  test("Main wires Network with --subnet and --ports, which it checks itself"):
    withTempDir: cwd =>
      def start(opts: CliOptions) = Main.modules(opts, cwd)(1) match
        case net: NetFeature => net.init._1
        case other           => fail(s"Network is a ${other.getClass.getSimpleName}")
      val chosen = start(CliOptions(subnet = Some("10.0.0.0/24"), ports = Some("22,80")))
      assertEquals(chosen.subnet, SubnetSetting.Chosen(Cidr.parse("10.0.0.0/24").fold(fail(_), identity)))
      assertEquals((chosen.ports.text, chosen.inputErrors), ("22,80", Vector.empty))
      val invalid = start(CliOptions(subnet = Some("nope"), ports = Some("none")))
      assertEquals(
        (invalid.subnet, invalid.ports, invalid.inputErrors.size),
        (SubnetSetting.Detecting, PortSpec.Common, 2)
      )

  test("Main wires REST with --host, which it checks itself"):
    withTempDir: cwd =>
      def start(opts: CliOptions) = Main.modules(opts, cwd)(3) match
        case rest: RestFeature => rest.init._1
        case other             => fail(s"REST is a ${other.getClass.getSimpleName}")
      assertEquals(start(CliOptions()).target, Target.default)
      assertEquals(start(CliOptions(host = Some("api.local:8080"))).target, Target.Host("api.local", Some(8080)))
      val invalid = start(CliOptions(host = Some("http://")))
      assertEquals((invalid.target, invalid.inputError.isDefined), (Target.default, true))
