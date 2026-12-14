// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.testkit.{FakeFeature, MenuCheck}
import owl.ui.{Key, ScreenBuffer}

class PlaceholderSuite extends munit.FunSuite:
  test("the registry has one placeholder per feature, in menu order"):
    assertEquals(Features.placeholders.map(_.id), FeatureId.values.toVector)
    assertEquals(Features.modules(PlaceholderFeature(FeatureId.Files)).map(_.id), FeatureId.values.toVector)
    assert(Features.placeholders.forall(_.context == UiContext.List))

  test("the menu of every placeholder is complete"):
    for id <- FeatureId.values do
      val module = PlaceholderFeature(id)
      MenuCheck.assertComplete(module, module.init._1)
      MenuCheck.assertComplete(module, module.init._1, width = 120)

  test("navigation keys and messages leave a placeholder unchanged and start nothing"):
    val slot = PlaceholderFeature(FeatureId.Rest).initSlot._1
    for k <- List(Key.Up, Key.Down, Key.PageUp, Key.PageDown, Key.Home, Key.End, Key.Enter, Key.Ch('x')) do
      assertEquals(slot.onKey(k), (slot, Nil), k)
    assertEquals(slot.onMsg(JobFailed("k", "boom")), (slot, Nil))
    assertEquals(slot.help.map(_._1), List("↑ ↓", "PgUp PgDn", "Home End"))

  test("the message is centred in the content area and cut to fit"):
    val module = PlaceholderFeature(FeatureId.Processes)
    val buf = ScreenBuffer(40, 5)
    module.render((), buf, buf.rect)
    assertEquals(buf.lines(2), "    Processes is not implemented yet    ")
    val narrow = ScreenBuffer(12, 1)
    module.render((), narrow, narrow.rect)
    assertEquals(narrow.lines, Vector("Processes i…"))

  test("the registry puts the Files module first and, without other modules, placeholders after it"):
    val files = FakeFeature(FeatureId.Files)
    val modules = Features.modules(files)
    assertEquals(modules.map(_.id), FeatureId.values.toVector)
    assert(modules.head eq files)
    assert(modules.tail.forall(_.isInstanceOf[PlaceholderFeature]))
    intercept[IllegalArgumentException](Features.modules(FakeFeature(FeatureId.Rest)))

  test("the registry puts the Network module second"):
    val net = FakeFeature(FeatureId.Network)
    val modules = Features.modules(FakeFeature(FeatureId.Files), net)
    assertEquals(modules.map(_.id), FeatureId.values.toVector)
    assert(modules(1) eq net)
    assert(modules.drop(2).forall(_.isInstanceOf[PlaceholderFeature]))
    intercept[IllegalArgumentException](Features.modules(FakeFeature(FeatureId.Files), FakeFeature(FeatureId.Rest)))

  test("the registry puts the Processes module third"):
    val proc = FakeFeature(FeatureId.Processes)
    val modules = Features.modules(FakeFeature(FeatureId.Files), FakeFeature(FeatureId.Network), proc)
    assertEquals(modules.map(_.id), FeatureId.values.toVector)
    assert(modules(2) eq proc)
    assert(modules.drop(3).forall(_.isInstanceOf[PlaceholderFeature]))
    intercept[IllegalArgumentException](
      Features.modules(FakeFeature(FeatureId.Files), FakeFeature(FeatureId.Network), FakeFeature(FeatureId.Rest))
    )

  test("the registry puts the REST module fourth"):
    val rest = FakeFeature(FeatureId.Rest)
    val modules = Features.modules(FakeFeature(FeatureId.Files), rest = rest)
    assertEquals(modules.map(_.id), FeatureId.values.toVector)
    assert(modules(3) eq rest)
    assert(modules.slice(1, 3).forall(_.isInstanceOf[PlaceholderFeature]))
    intercept[IllegalArgumentException](
      Features.modules(FakeFeature(FeatureId.Files), rest = FakeFeature(FeatureId.Files))
    )
