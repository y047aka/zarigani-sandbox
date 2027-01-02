// 左下の歩くスティック。台の中心は、画面の左下の角から 112 ずつ内側。
mod TestWalkPad {
    use Site.Site
    use World.{Mouse, Panel, Press, Tab}
    use fge::Vec2

    def center(): Vec2.Vec2 = { x = 112.0, y = 608.0 }

    def text(way: Vec2.Vec2): String = "${way#x} ${way#y}"

    /// 中心では止まり、遠くまで引いても、向きの長さは 1 まで。
    @Test
    def testWayFollowsTheCursor(): Unit \ Assert =
        Assert.assertEq(expected = true, Vec2.isZeroApprox(WalkPad.wayTo(World.size(), center())));
        Assert.assertEq(expected = "1.0 0.0", text(WalkPad.wayTo(World.size(), { x = 600.0, y = 608.0 })));
        Assert.assertEq(expected = "0.0 -1.0", text(WalkPad.wayTo(World.size(), { x = 112.0, y = 100.0 })))

    /// 斜めにも倒せる。
    @Test
    def testDiagonal(): Unit \ Assert =
        let way = WalkPad.wayTo(World.size(), { x = 152.0, y = 568.0 });
        Assert.assertTrue(way#x > 0.5);
        Assert.assertEq(expected = way#x, 0.0 - way#y)

    /// つかんだまま台の外へ出ても歩き続け、離すと止まる。谷あいの池は奥から見るので、画面の右は盤の x の小さい方。
    @Test
    def testGrabbedStickKeepsWalking(): Unit \ Assert =
        let grabbed = World.step({ cursor = center(), mouse = Mouse.OnStick | TestWorld.still() }, 0.01, TestWorld.playing(Site.Valley));
        let pulled = World.step({ cursor = { x = 700.0, y = 608.0 }, mouse = Mouse.Held | TestWorld.still() }, 0.01, grabbed);
        Assert.assertEq(expected = Some("1.0 0.0"), TestWorld.session(s -> text(s#steer), pulled));
        Assert.assertTrue(TestWorld.walkerX(TestWorld.ran(1, { cursor = { x = 700.0, y = 608.0 }, mouse = Mouse.Held | TestWorld.still() }, pulled)) < TestWorld.walkerX(pulled));
        Assert.assertEq(expected = Some(true), TestWorld.session(s -> Vec2.isZeroApprox(s#steer), World.step(TestWorld.still(), 0.01, pulled)))

    /// 池を押したままにしても、歩かない。
    @Test
    def testHoldingThePondDoesNotWalk(): Unit \ Assert =
        let pressed = World.step({ cursor = { x = 900.0, y = 400.0 }, mouse = Mouse.Clicked | TestWorld.still() }, 0.01, TestWorld.playing(Site.Terrace));
        let held = TestWorld.ran(1, { cursor = { x = 900.0, y = 400.0 }, mouse = Mouse.Held | TestWorld.still() }, pressed);
        Assert.assertEq(expected = TestWorld.walkerX(pressed), TestWorld.walkerX(held))

    /// 指の当たりは、歩ける時だけ。表紙・窓・歩く人のいない池では出さない。
    @Test
    def testWalkableScenes(): Unit \ Assert =
        Assert.assertTrue(World.isWalkable(TestWorld.playing(Site.Valley)));
        Assert.assertFalse(World.isWalkable(World.initial()));
        Assert.assertFalse(World.isWalkable(TestWorld.playing(Site.Fringe)));
        Assert.assertFalse(World.isWalkable(World.press(Press.Open(Panel.Menu(Tab.Report)), TestWorld.playing(Site.Valley))))
}
