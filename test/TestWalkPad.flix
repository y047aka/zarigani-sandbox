// 左下の歩くボタン。
mod TestWalkPad {
    use Site.Site
    use World.{Panel, Press, Tab}
    use fge::{Dir4, Ui}

    /// ボタンの上なら、その向き。ほかの部品の上なら止まる。
    @Test
    def testWayFollowsTheButton(): Unit \ Assert =
        Assert.assertEq(expected = "-1.0", Float64.toString((WalkPad.wayUnder(WalkPad.keyOf(Dir4.Dir4.Left) :: Nil))#x));
        Assert.assertEq(expected = "1.0", Float64.toString((WalkPad.wayUnder(WalkPad.keyOf(Dir4.Dir4.Down) :: Nil))#y));
        Assert.assertEq(expected = "0.0", Float64.toString((WalkPad.wayUnder(Ui.Key.Name("ほか") :: Nil))#x))

    /// 指の当たりは、歩ける時だけ。表紙・窓・歩く人のいない池では出さない。
    @Test
    def testWalkableScenes(): Unit \ Assert =
        Assert.assertTrue(World.isWalkable(TestWorld.playing(Site.Valley)));
        Assert.assertFalse(World.isWalkable(World.initial()));
        Assert.assertFalse(World.isWalkable(TestWorld.playing(Site.Fringe)));
        Assert.assertFalse(World.isWalkable(World.press(Press.Open(Panel.Menu(Tab.Report)), TestWorld.playing(Site.Valley))))
}
