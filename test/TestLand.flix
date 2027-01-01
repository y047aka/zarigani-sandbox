// 岸の巣穴の置き場所のきまり。
mod TestLand {
    use Site.Site
    use fge::{Mat4, Vec3}

    /// 谷あいの池の、巣穴の置き場所の全部。
    def burrows(): List[Mat4.Mat4] = Land.burrowsOf(2, None, Site.Valley) |> Vector.toList |> List.filterMap(identity)

    /// 巣穴の口の真ん中は、満水の水面より上にある。
    @Test
    def testBurrowsSitAboveTheWater(): Unit \ Assert =
        Assert.assertTrue(List.forAll(m -> Mat4.apply(m, Vec3.zero())#y > Stage.plotOf(Site.Valley)#lift + Stage.waterHeight(0.0), burrows()))

    /// 岸に接するマスには、どこにも巣穴の置き場所がある。
    @Test
    def testEveryShoreHasRoomForABurrow(): Unit \ Assert =
        let chart = Site.chart(Site.Valley);
        Assert.assertEq(expected = Vector.count(t -> t#shore != Site.Shore.Offshore, chart#tiles), Vector.count(b -> not Option.isEmpty(b), Land.burrowsOf(2, None, Site.Valley)))

    /// 池へ注ぐ流れは、両わきの岸より低い所を通る。
    @Test
    def testTheStreamRunsBelowItsBanks(): Unit \ Assert =
        Assert.assertTrue(List.forAll(at -> Stage.groundAt(Site.Valley, at) < Stage.groundAt(Site.Valley, { x = at#x + 2.5 | at }), Stage.courseOf(Site.Valley)))

    /// 2 つの池の面では、それぞれの流れ込みと、あいだの水路に水が流れる。
    @Test
    def testEveryWaterwayHasWater(): Unit \ Assert =
        Assert.assertEq(expected = 0 :: 1 :: 0 :: Nil, List.map(b -> b#pond, Land.brooksOf(3, None)))
}
