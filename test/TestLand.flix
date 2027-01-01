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
}
