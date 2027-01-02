// 文字の地図から作る地面のきまり。
mod TestGround {

    /// 左の半分が 0 段目、右の半分が 2 段目の地図。1 段は 0.5 m。
    def steps(): Ground.Plan =
        Ground.planOf({ stepHeight = 0.5, levels = List.repeat(5, "0000002222222"), kinds = Nil })

    @Test
    def testLowSideStaysFlat(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, Ground.riseAt({ x = -1.5, y = -5.5 }, steps()))

    @Test
    def testHighSideRisesByLevels(): Unit \ Assert =
        Assert.assertEq(expected = 1.0, Ground.riseAt({ x = 8.5, y = -5.5 }, steps()))

    /// 地図が読めない時は、平らな草地で続ける。
    @Test
    def testEmptyMapIsFlat(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, Ground.riseAt({ x = 1.5, y = 7.5 }, Ground.planOf(GroundDoc.rec(GroundDoc.defaults()))))

    /// 流れの真ん中は、地図の w の列を通る。
    @Test
    def testBrookFollowsTheMap(): Unit \ Assert =
        Assert.assertEq(expected = Some(0.5), Ground.courseOf(Ground.planOf({ stepHeight = 0.5, levels = List.repeat(5, "0000000"), kinds = List.repeat(5, "...w...") })) |> List.head |> Option.map(at -> at#x))

    /// 高さの境目も、崖にせずなめらかな斜面でつなぐ。
    @Test
    def testLevelsMeetInASlope(): Unit \ Assert =
        Assert.assertEq(expected = 0.5, Ground.riseAt({ x = 3.0, y = -5.5 }, steps()))

    /// 道の上には、木も草も植えない。
    @Test
    def testNothingGrowsOnTheRoad(): Unit \ Assert =
        Assert.assertFalse(Ground.isOpen({ x = 0.5, y = -5.5 }, Ground.planOf({ stepHeight = 0.5, levels = List.repeat(5, "0000000"), kinds = List.repeat(5, "..ddd..") })))
}
