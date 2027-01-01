// 文字の地図から作る地面のきまり。
mod TestGround {

    /// 左の半分が 0 段目、右の半分が 2 段目の地図。1 段は 0.5 m。
    def steps(): Ground.Plan =
        Ground.planOf({ stepHeight = 0.5, levels = List.repeat(5, "0000002222222"), kinds = Nil })

    @Test
    def testLowSideStaysFlat(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, Ground.riseAt({ x = -8.5, y = -7.5 }, steps()))

    @Test
    def testHighSideRisesByLevels(): Unit \ Assert =
        Assert.assertEq(expected = 1.0, Ground.riseAt({ x = 1.5, y = -7.5 }, steps()))

    /// 地図が読めない時は、平らな草地で続ける。
    @Test
    def testEmptyMapIsFlat(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, Ground.riseAt({ x = 1.5, y = 7.5 }, Ground.planOf(GroundDoc.rec(GroundDoc.defaults()))))

    /// 段の境目の斜面には、木も草も植えない。
    @Test
    def testNothingGrowsOnTheStep(): Unit \ Assert =
        Assert.assertFalse(Ground.isMeadow({ x = -4.0, y = -7.5 }, steps()))
}
