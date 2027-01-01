// 林の区域と、木の下の地面のきまり。
mod TestWoods {
    use fge::Vec3

    /// 原点に 1 本だけ立つ木の、まわりの林床。
    def floorUnder(isCedar: Bool): (Float64, Float64) -> Float64 =
        Woods.floorOf(-10.0, -10.0, 20.0, 20.0, { at = Vec3.zero(), reach = 2.5, isCedar = isCedar } :: Nil)

    @Test
    def testLeavesFallUnderTheTree(): Unit \ Assert =
        Assert.assertEq(expected = 1.0, floorUnder(false)(0.0, 0.0))

    @Test
    def testCedarFloorIsTold(): Unit \ Assert =
        Assert.assertEq(expected = 2.0, floorUnder(true)(0.0, 0.0))

    @Test
    def testMeadowStaysAwayFromTrees(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, floorUnder(false)(6.0, 6.0))

    /// 谷あいの池では、対岸の右が杉林、左が雑木林。
    @Test
    def testFarBankIsSplit(): Unit \ Assert =
        Assert.assertTrue(Woods.isCedarLand(2, -25.0, 24.0));
        Assert.assertFalse(Woods.isCedarLand(2, -10.0, -14.0))
}
