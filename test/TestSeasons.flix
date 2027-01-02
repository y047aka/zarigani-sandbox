// 季節の見え方の移り変わり。日は 1 月 1 日を 0 とした通日。
mod TestSeasons {
    @Test
    def testSnowLiesInJanuary(): Unit \ Assert =
        Assert.assertEq(expected = 1.0, SceneView.snowAt(14))

    @Test
    def testSnowLiesInLateDecember(): Unit \ Assert =
        Assert.assertEq(expected = 1.0, SceneView.snowAt(360))

    @Test
    def testNoSnowInSummer(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, SceneView.snowAt(200))

    @Test
    def testCherriesBloomInApril(): Unit \ Assert =
        Assert.assertEq(expected = 1.0, SceneView.bloomAt(100))

    @Test
    def testCherriesAreGreenInJune(): Unit \ Assert =
        Assert.assertEq(expected = 0.0, SceneView.bloomAt(160))
}
