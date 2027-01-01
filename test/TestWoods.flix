// 林の区域のきまり。
mod TestWoods {

    /// 谷あいの池では、対岸の右が杉林、左が雑木林。
    @Test
    def testFarBankIsSplit(): Unit \ Assert =
        Assert.assertTrue(Woods.isCedarLand(2, -25.0, 24.0));
        Assert.assertFalse(Woods.isCedarLand(2, -10.0, -14.0))
}
