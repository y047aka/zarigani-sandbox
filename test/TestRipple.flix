// 水面に残る跡のきまり。
mod TestRipple {

    @Test
    def testWalkingMakesWaves(): Unit \ Assert =
        Assert.assertTrue(List.exists(m -> m#kind == Ripple.Kind.Wade, Rehearsal.ripplesAfter(34)))

    @Test
    def testCatchingMakesASplash(): Unit \ Assert =
        Assert.assertTrue(List.exists(m -> Ripple.isCatch(m#kind), Rehearsal.ripplesAfter(34)))

    /// どの跡も、決まった秒がたてば消える。
    @Test
    def testRipplesFade(): Unit \ Assert =
        Assert.assertTrue(List.forAll(m -> m#age < Ripple.life(m#kind), Rehearsal.ripplesAfter(120)))
}
