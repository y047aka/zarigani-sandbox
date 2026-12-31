// 池で働く仲間の歩き方のきまり。
mod TestFolk {
    use Folk.Role

    /// 網・シャベル・見回りの 3 人が、ずっといる。
    @Test
    def testCrewStays(): Unit \ Assert =
        Assert.assertEq(expected = Set#{Role.Netter :: Role.Digger :: Role.Elder :: Nil}, Rehearsal.shift(60)#crews)

    /// 持ち場がどんなに遠くても、急がず、飛ばない。
    @Test
    def testNobodyRushes(): Unit \ Assert =
        Assert.assertTrue(Rehearsal.shift(60)#fastest < TuneDoc.rec(TuneDoc.defaults())#crewPace + 0.001)

    /// だれもが、歩く時と、立ち止まってはたらく時の両方を持つ。
    @Test
    def testEveryoneWalksAndWorks(): Unit \ Assert =
        let both = Set#{true, false};
        Assert.assertEq(expected = Map#{Role.Netter => both, Role.Digger => both, Role.Elder => both}, Rehearsal.shift(60)#states)
}
