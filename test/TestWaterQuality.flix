// 場所ごとの水温と酸素。
mod TestWaterQuality {
    use Site.Site

    def law(): EcologyDoc.Doc = EcologyDoc.defaults()

    /// 水草のない、平均の水温の所の底の酸素。
    def bareOxygen(temperature: Float64, depth: Float64): Float64 =
        fst(WaterQuality.bottomOxygen(law(), { pond = temperature, here = temperature, depth = depth, plant = 0.0, settled = 0.0 }))

    /// 空気とつり合う酸素は、真水の表の値（22℃で 8.73mg/L・R128）に合う。
    @Test
    def testSaturationFollowsTheTable(): Unit \ Assert =
        Assert.assertTrue(Float64.abs(WaterQuality.saturation(22.0) - 8.73) < 0.1)

    /// 夏は 2m の底に酸素がほとんど無く、浅い所には足りている。冬は深い所まで混ざる。
    @Test
    def testSummerDeepBottomLacksOxygen(): Unit \ Assert =
        Assert.assertEq(expected = (true, true, true), (bareOxygen(27.0, 2.0) < 0.5, bareOxygen(27.0, 0.5) > 4.0, bareOxygen(5.0, 2.0) > 10.0))

    /// 昼と夜の水温の差は、浅い所ほど大きい。
    @Test
    def testShallowWaterSwingsMore(): Unit \ Assert =
        let (day, night) = WaterQuality.dayAndNight(law(), 20.0, 0.2);
        let (deepDay, deepNight) = WaterQuality.dayAndNight(law(), 20.0, 1.5);
        Assert.assertTrue(day - night > deepDay - deepNight)

    /// 真夏の夜明けに底の酸素が 2mg/L より少ない所は、谷と下の大きな池では 1 割から 2 割。棚田と里はずれの池には無い。
    @Test
    def testBigPondsHaveLowOxygenInSummer(): Unit \ Assert =
        let isSome = x -> x > 0.1 and x < 0.2;
        Assert.assertEq(expected = (true, true, 0.0, 0.0),
            (isSome(Rehearsal.lowOxygen(Site.Valley)), isSome(Rehearsal.lowOxygen(Site.Lake)), Rehearsal.lowOxygen(Site.Terrace), Rehearsal.lowOxygen(Site.Fringe)))

    /// 池を深くしても、水草がよく育つ 60cm より浅い所が半分より多く残り、底にがけが無い（隣のマスとの差が 1m より小さい）。
    @Test
    def testPondsKeepShallowsWithoutCliffs(): Unit \ Assert =
        let isFine = site -> { let (shallows, step) = Rehearsal.bedOf(site); shallows > 0.5 and step < 1.0 };
        Assert.assertEq(expected = (true, true, true, true), (isFine(Site.Terrace), isFine(Site.Valley), isFine(Site.Fringe), isFine(Site.Lake)))
}
