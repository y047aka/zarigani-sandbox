// すみやすさと、昼と夜の居場所。
mod TestSuitability {
    use Site.{Shore, Site}

    type alias Spot = { temperature = Float64, oxygen = Float64, shore = Shore, plant = Float64, food = Float64 }

    def spot(): Spot = { temperature = 24.0, oxygen = 6.0, shore = Shore.Natural, plant = 0.0, food = 3.0 }

    def rate(s: Spot): Suitability.Rating =
        (Suitability.rate(EcologyDoc.defaults()))((s#temperature, s#temperature), (s#oxygen, s#oxygen), s#shore, s#plant, s#food)

    /// 条件が変わらなければ、分布は「すみやすさ × いまと隣の合計」に比例する形へ落ち着く。
    @Test
    def testStrollSettlesToTheExpectedShape(): Unit \ Assert =
        Assert.assertTrue(Vector.forAll(x -> Float64.abs(fst(x) - snd(x)) < 0.02 * snd(x), Rehearsal.strolled(4000)))

    /// 稚ザリは、成体より酸素の多い所でないとすみにくい。
    @Test
    def testYoungNeedMoreOxygen(): Unit \ Assert =
        let r = rate({ oxygen = 1.5 | spot() });
        Assert.assertTrue(r#youngNight < r#olderNight)

    /// 昼は岸のほうが沖よりすみやすく、夜は同じ。
    @Test
    def testShelterMattersByDay(): Unit \ Assert =
        let (bank, open) = (rate(spot()), rate({ shore = Shore.Offshore | spot() }));
        Assert.assertEq(expected = (true, true), (bank#olderDay > open#olderDay, bank#olderNight == open#olderNight))

    /// 31℃より熱い所と 12℃より冷たい所は、好む水温の所よりずっとすみにくい。
    @Test
    def testHotAndColdAreAvoided(): Unit \ Assert =
        let at = t -> rate({ temperature = t | spot() })#olderNight;
        Assert.assertEq(expected = (true, true), (at(32.0) < 0.1 * at(24.0), at(10.0) < 0.1 * at(24.0)))

    /// 7 月下旬の谷の池で、底の酸素が 2mg/L より少ない所（底の 1 割あまり）にいる成体は、100 匹に 3 匹より少ない。
    @Test
    def testAdultsAvoidLowOxygenInSummer(): Unit \ Assert =
        let x = Rehearsal.dayAndNight(Site.Valley, 200);
        Assert.assertTrue(Rehearsal.shareAt(x#airless, x#night) < 0.03)

    /// 秋の昼は、夜より多くの成体が岸にいる。夏の昼は浅い岸が暑すぎるので、この差は出ない。
    @Test
    def testAdultsReturnToTheBankByDay(): Unit \ Assert =
        let x = Rehearsal.dayAndNight(Site.Valley, 285);
        Assert.assertTrue(Rehearsal.shareAt(x#shore, x#day) > Rehearsal.shareAt(x#shore, x#night) + 0.05)
}
