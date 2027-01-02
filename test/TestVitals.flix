// 食べる・食べられる・死ぬ・育つ・産む。文献の目安は docs/design/ecology-model.md の 8 節。
mod TestVitals {
    use Census.{Build, Census, Class, Phase}
    use Site.{Footing, Shore, Site}

    def place(): Crayfish.Habitat =
        { temperature = 24.0, activity = 1.0, footing = Footing.Submerged(0.5), shore = Shore.Natural, plant = 0.0, carp = 0.0, isFalling = false, oxygen = 8.0, noon = 25.0 }

    def live(h: Crayfish.Habitat, food: Float64, c: Census): Crayfish.Life = (Crayfish.living(EcologyDoc.defaults()))(h, food, c)

    def large(n: Float64): Census = Census.only(Class.Adult(Build.Large, Phase.Active), n)

    def withHatchlings(): Census = Census.add(Census.only(Class.Hatchling, 10.0), large(3.0))

    /// 5 月生まれは、翌年 2 月に頭胸甲長 25〜28mm になる [R02]。餌は、ほうっておいた池の平均に近い量。
    @Test
    def testGrowthMatchesTheField(): Unit \ Assert =
        let length = Rehearsal.lengthAfter(EcologyDoc.defaults(), 8.0, 290);
        Assert.assertTrue(length >= 25.0 and length <= 28.0)

    /// 成体の自然死亡は、1 年あたりの瞬間率で 0.93〜2.83 [R02]。
    @Test
    def testAdultMortalityMatchesTheField(): Unit \ Assert =
        Assert.assertTrue(List.forAll(y -> y#mortality >= 0.93 and y#mortality <= 2.83, Rehearsal.yearsAlone(Site.Terrace, 4)))

    /// ほうっておいた谷あいの池で、罠に入りうる大きさの密度は、高密度の試験池の約 1 匹/m² [R43] の半分から 1.5 倍に入る。
    @Test
    def testDensityMatchesTheField(): Unit \ Assert =
        let density = Trials.wildDensity();
        Assert.assertTrue(density >= 0.5 and density <= 1.5)

    /// 連続捕獲装置は、1 週に 1 台 40〜200 匹（文献は 50〜200 匹 [R42]）、1 年で成体を 1〜3 割に減らす（文献は約 1/5 [R46]）。
    @Test
    def testDeviceCatchesLikeTheField(): Unit \ Assert =
        let haul = Trials.deviceHaul();
        Assert.assertEq(expected = (true, true), (haul#week >= 40.0 and haul#week <= 200.0, haul#adults >= 0.1 and haul#adults <= 0.3))

    /// 値を 1 つ替えると、その値だけが変わる。
    @Test
    def testOneValueIsReplaced(): Unit \ Assert =
        let (before, after) = (EcologyDoc.rec(EcologyDoc.defaults()), EcologyDoc.rec(EcologyDoc.withValue("growth", "rate", 2.0, EcologyDoc.defaults())));
        Assert.assertEq(expected = (2.0, before#growth#maxLength, before#death#base), (after#growth#rate, after#growth#maxLength, after#death#base))

    /// 死んだ数と、生き残った数を足すと、始めの数になる。
    @Test
    def testDeathsAddUp(): Unit \ Assert =
        let r = live({ carp = 2.0 | place() }, 3.0, withHatchlings());
        Assert.assertTrue(Float64.abs(Census.total(r#alive) + Census.total(r#byCarp) + r#died - 13.0) < 1.0e-9)

    /// 同じ大きさどうしでは、共食いは起きない。
    @Test
    def testEqualsAreNotEaten(): Unit \ Assert = Assert.assertEq(expected = 0.0, live(place(), 3.0, large(5.0))#eaten)

    /// 水草があると、共食いが減る。
    @Test
    def testPlantsHideTheYoung(): Unit \ Assert =
        Assert.assertTrue(live({ plant = 0.8 | place() }, 3.0, withHatchlings())#eaten < live(place(), 3.0, withHatchlings())#eaten)

    /// 底の酸素が尽きた所と、昼に熱くなりすぎた所では、よけいに死ぬ。
    @Test
    def testAirlessAndHotPlacesKill(): Unit \ Assert =
        let died = h -> live(h, 3.0, large(5.0))#died;
        Assert.assertEq(expected = (true, true), (died({ oxygen = 0.3 | place() }) > died(place()), died({ noon = 35.0 | place() }) > died(place())))

    /// 餌の多い所ほど、育って次の区分へ移るものが多い。
    @Test
    def testFoodSpeedsGrowth(): Unit \ Assert =
        let grown = food -> Census.get(Class.Juvenile, live(place(), food, Census.only(Class.Hatchling, 10.0))#alive);
        Assert.assertTrue(grown(10.0) > grown(1.0))

    /// 大きなメスほど、ひと腹の数が多い。
    @Test
    def testLargerMothersHaveMoreYoung(): Unit \ Assert =
        let (medium, big) = Crayfish.broodSizes(EcologyDoc.defaults());
        Assert.assertTrue(big > medium)
}
