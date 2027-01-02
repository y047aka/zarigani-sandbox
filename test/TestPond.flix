// 池の計算が守る約束。
mod TestPond {
    use Site.Site
    use Village.Village

    def valley(): Village = Rehearsal.openedAt(Site.Valley)

    def after(days: Int32, v: Village): Village = List.foldLeft((w, _) -> { let (next, _, _) = Village.step(w); next }, v, List.range(0, days))

    def adults(v: Village): Float64 = List.foldLeft((s, p) -> s + Census.adults(Pond.census(p)), 0.0, v#ponds)

    /// ほうっておいた池には、たくさんのザリガニがいて、水草がない。
    @Test
    def testUntendedPondTeems(): Unit \ Assert =
        let v = valley();
        Assert.assertTrue(adults(v) > 200.0);
        Assert.assertTrue(List.forAll(p -> Pond.plantCover(p) < 0.1, v#ponds))

    /// 同じ手順なら、必ず同じ結果になる。
    @Test
    def testSameDaysSameResult(): Unit \ Assert =
        Assert.assertEq(expected = adults(after(40, valley())), adults(after(40, valley())))

    /// 数がマイナスにならない。
    @Test
    def testCountsStayNonNegative(): Unit \ Assert =
        let v = after(200, valley());
        Assert.assertTrue(List.forAll(p -> Vector.forAll(q -> List.forAll(c -> Census.get(c, q#cray) >= 0.0, Census.classes()), p#patches), v#ponds))

    def balances(v: Village): List[Float64] = List.map(Pond.balance, v#ponds)

    /// 前と後の差が、どの池でも 0.001 匹に満たない。
    def isSame(before: List[Float64], later: List[Float64]): Bool = List.forAll(x -> Float64.abs(fst(x) - snd(x)) < 0.001, List.zip(before, later))

    /// 居場所を移しても、大きさごとの数は変わらない。
    @Test
    def testMovingKeepsCounts(): Unit \ Assert =
        let (before, later) = Rehearsal.moved(Site.Valley);
        Assert.assertTrue(isSame(before, later))

    /// 何もしない 1 年で、生まれた数・入った数・死んだ数・残った数のつじつまが合う。
    @Test
    def testUntendedYearBalances(): Unit \ Assert =
        let v = valley();
        Assert.assertTrue(isSame(balances(v), balances(after(365, v))))

    /// 罠・網・池干しを組み合わせ、冬を越しても、匹数のつじつまが合う。
    @Test
    def testTendedYearBalances(): Unit \ Assert =
        Assert.assertTrue(isSame(balances(valley()), balances(World.villageOf(Rehearsal.playing(Site.Valley, 400, World.initial())))))

    /// 水路から上ってくる池でも、匹数のつじつまが合う。
    @Test
    def testCanalYearBalances(): Unit \ Assert =
        Assert.assertTrue(isSame(balances(Rehearsal.openedAt(Site.Fringe)), balances(World.villageOf(Rehearsal.playing(Site.Fringe, 400, World.initial())))))

    /// 読み込んだ生態の値は、始めの 3 年から効く。子を放てるメスがいなければ、3 年後に稚ザリと S はいない。
    @Test
    def testLoadedEcologyShapesFirstYears(): Unit \ Assert =
        let eco = EcologyDoc.rec(EcologyDoc.defaults());
        let barren = EcologyDoc.Doc.Doc({ breeding = { success = 0.0 | eco#breeding } | eco });
        Assert.assertEq(expected = (0, true), Rehearsal.survivorsUnder(barren))

    /// 手入れを始めて 6 日で、ザリガニが入っている罠のマス。
    def filledTrap(v: Village): Option[Int32] = List.flatMap(p -> Map.toList(p#traps), v#ponds) |> List.find(x -> Trap.held(snd(x)) >= 1.0) |> Option.map(fst)

    def heldAt(k: Int32, v: Village): Option[Float64] = List.head(v#ponds) |> Option.flatMap(p -> Map.get(k, p#traps)) |> Option.map(Trap.held)

    /// 罠を引き上げると、罠は空になり、捕獲が増える。
    @Test
    def testHaulMovesTrapIntoCatches(): Unit \ Assert =
        let v = after(6, valley());
        Assert.assertEq(expected = Some(0.0), Option.flatMap(k -> heldAt(k, Village.haul(0, k, v)), filledTrap(v)));
        Assert.assertEq(expected = Some(true), Option.map(k -> Village.caught(Village.haul(0, k, v)) > Village.caught(v), filledTrap(v)))

    /// 罠を 1 つ引き上げた後の、週ごとの捕獲。
    def weeksAfterHaul(v: Village): Option[List[Float64]] = Option.map(k -> Village.weeklyCaught(Village.haul(0, k, v)), filledTrap(v))

    /// いま捕った分は、12 週の最後（いちばん新しい週）だけに入る。
    @Test
    def testHaulGoesToNewestWeek(): Unit \ Assert =
        let v = after(20, valley());
        Assert.assertEq(expected = Some(11 :: Nil), Option.map(ws -> Rehearsal.changedAt(Village.weeklyCaught(v), ws), weeksAfterHaul(v)))

    /// 2 つの池の仲間は、合わせて 10 人のまま動く。
    @Test
    def testAllotKeepsHelpersInRange(): Unit \ Assert =
        let v = Rehearsal.openedAt(Site.Fringe);
        Assert.assertEq(expected = 10, Village.allot(30, v)#upperHelpers);
        Assert.assertEq(expected = 0, Village.allot(-3, v)#upperHelpers)

    /// その行にある池のマスの数。
    def widthAt(y: Int32, site: Site): Int32 = let c = Site.chart(site); List.count(k -> Site.tile(k, c)#y == y, Site.cells(c))

    /// 堤は谷のくびれにある。堤ぎわの水面は、奥よりずっと狭い。
    @Test
    def testDamClosesTheNarrows(): Unit \ Assert =
        Assert.assertTrue(widthAt(13, Site.Valley) + 4 < widthAt(7, Site.Valley));
        Assert.assertTrue(widthAt(13, Site.Lake) + 4 < widthAt(7, Site.Lake))
}
