// 池の計算が守る約束。
mod TestPond {
    use Site.Site
    use Skill.Skill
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
        Assert.assertTrue(List.forAll(p -> List.forAll(c -> Census.get(c, Pond.census(p)) >= 0.0, Census.classes()), v#ponds))

    /// 罠を引き上げると、中のザリガニが捕獲に移って、罠は空になる。
    @Test
    def testHaulMovesTrapIntoCatches(): Unit \ Assert =
        let v = after(6, valley());
        let full = List.flatMap(p -> Map.toList(p#traps), v#ponds) |> List.find(x -> Trap.held(snd(x)) >= 1.0);
        let k = Option.map(fst, full) |> Option.getWithDefault(-1);
        let held = Option.map(x -> Trap.held(snd(x)), full) |> Option.getWithDefault(0.0);
        let hauled = Village.haul(0, k, v);
        Assert.assertTrue(held >= 1.0);
        Assert.assertTrue(Float64.abs(Village.caught(hauled) - Village.caught(v) - held) < 0.001);
        Assert.assertEq(expected = 0.0, List.flatMap(p -> Map.toList(p#traps), hauled#ponds) |> List.filter(x -> fst(x) == k) |> List.foldLeft((s, x) -> s + Trap.held(snd(x)), 0.0))

    /// 2 つの池の仲間は、合わせて 10 人のまま動く。
    @Test
    def testAllotKeepsHelpersInRange(): Unit \ Assert =
        let v = Rehearsal.openedAt(Site.Fringe);
        Assert.assertEq(expected = 10, Village.allot(30, v)#upperHelpers);
        Assert.assertEq(expected = 0, Village.allot(-3, v)#upperHelpers)
}
