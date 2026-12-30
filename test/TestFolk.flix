// 池で働く仲間の歩き方のきまり。
mod TestFolk {
    use Folk.{Person, Role}
    use Site.Site

    def dt(): Float64 = 0.1

    /// 仲間に任せるスキルをどれも習得した池で、同じ日のまま 60 秒はたらく間の、1 コマごとの姿。
    def shift(): List[List[Person]] =
        let known = Set#{Skill.Skill.DipNetting, Skill.Skill.NetSquad, Skill.Skill.BurrowDigging, Skill.Skill.BurrowSquad, Skill.Skill.CageTrapping, Skill.Skill.TrapSquad};
        let v = Village.open(Site.Valley, Pond.untended(Site.chart(Site.Valley), 7) :: Nil, known, 40);
        List.scanLeft((folk, _) -> Folk.step(v, dt(), folk), Folk.step(v, 0.0, Nil), List.range(0, 600))

    def strides(frames: List[List[Person]]): List[Float64] =
        List.zip(frames, List.drop(1, frames)) |> List.flatMap(x -> List.zipWith((a, b) -> Folk.far(Folk.between(a#at, b#at)), fst(x), snd(x)))

    /// 網・シャベル・見回りの 3 人が、ずっといる。
    @Test
    def testCrewStays(): Unit \ Assert =
        Assert.assertTrue(List.forAll(folk -> List.map(f -> f#role, folk) == Role.Netter :: Role.Digger :: Role.Elder :: Nil, shift()))

    /// どんなに遠くても、急がず、飛ばない。
    @Test
    def testNobodyRushes(): Unit \ Assert =
        Assert.assertTrue(List.forAll(d -> d <= Folk.pace() * dt() + 0.0001, strides(shift())))

    /// だれもが、歩く時と、立ち止まってはたらく時の両方を持つ。
    @Test
    def testEveryoneWalksAndWorks(): Unit \ Assert =
        let frames = shift();
        let states = role -> List.flatMap(folk -> List.filter(f -> f#role == role, folk) |> List.map(f -> f#isMoving), frames) |> List.toSet;
        Assert.assertTrue(List.forAll(role -> states(role) == Set#{true, false}, Role.Netter :: Role.Digger :: Role.Elder :: Nil))
}
