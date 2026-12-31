/// 場面作りと確かめのために、決まった手順で池を進める。
mod Rehearsal {
    use Site.Site
    use Village.Village

    // WhyNot: 遊びと同じ 3 年を待たない。描き出しの場面は、ほうっておいた池のあらましが合えばよいので 1 年で切り上げる。
    pub def openedAt(site: Site): Village =
        let ponds = List.map(s -> List.foldLeft((p, d) -> Pond.neglect(d, p), Pond.untended(Site.chart(s), 7), List.range(Pond.spinUpDays() - 364, Pond.spinUpDays() + 1)), Village.pondsOf(site));
        let known = Skill.starting(site);
        Village.open(site, ponds, known, Skill.costOf(known))

    /// 自動で遊ぶ役が days 日だけ手入れした所。
    pub def playing(site: Site, days: Int32, w: World.World): World.World =
        let plan = Balance.bestPlan(site);
        let s0 = { panels = Nil | World.begin(TuneDoc.rec(TuneDoc.defaults()), openedAt(site)) };
        let s = List.foldLeft((acc, _) -> {
            let (v, told, report) = Balance.day(plan, acc#village);
            let next = World.absorb(told, report, { village = v, notices = List.filter(n -> n#left > 0.0, List.map(n -> { left = n#left - 1.0 | n }, acc#notices)) | acc });
            { panels = Nil | next }
        }, s0, List.range(0, days));
        { screen = World.Screen.Play({ folk = Folk.step(TuneDoc.rec(TuneDoc.defaults()), s#village, 0.0, Nil) | s }) | w }

    /// 仲間の歩き方の記録。crews は居合わせた顔ぶれ、fastest は 1 秒あたりの速さの最大、states は役ごとの「歩いているか」。
    pub type alias Shift = { crews = Set[List[Folk.Role]], fastest = Float64, states = Map[Folk.Role, Set[Bool]] }

    /// 仲間に任せるスキルをどれも習得した谷あいの池で、同じ日のまま seconds 秒はたらかせて、0.1 秒ごとに見る。
    pub def shift(seconds: Int32): Shift =
        let dt = 0.1;
        let known = Set#{Skill.Skill.DipNetting, Skill.Skill.NetSquad, Skill.Skill.BurrowDigging, Skill.Skill.BurrowSquad, Skill.Skill.CageTrapping, Skill.Skill.TrapSquad};
        let v = Village.open(Site.Valley, Pond.untended(Site.chart(Site.Valley), 7) :: Nil, known, Skill.costOf(known));
        let tune = TuneDoc.rec(TuneDoc.defaults());
        let frames = List.scanLeft((folk, _) -> Folk.step(tune, v, dt, folk), Folk.step(tune, v, 0.0, Nil), List.range(0, seconds * 10));
        let paces = List.zip(frames, List.drop(1, frames)) |> List.flatMap(x -> List.zipWith((a, b) -> Folk.far(Folk.between(a#at, b#at)) / dt, fst(x), snd(x)));
        { crews = List.map(List.map(f -> f#role), frames) |> List.toSet,
          fastest = List.foldLeft(Float64.max, 0.0, paces),
          states = List.foldLeft((m, f) -> Map.insertWith(Set.union, f#role, Set#{f#isMoving}, m), Map.empty(), List.flatten(frames)) }

    /// 前と後で値が変わった所の番号（先頭が 0）。
    pub def changedAt(before: List[Float64], later: List[Float64]): List[Int32] =
        List.zip(before, later) |> List.zipWithIndex |> List.filterMap(x -> { let (i, (a, b)) = x; if (a != b) Some(i) else None })
}
