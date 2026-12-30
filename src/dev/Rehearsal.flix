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
        let s0 = { panels = Nil | World.begin(openedAt(site)) };
        let s = List.foldLeft((acc, _) -> {
            let (v, told, report) = Balance.day(plan, acc#village);
            let next = World.absorb(told, report, { village = v, notices = List.filter(n -> n#left > 0.0, List.map(n -> { left = n#left - 1.0 | n }, acc#notices)) | acc });
            { panels = Nil | next }
        }, s0, List.range(0, days));
        { screen = World.Screen.Play({ folk = Folk.step(s#village, 0.0, Nil) | s }) | w }
}
