/// 習得できる技・道具・知恵。効き目そのものは PondSim と Village が見る。
mod Skill {
    use Site.Site

    enum Skill with Eq, Order, ToString {
        case DipNetting case SkilledNetting case NetSquad case BurrowDigging case BurrowSquad
        case CageTrapping case MoreCages case ManyCages case TrapSquad case FinerMesh case TwinRooms
        case SundayClass case DrainingTogether
        case SizeSurvey case WeedBundles case TrapLog case TrapScouts case BurrowSurvey case WinterLowering
        case InflowSurvey case CanalNet case LandSurvey case SheetFence
        case WeedFence case RefugeTub case Carp1 case Carp2 case Carp3 case Carp4
    }

    pub enum Branch with Eq, Order, ToString { case Searching case Trapping case Community case Research case Restoring }

    pub type alias Node = { branch = Branch, parent = Option[Skill], cost = Int32, at = (Int32, Int32) }

    pub def all(): List[Skill] =
        Skill.DipNetting :: Skill.SkilledNetting :: Skill.NetSquad :: Skill.BurrowDigging :: Skill.BurrowSquad ::
        Skill.CageTrapping :: Skill.MoreCages :: Skill.ManyCages :: Skill.TrapSquad :: Skill.FinerMesh :: Skill.TwinRooms ::
        Skill.SundayClass :: Skill.DrainingTogether ::
        Skill.SizeSurvey :: Skill.WeedBundles :: Skill.TrapLog :: Skill.TrapScouts :: Skill.BurrowSurvey :: Skill.WinterLowering ::
        Skill.InflowSurvey :: Skill.CanalNet :: Skill.LandSurvey :: Skill.SheetFence ::
        Skill.WeedFence :: Skill.RefugeTub :: Skill.Carp1 :: Skill.Carp2 :: Skill.Carp3 :: Skill.Carp4 :: Nil

    // WhyNot: at を枝ごとの相対にしない。スキルの画面は 1 枚の表で、線は表の上の 2 点を結ぶ。
    /// at は画面の表の（列, 段）。
    pub def node(s: Skill): Node = match s {
        case Skill.DipNetting => { branch = Branch.Searching, parent = None, cost = 2, at = (0, 0) }
        case Skill.SkilledNetting => { branch = Branch.Searching, parent = Some(Skill.DipNetting), cost = 2, at = (0, 1) }
        case Skill.NetSquad => { branch = Branch.Searching, parent = Some(Skill.SkilledNetting), cost = 3, at = (0, 2) }
        case Skill.BurrowDigging => { branch = Branch.Searching, parent = Some(Skill.DipNetting), cost = 2, at = (1, 1) }
        case Skill.BurrowSquad => { branch = Branch.Searching, parent = Some(Skill.BurrowDigging), cost = 3, at = (1, 2) }
        case Skill.CageTrapping => { branch = Branch.Trapping, parent = None, cost = 2, at = (3, 0) }
        case Skill.MoreCages => { branch = Branch.Trapping, parent = Some(Skill.CageTrapping), cost = 3, at = (2, 1) }
        case Skill.ManyCages => { branch = Branch.Trapping, parent = Some(Skill.MoreCages), cost = 4, at = (2, 2) }
        case Skill.TrapSquad => { branch = Branch.Trapping, parent = Some(Skill.CageTrapping), cost = 3, at = (3, 1) }
        case Skill.FinerMesh => { branch = Branch.Trapping, parent = Some(Skill.CageTrapping), cost = 3, at = (4, 1) }
        case Skill.TwinRooms => { branch = Branch.Trapping, parent = Some(Skill.FinerMesh), cost = 4, at = (4, 2) }
        case Skill.SundayClass => { branch = Branch.Community, parent = None, cost = 1, at = (0, 0) }
        case Skill.DrainingTogether => { branch = Branch.Community, parent = Some(Skill.SundayClass), cost = 3, at = (0, 1) }
        case Skill.SizeSurvey => { branch = Branch.Research, parent = None, cost = 1, at = (1, 0) }
        case Skill.WeedBundles => { branch = Branch.Research, parent = Some(Skill.SizeSurvey), cost = 2, at = (2, 0) }
        case Skill.TrapLog => { branch = Branch.Research, parent = Some(Skill.SizeSurvey), cost = 1, at = (1, 1) }
        case Skill.TrapScouts => { branch = Branch.Research, parent = Some(Skill.TrapLog), cost = 3, at = (2, 1) }
        case Skill.BurrowSurvey => { branch = Branch.Research, parent = Some(Skill.TrapLog), cost = 1, at = (1, 2) }
        case Skill.WinterLowering => { branch = Branch.Research, parent = Some(Skill.BurrowSurvey), cost = 2, at = (2, 2) }
        case Skill.InflowSurvey => { branch = Branch.Research, parent = Some(Skill.BurrowSurvey), cost = 1, at = (1, 3) }
        case Skill.CanalNet => { branch = Branch.Research, parent = Some(Skill.InflowSurvey), cost = 3, at = (2, 3) }
        case Skill.LandSurvey => { branch = Branch.Research, parent = Some(Skill.InflowSurvey), cost = 1, at = (1, 4) }
        case Skill.SheetFence => { branch = Branch.Research, parent = Some(Skill.LandSurvey), cost = 2, at = (2, 4) }
        case Skill.WeedFence => { branch = Branch.Restoring, parent = None, cost = 3, at = (3, 0) }
        case Skill.RefugeTub => { branch = Branch.Restoring, parent = Some(Skill.WeedFence), cost = 2, at = (3, 1) }
        case Skill.Carp1 => { branch = Branch.Restoring, parent = None, cost = 1, at = (4, 0) }
        case Skill.Carp2 => { branch = Branch.Restoring, parent = Some(Skill.Carp1), cost = 1, at = (4, 1) }
        case Skill.Carp3 => { branch = Branch.Restoring, parent = Some(Skill.Carp2), cost = 1, at = (4, 2) }
        case Skill.Carp4 => { branch = Branch.Restoring, parent = Some(Skill.Carp3), cost = 1, at = (4, 3) }
    }

    pub def cost(s: Skill): Int32 = node(s)#cost

    pub def costOf(ss: Set[Skill]): Int32 = Set.foldLeft((n, s) -> n + cost(s), 0, ss)

    pub def stage(site: Site): Int32 = match site {
        case Site.Terrace => 1
        case Site.Valley => 2
        case Site.Fringe => 3
        case Site.Lake => 3
    }

    /// どの池から習得できるか。
    pub def opensAt(s: Skill): Site = match node(s)#branch {
        case Branch.Searching => Site.Terrace
        case Branch.Trapping => Site.Terrace
        case _ => if (List.memberOf(s, Skill.InflowSurvey :: Skill.CanalNet :: Skill.LandSurvey :: Skill.SheetFence :: Nil)) Site.Fringe else Site.Valley
    }

    pub def isTaught(site: Site, s: Skill): Bool = stage(site) >= stage(opensAt(s))

    /// その池から始めるとき、はじめから身についているもの。
    pub def starting(site: Site): Set[Skill] = match site {
        case Site.Terrace => Set#{}
        case Site.Valley => Set#{Skill.DipNetting, Skill.SkilledNetting, Skill.NetSquad, Skill.BurrowDigging, Skill.CageTrapping}
        case _ => Set#{Skill.DipNetting, Skill.SkilledNetting, Skill.NetSquad, Skill.CageTrapping, Skill.TrapSquad, Skill.MoreCages, Skill.ManyCages,
                       Skill.FinerMesh, Skill.SundayClass, Skill.SizeSurvey, Skill.TrapLog, Skill.TrapScouts, Skill.BurrowSurvey,
                       Skill.WinterLowering, Skill.WeedFence, Skill.RefugeTub, Skill.DrainingTogether}
    }

    def isPaired(site: Site): Bool = stage(site) == 3

    /// 持っている罠の数（2 つの池では合わせた数）。
    pub def cages(site: Site, known: Set[Skill]): Int32 =
        let steps = if (Set.memberOf(Skill.ManyCages, known)) 3 else if (Set.memberOf(Skill.MoreCages, known)) 2
                    else if (Set.memberOf(Skill.CageTrapping, known)) 1 else 0;
        steps * 5 * (if (isPaired(site)) 2 else 1)

    pub def bundles(site: Site): Int32 = if (isPaired(site)) 10 else 5

    pub def carpOf(s: Skill): Int32 =
        if (List.memberOf(s, Skill.Carp1 :: Skill.Carp2 :: Skill.Carp3 :: Skill.Carp4 :: Nil)) 3 else 0

    /// n 点目までに捕る数。
    pub def caughtFor(site: Site, n: Int32): Int32 = match site {
        case Site.Terrace => 15 * n + 4 * n * (n - 1)
        case Site.Valley => 200 * n
        case _ => 300 * n + 6 * n * (n - 1)
    }

    pub def pointsFrom(site: Site, caught: Float64): Int32 =
        def go(n: Int32): Int32 = if (caught >= Int32.toFloat64(caughtFor(site, n + 1))) go(n + 1) else n;
        go(0)
}
