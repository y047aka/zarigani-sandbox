/// 習得できる技・道具・知恵。効き目そのものは PondSim と Village が見る。
mod Skill {
    use Site.Site
    use fge::GameCatalog

    enum Skill with Eq, Order, ToString {
        case DipNetting case SkilledNetting case NetSquad case BurrowDigging case BurrowSquad
        case CageTrapping case MoreCages case TrapSquad case ManyCages case FinerMesh case TwinRooms
        case SundayClass case DrainingTogether
        case SizeSurvey case WeedBundles case TrapLog case TrapScouts case BurrowSurvey case WinterLowering
        case InflowSurvey case CanalNet case LandSurvey case SheetFence
        case WeedFence case RefugeTub case CarpRelease case MoreCarp case ManyCarp case CrowdedCarp
    }

    pub enum Branch with Eq, Order, ToString { case Searching case Trapping case Community case Research case Restoring }

    pub type alias Node = { branch = Branch, parent = Option[Skill], cost = Int32, at = (Float64, Int32) }

    pub def all(): List[Skill] = GameCatalog.Entry.all()

    instance GameCatalog.Entry[Skill] {
        pub def section(_: Skill): String = "スキル"
        pub def all(): List[Skill] = List#{Skill.DipNetting, Skill.SkilledNetting, Skill.NetSquad, Skill.BurrowDigging, Skill.BurrowSquad, Skill.CageTrapping, Skill.MoreCages, Skill.TrapSquad, Skill.ManyCages, Skill.FinerMesh, Skill.TwinRooms, Skill.SundayClass, Skill.DrainingTogether, Skill.SizeSurvey, Skill.WeedBundles, Skill.TrapLog, Skill.TrapScouts, Skill.BurrowSurvey, Skill.WinterLowering, Skill.InflowSurvey, Skill.CanalNet, Skill.LandSurvey, Skill.SheetFence, Skill.WeedFence, Skill.RefugeTub, Skill.CarpRelease, Skill.MoreCarp, Skill.ManyCarp, Skill.CrowdedCarp}
        pub def label(k: Skill): GameCatalog.Label = match k {
            case Skill.DipNetting => { name = "たも網 I", group = heading(node(k)#branch) }
            case Skill.SkilledNetting => { name = "たも網 II", group = heading(node(k)#branch) }
            case Skill.NetSquad => { name = "網を任せる", group = heading(node(k)#branch) }
            case Skill.BurrowDigging => { name = "巣穴掘り", group = heading(node(k)#branch) }
            case Skill.BurrowSquad => { name = "巣穴掘りを任せる", group = heading(node(k)#branch) }
            case Skill.CageTrapping => { name = "かご罠", group = heading(node(k)#branch) }
            case Skill.MoreCages => { name = "罠を増やす I", group = heading(node(k)#branch) }
            case Skill.ManyCages => { name = "罠を増やす II", group = heading(node(k)#branch) }
            case Skill.TrapSquad => { name = "罠を任せる", group = heading(node(k)#branch) }
            case Skill.FinerMesh => { name = "罠の改良 I", group = heading(node(k)#branch) }
            case Skill.TwinRooms => { name = "罠の改良 II", group = heading(node(k)#branch) }
            case Skill.SundayClass => { name = "日曜の親子教室", group = heading(node(k)#branch) }
            case Skill.DrainingTogether => { name = "池干しと捕獲", group = heading(node(k)#branch) }
            case Skill.SizeSurvey => { name = "大きさを測る調査", group = heading(node(k)#branch) }
            case Skill.WeedBundles => { name = "人工水草", group = heading(node(k)#branch) }
            case Skill.TrapLog => { name = "罠ごとの記録", group = heading(node(k)#branch) }
            case Skill.TrapScouts => { name = "罠の再配置", group = heading(node(k)#branch) }
            case Skill.BurrowSurvey => { name = "巣穴の調査", group = heading(node(k)#branch) }
            case Skill.WinterLowering => { name = "冬の水位下げ", group = heading(node(k)#branch) }
            case Skill.InflowSurvey => { name = "入ってくる道の調査", group = heading(node(k)#branch) }
            case Skill.CanalNet => { name = "水路の網", group = heading(node(k)#branch) }
            case Skill.LandSurvey => { name = "陸の移動の調査", group = heading(node(k)#branch) }
            case Skill.SheetFence => { name = "波板の囲い", group = heading(node(k)#branch) }
            case Skill.WeedFence => { name = "水草の囲い", group = heading(node(k)#branch) }
            case Skill.RefugeTub => { name = "避難ビオトープ", group = heading(node(k)#branch) }
            case Skill.CarpRelease => { name = "コイの放流 I", group = heading(node(k)#branch) }
            case Skill.MoreCarp => { name = "コイの放流 II", group = heading(node(k)#branch) }
            case Skill.ManyCarp => { name = "コイの放流 III", group = heading(node(k)#branch) }
            case Skill.CrowdedCarp => { name = "コイの放流 IV", group = heading(node(k)#branch) }
        }
    }

    pub def heading(b: Branch): String = match b {
        case Branch.Searching => "技"
        case Branch.Trapping => "罠"
        case Branch.Community => "地域"
        case Branch.Research => "研究"
        case Branch.Restoring => "水辺"
    }

    /// 自分たちでザリガニを捕る株か、地域の人たちと池に手を入れる株か。
    pub def isCatching(b: Branch): Bool = b == Branch.Searching or b == Branch.Trapping

    // WhyNot: at を枝ごとの相対にしない。線は株の上の 2 点を結ぶ。
    /// at は株の中の（列, 段）。枝分かれの上は、下の 2 つの真ん中の列に置く。
    pub def node(s: Skill): Node = match s {
        case Skill.DipNetting => { branch = Branch.Searching, parent = None, cost = 1, at = (1.0, 0) }
        case Skill.SkilledNetting => { branch = Branch.Searching, parent = Some(Skill.DipNetting), cost = 1, at = (0.5, 1) }
        case Skill.NetSquad => { branch = Branch.Searching, parent = Some(Skill.SkilledNetting), cost = 3, at = (0.5, 2) }
        case Skill.BurrowDigging => { branch = Branch.Searching, parent = Some(Skill.DipNetting), cost = 1, at = (1.5, 1) }
        case Skill.BurrowSquad => { branch = Branch.Searching, parent = Some(Skill.BurrowDigging), cost = 3, at = (1.5, 2) }
        case Skill.CageTrapping => { branch = Branch.Trapping, parent = None, cost = 1, at = (3.5, 0) }
        case Skill.MoreCages => { branch = Branch.Trapping, parent = Some(Skill.CageTrapping), cost = 3, at = (2.5, 1) }
        case Skill.ManyCages => { branch = Branch.Trapping, parent = Some(Skill.MoreCages), cost = 4, at = (2.5, 2) }
        case Skill.TrapSquad => { branch = Branch.Trapping, parent = Some(Skill.CageTrapping), cost = 3, at = (4.5, 1) }
        case Skill.FinerMesh => { branch = Branch.Trapping, parent = Some(Skill.CageTrapping), cost = 3, at = (3.5, 1) }
        case Skill.TwinRooms => { branch = Branch.Trapping, parent = Some(Skill.FinerMesh), cost = 4, at = (3.5, 2) }
        case Skill.SundayClass => { branch = Branch.Community, parent = None, cost = 1, at = (0.0, 0) }
        case Skill.DrainingTogether => { branch = Branch.Community, parent = Some(Skill.SundayClass), cost = 3, at = (0.0, 1) }
        case Skill.SizeSurvey => { branch = Branch.Research, parent = None, cost = 1, at = (1.0, 0) }
        case Skill.WeedBundles => { branch = Branch.Research, parent = Some(Skill.SizeSurvey), cost = 2, at = (2.0, 0) }
        case Skill.TrapLog => { branch = Branch.Research, parent = Some(Skill.SizeSurvey), cost = 1, at = (1.0, 1) }
        case Skill.TrapScouts => { branch = Branch.Research, parent = Some(Skill.TrapLog), cost = 3, at = (2.0, 1) }
        case Skill.BurrowSurvey => { branch = Branch.Research, parent = Some(Skill.TrapLog), cost = 1, at = (1.0, 2) }
        case Skill.WinterLowering => { branch = Branch.Research, parent = Some(Skill.BurrowSurvey), cost = 2, at = (2.0, 2) }
        case Skill.InflowSurvey => { branch = Branch.Research, parent = Some(Skill.BurrowSurvey), cost = 1, at = (1.0, 3) }
        case Skill.CanalNet => { branch = Branch.Research, parent = Some(Skill.InflowSurvey), cost = 3, at = (2.0, 3) }
        case Skill.LandSurvey => { branch = Branch.Research, parent = Some(Skill.InflowSurvey), cost = 1, at = (1.0, 4) }
        case Skill.SheetFence => { branch = Branch.Research, parent = Some(Skill.LandSurvey), cost = 2, at = (2.0, 4) }
        case Skill.WeedFence => { branch = Branch.Restoring, parent = None, cost = 3, at = (4.0, 0) }
        case Skill.RefugeTub => { branch = Branch.Restoring, parent = Some(Skill.WeedFence), cost = 2, at = (4.0, 1) }
        case Skill.CarpRelease => { branch = Branch.Restoring, parent = None, cost = 1, at = (5.0, 0) }
        case Skill.MoreCarp => { branch = Branch.Restoring, parent = Some(Skill.CarpRelease), cost = 1, at = (5.0, 1) }
        case Skill.ManyCarp => { branch = Branch.Restoring, parent = Some(Skill.MoreCarp), cost = 1, at = (5.0, 2) }
        case Skill.CrowdedCarp => { branch = Branch.Restoring, parent = Some(Skill.ManyCarp), cost = 1, at = (5.0, 3) }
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

    /// その池から始めるとき、はじめから習得しているもの。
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
        steps * 3 * (if (isPaired(site)) 2 else 1)

    pub def bundles(site: Site): Int32 = if (isPaired(site)) 10 else 5

    pub def carpOf(s: Skill): Int32 =
        if (List.memberOf(s, Skill.CarpRelease :: Skill.MoreCarp :: Skill.ManyCarp :: Skill.CrowdedCarp :: Nil)) 3 else 0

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
