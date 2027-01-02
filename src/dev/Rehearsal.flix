/// 場面作りと確かめのために、決まった手順で池を進める。
mod Rehearsal {
    use Site.Site
    use Story.Story
    use Village.Village
    use fge::{Num, Vec2}

    // WhyNot: 遊びと同じ 3 年を待たない。描き出しの場面は、ほうっておいた池のあらましが合えばよいので 1 年で切り上げる。
    pub def openedAt(site: Site): Village =
        let ponds = List.map(s -> List.foldLeft((p, d) -> Pond.neglect(d, p), Pond.untended(EcologyDoc.defaults(), Site.chart(s), 7), List.range(Pond.spinUpDays() - 364, Pond.spinUpDays() + 1)), Village.pondsOf(site));
        let known = Skill.starting(site);
        Village.open(site, ponds, known, Skill.costOf(known))

    /// 池の大きさごとの匹数の、1 回の移動の前と後。
    pub def moved(site: Site): (List[Float64], List[Float64]) =
        let v = openedAt(site);
        let p = List.head(v#ponds) |> Option.getWithDefault(Pond.untended(EcologyDoc.defaults(), Site.chart(site), 7));
        let counts = ps -> List.map(cl -> Census.get(cl, Field.sumOf(ps)), Census.classes());
        (counts(p#patches), counts(movedNight(Village.envOf(0, v), p) |> Field.settle(Pond.dayOf(Village.envOf(0, v), p), ratings(Village.envOf(0, v), p))))

    def ratings(e: Pond.Env, p: Pond.Pond): Vector[Suitability.Rating] = Pond.suitability(e, Pond.dayOf(e, p), p)

    def movedNight(e: Pond.Env, p: Pond.Pond): Vector[Field.Patch] = Field.roam(Pond.dayOf(e, p), ratings(e, p), p#traps, p#patches)

    /// ザリガニが入り込んだばかりの池の、7 月下旬の夜明けに、底の酸素が 2mg/L より少ないマスの割合。
    pub def lowOxygen(site: Site): Float64 =
        let p = Pond.untended(EcologyDoc.defaults(), Site.chart(site), 7);
        let e = { day = midsummer(), regime = Water.Regime.Full, turn = None, known = Set#{}, share = { here = 1, among = 1, takesRest = false } };
        let d = Pond.dayOf(e, p);
        Int32.toFloat64(List.count(k -> snd(Pond.bottomOxygen(k, e, d, p)) < 2.0, Pond.cells(p))) / Int32.toFloat64(List.length(Pond.cells(p)))

    /// 1 月 1 日から数えて 200 日めにあたる日。
    def midsummer(): Int32 = List.find(d -> Cal.doyOf(d) == 200, List.range(0, 366)) |> Option.getWithDefault(0)

    /// 満水で 60cm より浅いマスの割合と、隣のマスとの深さの差の最大（m）。
    pub def bedOf(site: Site): (Float64, Float64) =
        let tiles = Site.chart(site)#tiles;
        let steps = Vector.map(t -> List.foldLeft((m, n) -> Float64.max(m, Float64.abs(Vector.get(n, tiles)#depth - t#depth)), 0.0, t#near), tiles);
        (Int32.toFloat64(Vector.count(t -> t#depth < 0.6, tiles)) / Int32.toFloat64(Vector.length(tiles)), Vector.foldLeft(Float64.max, 0.0, steps))

    /// doy の日まで 3 年あまりほうっておいた池の、昼と夜の居場所。1 月 1 日を 0 とした通日で指す。
    pub def dayAndNight(site: Site, doy: Int32): { site = Site, day = Vector[Field.Patch], night = Vector[Field.Patch], airless = Vector[Bool], shore = Vector[Bool], deep = Vector[Bool] } =
        let days = List.range(1, 1400) |> List.filter(n -> n > 1000 and Cal.doyOf(n) == doy) |> List.head |> Option.getWithDefault(1000);
        let p = List.foldLeft((q, n) -> Pond.neglect(n, q), Pond.untended(EcologyDoc.defaults(), Site.chart(site), 7), List.range(1, days));
        let e = { day = days, regime = Water.Regime.Full, turn = None, known = Set#{}, share = { here = 1, among = 1, takesRest = false } };
        let d = Pond.dayOf(e, p);
        let night = movedNight(e, p);
        { site = site, day = Field.settle(d, ratings(e, p), night), night = night,
          airless = Vector.mapWithIndex((k, _) -> snd(Pond.bottomOxygen(k, e, d, p)) < 2.0, d#tiles), shore = Vector.map(t -> t#shore != Site.Shore.Offshore, d#tiles),
          deep = Vector.map(t -> match Site.footing(d#drawdown, t) { case Site.Footing.Submerged(z) => z > 1.0 case _ => false }, d#tiles) }

    /// isThere のマスにいる、動いている成体の割合。
    pub def shareAt(isThere: Vector[Bool], ps: Vector[Field.Patch]): Float64 =
        let n = Vector.zipWith((b, q) -> (if (b) Census.active(q#cray) else 0.0, Census.active(q#cray)), isThere, ps);
        let (here, all) = Vector.foldLeft((a, x) -> (fst(a) + fst(x), snd(a) + snd(x)), (0.0, 0.0), n);
        if (all > 0.0) here / all else 0.0

    /// 条件の変わらない棚田の池で 1 匹を steps 歩だけ歩かせた後の数と、式から出る落ち着き先。
    pub def strolled(steps: Int32): Vector[(Float64, Float64)] =
        let near = Vector.map(t -> t#near, Site.chart(Site.Terrace)#tiles);
        let weight = Vector.mapWithIndex((k, _) -> 0.2 + Int32.toFloat64(Int32.modulo(k, 5)) * 0.2, near);
        let goal = Vector.mapWithIndex((k, ns) -> Vector.get(k, weight) * Field.addNear(ns, weight, Vector.get(k, weight)), near);
        let whole = Vector.foldLeft((a, b) -> a + b, 0.0, goal);
        Vector.zip(Field.stroll(near, steps, { move = 0.6, dry = 0.9 }, weight, Vector.mapWithIndex((k, _) -> if (k == 0) 1.0 else 0.0, near)), Vector.map(g -> g / whole, goal))

    /// 誰も手を入れない池の 1 年。mortality は成体の自然死亡（1 年あたりの瞬間率）、eatenShare は死んだもののうち共食いの割合。
    pub type alias Year = { year = Int32, adults = Float64, fewest = Float64, most = Float64, born = Float64, mortality = Float64, eatenShare = Float64, condition = Float64, food = Float64 }

    def aloneFor(site: Site, years: Int32): List[(Int32, Pond.Pond)] =
        List.scanLeft((x, n) -> (n, Pond.neglect(n, snd(x))), (0, Pond.untended(EcologyDoc.defaults(), Site.chart(site), 7)), List.range(1, 365 * years + 1))

    pub def yearsAlone(site: Site, years: Int32): List[Year] =
        let days = aloneFor(site, years);
        List.map(y -> {
            let ps = List.filter(x -> fst(x) >= 365 * (y - 1) and fst(x) <= 365 * y, days) |> List.map(snd);
            let (a, z) = (List.head(ps) |> Option.getWithDefault(Pond.untended(EcologyDoc.defaults(), Site.chart(site), 7)), List.last(ps) |> Option.getWithDefault(Pond.untended(EcologyDoc.defaults(), Site.chart(site), 7)));
            let n = Int32.toFloat64(List.length(ps));
            let adults = List.foldLeft((s, p) -> s + Census.adults(Pond.census(p)), 0.0, ps) / n;
            let kids = List.map(p -> Census.immature(Pond.census(p)), ps);
            { year = y, adults = adults, fewest = List.foldLeft(Float64.min, 1.0e9, kids), most = List.foldLeft(Float64.max, 0.0, kids),
              born = z#tally#born - a#tally#born, mortality = (z#tally#adultsDied - a#tally#adultsDied) / Float64.max(1.0, adults),
              eatenShare = (z#tally#eaten - a#tally#eaten) / Float64.max(1.0, z#tally#died - a#tally#died), condition = z#condition,
              food = List.foldLeft((s, p) -> s + Vector.foldLeft((f, q) -> f + q#food, 0.0, p#patches) / Int32.toFloat64(Vector.length(p#patches)), 0.0, ps) / n }
        }, List.range(1, years + 1))

    pub def monthsAlone(site: Site, years: Int32): List[String] =
        List.filter(x -> fst(x) > 365 * (years - 1) and Int32.modulo(fst(x), 30) == 0, aloneFor(site, years)) |> List.map(x -> {
            let c = Pond.census(snd(x));
            let n = v -> "${Num.roundInt(v)}";
            let Census.Of(h, j, s, ma, mb, me, la, lb, le) = c;
            "${Cal.fullText(fst(x))} " + String.intercalate("/", List.map(n, h :: j :: s :: ma + mb :: la + lb :: me + le :: Nil))
        })

    /// 5 月 1 日に独り立ちした稚ザリだけを、底の餌が food グラムのままの 1 マスで days 日育てた時の、平均の頭胸甲長（mm）。
    pub def lengthAfter(food: Float64, days: Int32): Float64 =
        let law = EcologyDoc.defaults();
        let z = EcologyDoc.rec(law)#size;
        let live = Crayfish.living(law);
        let start = List.find(d -> Cal.doyOf(d) == 121, List.range(0, 366)) |> Option.getWithDefault(0);
        let c = List.foldLeft((c, d) -> {
            let t = Cal.waterTemperature(d);
            live({ temperature = t, activity = Crayfish.activity(law, t), footing = Site.Footing.Submerged(0.5), shore = Site.Shore.Natural,
                   plant = 0.0, carp = 0.0, isFalling = false, oxygen = 8.0, noon = t }, food, c)#alive
        }, Census.only(Census.Class.Hatchling, 1.0), List.range(start, start + days));
        let Census.Of(h, j, s, m, _, _, l, _, _) = c;
        (h * z#hatchlingLength + j * z#juvenileLength + s * z#subadultLength + m * z#mediumLength + l * z#largeLength) / Census.total(c)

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

    /// 表紙から、その生態の値で 3 年を早送りし終えた所。
    def arrived(law: EcologyDoc.Doc): World.World =
        let input = { ecology = law | steering(Vec2.zero()) };
        List.foldLeft((acc, _) -> World.step(input, 0.1, acc), World.press(World.Press.Depart, World.initial()), List.range(0, 93))

    /// 早送りし終えた池の、稚ザリと S の数（四捨五入）と、成体がいるか。
    pub def survivorsUnder(law: EcologyDoc.Doc): (Int32, Bool) =
        let c = List.map(Pond.census, World.villageOf(arrived(law))#ponds) |> Census.sum;
        (Num.roundInt(Census.immature(c)), Census.adults(c) > 1.0)

    /// 歩く向きのほかは、何も押していない入力。
    pub def steering(way: Vec2.Vec2): World.Input =
        { way = way, cursor = Vec2.zero(), mouse = World.Mouse.Up, isOnUi = false, wheel = 0.0, commands = Nil, tune = TuneDoc.rec(TuneDoc.defaults()), ecology = EcologyDoc.defaults() }

    /// way の向きへ、0.05 秒ずつ frames コマ歩いた所。
    pub def walked(way: Vec2.Vec2, frames: Int32, w: World.World): World.World =
        List.foldLeft((acc, _) -> World.step(steering(way), 0.05, acc), w, List.range(0, frames))

    /// 谷あいの池で右へ frames コマ歩いた後に、水面に残っている跡。
    pub def ripplesAfter(frames: Int32): List[Ripple.Mark] =
        walked({ x = 1.0, y = 0.0 }, frames, playing(Site.Valley, 75, World.initial())) |> World.sessionOf |> Option.map(s -> s#ripples) |> Option.getWithDefault(Nil)

    /// 仲間の歩き方の記録。crews は居合わせた顔ぶれ、fastest は 1 秒あたりの速さの最大、states は役ごとの「歩いているか」。
    pub type alias Shift = { crews = Set[List[Folk.Role]], fastest = Float64, states = Map[Folk.Role, Set[Bool]] }

    /// 仲間に任せるスキルをどれも習得した谷あいの池で、同じ日のまま seconds 秒はたらかせて、0.1 秒ごとに見る。
    pub def shift(seconds: Int32): Shift =
        let dt = 0.1;
        let known = Set#{Skill.Skill.DipNetting, Skill.Skill.NetSquad, Skill.Skill.BurrowDigging, Skill.Skill.BurrowSquad, Skill.Skill.CageTrapping, Skill.Skill.TrapSquad};
        let v = Village.open(Site.Valley, Pond.untended(EcologyDoc.defaults(), Site.chart(Site.Valley), 7) :: Nil, known, Skill.costOf(known));
        let tune = TuneDoc.rec(TuneDoc.defaults());
        let frames = List.scanLeft((folk, _) -> Folk.step(tune, v, dt, folk), Folk.step(tune, v, 0.0, Nil), List.range(0, seconds * 10));
        let paces = List.zip(frames, List.drop(1, frames)) |> List.flatMap(x -> List.zipWith((a, b) -> Folk.far(Folk.between(a#at, b#at)) / dt, fst(x), snd(x)));
        { crews = List.map(List.map(f -> f#role), frames) |> List.toSet,
          fastest = List.foldLeft(Float64.max, 0.0, paces),
          states = List.foldLeft((m, f) -> Map.insertWith(Set.union, f#role, Set#{f#isMoving}, m), Map.empty(), List.flatten(frames)) }

    /// 前と後で値が変わった所の番号（先頭が 0）。
    pub def changedAt(before: List[Float64], later: List[Float64]): List[Int32] =
        List.zip(before, later) |> List.zipWithIndex |> List.filterMap(x -> { let (i, (a, b)) = x; if (a != b) Some(i) else None })

    /// 起きうる出来事のならび。中身のある物は、文が変わる組み合わせを全部入れる。
    def stories(): List[Story] =
        Story.FirstPoint :: Story.WinterDormancy :: Story.SpringAwakening :: Story.BroodingInBurrows :: Story.JuvenileRelease ::
        Story.BroodReleased :: Story.Compensation :: Story.LowDensityReached :: Story.DrainingStarted :: Story.LoweringStarted ::
        Story.EgretsCome :: Story.SummerFalling :: Story.WinterTalkComing :: Story.SeedBankSprouts :: Story.CatchRules ::
        Story.CarpReleased :: Story.PlantsReturning :: Story.MurkyWater :: Story.WaterClearing :: Story.DragonflyBoom ::
        Story.ClassOpened :: Story.ClimbersCome :: Story.StragglersFound :: Story.EradicationAchieved :: Story.EradicationConfirmed ::
        List.flatMap(site -> Story.Welcome(site) :: Story.PondRecovered(site) :: Story.EcosystemRecovered(site) :: Nil, Site.Terrace :: Site.Valley :: Site.Fringe :: Nil) :::
        List.flatMap(n -> Story.NativeReturned(n) :: Story.NativeLost(n) :: Nil, Natives.all()) ::: (Story.Harvest(1, 2, 3, 4, true) :: Nil)

    /// words だけを見て画面に出す、すべての文。
    pub def allLines(words: Words.Words): List[String] =
        List.flatMap(site -> StoryText.siteName(words, site) :: Nil, Site.Terrace :: Site.Valley :: Site.Fringe :: Site.Lake :: Nil) :::
        List.flatMap(site -> StoryText.siteLead(words, site) :: StoryText.siteGoal(words, site) :: Nil, Site.Terrace :: Site.Valley :: Site.Fringe :: Nil) :::
        List.flatMap(s -> StoryText.headline(words, s) :: StoryText.body(words, s), stories()) :::
        List.flatMap(k -> SkillText.effect(words, k) :: SkillText.deed(words, k) :: SkillText.done(words, 0, k) :: SkillText.done(words, 2, k) :: SkillText.shortName(words, k), Skill.all()) :::
        List.flatMap(t -> TroubleText.headline(words, t) :: TroubleText.explanation(words, t) :: Nil, Trouble.all()) :::
        List.flatMap(t -> t#title :: List.flatMap(f -> f#text :: f#source :: Nil, t#facts) ::: t#game, Library.topics(words))

    /// 引けなかった文（? で始まる）、値の入っていない {n}、空の文。
    pub def broken(lines: List[String]): List[String] =
        List.filter(s -> s == "" or String.contains(substr = "?", s) or String.contains(substr = "{", s), lines)
}
