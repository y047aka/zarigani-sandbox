/// 1 つの現場。同じ暦とスキルで手入れする池（1 つか 2 つ）と、そこで暮らす人たちの決めごと。
mod Village {
    use Pond.{Env, Pond}
    use Site.Site
    use Skill.Skill
    use Story.Story
    use Walker.Walker
    use Water.{Regime, Winter}
    use fge::Vec2

    pub type alias Report = { year = Int32, season = Cal.Season, isFinal = Bool, ponds = List[Pond.Report] }

    pub type alias Village = {
        site = Site, day = Int32, clock = Float64, regime = Regime, known = Set[Skill], brought = Int32,
        ponds = List[Pond], walker = Option[Walker], upperHelpers = Int32,
        told = Set[Story], asked = Set[Int32], decided = Set[Int32], isWinterPlan = Bool, isDone = Bool
    }

    pub enum Refusal with Eq, ToString {
        case AlreadyLearned
        case NotTaughtHere(Site)
        case NeedsSkill(Skill)
        case NotEnoughPoints(Int32)
        case WaterBusy
    }

    /// 2 つの池を手入れする地元の人数。
    pub def helpers(): Int32 = 10

    pub def years(site: Site): Int32 = if (site == Site.Terrace) 3 else 5

    pub def pondsOf(site: Site): List[Site] = if (Skill.stage(site) == 3) Site.Fringe :: Site.Lake :: Nil else site :: Nil

    pub def nextStage(site: Site): Option[Site] = match site {
        case Site.Terrace => Some(Site.Valley)
        case Site.Valley => Some(Site.Fringe)
        case _ => None
    }

    // WhyNot: 池を引数で受けず、ここで 3 年まわさない。千日ぶんの計算は、移動の場面で数コマに分ける。
    /// 3 年ほうっておいた池（ponds）を受け取り、手入れを始める。
    pub def open(site: Site, ponds: List[Pond], known: Set[Skill], points: Int32): Village =
        let blank = { site = site, day = 0, clock = 0.0, regime = Regime.Full, known = Set#{}, brought = points,
                      ponds = List.map(Pond.opened, ponds), walker = None, upperHelpers = helpers() / 2,
                      told = Set#{Story.Welcome(site)}, asked = Set#{}, decided = Set#{}, isWinterPlan = false, isDone = false };
        // WhyNot: 前の池で放したコイを連れてこない。受けつぐのは腕と道具だけ。
        let taught = List.foldLeft((v, s) -> learn(s, v), blank, List.filter(s -> Set.memberOf(s, known), Skill.all()));
        let v = { ponds = List.map(p -> { carp = 0 | p }, taught#ponds) | taught };
        { ponds = mapPonds((e, p) -> { mark = Pond.markOf(e, p) | p }, v)#ponds,
          walker = if (List.length(ponds) == 1) Option.map(p -> Walker.start(p#chart), List.head(ponds)) else None | v }

    def shareOf(i: Int32, v: Village): Pond.Share =
        if (List.length(v#ponds) == 1) { here = 1, among = 1, takesRest = false }
        else if (i == 0) { here = v#upperHelpers, among = helpers(), takesRest = false }
        else { here = helpers() - v#upperHelpers, among = helpers(), takesRest = true }

    pub def envOf(i: Int32, v: Village): Env = { day = v#day, regime = v#regime, turn = None, known = v#known, share = shareOf(i, v) }

    def mapPonds(f: (Env, Pond) -> Pond, v: Village): Village =
        { ponds = List.mapWithIndex((i, p) -> f(envOf(i, v), p), v#ponds) | v }

    def mapPond(i: Int32, f: (Env, Pond) -> Pond, v: Village): Village =
        { ponds = List.mapWithIndex((j, p) -> if (i == j) f(envOf(j, v), p) else p, v#ponds) | v }

    // ---- 点とスキル ----

    pub def caught(v: Village): Float64 = List.foldLeft((s, p) -> s + Catches.total(p#caught), 0.0, v#ponds)

    /// 週ごとの捕獲を 12 週分。古い順で、最後がまだ終わっていない今の週。
    pub def weeklyCaught(v: Village): List[Float64] =
        let rows = List.map(p -> List.toVector(List.map(w -> Catches.total(w#caught), List.take(12, p#weeks))), v#ponds);
        let at = i -> List.foldLeft((s, ws) -> s + (Vector.nth(i, ws) |> Option.getWithDefault(0.0)), 0.0, rows);
        let past = List.map(i -> Float64.max(0.0, at(i) - at(i + 1)), List.range(0, 11));
        // WhyNot: 「::」のあとに続けて並べ直さない。並べ直しが後ろの列だけにかかり、今の週がいちばん古い側に残る。
        List.reverse((caught(v) - at(0)) :: past)

    pub def pointsEarned(v: Village): Int32 = v#brought + Skill.pointsFrom(v#site, caught(v))

    pub def pointsLeft(v: Village): Int32 = pointsEarned(v) - Skill.costOf(v#known)

    /// 次の 1 点までの進み（0〜1）と、あと何匹か。
    pub def nextPoint(v: Village): (Float64, Int32) =
        let now = caught(v);
        let n = Skill.pointsFrom(v#site, now);
        let (low, high) = (Int32.toFloat64(Skill.caughtFor(v#site, n)), Int32.toFloat64(Skill.caughtFor(v#site, n + 1)));
        ((now - low) / (high - low), Int32.max(1, Float64.truncateToInt32(Float64.ceil(high - now))))

    pub def refusalOf(s: Skill, v: Village): Option[Refusal] =
        let node = Skill.node(s);
        let lack = node#cost - pointsLeft(v);
        if (Set.memberOf(s, v#known)) Some(Refusal.AlreadyLearned)
        else if (not Skill.isTaught(v#site, s)) Some(Refusal.NotTaughtHere(Skill.opensAt(s)))
        else match Option.filter(p -> not Set.memberOf(p, v#known), node#parent) {
            case Some(p) => Some(Refusal.NeedsSkill(p))
            case None =>
                if (lack > 0) Some(Refusal.NotEnoughPoints(lack))
                else if ((s == Skill.WeedFence or Skill.carpOf(s) > 0) and Water.isDrained(v#regime)) Some(Refusal.WaterBusy)
                else None
        }

    def learn(s: Skill, v0: Village): Village =
        let v = { known = Set.insert(s, v0#known) | v0 };
        let year = Cal.yearOf(v#day);
        let gives = List.memberOf(s, Skill.CageTrapping :: Skill.MoreCages :: Skill.ManyCages :: Skill.FinerMesh :: Skill.TwinRooms :: Nil);
        if (gives) mapPonds(Work.readyTraps, v)
        else match s {
            case Skill.WeedFence => mapPonds((_, p) -> Work.buildFence(p), v)
            // WhyNot: 冬の途中で習得した人を、来年まで待たせない。聞き直す。
            case Skill.WinterLowering => { asked = Set.remove(year, v#asked) | v }
            case Skill.DrainingTogether => { asked = Set.remove(year, v#asked), decided = Set.remove(year, v#decided) | v }
            case _ =>
                if (Skill.carpOf(s) == 0) v
                else mapPonds((_, p) -> if (Pond.site(p) == Site.Fringe) p else { carp = p#carp + Skill.carpOf(s) | p }, v)
        }

    pub def tryLearn(s: Skill, v: Village): (Village, List[Story]) = match refusalOf(s, v) {
        case Some(_) => (v, Nil)
        case None => announce(if (Skill.carpOf(s) > 0) Story.CarpReleased :: Nil else Nil, learn(s, v))
    }

    def announce(stories: List[Story], v: Village): (Village, List[Story]) =
        let fresh = List.filter(s -> Story.isRepeating(s) or not Set.memberOf(s, v#told), stories);
        ({ told = List.foldLeft((t, s) -> Set.insert(s, t), v#told, fresh) | v }, fresh)

    /// 次の現場へ持っていくもの。
    pub def kit(v: Village): (Set[Skill], Int32) = (v#known, pointsEarned(mapPonds((_, p) -> Work.haulAll(p), v)))

    // ---- 操作 ----

    pub def isOpenTo(e: Env, p: Pond): Int32 -> Bool =
        let dd = Pond.drawdown(e, p);
        k -> not List.memberOf(k, p#fence) and (match Site.footing(dd, Site.tile(k, p#chart)) {
            case Site.Footing.Submerged(d) => d < Walker.wadeable()
            case Site.Footing.Exposed => true
        })

    /// 人物を歩かせる。探ったマスと、捕れた数も返す。
    pub def walk(tune: TuneDoc.Rec, way: Vec2.Vec2, days: Float64, v: Village): (Village, Option[(Int32, Float64)]) = match (v#walker, List.head(v#ponds)) {
        case (Some(w), Some(p)) =>
            let e = envOf(0, v);
            let (moved, target) = Walker.advance(tune, p#chart, isOpenTo(e, p), way, days, w);
            match Option.filter(k -> not List.memberOf(k, p#fence), target) {
                case None => ({ walker = Some(moved) | v }, None)
                case Some(k) =>
                    let q = Work.gather(k, Pond.dayOf(e, p), e, p);
                    ({ walker = Some(Walker.searched(tune, k, moved)), ponds = q :: Nil | v }, Some((k, Catches.total(q#caught) - Catches.total(p#caught))))
            }
        case _ => (v, None)
    }

    pub def haul(i: Int32, k: Int32, v: Village): Village =
        if (Water.isDrained(v#regime)) v else mapPond(i, (_, p) -> Work.haulAt(k, p), v)

    pub def moveTrap(i: Int32, k: Int32, dest: Int32, v: Village): Village =
        mapPond(i, (e, p) -> if (Water.isDrained(e#regime) or not Work.canHold(dest, Pond.dayOf(e, p), p)) p else Work.carry(k, dest, p), v)

    pub def moveFence(i: Int32, plot: List[Int32], v: Village): Village =
        if (Water.isDrained(v#regime)) v else mapPond(i, (_, p) -> Work.moveFence(plot, p), v)

    /// 上の池へ回す人数を変える。世話をしている罠も一緒に移る。
    pub def allot(n: Int32, v: Village): Village =
        mapPonds(Work.reallot, { upperHelpers = Int32.max(0, Int32.min(helpers(), n)) | v })

    // ---- 冬の話し合い ----

    pub def canDrain(v: Village): Bool = Set.memberOf(Skill.DrainingTogether, v#known)
    pub def canLower(v: Village): Bool = Set.memberOf(Skill.WinterLowering, v#known) and v#regime == Regime.Full

    pub def decideWinter(w: Winter, v0: Village): (Village, List[Story]) =
        let v = { isWinterPlan = false | v0 };
        let begin = (regime, story) -> announce(story :: Nil,
            mapPonds((_, p) -> { stranded = 0.0 | p }, { regime = regime, decided = Set.insert(Cal.yearOf(v#day), v#decided) | v }));
        match w {
            case Winter.KeepWater => (v, Nil)
            case Winter.LowerWater => if (canLower(v)) begin(Regime.Lowering(0), Story.LoweringStarted) else (v, Nil)
            case Winter.DrainPond =>
                if (not canDrain(v)) (v, Nil)
                else {
                    let (next, stories) = begin(Water.startDraining(v#regime), Story.DrainingStarted);
                    (mapPonds((_, p) -> Work.haulAll(p), next), stories)
                }
        }

    def askWinter(v: Village): Village =
        let year = Cal.yearOf(v#day);
        if (not v#isWinterPlan and (canDrain(v) or canLower(v)) and Water.isWinterSeason(Cal.doyOf(v#day)) and not Water.isDrained(v#regime)
            and not Set.memberOf(year, v#asked) and not Set.memberOf(year, v#decided))
            { isWinterPlan = true, asked = Set.insert(year, v#asked) | v }
        else v

    // ---- 1 日 ----

    pub type alias Told = { site = Site, story = Story }

    /// 1 日進める。起きた出来事と、季節が変わったならレポートも返す。
    pub def step(v0: Village): (Village, List[Told], Option[Report]) =
        let day = v0#day + 1;
        let (regime, turn) = Water.advance(Cal.doyOf(day), v0#regime);
        let v1 = { day = day, regime = regime, ponds = connect(v0#ponds) | v0 };
        let stepped = List.mapWithIndex((i, p) -> pondDay({ turn = turn | envOf(i, v1) }, p), v1#ponds);
        let v2 = { ponds = List.map(fst, stepped) | v1 };
        let (v3, common) = announce(commonStories(v2), v2);
        let local = List.flatMap(x -> { let (p, stories) = x; List.map(s -> { site = Pond.site(p), story = s }, stories) }, stepped);
        let (v4, report) = closeSeason(closeMonth(v3));
        ({ isDone = v4#isDone or isSettled(v4) | askWinter(v4) } |> keepFooting, local ::: List.map(s -> { site = v0#site, story = s }, common), report)

    /// 下の池の混みぐあいが、水路を上る数を決める。虫は、もう片方の池からも飛んでくる。
    def connect(ponds: List[Pond]): List[Pond] = match ponds {
        case upper :: lower :: Nil =>
            let crowd = Float64.min(1.0, Census.adults(Pond.census(lower)) / Float64.max(1.0, lower#initialAdults));
            { source = crowd, nearby = lower#natives | upper } :: { nearby = upper#natives | lower } :: Nil
        case _ => ponds
    }

    def pondDay(e: Env, p0: Pond): (Pond, List[Story]) =
        let before = p0#natives;
        let (p1, nature) = Pond.ecology(e, p0);
        let p2 = Work.crew(e, p1);
        let p3 = if (Cal.isWeekStart(e#day)) Pond.snapshot(e, p2) else p2;
        let candidates = nature ::: pondStories(e, before, p3);
        let fresh = List.filter(s -> Story.isRepeating(s) or not Set.memberOf(s, p3#told), candidates);
        let calm = if (List.memberOf(Story.StragglersFound, fresh)) { quiet = { days = 0 | p3#quiet } | p3 } else p3;
        ({ told = List.foldLeft((t, s) -> Set.insert(s, t), calm#told, fresh) | calm }, fresh)

    def keepFooting(v: Village): Village = match (v#walker, List.head(v#ponds)) {
        case (Some(w), Some(p)) => { walker = Some(Walker.keepFooting(p#chart, isOpenTo(envOf(0, v), p), w)) | v }
        case _ => v
    }

    def onlyIf(cond: Bool, s: Story): List[Story] = if (cond) s :: Nil else Nil

    def pondStories(e: Env, before: Map[Natives.Native, Float64], p: Pond): List[Story] =
        let c = Pond.census(p);
        let doy = Cal.doyOf(e#day);
        let site = Pond.site(p);
        let phase = Pond.phase(p);
        let clear = Pond.transparency(p);
        let isReleasing = doy >= 260 and doy <= 340 or doy >= 60 and doy <= 150;
        onlyIf(Census.adults(c) < 0.5 * p#initialAdults and Census.immature(c) > 2.5 * Census.adults(c) and not isReleasing, Story.Compensation)
            ::: onlyIf(phase == Pond.Stage.Sparse or phase == Pond.Stage.Gone, Story.LowDensityReached)
            ::: onlyIf(Pond.plantCover(p) >= 0.15, Story.PlantsReturning)
            ::: onlyIf(e#day >= 20 and clear < 40.0, Story.MurkyWater)
            ::: onlyIf(clear >= 80.0 and Cal.waterTemperature(e#day) >= 20.0 and Set.memberOf(Story.MurkyWater, p#told) and not Water.isDrained(e#regime), Story.WaterClearing)
            ::: onlyIf(Natives.countOf(Natives.Native.Dragonfly, p#natives) >= 500.0 * Pond.room(p), Story.DragonflyBoom)
            ::: List.map(Story.NativeLost, List.filter(n -> Natives.countOf(n, before) >= 1.0 and Natives.countOf(n, p#natives) <= 0.0, Natives.all()))
            ::: endings(site, phase, p)

    def endings(site: Site, phase: Pond.Stage, p: Pond): List[Story] = match site {
        case Site.Terrace =>
            if (p#quiet#days < Pond.quietDays() or Set.memberOf(Story.EradicationConfirmed, p#told)) Nil
            else if (Pond.survivors(p) > 0.0) Story.StragglersFound :: Nil else Story.EradicationConfirmed :: Nil
        case Site.Valley => onlyIf(phase == Pond.Stage.Gone, Story.EradicationAchieved) ::: onlyIf(Pond.isRecovered(p), Story.EcosystemRecovered(site))
        case _ => onlyIf(isPondSettled(p), Story.PondRecovered(site))
    }

    def commonStories(v: Village): List[Story] =
        let doy = Cal.doyOf(v#day);
        let warm = Cal.waterTemperature(v#day);
        let isClass = Work.isClassDay(envOf(0, v));
        let isTaught = s -> Skill.isTaught(v#site, s);
        onlyIf(pointsLeft(v) > 0, Story.FirstPoint)
            ::: onlyIf(warm < 10.0 and doy > 300, Story.WinterDormancy)
            ::: onlyIf(warm > 15.0 and doy > 60 and doy < 120, Story.SpringAwakening)
            ::: onlyIf(doy == 245, Story.BroodingInBurrows)
            ::: onlyIf(doy == 276, Story.JuvenileRelease)
            ::: onlyIf(isClass and doy < 158, Story.ClassOpened)
            ::: onlyIf(isClass, Story.CatchRules)
            ::: onlyIf(doy == 180, Story.SummerFalling)
            ::: onlyIf(doy == 253 and isTaught(Skill.DrainingTogether) and not (Set.memberOf(Skill.WinterLowering, v#known) and canDrain(v)), Story.WinterTalkComing)
            ::: onlyIf(v#regime == Regime.Low(7) or v#regime == Regime.Dry(3), Story.EgretsCome)
            ::: onlyIf(v#site == Site.Fringe and doy == Canal.rushDoy(), Story.ClimbersCome)
            ::: onlyIf(v#site == Site.Fringe and isSettled(v), Story.EcosystemRecovered(Site.Fringe))

    def isPondSettled(p: Pond): Bool = match Pond.site(p) {
        case Site.Terrace => Set.memberOf(Story.EradicationConfirmed, p#told)
        case _ => Pond.phase(p) == Pond.Stage.Gone or Pond.isRecovered(p)
    }

    def isSettled(v: Village): Bool = List.forAll(isPondSettled, v#ponds)

    def closeSeason(v: Village): (Village, Option[Report]) =
        if (not Cal.isSeasonStart(v#day)) (v, None)
        else {
            let season = Cal.seasonOf(v#day - 1);
            let closed = List.mapWithIndex((i, p) -> Pond.closeSeason(envOf(i, v), season, p), v#ponds);
            ({ ponds = List.map(snd, closed) | v },
             Some(reportOf(true, v#day - 1, v#site, List.map(fst, closed))))
        }

    def closeMonth(v: Village): Village =
        if (Cal.isMonthStart(v#day)) { ponds = List.map(Pond.closeMonth(v#day), v#ponds) | v } else v

    /// lastDay を含む季節のレポート。
    def reportOf(isClosed: Bool, lastDay: Int32, site: Site, ponds: List[Pond.Report]): Report =
        let season = Cal.seasonOf(lastDay);
        let year = Cal.seasonYearOf(lastDay);
        { year = year, season = season, isFinal = isClosed and year == years(site) + 1 and season == Cal.Season.Spring, ponds = ponds }

    /// ago 回前に終わった季節のレポート。0 なら、いまの季節の途中まで。
    pub def reportAgo(ago: Int32, v: Village): Option[Report] =
        if (ago <= 0) Some(reportOf(false, v#day, v#site, List.mapWithIndex((i, p) -> Pond.reportSoFar(envOf(i, v), p), v#ponds)))
        else match List.filterMap(p -> List.head(List.drop(ago - 1, p#reports)), v#ponds) {
            case Nil => None
            case r :: rest => Some(reportOf(true, r#end#day - 1, v#site, r :: rest))
        }

    /// さかのぼれる季節の数。
    pub def seasonsClosed(v: Village): Int32 = List.head(v#ponds) |> Option.map(p -> List.length(p#reports)) |> Option.getWithDefault(0)

    /// 総合評価の星（0〜3）。いちばん遅れている池に合わせる。
    pub def stars(v: Village): Int32 = List.foldLeft((m, p) -> Int32.min(m, starsOf(p)), 3, v#ponds)

    def starsOf(p: Pond): Int32 =
        if (isPondSettled(p)) 3
        else match Pond.phase(p) {
            case Pond.Stage.Teeming => 0
            case Pond.Stage.Declining => 1
            case _ => if (Pond.site(p) != Site.Terrace and List.count(Pond.isMet, Pond.goals(p)) >= 4) 3 else 2
        }
}
