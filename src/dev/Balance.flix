/// 釣り合いの確かめ。自動で遊ぶ役を何年か働かせて、季節ごとの池のようすを書き出す（bin/fge task balance）。
mod Balance {
    use Site.Site
    use Skill.Skill
    use Village.Village
    use Water.Winter
    use fge::{Num, Vec2}

    /// wish は、点がたまったら上から順に習得するもの。
    pub type alias Plan = { name = String, site = Site, isWalking = Bool, wish = List[Skill], winter = Winter }

    def spun(site: Site): List[Pond.Pond] =
        List.map(s -> List.foldLeft((p, d) -> Pond.neglect(d, p), Pond.untended(EcologyDoc.defaults(), Site.chart(s), 7), List.range(1, Pond.spinUpDays() + 1)), Village.pondsOf(site))

    pub def write(): Unit \ IO = run { writeAll() } with Time.Clock.runWithIO

    def writeAll(): Unit \ IO + Time.Clock =
        let t0 = Time.Clock.now();
        let ponds = List.map(s -> (s, spun(s)), Site.Terrace :: Site.Valley :: Site.Fringe :: Nil);
        println("ほうっておいた 3 年: ${Time.Clock.now() - t0} ms");
        List.forEach(p -> {
            let start = List.find(x -> fst(x) == p#site, ponds) |> Option.map(snd) |> Option.getWithDefault(Nil);
            let known = Skill.starting(p#site);
            let t1 = Time.Clock.now();
            println("== ${p#name}（${Site.name(p#site)}）");
            play(p, Village.open(p#site, start, known, Skill.costOf(known)));
            println("   ${Time.Clock.now() - t1} ms")
        }, plans())

    /// 3 年ほうっておいた池で、動いている成体がどこにいるかを、季節ごとに昼と夜で書き出す。
    pub def places(): Unit \ IO =
        foreach (site <- Site.Terrace :: Site.Valley :: Site.Lake :: Nil; doy <- 105 :: 200 :: 285 :: 15 :: Nil) {
            let x = Rehearsal.dayAndNight(site, doy);
            let pct = v -> "${Num.roundInt(100.0 * v)}%";
            let cells = at -> pct(Int32.toFloat64(Vector.count(identity, at)) / Int32.toFloat64(Vector.length(at)));
            let row = at -> "広さ${cells(at)} 昼${pct(Rehearsal.shareAt(at, x#day))} 夜${pct(Rehearsal.shareAt(at, x#night))}";
            println("${Site.name(site)} ${doy}日め 岸 ${row(x#shore)}｜1mより深い ${row(x#deep)}｜酸素2mg/L未満 ${row(x#airless)}")
        }

    def plans(): List[Plan] =
        { name = "何もしない", site = Site.Terrace, isWalking = false, wish = Nil, winter = Winter.KeepWater } ::
        { name = "歩いて全部習得", site = Site.Terrace, isWalking = true, winter = Winter.KeepWater,
          wish = Skill.DipNetting :: Skill.CageTrapping :: Skill.BurrowDigging :: Skill.SkilledNetting :: Skill.FinerMesh :: Skill.TrapSquad :: Skill.NetSquad :: Skill.BurrowSquad :: Skill.TwinRooms :: Skill.MoreCages :: Skill.ManyCages :: Nil } ::
        { name = "何もしない", site = Site.Valley, isWalking = false, wish = Nil, winter = Winter.KeepWater } ::
        { name = "罠だけ", site = Site.Valley, isWalking = false, wish = Skill.TrapSquad :: Skill.MoreCages :: Skill.ManyCages :: Nil, winter = Winter.KeepWater } ::
        { name = "組み合わせ", site = Site.Valley, isWalking = true, winter = Winter.DrainPond,
          wish = Skill.TrapSquad :: Skill.WeedFence :: Skill.SundayClass :: Skill.MoreCages :: Skill.DrainingTogether :: Skill.FinerMesh :: Skill.SizeSurvey :: Skill.TwinRooms :: Skill.RefugeTub :: Skill.TrapLog :: Skill.TrapScouts :: Skill.WeedBundles :: Skill.BurrowSquad :: Skill.ManyCages :: Nil } ::
        { name = "手伝いだけ", site = Site.Fringe, isWalking = false, wish = Nil, winter = Winter.KeepWater } ::
        { name = "組み合わせ", site = Site.Fringe, isWalking = false, winter = Winter.DrainPond,
          wish = Skill.TwinRooms :: Skill.InflowSurvey :: Skill.CanalNet :: Skill.WeedBundles :: Skill.BurrowDigging :: Skill.BurrowSquad :: Skill.LandSurvey :: Skill.SheetFence :: Nil } ::
        Nil

    def play(p: Plan, v0: Village): Unit \ IO =
        let days = 365 * (Village.years(p#site) + 1);
        discard List.foldLeft((v, _) -> {
            let (v4, told, report) = day(p, v);
            List.forEach(t -> if (Story.isEnding(t#story)) println("   ★ ${Cal.fullText(v4#day)} ${t#story}") else (), told);
            match report {
                case None => ()
                case Some(r) => println("   " + lineOf(r, v4))
            };
            v4
        }, v0, List.range(0, days))

    /// 自動で遊ぶ役の 1 日。
    pub def day(p: Plan, v: Village): (Village, List[Village.Told], Option[Village.Report]) =
        let v1 = if (p#isWalking) wander(4, v) else v;
        let v2 = match List.find(s -> not Set.memberOf(s, v1#known), p#wish) {
            case Some(s) => fst(Village.tryLearn(s, v1))
            case None => v1
        };
        Village.step(if (v2#isWinterPlan) fst(Village.decideWinter(p#winter, v2)) else v2)

    /// その池でいちばん手を尽くす役。
    pub def bestPlan(site: Site): Plan =
        List.filter(p -> p#site == site, plans()) |> List.last |> Option.getWithDefault({ name = "何もしない", site = site, isWalking = false, wish = Nil, winter = Winter.KeepWater })

    def lineOf(r: Village.Report, v: Village): String =
        let ponds = List.map(p -> {
            let c = Pond.census(p);
            let met = List.count(Pond.isMet, Pond.goals(p));
            let n = x -> Float64.truncateToInt32(x);
            "成体${n(Census.adults(c))} 子${n(Census.immature(c))} 水草${n(100.0 * Pond.plantCover(p))}% 透明${n(Pond.transparency(p))}cm 目標${met}/5"
        }, v#ponds) |> String.intercalate(" ｜ ");
        "${r#year}年目${Cal.seasonName(r#season)} 累計${Float64.truncateToInt32(Village.caught(v))}匹 点${Village.pointsEarned(v)}(残${Village.pointsLeft(v)}) 罠${List.sumWith(p -> Map.size(p#traps), v#ponds)} ${ponds} ★${Village.stars(v)}"

    /// 道具が届く所のうち、近くてザリガニの多いマスへ向かって歩く。
    def wander(steps: Int32, v0: Village): Village =
        List.foldLeft((v, _) -> fst(Village.walk(TuneDoc.rec(TuneDoc.defaults()), wayOf(v), 1.0 / Int32.toFloat64(steps), v)), v0, List.range(0, steps))

    def wayOf(v: Village): Vec2.Vec2 = match (v#walker, List.head(v#ponds)) {
        case (Some(w), Some(p)) =>
            let e = Village.envOf(0, v);
            let d = Pond.dayOf(e, p);
            let isOpen = Village.isOpenTo(e, p);
            let worth = k -> {
                let t = Site.tile(k, p#chart);
                let (dx, dy) = (Int32.toFloat64(t#x) - w#at#x, Int32.toFloat64(t#y) - w#at#y);
                Census.total(Vector.get(k, p#patches)#cray) * Work.ease(k, p) / (1.0 + dx * dx + dy * dy)
            };
            let near = Walker.cellNear(w#at, p#chart);
            match List.maximum(List.map(k -> (worth(k), k), List.filter(k -> isOpen(k) and Work.isInReach(k, d, e) and Some(k) != near, Pond.cells(p)))) {
                case None => Vec2.zero()
                case Some((_, k)) => let t = Site.tile(k, p#chart); { x = Int32.toFloat64(t#x) - w#at#x, y = Int32.toFloat64(t#y) - w#at#y }
            }
        case _ => Vec2.zero()
    }
}
