/// 1 つの池の状態と、その 1 日。人の手（罠・網・巣穴掘り・囲い）は Work が受け持つ。
mod Pond {
    use Catches.{Catches, Means}
    use Census.{Census, Class, Build, Phase}
    use Field.{Day, Patch}
    use Natives.Native
    use Site.{Chart, Footing, Shore, Site}
    use Skill.Skill
    use Story.Story
    use Trap.Trap
    use Water.{Regime, Turn}
    use fge::Num

    /// 仲間と罠のうち、この池に回す分。takesRest なら、もう片方が取った残りを受け取る。
    pub type alias Share = { here = Int32, among = Int32, takesRest = Bool }

    /// その日の、池の外の事情。
    pub type alias Env = { day = Int32, regime = Regime, turn = Option[Turn], known = Set[Skill], share = Share }

    pub type alias Week = { day = Int32, cray = Census, plant = Float64, caught = Catches, transparency = Float64, natives = Map[Native, Float64], carp = Int32, isSurveyed = Bool }

    pub type alias Mark = { plant = Float64, transparency = Float64, recovery = Float64, entered = Int32, strayed = Float64, remaining = Option[Float64],
                            caught = Catches, adults = Float64, scorpions = Float64, day = Int32 }

    /// 月の変わり目に書き留める、始めからの捕獲。day は次の月の 1 日。
    pub type alias Month = { day = Int32, caught = Catches }

    /// 季節の間に池で変わったこと。どの季節かは end の日から分かる。
    pub type alias Report = { site = Site, start = Mark, end = Mark, caught = Catches, yearAgo = Option[Float64], troubles = List[Trouble.Trouble] }

    pub type alias Quiet = { days = Int32, caught = Float64, effort = Float64 }

    /// 始めからの匹数の出入り。died は、捕獲と、コイ・サギに食べられた分を除く。
    /// eaten は共食いで、adultsDied は成体で死んだ分（どちらも died のうち）。
    pub type alias Tally = { born = Float64, entered = Float64, died = Float64, eaten = Float64, adultsDied = Float64 }

    /// condition は、池じゅうの個体の栄養の状態（0 から 1）。ひと腹の数に効く。
    /// law は、池を作った時の生態の値。同じ池の途中では変えない。
    pub type alias Pond = {
        chart = Chart, patches = Vector[Patch], natives = Map[Native, Float64], carp = Int32,
        turbidity = Float64, settled = Float64, mated = Float64, seed = Dice.Seed,
        traps = Map[Int32, Trap], shifted = Map[Int32, Int32], fence = List[Int32], wary = Map[Int32, Float64],
        caught = Catches, recent = List[Map[Int32, Float64]], places = Map[Int32, Float64], landed = List[(Int32, Float64)],
        ashore = Census, strayed = Float64, stranded = Float64, quiet = Quiet,
        canal = Option[Canal.Canal], entering = List[(Int32, Int32, Int32)], source = Float64, nearby = Map[Native, Float64],
        initialAdults = Float64, startPlant = Float64, mark = Mark, weeks = List[Week], months = List[Month], reports = List[Report], told = Set[Story], tally = Tally, condition = Float64, law = EcologyDoc.Doc
    }

    def blankMark(): Mark = { plant = 0.0, transparency = 0.0, recovery = 0.0, entered = 0, strayed = 0.0, remaining = None, caught = Map.empty(), adults = 1.0, scorpions = 0.0, day = 0 }

    /// ザリガニが入り込んだばかりの池。ここから 3 年ほうっておいた池が、遊びの始まりになる。
    pub def untended(law: EcologyDoc.Doc, chart: Chart, seed: Int32): Pond =
        let room = Site.roominess(chart);
        { chart = chart,
          patches = Vector.map(t -> { plant = 0.05 * t#ceiling, food = EcologyDoc.rec(law)#feeding#bottomMost, cray = Census.add(Census.only(Class.Hatchling, 4.0), Census.only(Class.Adult(Build.Large, Phase.Active), 6.0)) }, chart#tiles),
          natives = Natives.initial(room), carp = 0, turbidity = 0.5, settled = 0.0, mated = Crayfish.mated(law, 1000.0), seed = Dice.seedOf(seed),
          traps = Map.empty(), shifted = Map.empty(), fence = Nil, wary = Map.empty(),
          caught = Map.empty(), recent = Nil, places = Map.empty(), landed = Nil,
          ashore = Census.empty(), strayed = 0.0, stranded = 0.0, quiet = { days = 0, caught = 0.0, effort = 0.0 },
          canal = if (chart#site == Site.Fringe) Some(Canal.quiet()) else None, entering = Nil, source = 1.0, nearby = Map.empty(),
          initialAdults = 1.0, startPlant = 0.0, mark = blankMark(), weeks = Nil, months = Nil, reports = Nil, told = Set#{}, tally = { born = 0.0, entered = 0.0, died = 0.0, eaten = 0.0, adultsDied = 0.0 }, condition = 1.0, law = law }

    pub def spinUpDays(): Int32 = 1095

    /// ほうっておいた 1 日。day は 1〜spinUpDays。
    pub def neglect(day: Int32, p: Pond): Pond = fst(ecology(wild(day), p))

    pub def wild(day: Int32): Env = { day = day, regime = Regime.Full, turn = None, known = Set#{}, share = { here = 1, among = 1, takesRest = false } }

    // WhyNot: 在来種を 3 年ぶん減ったままにしない。始まりの数は、手引きにある「残っている池」に合わせて決めてある。
    /// 手入れを始める日の池。
    pub def opened(p: Pond): Pond =
        let q = { natives = Natives.initial(room(p)), initialAdults = Census.adults(census(p)), startPlant = plantCover(p),
                  canal = Option.map(c -> { climbers = Nil, entered = 0 | c }, p#canal), entering = Nil, caught = Map.empty(),
                  recent = Nil, places = Map.empty(), stranded = 0.0 | p };
        { mark = markOf(wild(0), q) | q } |> snapshot(wild(0))

    pub def site(p: Pond): Site = p#chart#site
    pub def room(p: Pond): Float64 = Site.roominess(p#chart)
    pub def census(p: Pond): Census = Field.sumOf(p#patches)
    pub def cells(p: Pond): List[Int32] = Site.cells(p#chart)
    def cellCount(p: Pond): Float64 = Int32.toFloat64(Site.size(p#chart))

    pub def plantCover(p: Pond): Float64 = Vector.foldLeft((s, q) -> s + q#plant, 0.0, p#patches) / cellCount(p)

    /// 1 マスあたりの、動いているザリガニ（食べる量で比べて、M 何匹にあたるか）。
    def density(p: Pond): Float64 = (Crayfish.appetite(p#law))(census(p)) / cellCount(p)

    def carpCrowd(p: Pond): Float64 = Int32.toFloat64(p#carp) / room(p)

    /// 陸へ逃げて、水が戻るのを待っているものも数える。
    pub def survivors(p: Pond): Float64 = Census.total(census(p)) + EcologyDoc.rec(p#law)#movement#comeBack * Census.total(p#ashore)

    /// 死んだ数を書き留める。期待値の端数を 1 匹として捕った時は、死んだと数えていた分が生きていたので、負の数で戻す。
    pub def lost(n: Float64, p: Pond): Pond = { tally = { died = p#tally#died + n | p#tally } | p }

    // WhyNot: survivors で数えない。陸のものを少なく見積もるので、収支が合わない。
    /// いまいる数（罠の中と陸を含む）に出ていった数を足し、入ってきた数を引く。1 日進めても変わらない。
    pub def balance(p: Pond): Float64 =
        Census.total(census(p)) + Census.total(p#ashore) + Map.foldLeft((s, t) -> s + Trap.held(t), 0.0, p#traps)
            + Catches.total(p#caught) + p#tally#died - p#tally#born - p#tally#entered

    pub def drawdown(e: Env, p: Pond): Float64 = Water.level(site(p), Cal.doyOf(e#day), e#regime)

    pub def dayOf(e: Env, p: Pond): Day =
        let dd = drawdown(e, p);
        { chart = p#chart, drawdown = dd, tiles = Field.shoreline(p#chart, dd, Water.isDrained(e#regime)),
          warmth = Field.warmth(p#chart, dd, e#day), fence = p#fence, activity = Crayfish.activity(p#law, Cal.waterTemperature(e#day)), law = p#law }

    /// マス k の、昼と夜の水温。
    pub def dayAndNight(k: Int32, d: Day): (Float64, Float64) =
        (WaterQuality.dayAndNight(d#law))(Vector.get(k, d#warmth), depthOf(k, d))

    /// マス k の、昼と夜明けの、底の酸素（mg/L）。
    pub def bottomOxygen(k: Int32, e: Env, d: Day, p: Pond): (Float64, Float64) =
        (WaterQuality.bottomOxygen(d#law, Cal.waterTemperature(e#day), p#settled))(Vector.get(k, d#warmth), depthOf(k, d), Vector.get(k, p#patches)#plant)

    /// マスごとのすみやすさ。水の無い所と、囲いの中は 0。
    pub def suitability(e: Env, d: Day, p: Pond): Vector[Suitability.Rating] =
        let rate = Suitability.rate(d#law);
        let swing = WaterQuality.dayAndNight(d#law);
        let oxygen = WaterQuality.bottomOxygen(d#law, Cal.waterTemperature(e#day), p#settled);
        let (tiles, warmth, drawdown) = (d#tiles, d#warmth, d#drawdown);
        Vector.mapWithIndex((k, q) -> {
            let t = Vector.get(k, tiles);
            match Site.footing(drawdown, t) {
                case Footing.Submerged(depth) if not Field.isFenced(k, d) =>
                    let (here, plant) = (Vector.get(k, warmth), q#plant);
                    rate(swing(here, depth), oxygen(here, depth, plant), t#shore, plant, q#food)
                case _ => Suitability.none()
            }
        }, p#patches)

    def depthOf(k: Int32, d: Day): Float64 = match Field.footingAt(k, d) {
        case Footing.Submerged(depth) => depth
        case Footing.Exposed => 0.0
    }

    pub def knows(s: Skill, e: Env): Bool = Set.memberOf(s, e#known)

    /// 捕った場所を地図に残す。
    pub def pin(k: Int32, n: Float64, p: Pond): Pond =
        if (n <= 0.0) p
        else {
            let plus = Map.insertWith((a, b) -> a + b, k, n);
            { places = plus(p#places), recent = match p#recent { case Nil => plus(Map.empty()) :: Nil case x :: xs => plus(x) :: xs } | p }
        }

    def pinAll(before: Vector[Patch], p: Pond): Pond =
        Vector.foldLeft((acc, x) -> { let (k, b, a) = x; pin(k, Census.total(b#cray) - Census.total(a#cray), acc) }, p,
            Vector.mapWithIndex((k, b) -> (k, b, Vector.get(k, p#patches)), before))

    pub def book(m: Means, got: Census, p: Pond): Pond = { caught = Catches.record(m, got, p#caught) | p }

    /// 自然の 1 日。罠が働くのもここ。
    pub def ecology(e: Env, p0: Pond): (Pond, List[Story]) =
        let d = dayOf(e, p0);
        let doy = Cal.doyOf(e#day);
        let warm = Cal.waterTemperature(e#day);
        let isFalling = Water.isEmptying(e#regime) or (match e#regime { case Regime.Lowering(_) => true case _ => false });
        let law = p0#law;
        let swing = WaterQuality.dayAndNight(law);
        let oxygen = WaterQuality.bottomOxygen(law, warm, p0#settled);
        let active = Crayfish.activityAt(law);
        let (tiles, warmth, drawdown) = (d#tiles, d#warmth, d#drawdown);
        let carp = carpCrowd(p0) / 2.0;
        // WhyNot: 使うたびに求め直さない。1 日の中では同じなので、始めに 1 度だけ求める。
        let habitats = Vector.mapWithIndex((k, q) -> {
            let t = Vector.get(k, tiles);
            let w = Vector.get(k, warmth);
            let plant = q#plant;
            let footing = Site.footing(drawdown, t);
            let depth = match footing { case Footing.Submerged(z) => z case Footing.Exposed => 0.0 };
            { temperature = w, activity = active(w), footing = footing, shore = t#shore,
              plant = plant, carp = carp, isFalling = isFalling,
              oxygen = snd(oxygen(w, depth, plant)), noon = fst(swing(w, depth)) }
        }, p0#patches);
        let adultsBefore = Census.adults(census(p0));
        let sunk = if (Water.isDrained(e#regime)) Map.empty() else p0#traps;
        let ratings = suitability(e, d, p0);
        let burrow = Crayfish.burrow(law);
        // 巣穴への出入り → 逃げる → 夜に散る → 罠
        let hidden = Field.keepOut(p0#chart, p0#fence, p0#patches)
            |> Vector.zipWith((h, q) -> { cray = burrow(h, q#cray) | q }, habitats);
        let (stayed, fled) = if (isFalling) Field.fleeing(d, hidden) else (hidden, Census.empty());
        let (trapped, filled) = Field.runTraps(d, sunk, Field.roam(d, ratings, sunk, stayed));
        let p1 = tended(e, sunk, filled, { patches = trapped, recent = List.take(30, Map.empty() :: p0#recent), landed = Nil | p0 })
            |> escape(e, fled) |> climb(e, doy, d#activity);
        let (p2, turned) = turn(e, d, p1);
        // 育つ・食べられる・産む
        let mating = if (doy == EcologyDoc.rec(p0#law)#breeding#matingDay) Crayfish.mated(p0#law, adultsBefore) else p2#mated;
        let gathering = gatheringOf(d, p2#patches);
        let seeds = if (List.isEmpty(p2#fence)) 0.0
            else 0.0012 * List.foldLeft((s, k) -> s + Vector.get(k, p0#patches)#plant, 0.0, p2#fence) / Int32.toFloat64(List.length(p2#fence));
        let growing = { temperature = warm, activity = d#activity, seeds = seeds, isDrained = Water.isDrained(e#regime), carp = carpCrowd(p2), turbidity = p0#turbidity, crowd = Crayfish.appetite(law) };
        let live = Crayfish.living(law);
        let refill = Field.refill(law);
        let brood = Crayfish.brood(law, doy, mating, gathering);
        let grow = Field.grow(law, growing);
        let grown = Vector.mapWithIndex((k, q) -> {
            let h = Vector.get(k, habitats);
            let life = live(h, q#food, q#cray);
            let (alive, byCarp) = (life#alive, life#byCarp);
            let byEgrets = egretsEat(e#regime, h#footing, alive);
            let spared = Census.without(byEgrets, alive);
            let left = dryOut(e#regime, h#footing, spared);
            let (cray, hatched) = brood(h, left);
            { patch = { plant = grow(Field.isFenced(k, d), Vector.get(k, tiles), h#footing, q), cray = cray, food = refill(h#temperature, life#bottom, q#food) },
              hatched = hatched, byCarp = byCarp, byEgrets = byEgrets, intake = life#intake, demand = life#demand, eaten = life#eaten, adultsDied = life#adultsDied + Census.adults(spared) - Census.adults(left),
              died = life#died + Census.total(spared) - Census.total(left),
              stranded = if (Water.isEmptying(e#regime) and h#footing == Footing.Exposed) Float64.max(0.0, Census.total(q#cray) - Census.total(left)) else 0.0 }
        }, p2#patches);
        let (ofMedium, ofLarge) = Crayfish.broodSizes(law);
        let (born, broods, young, seed1) = Field.release(d, Vector.map(g -> g#hatched, grown), (ofMedium * p2#condition, ofLarge * p2#condition), Vector.map(g -> g#patch, grown), p2#seed);
        let sum = f -> Vector.foldLeft((s, g) -> s + f(g), 0.0, grown);
        let demand = sum(g -> g#demand);
        // WhyNot: 食べない冬にも同じ速さで変えない。暖かい日の数だけで、腹の空きぐあいが決まる。
        let feeling = if (demand <= 0.0) p2#condition
            else p2#condition + Float64.min(1.0, d#activity / EcologyDoc.rec(law)#breeding#conditionDays) * (sum(g -> g#intake) / demand - p2#condition);
        let eaten = f -> Vector.foldLeft((s, g) -> Census.add(s, f(g)), Census.empty(), grown);
        // WhyNot: 夜の居場所のまま 1 日を終えない。人の手と画面は昼なので、隠れ場所へ戻った後のものを見せる。
        let p3 = { patches = Field.settle(d, ratings, born), seed = seed1, mated = mating, condition = feeling,
                   tally = { born = p2#tally#born + young, entered = p2#tally#entered, died = p2#tally#died + sum(g -> g#died),
                             eaten = p2#tally#eaten + sum(g -> g#eaten), adultsDied = p2#tally#adultsDied + sum(g -> g#adultsDied) },
                   stranded = p2#stranded + sum(g -> g#stranded),
                   caught = p2#caught |> Catches.addTo(Means.ByCarp, eaten(g -> g#byCarp)) |> Catches.addTo(Means.ByEgrets, eaten(g -> g#byEgrets)) | p2 };
        let p4 = murk(e, d#activity, p3);
        let (natives, arrived, seed2) = Natives.step({
            room = room(p4), doy = doy, activity = d#activity, density = EcologyDoc.rec(law)#impact#nativeToll * density(p4), carp = carpCrowd(p4), plants = plantCover(p4),
            hasWater = not Water.isEmptying(e#regime), nearby = p4#nearby, sheltered = sheltered(e, doy) }, p4#natives, p4#seed);
        let p5 = { natives = natives, seed = seed2 | p4 };
        // WhyNot: 半匹に満たない期待値を残さない。いない池で、いつまでも増え直してしまう。
        let p6 = if (survivors(p5) >= 0.5) p5
                 else lost(Census.total(census(p5)) + Census.total(p5#ashore), { patches = Vector.map(q -> { cray = Census.empty() | q }, p5#patches), ashore = Census.empty() | p5 });
        (p6, turned ::: (if (adultsBefore < 20.0 and broods > 0) Story.BroodReleased :: Nil else Nil) ::: List.map(Story.NativeReturned, arrived))

    /// 仲間が見回る罠は、入ったその日に空になる。
    def tended(e: Env, sunk: Map[Int32, Trap], filled: Map[Int32, Trap], p: Pond): Pond =
        let days = Map.foldLeft((c, _) -> Catches.record(Means.ByTrap, Census.empty(), c), p#caught, sunk);
        if (Water.isDrained(e#regime)) p
        else if (knows(Skill.TrapSquad, e))
            Map.foldLeftWithKey((acc, k, t) -> pin(k, Trap.held(t), { landed = (k, Trap.held(t)) :: acc#landed, caught = Catches.addTo(Means.ByTrap, t#inside, acc#caught) | acc }),
                { traps = Map.map(Trap.emptied, filled), caught = days | p }, filled)
        else { traps = filled, caught = days | p }

    /// 陸へ逃げたもの。波板があれば、その内側で捕れる。
    def escape(e: Env, fled: Census, p: Pond): Pond =
        if (Census.total(fled) <= 0.0) p
        else {
            let q = { strayed = p#strayed + Census.total(fled) | p };
            if (knows(Skill.SheetFence, e)) book(Means.ByDraining, fled, q) else { ashore = Census.add(p#ashore, fled) | q }
        }

    def climb(e: Env, doy: Int32, activity: Float64, p: Pond): Pond = match p#canal {
        case None => p
        case Some(way) =>
            let (next, came, netted) = Canal.step(doy, activity, p#source, if (knows(Skill.CanalNet, e)) 0.7 else 0.0, way);
            let q = { canal = Some(next), patches = Field.addCray(p#chart#outfall, Canal.censusOf(doy, came), p#patches),
                      caught = Catches.addTo(Means.ByCanal, Canal.censusOf(doy, netted), p#caught),
                      tally = { entered = p#tally#entered + Int32.toFloat64(List.length(came) + List.length(netted)) | p#tally } | p };
            if (List.isEmpty(came) and List.isEmpty(netted)) q
            else { entering = List.take(7, (e#day, List.length(came), List.length(netted)) :: p#entering) | q }
    }

    /// 水位の節目に起きること。
    def turn(e: Env, d: Day, p: Pond): (Pond, List[Story]) = match e#turn {
        case None => (p, Nil)
        case Some(Turn.LevelRestored) => (comeBack(p), Nil)
        case Some(Turn.RefillComplete) =>
            (comeBack({ patches = Vector.zipWith(Field.sprout, p#chart#tiles, p#patches), settled = 1.0 | p }), Story.SeedBankSprouts :: Nil)
        case Some(Turn.DryReached) =>
            let taken = Vector.mapWithIndex((k, q) -> Census.map((cl, v) -> match cl {
                case Class.Adult(_, Phase.InBurrow) => 0.0
                case Class.Adult(_, Phase.Brooding) => 0.3 * v * basketRate(k, d)
                case _ => v * basketRate(k, d)
            }, q#cray), p#patches);
            let got = Vector.foldLeft(Census.add, Census.empty(), taken);
            let q = { patches = Vector.zipWith((a, t) -> { cray = Census.without(t, a#cray) | a }, p#patches, taken),
                      natives = Natives.afterDraining(p#natives), carp = 0 | p } |> book(Means.ByDraining, got);
            (pinAll(p#patches, q), Story.Harvest(Num.roundInt(Census.total(got)), Num.roundInt(p#stranded), p#carp, Map.size(p#traps), Census.total(census(q)) >= 1.0) :: Nil)
    }

    def basketRate(k: Int32, d: Day): Float64 = if (Field.isWet(k, d)) 0.8 else 0.6

    /// 陸へ逃げていたものの一部が、水の戻った岸へ帰ってくる。
    def comeBack(p: Pond): Pond =
        let shore = List.filter(k -> Site.tile(k, p#chart)#shore != Shore.Offshore and not List.memberOf(k, p#fence), cells(p));
        let each = Census.scale(EcologyDoc.rec(p#law)#movement#comeBack / Int32.toFloat64(Int32.max(1, List.length(shore))), p#ashore);
        { ashore = Census.empty(), patches = List.foldLeft((ps, k) -> Field.addCray(k, each, ps), p#patches, shore) | p }
            |> lost(Census.total(p#ashore) - Census.total(each) * Int32.toFloat64(List.length(shore)))

    /// 産む場所（水ぎわ）に、池じゅうの成体が集まることによる濃さ。
    def gatheringOf(d: Day, ps: Vector[Patch]): Float64 =
        let (shore, all) = Vector.foldLeft((acc, x) -> {
            let (s, a) = acc;
            let (k, n) = x;
            (if (Vector.get(k, d#tiles)#shore != Shore.Offshore and Field.isWet(k, d)) s + n else s, a + n)
        }, (0.0, 0.0), Vector.mapWithIndex((k, q) -> (k, Census.active(q#cray) + Census.burrowed(q#cray)), ps));
        if (shore > 0.0) all / shore else 0.0

    def egretsEat(r: Regime, f: Footing, c: Census): Census = match f {
        case Footing.Submerged(d) =>
            if (not Water.drawsEgrets(r) or d >= 0.3) Census.empty()
            else Census.map((cl, v) -> match cl {
                case Class.Adult(_, Phase.InBurrow) => 0.0
                case Class.Adult(_, Phase.Brooding) => 0.0
                case _ => 0.015 * v
            }, c)
        case Footing.Exposed => Census.empty()
    }

    /// 冬に水を下げている間、干上がった巣穴は少しずつ乾く。
    def dryOut(r: Regime, f: Footing, c: Census): Census = match (r, f) {
        case (Regime.Low(_), Footing.Exposed) => Census.map((cl, v) -> match cl {
            case Class.Adult(_, Phase.InBurrow) => 0.996 * v
            case Class.Adult(_, Phase.Brooding) => 0.996 * v
            case _ => v
        }, c)
        case _ => c
    }

    def murk(e: Env, activity: Float64, p: Pond): Pond =
        let (turbidity, settled) = Water.murkier({ regime = e#regime, activity = activity, density = density(p), mudHalf = EcologyDoc.rec(p#law)#impact#mudHalf, carp = carpCrowd(p), plants = plantCover(p) }, p#turbidity, p#settled);
        { turbidity = turbidity, settled = settled | p }

    /// 避難ビオトープから、春〜夏に毎日加わる数。
    def sheltered(e: Env, doy: Int32): Native -> Float64 = n ->
        if (not knows(Skill.RefugeTub, e) or doy < 130 or doy > 230) 0.0
        else match n {
            case Native.Dragonfly => 15.0
            case Native.WaterScorpion => 0.15
            case _ => 0.0
        }

    pub def transparency(p: Pond): Float64 = Water.transparency(p#turbidity)

    // ---- 目標と回復 ----

    pub type alias Goal = { label = String, now = Float64, target = Float64, unit = String }

    pub def goals(p: Pond): List[Goal] =
        let native = n -> { label = Natives.name(n), now = Natives.countOf(n, p#natives), target = Natives.target(room(p), n), unit = "匹" };
        { label = "水草の広がり", now = plantCover(p) * 100.0, target = 35.0, unit = "%" }
            :: List.map(native, Native.Medaka :: Native.Dragonfly :: Native.DivingBeetle :: Native.WaterScorpion :: Nil)

    /// 1 匹も捕れない日がこれだけ続いたら、みんなで一斉に調べる。
    pub def quietDays(): Int32 = 30

    pub def isMet(g: Goal): Bool = g#now >= g#target

    pub def isRecovered(p: Pond): Bool = List.forAll(isMet, goals(p))

    /// 池の回復（0〜1）。水草・在来種 7 種・透明度（2 倍に数える）の、始めから目標までの進み。
    def recovery(p: Pond): Float64 =
        let part = (start, goal, now) -> Num.clamp01((now - start) / Float64.max(0.0001, goal - start));
        let natives = List.foldLeft((s, n) -> s + part(Natives.startOf(room(p), n), Natives.target(room(p), n), Natives.countOf(n, p#natives)), 0.0, Natives.all());
        (part(p#startPlant, 0.35, plantCover(p)) + natives + 2.0 * part(60.0, 120.0, transparency(p))) / 10.0

    pub enum Stage with Eq, ToString { case Teeming case Declining case Sparse case Gone }

    // WhyNot: 水路でつながる池を Gone にしない。0 匹になっても、下の池からまた上ってくる。
    pub def phase(p: Pond): Stage =
        let ratio = Census.adults(census(p)) / Float64.max(1.0, p#initialAdults);
        if (survivors(p) <= 0.0 and site(p) != Site.Fringe) Stage.Gone
        else if (ratio < 0.1) Stage.Sparse
        else if (ratio < 0.5) Stage.Declining
        else Stage.Teeming

    // ---- 記録 ----

    pub def markOf(e: Env, p: Pond): Mark =
        let c = census(p);
        { plant = plantCover(p), transparency = transparency(p), recovery = recovery(p),
          entered = Option.map(w -> w#entered, p#canal) |> Option.getWithDefault(0), strayed = p#strayed,
          remaining = if (knows(Skill.SizeSurvey, e)) Some(Census.total(c)) else None,
          caught = p#caught, adults = Census.adults(c), scorpions = Natives.countOf(Native.WaterScorpion, p#natives), day = e#day }

    pub def snapshot(e: Env, p: Pond): Pond =
        { weeks = { day = e#day, cray = census(p), plant = plantCover(p), caught = p#caught, transparency = transparency(p), natives = p#natives, carp = p#carp, isSurveyed = knows(Skill.SizeSurvey, e) } :: p#weeks | p }

    /// 週に 1 度の推定。大きさを測る調査を習得していなければ分からない。
    pub def estimate(e: Env, p: Pond): Option[Census] =
        if (knows(Skill.SizeSurvey, e)) List.head(p#weeks) |> Option.map(w -> w#cray) else None

    pub def closeMonth(day: Int32, p: Pond): Pond = { months = { day = day, caught = p#caught } :: p#months | p }

    // WhyNot: 途中のレポートに困りごとと前の年との比較を載せない。起きるそばから知らせると、手を指図することになる。
    /// いまの季節の、きょうまで。
    pub def reportSoFar(e: Env, p: Pond): Report =
        { site = site(p), start = p#mark, end = markOf(e, p), caught = Catches.since(p#mark#caught, p#caught), yearAgo = None, troubles = Nil }

    /// 季節の終わりのレポートを作り、次の季節の記録を始める。
    pub def closeSeason(e: Env, season: Cal.Season, p: Pond): (Report, Pond) =
        let end = markOf(e, p);
        let caught = Catches.since(p#mark#caught, p#caught);
        let days = e#day - p#mark#day;
        let yearAgo = List.head(List.drop(3, p#reports))
            |> Option.filter(r -> r#end#day - r#start#day == days) |> Option.map(r -> Catches.total(r#caught));
        let recent = List.flatMap(r -> r#troubles, List.take(3, p#reports));
        let r = { site = site(p), start = p#mark, end = end, caught = caught, yearAgo = yearAgo,
                  troubles = Trouble.pickTwo(recent, signsOf(season, days, Catches.byPeople(caught), p)) };
        (r, { mark = end, reports = r :: p#reports | p })

    def signsOf(season: Cal.Season, days: Int32, caught: Float64, p: Pond): Trouble.Signs =
        let c = census(p);
        let adults = Census.adults(c);
        let ratio = (a, b) -> a / Float64.max(1.0, b);
        let crowd = (low, high) -> {
            let ks = List.filter(k -> { let t = Site.tile(k, p#chart)#depth; t >= low and t < high }, cells(p));
            let sum = List.foldLeft((s, k) -> { let q = Vector.get(k, p#patches)#cray; s + Census.active(q) + 0.3 * Census.immature(q) }, 0.0, ks);
            ratio(sum, Int32.toFloat64(List.length(ks)))
        };
        { season = season, days = days, caught = caught, adultsShare = ratio(adults, p#initialAdults), adultsTrend = ratio(adults, p#mark#adults),
          shallows = crowd(0.0, 0.4), deeper = crowd(0.4, 1.0), largeShare = ratio(Census.adultsOf(Build.Large, c), adults),
          broodingPeak = List.foldLeft((m, w) -> if (w#day >= p#mark#day) Float64.max(m, Census.brooding(w#cray)) else m, 0.0, p#weeks),
          plant = plantCover(p), plantGrowth = plantCover(p) - p#mark#plant,
          scorpions = Natives.countOf(Native.WaterScorpion, p#natives), scorpionsLost = p#mark#scorpions - Natives.countOf(Native.WaterScorpion, p#natives) }
}
