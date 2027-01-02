/// 池のマスの並びの上で起きること：歩いて散る、罠に入る、稚ザリが広がる、水草が育つ。
mod Field {
    use Census.{Census, Class, Build, Phase}
    use Site.{Chart, Footing, Shore, Tile}
    use Trap.Trap
    use fge::Num

    /// food は底の餌（落ち葉などの有機物と小さな動物。g）。
    pub type alias Patch = { plant = Float64, cray = Census, food = Float64 }

    /// その日の水のようす。tiles の岸は、水が引いて新しくできた水ぎわを映す。
    pub type alias Day = { chart = Chart, drawdown = Float64, tiles = Vector[Tile], warmth = Vector[Float64], fence = List[Int32], activity = Float64, law = EcologyDoc.Doc }

    pub def footingAt(k: Int32, d: Day): Footing = Site.footing(d#drawdown, Vector.get(k, d#tiles))

    pub def isWet(k: Int32, d: Day): Bool = not Site.isExposed(footingAt(k, d))

    pub def isFenced(k: Int32, d: Day): Bool = List.memberOf(k, d#fence)

    /// 水が引いたら、残った水のふちを新しい岸として扱う。
    pub def shoreline(chart: Chart, drawdown: Float64, isDrained: Bool): Vector[Tile] =
        if (drawdown <= 0.0 or isDrained) chart#tiles
        else {
            let isDry = t -> Site.isExposed(Site.footing(drawdown, t));
            Vector.map(t ->
                if (t#shore == Shore.Offshore and not isDry(t) and List.exists(n -> isDry(Vector.get(n, chart#tiles)), t#near)) { shore = Shore.Natural | t }
                else t, chart#tiles)
        }

    pub def warmth(chart: Chart, drawdown: Float64, day: Int32): Vector[Float64] =
        let depths = Vector.filterMap(t -> match Site.footing(drawdown, t) {
            case Footing.Submerged(d) => Some(d)
            case Footing.Exposed => None
        }, chart#tiles);
        let mean = Vector.foldLeft((a, b) -> a + b, 0.0, depths) / Int32.toFloat64(Int32.max(1, Vector.length(depths)));
        Vector.map(t -> match Site.footing(drawdown, t) {
            case Footing.Submerged(d) => Cal.waterTemperatureAt(d - mean, day)
            case Footing.Exposed => Cal.waterTemperature(day)
        }, chart#tiles)

    pub def updateAt(k: Int32, f: Patch -> Patch, ps: Vector[Patch]): Vector[Patch] = Vector.update(k, f(Vector.get(k, ps)), ps)

    pub def addCray(k: Int32, c: Census, ps: Vector[Patch]): Vector[Patch] = updateAt(k, p -> { cray = Census.add(p#cray, c) | p }, ps)

    pub def sumOf(ps: Vector[Patch]): Census = Vector.foldLeft((s, p) -> Census.add(s, p#cray), Census.empty(), ps)

    /// 囲いの中に入り込んだものを外へ出す。
    pub def keepOut(chart: Chart, fence: List[Int32], ps: Vector[Patch]): Vector[Patch] =
        let outside = Site.cells(chart) |> List.filter(k ->
            not List.memberOf(k, fence) and List.exists(n -> List.memberOf(n, fence), Site.tile(k, chart)#near));
        if (List.isEmpty(fence) or List.isEmpty(outside)) ps
        else {
            let inside = Census.sum(List.map(k -> Vector.get(k, ps)#cray, fence));
            let share = Census.scale(1.0 / Int32.toFloat64(List.length(outside)), inside);
            let cleared = List.foldLeft((acc, k) -> updateAt(k, p -> { cray = Census.empty() | p }, acc), ps, fence);
            List.foldLeft((acc, k) -> addCray(k, share, acc), cleared, outside)
        }

    /// 水が引いた所から、動ける成体の一部が陸へ逃げる。
    pub def fleeing(d: Day, ps: Vector[Patch]): (Vector[Patch], Census) =
        let share = EcologyDoc.rec(d#law)#movement#flee;
        let gone = Vector.mapWithIndex((k, p) -> if (isWet(k, d)) Census.empty() else Census.map((cl, v) -> match cl {
            case Class.Adult(_, Phase.Active) => share * v
            case _ => 0.0
        }, p#cray), ps);
        (Vector.zipWith((p, g) -> { cray = Census.without(g, p#cray) | p }, ps, gone), Vector.foldLeft(Census.add, Census.empty(), gone))

    /// 夜の移動。餌のある所へ散る。罠の餌は、においの届く所の動く個体を引き寄せる。
    pub def roam(d: Day, ratings: Vector[Suitability.Rating], traps: Map[Int32, Trap], ps: Vector[Patch]): Vector[Patch] =
        let bait = scented(d, traps, roominess(d, ps));
        let older = Vector.zipWith((r, x) -> r#olderNight * x, ratings, bait);
        walk(d, { young = Vector.zipWith((r, x) -> r#youngNight * x, ratings, bait), subadult = older, medium = older, large = older }, ps)

    /// xs に、罠の餌のにおいの強さを掛ける。においは罠から離れるほど弱く、重なる所では強いほうだけが効く。
    def scented(d: Day, traps: Map[Int32, Trap], xs: Vector[Float64]): Vector[Float64] =
        let range = EcologyDoc.rec(d#law)#trap#smellReach + 1.0;
        let sources = Map.foldLeftWithKey((acc, k, t) -> match footingAt(k, d) {
            case Footing.Exposed => acc
            case Footing.Submerged(depth) =>
                let c = Vector.get(k, d#tiles);
                (c#x, c#y, Trap.scent(d#law, d#activity, Trap.siting(d#law, c#shore, depth), t)) :: acc
        }, Nil, traps);
        if (List.isEmpty(sources)) xs
        else Vector.zipWith((x, c) -> x * (1.0 + List.foldLeft((m, s) -> {
            let (sx, sy, strength) = s;
            let (dx, dy) = (Int32.toFloat64(sx - c#x), Int32.toFloat64(sy - c#y));
            Float64.max(m, strength * (1.0 - Num.sqrt(dx * dx + dy * dy) / range))
        }, 0.0, sources)), xs, d#tiles)

    /// 昼の移動。隠れ場所のある所へ戻る。
    pub def settle(d: Day, ratings: Vector[Suitability.Rating], ps: Vector[Patch]): Vector[Patch] =
        let room = roominess(d, ps);
        let older = Vector.zipWith((r, x) -> r#olderDay * x, ratings, room);
        walk(d, { young = Vector.zipWith((r, x) -> r#youngDay * x, ratings, room), subadult = older, medium = older, large = older }, ps)

    def roominess(d: Day, ps: Vector[Patch]): Vector[Float64] =
        let room = Suitability.roominess(d#law);
        Vector.map(p -> room(p#cray), ps)

    type alias Draw = { young = Vector[Float64], subadult = Vector[Float64], medium = Vector[Float64], large = Vector[Float64] }

    def walk(d: Day, w: Draw, ps: Vector[Patch]): Vector[Patch] =
        let m = EcologyDoc.rec(d#law)#movement;
        let col = f -> Vector.map(p -> f(p#cray), ps);
        let near = Vector.map(t -> t#near, d#tiles);
        let go = (step, weight, field) -> stroll(near, m#steps, { move = step * d#activity, dry = m#dryStep }, weight, field);
        let hatchlings = go(m#youngStep, w#young, col(Census.get(Class.Hatchling)));
        let juveniles = go(m#youngStep, w#young, col(Census.get(Class.Juvenile)));
        let subadults = go(m#youngStep, w#subadult, col(Census.get(Class.Subadult)));
        let mediums = go(m#adultStep, w#medium, col(Census.get(Class.Adult(Build.Medium, Phase.Active))));
        let larges = go(m#adultStep, w#large, col(Census.get(Class.Adult(Build.Large, Phase.Active))));
        Vector.mapWithIndex((k, p) -> {
            let Census.Of(_, _, _, _, mb, me, _, lb, le) = p#cray;
            { cray = Census.Of(Vector.get(k, hatchlings), Vector.get(k, juveniles), Vector.get(k, subadults), Vector.get(k, mediums), mb, me, Vector.get(k, larges), lb, le) | p }
        }, ps)

    /// steps 歩だけ歩かせる。1 歩ごとに move の割合が、いまのマスと隣の 4 マスから、weight に比例して行き先を選ぶ。
    /// weight が変わらなければ、どのマスの数も、weight と「いまと隣の weight の合計」の積に比例する形へ落ち着く。
    pub def stroll(near: Vector[List[Int32]], steps: Int32, share: { move = Float64, dry = Float64 }, weight: Vector[Float64], field: Vector[Float64]): Vector[Float64] =
        let (move, dry) = (share#move, share#dry);
        // WhyNot: すめないマスでも同じ割合にしない。水の引いた所からは、ほとんどが水のある方へ歩く。
        let all = Vector.mapWithIndex((k, ns) -> addNear(ns, weight, Vector.get(k, weight)), near);
        let leaving = Vector.zipWith((a, w) -> if (a <= 0.0) 0.0 else if (w <= 0.0) dry else move, all, weight);
        let perWeight = Vector.zipWith((a, l) -> if (a > 0.0) l / a else 0.0, all, leaving);
        List.foldLeft((f, _) -> {
            let flux = Vector.zipWith((v, r) -> v * r, f, perWeight);
            Vector.mapWithIndex((k, ns) -> Vector.get(k, f) * (1.0 - Vector.get(k, leaving)) + Vector.get(k, weight) * addNear(ns, flux, Vector.get(k, flux)), near)
        }, field, List.range(0, steps))

    // WhyNot: List.foldLeft にしない。マスごと・1 歩ごとに関数を作ることになり、3 年の早送りが目に見えて遅くなる。
    /// sum に、隣のマスの値を足す。
    pub def addNear(near: List[Int32], xs: Vector[Float64], sum: Float64): Float64 = match near {
        case Nil => sum
        case n :: rest => addNear(rest, xs, sum + Vector.get(n, xs))
    }

    /// 罠を 1 日ぶん働かせる。
    pub def runTraps(d: Day, traps: Map[Int32, Trap], ps: Vector[Patch]): (Vector[Patch], Map[Int32, Trap]) =
        Map.foldLeftWithKey((acc, k, trap) -> {
            let (field, done) = acc;
            match footingAt(k, d) {
                case Footing.Exposed => (field, done)
                case Footing.Submerged(depth) =>
                    let t = Vector.get(k, d#tiles);
                    let pull = Crayfish.activity(d#law, Vector.get(k, d#warmth)) * Trap.siting(d#law, t#shore, depth);
                    let reach = Trap.catchment(d#law, trap) |> List.filterMap(o -> Site.cellAt(t#x + fst(o), t#y + snd(o), d#chart)) |> List.filter(c -> isWet(c, d));
                    let (field1, inside) = List.foldLeft((a, c) -> {
                        let (f, held) = a;
                        let p = Vector.get(c, f);
                        let got = Trap.enter(d#law, pull, held, p#cray, trap);
                        (Vector.update(c, { cray = Census.without(got, p#cray) | p }, f), Census.add(held, got))
                    }, (field, trap#inside), reach);
                    (field1, Map.insert(k, Trap.fill(d#law, inside, trap), done))
            }
        }, (ps, traps), traps)

    /// 孵った稚ザリを、巣穴とそのまわりの水へ放つ。mothers は、マスごとの子を放つメス（M, L）の数、sizes はそれぞれのひと腹の数。
    /// ひと腹ごとに抽選し、何腹だったかと、生まれた匹数も返す。
    pub def release(d: Day, mothers: Vector[(Float64, Float64)], sizes: (Float64, Float64), ps: Vector[Patch], seed: Dice.Seed): (Vector[Patch], Int32, Float64, Dice.Seed) =
        let (n, s0) = Dice.whole(Vector.foldLeft((a, b) -> a + fst(b) + snd(b), 0.0, mothers), seed);
        if (n == 0) (ps, 0, 0.0, s0)
        else {
            let nests = Vector.toList(Vector.mapWithIndex((k, w) -> (fst(w), (k, fst(sizes))) :: (snd(w), (k, snd(sizes))) :: Nil, mothers))
                |> List.flatMap(List.filter(x -> fst(x) > 0.0));
            let (field, born, s1) = List.foldLeft((acc, _) -> {
                let (f, b, s) = acc;
                let (nest, next) = Dice.weighted(nests, s);
                match nest { case None => (f, b, next) case Some((k, size)) => (hatchAt(d, k, size, f), b + size, next) }
            }, (ps, 0.0, s0), List.range(0, n));
            (field, n, born, s1)
        }

    def hatchAt(d: Day, nest: Int32, size: Float64, ps: Vector[Patch]): Vector[Patch] =
        let around = List.filter(k -> isWet(k, d), Vector.get(nest, d#tiles)#near);
        let share = if (List.isEmpty(around)) 0.0 else size / 2.0 / Int32.toFloat64(List.length(around));
        let young = x -> Census.only(Class.Hatchling, x);
        List.foldLeft((f, k) -> addCray(k, young(share), f),
            addCray(nest, young(size - share * Int32.toFloat64(List.length(around))), ps), around)

    pub type alias Growing = { temperature = Float64, activity = Float64, seeds = Float64, isDrained = Bool, carp = Float64, turbidity = Float64, crowd = Census -> Float64 }

    /// 水草を 1 日ぶん進める関数。ザリガニの食害・コイの掘り返し・濁りによる光不足で減る。
    pub def grow(law: EcologyDoc.Doc, g: Growing): (Bool, Tile, Footing, Patch) -> Float64 =
        let e = EcologyDoc.rec(law)#feeding;
        let (crowd, halfCover, turbidity) = (g#crowd, e#halfCover, g#turbidity);
        let warm = Num.clamp01((g#temperature - 12.0) / 10.0);
        let bite = e#plantRate * g#activity;
        let sprouting = (0.0006 + g#seeds) * warm;
        let dying = 0.0012 * g#carp * g#activity + (if (g#temperature < 10.0) 0.003 else 0.0);
        let dry = 1.0 - (if (g#isDrained) 0.01 else 0.001);
        (isFenced, t, f, p) -> {
            let (v, most) = (p#plant, t#ceiling);
            match f {
                case Footing.Exposed => v * dry
                case Footing.Submerged(_) =>
                    let grazing = if (isFenced) 0.0 else bite * crowd(p#cray) * v / (v + halfCover);
                    let growth = Water.light(turbidity, f) * (0.035 * warm * v * (1.0 - v / most) + sprouting * most);
                    Num.clamp(0.0, most, v + growth - grazing - dying * v)
            }
        }

    /// 底の餌を 1 日ぶん進める関数。上限に近いほど増えにくく、食べられた分だけ減る。
    pub def refill(law: EcologyDoc.Doc): (Float64, Float64, Float64) -> Float64 =
        let f = EcologyDoc.rec(law)#feeding;
        let (most, input) = (f#bottomMost, f#bottomInput);
        (temperature, eaten, food) ->
            Num.clamp(0.0, most, food - Float64.min(0.5 * food, eaten) + input * Num.clamp(0.1, 1.0, (temperature - 5.0) / 15.0) * (1.0 - food / most))

    /// 干した泥から芽吹く。
    pub def sprout(t: Tile, p: Patch): Patch =
        if (t#ceiling >= 0.6) { plant = Float64.min(t#ceiling, p#plant + 0.12 * t#ceiling) | p } else p

    /// 池全体の期待値から、抽選で決まった 1 匹を取り上げる。そのマスに足りない分は、ほかのマスから薄く引く。
    /// 池じゅうの期待値を足しても 1 匹に届かない時の、足りない分も返す。
    pub def takeOne(k: Int32, cl: Class, ps: Vector[Patch]): (Vector[Patch], Float64) =
        let here = Census.get(cl, Vector.get(k, ps)#cray);
        let near = Float64.min(1.0, here);
        let elsewhere = Float64.max(0.0, Vector.foldLeft((s, p) -> s + Census.get(cl, p#cray), 0.0, ps) - here);
        let far = Float64.min(1.0 - near, elsewhere);
        let thinned = if (far <= 0.0) ps
            else Vector.mapWithIndex((i, p) -> if (i == k) p else { cray = Census.update(cl, v -> v * (1.0 - far / elsewhere), p#cray) | p }, ps);
        (updateAt(k, p -> { cray = Census.update(cl, v -> Float64.max(0.0, v - near), p#cray) | p }, thinned), 1.0 - near - far)

    /// 1 回に捕れる期待値。cap が 1 回に手に取れる上限、ease がそのマスの捕りやすさ。
    pub def pick(cap: Float64, ease: Float64, found: Census): Census =
        let x = Census.total(found);
        if (x <= 0.0) Census.empty() else Census.scale(cap / (cap + x) * ease, found)
}
