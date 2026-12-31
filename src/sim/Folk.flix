/// 池で働く人たちの姿。1 か所で数秒はたらいては、次の持ち場へゆっくり歩く。捕獲の計算には関わらない。
mod Folk {
    use Pond.{Env, Pond}
    use Site.{Chart, Footing, Shore, Terrain}
    use Skill.Skill
    use Village.Village
    use fge::{Num, Sort, Vec2}

    pub enum Role with Eq, Order, ToString { case Me case Netter case Digger case Child case Elder }

    /// cell は受け持っているマス、stay はそこにとどまる残りの秒。
    pub type alias Person = {
        role = Role, id = Int32, pond = Int32, cell = Option[Int32], at = Vec2.Vec2, goal = Vec2.Vec2, heading = Vec2.Vec2, isMoving = Bool, stay = Float64
    }

    /// 仲間 1 人の回り方。cells は池をひと回りする順。from は始める所（0〜1）、stride は何か所先へ歩くか。
    type alias Round = { role = Role, id = Int32, start = Float64, stride = Int32, cells = Unit -> List[Int32] }

    def stayOf(tune: TuneDoc.Rec, r: Role): Float64 = if (r == Role.Elder) tune#haulStay else tune#crewStay

    /// 見回りの仲間が、そばの罠を持ち上げている高さ。
    pub def lift(tune: TuneDoc.Rec, f: Person): Float64 =
        if (f#isMoving) 0.0 else 0.45 * Num.sin(Num.pi() * Num.clamp01(f#stay / tune#haulStay))

    def spot(k: Int32, c: Chart): Vec2.Vec2 = let t = Site.tile(k, c); { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }

    pub def between(a: Vec2.Vec2, b: Vec2.Vec2): Vec2.Vec2 = { x = b#x - a#x, y = b#y - a#y }

    pub def far(v: Vec2.Vec2): Float64 = Num.sqrt(v#x * v#x + v#y * v#y)

    def heart(c: Chart): Vec2.Vec2 =
        let n = Int32.toFloat64(Int32.max(1, Site.size(c)));
        let sum = List.foldLeft((s, k) -> { let q = spot(k, c); { x = s#x + q#x, y = s#y + q#y } }, Vec2.zero(), Site.cells(c));
        { x = sum#x / n, y = sum#y / n }

    /// 池の中心から見た向き（0〜2π）。
    def bearing(c: Vec2.Vec2, at: Vec2.Vec2): Float64 = Num.fract(Num.atan2(at#y - c#y, at#x - c#x) / Num.tau()) * Num.tau()

    /// その日に池で働く仲間。
    def rounds(e: Env, p: Pond): List[Round] =
        let d = Pond.dayOf(e, p);
        let has = s -> Pond.knows(s, e);
        let depthOf = k -> match Field.footingAt(k, d) {
            case Footing.Submerged(depth) => depth
            case Footing.Exposed => 0.0
        };
        let isFree = k -> not List.memberOf(k, p#fence) and not Map.memberOf(k, p#traps);
        let shallows = () -> List.filter(k -> depthOf(k) > 0.05 and depthOf(k) < 0.4 and isFree(k), Pond.cells(p));
        let banks = () -> List.filter(k -> Work.isDiggable(k, d) and depthOf(k) < 0.6 and isFree(k), Pond.cells(p));
        let netter = if (has(Skill.NetSquad)) { role = Role.Netter, id = 10, start = 0.5, stride = 2, cells = shallows } :: Nil else Nil;
        let digger = if (has(Skill.BurrowSquad) and Option.nonEmpty(Work.digSpot(d, p))) { role = Role.Digger, id = 20, start = 0.75, stride = -2, cells = banks } :: Nil else Nil;
        let trapper = if (has(Skill.TrapSquad) and not Water.isDrained(e#regime) and not Map.isEmpty(p#traps))
            { role = Role.Elder, id = 30, start = 0.0, stride = 1, cells = () -> Set.toList(Map.keysOf(p#traps)) } :: Nil else Nil;
        netter ::: digger ::: trapper

    // WhyNot: 日曜だけ出さない。1 日は 1 秒なので、週に一度だけ現れると点滅に見える。
    /// 夏の親子教室と、池干しの日に集まる人。
    def visitors(e: Env, p: Pond): Option[Unit -> List[Int32]] =
        let d = Pond.dayOf(e, p);
        let isHarvest = match e#regime {
            case Water.Regime.Dry(n) => n < 14
            case _ => false
        };
        let hasClass = Pond.knows(Skill.SundayClass, e) and Cal.within(151, 272, Cal.doyOf(e#day)) and not Water.isDrained(e#regime);
        if (hasClass) Some(() -> List.filter(k -> Site.tile(k, d#chart)#shore != Shore.Offshore, Site.cells(d#chart)) |> spaced(7))
        else if (isHarvest) Some(() -> List.filter(k -> match Field.footingAt(k, d) {
            case Footing.Exposed => true
            case Footing.Submerged(depth) => depth < 0.4
        }, Site.cells(d#chart)) |> spaced(9))
        else None

    /// 並びから、間をあけて n 個。
    def spaced(n: Int32, ks: List[Int32]): List[Int32] =
        List.filterMap(i -> List.nth(i * List.length(ks) / n, ks), List.range(0, n))

    /// 毎コマ、それぞれをはたらかせるか、次の持ち場へ少し歩かせる。
    pub def step(tune: TuneDoc.Rec, v: Village, dt: Float64, folk: List[Person]): List[Person] =
        List.mapWithIndex((i, p) -> {
            let e = Village.envOf(i, v);
            let find = id -> List.find(f -> f#id == id + 100 * i, folk);
            let crew = List.filterMap(r -> match find(r#id) {
                case None => List.nth(Num.floorInt(r#start * Int32.toFloat64(List.length(r#cells()))), ring(p#chart, r#cells())) |> Option.map(k -> arriving(tune, i, r#role, r#id, k, p))
                case Some(f) => Some(work(tune, r, p, dt, f))
            }, rounds(e, p));
            crew ::: guests(tune, i, visitors(e, p), folk, p)
        }, v#ponds) |> List.flatMap(identity)

    /// 集まった人は、終わるまで同じ所にいる。
    def guests(tune: TuneDoc.Rec, pond: Int32, called: Option[Unit -> List[Int32]], folk: List[Person], p: Pond): List[Person] = match called {
        case None => Nil
        case Some(cells) => match List.filter(f -> f#pond == pond and f#id >= 40 + 100 * pond, folk) {
            case Nil => List.mapWithIndex((n, k) -> arriving(tune, pond, if (Int32.modulo(n, 3) == 2) Role.Elder else Role.Child, 40 + n, k, p) |> still, cells())
            case here => here
        }
    }

    /// 持ち場の罠を持たない人にする。
    def still(f: Person): Person = { cell = None | f }

    def arriving(tune: TuneDoc.Rec, pond: Int32, role: Role, id: Int32, k: Int32, p: Pond): Person =
        let at = post(role, k, p);
        { role = role, id = id + 100 * pond, pond = pond, cell = Some(k), at = at, goal = at, heading = facing(role, k, at, p), isMoving = false, stay = stayOf(tune, role) }

    /// マス k の仕事をするときに立つ所。罠は、池の内側のそばに立つ。
    def post(role: Role, k: Int32, p: Pond): Vec2.Vec2 =
        let at = spot(k, p#chart);
        if (role != Role.Elder) at
        else {
            let to = between(at, heart(p#chart));
            let n = Float64.max(0.1, far(to));
            { x = at#x + 0.7 * to#x / n, y = at#y + 0.7 * to#y / n }
        }

    /// 仕事をする向き。網は池の中、シャベルは岸、見回りは罠を向く。
    def facing(role: Role, k: Int32, at: Vec2.Vec2, p: Pond): Vec2.Vec2 = match role {
        case Role.Digger => between(heart(p#chart), at)
        case Role.Elder => between(at, spot(k, p#chart))
        case _ => between(at, heart(p#chart))
    }

    /// 池をひと回りする順に並べる。
    def ring(c: Chart, ks: List[Int32]): List[Int32] =
        let middle = heart(c);
        List.map(k -> (bearing(middle, spot(k, c)), k), ks) |> Sort.sortStable |> List.map(snd)

    def work(tune: TuneDoc.Rec, r: Round, p: Pond, dt: Float64, f: Person): Person =
        if (f#isMoving) walk(tune, dt, p, f)
        else if (f#stay > dt) {
            let to = Option.map(k -> facing(f#role, k, f#at, p), f#cell) |> Option.getWithDefault(f#heading);
            { stay = f#stay - dt, heading = turned(dt, to, f#heading) | f }
        }
        else match next(r, p, f) {
            case None => { stay = 1.0 | f }
            case Some(k) => { cell = Some(k), goal = post(f#role, k, p), isMoving = true, stay = 0.0 | f }
        }

    /// いまの所から stride か所先。
    def next(r: Round, p: Pond, f: Person): Option[Int32] =
        let middle = heart(p#chart);
        let cells = ring(p#chart, r#cells());
        let here = Option.map(k -> bearing(middle, spot(k, p#chart)), f#cell) |> Option.getWithDefault(bearing(middle, f#at));
        let i = List.count(k -> bearing(middle, spot(k, p#chart)) < here, cells);
        List.nth(Int32.modulo(i + r#stride, Int32.max(1, List.length(cells))), cells)

    def walk(tune: TuneDoc.Rec, dt: Float64, p: Pond, f: Person): Person =
        let s = dt * tune#crewPace;
        let to = between(f#at, f#goal);
        let d = far(to);
        if (d <= s) { at = f#goal, isMoving = false, stay = stayOf(tune, f#role) | f }
        else {
            let way = if (f#role == Role.Elder) alongShore(p, f) else to;
            let n = Float64.max(0.0001, far(way));
            { at = { x = f#at#x + way#x / n * s, y = f#at#y + way#y / n * s }, heading = turned(dt, way, f#heading) | f }
        }

    // WhyNot: 罠から罠へまっすぐ歩かせない。罠が少ないと、深い真ん中を突っ切る。
    /// 岸に沿って、次の罠へ向かう向き。罠の近くでは、まっすぐ寄る。
    def alongShore(p: Pond, f: Person): Vec2.Vec2 =
        let middle = heart(p#chart);
        let a = bearing(middle, f#at);
        let left = Num.fract((bearing(middle, f#goal) - a) / Num.tau()) * Num.tau();
        if (left < 0.3 or left > Num.tau() - 0.6) between(f#at, f#goal)
        else {
            let ahead = a + 0.2;
            let r = shoreAt(p#chart, middle, ahead);
            between(f#at, { x = middle#x + r * Num.cos(ahead), y = middle#y + r * Num.sin(ahead) })
        }

    /// 中心から見た向き a の、岸の少し内側までの距離。まわりとならして、でこぼこを消す。
    def shoreAt(c: Chart, middle: Vec2.Vec2, a: Float64): Float64 =
        let isWater = (r, b) -> Site.terrainOf(Num.roundInt(middle#x + r * Num.cos(b)), Num.roundInt(middle#y + r * Num.sin(b)), c) == Terrain.Water;
        def reach(r: Float64, b: Float64): Float64 = if (r < 14.0 and isWater(r, b)) reach(r + 0.25, b) else r;
        List.foldLeft((sum, i) -> sum + reach(1.0, a + 0.12 * Int32.toFloat64(i)), 0.0, List.range(-2, 3)) / 5.0 - 0.6

    /// 向きを、行き先へゆっくり変える。
    def turned(dt: Float64, to: Vec2.Vec2, h: Vec2.Vec2): Vec2.Vec2 =
        let n = Float64.max(0.0001, far(to));
        let k = Float64.min(1.0, dt * 3.0);
        { x = Num.lerp(h#x, to#x / n, k), y = Num.lerp(h#y, to#y / n, k) }
}
