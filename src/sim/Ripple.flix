/// 水面に残る跡。人が歩く・網を入れる・罠を動かす・捕まえるたびに生まれ、広がって消える。捕獲の計算には関わらない。
mod Ripple {
    use Folk.{Person, Role}
    use Village.Village
    use fge::{Num, Vec2}

    /// Wade は足もとの波、Dip は網やシャベルを入れた波、Put は罠を入れた・上げた波、Catch は捕まえた数だけ大きくなるしぶき。
    pub enum Kind with Eq, ToString { case Wade case Dip case Put case Catch(Int32) }

    pub type alias Mark = { pond = Int32, at = Vec2.Vec2, kind = Kind, age = Float64 }

    /// 1 コマの前か後の様子。caught は、いま捕れたばかりの（池・マス・数）。
    pub type alias Seen = { village = Village, folk = List[Person], caught = List[(Int32, Int32, Int32)] }

    /// 消えるまでの秒。
    pub def life(k: Kind): Float64 = match k {
        case Kind.Wade => 1.7
        case Kind.Dip => 1.3
        case Kind.Put => 1.6
        case Kind.Catch(_) => 1.6
    }

    pub def isCatch(k: Kind): Bool = match k {
        case Kind.Catch(_) => true
        case _ => false
    }

    /// 一度に残す跡の数。人の多い池でも、描く手間を増やしすぎない。
    def most(): Int32 = 40

    /// now は場面の時刻（秒）。人の動きの絵と同じ時刻なので、網が水に入る時に波が立つ。
    pub def step(now: Float64, dt: Float64, before: Seen, after: Seen, marks: List[Mark]): List[Mark] =
        let old = List.map(m -> { age = m#age + dt | m }, marks) |> List.filter(m -> m#age < life(m#kind));
        List.take(most(), catches(after) ::: moved(before, after) ::: hauls(before, after) ::: walkers(now, dt, before, after) ::: List.flatMap(f -> stirs(now, dt, f), after#folk) ::: old)

    def mark(pond: Int32, at: Vec2.Vec2, kind: Kind): Mark = { pond = pond, at = at, kind = kind, age = 0.0 }

    /// 池 i のマス k に立てる跡。
    def onCell(v: Village, i: Int32, k: Int32, kind: Kind): List[Mark] =
        List.nth(i, v#ponds) |> Option.map(p -> { let t = Site.tile(k, p#chart); mark(i, { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }, kind) }) |> Option.toList

    def catches(s: Seen): List[Mark] = List.flatMap(x -> { let (i, k, n) = x; onCell(s#village, i, k, Kind.Catch(n)) }, s#caught)

    /// 新しいマスに入った罠。
    def moved(before: Seen, after: Seen): List[Mark] =
        List.zip(before#village#ponds, after#village#ponds) |> List.mapWithIndex((i, x) -> {
            let (p, q) = x;
            Set.difference(Map.keysOf(q#traps), Map.keysOf(p#traps)) |> Set.toList |> List.flatMap(k -> onCell(after#village, i, k, Kind.Put))
        }) |> List.flatten

    /// 見回りの仲間が、罠を上げ始めた時と、下ろし終えた時。
    def hauls(before: Seen, after: Seen): List[Mark] =
        List.filter(f -> f#role == Role.Elder, after#folk) |> List.flatMap(f -> match List.find(b -> b#id == f#id, before#folk) {
            case Some(b) if b#isMoving != f#isMoving => Option.map(k -> onCell(after#village, f#pond, k, Kind.Put), if (f#isMoving) b#cell else f#cell) |> Option.getWithDefault(Nil)
            case _ => Nil
        })

    /// 自分。歩く波と、すくう動きのまん中で立つ波。
    def walkers(now: Float64, dt: Float64, before: Seen, after: Seen): List[Mark] = match (before#village#walker, after#village#walker) {
        case (Some(b), Some(w)) =>
            let dip = if (b#sinceSwing < 0.25 and w#sinceSwing >= 0.25) mark(0, ahead(w#at, w#heading), Kind.Dip) :: Nil else Nil;
            dip ::: wade(now, dt, 1, 0, w#at, w#isMoving)
        case _ => Nil
    }

    def stirs(now: Float64, dt: Float64, f: Person): List[Mark] =
        // 手に持つ物は sin(2.2 t + 番号) で上げ下げしている。いちばん下がった時に波を立てる
        let turn = Num.tau() / 2.2;
        let isWorking = not f#isMoving and f#role != Role.Elder;
        let dip = if (isWorking and isDue(now, dt, turn, Int32.toFloat64(f#id) / 2.2 - turn / 4.0)) mark(f#pond, ahead(f#at, f#heading), Kind.Dip) :: Nil else Nil;
        dip ::: wade(now, dt, f#id, f#pond, f#at, f#isMoving)

    /// 歩くと続けて、立っていてもときどき、足もとに波が立つ。
    def wade(now: Float64, dt: Float64, id: Int32, pond: Int32, at: Vec2.Vec2, isMoving: Bool): List[Mark] =
        if (isDue(now, dt, if (isMoving) 0.42 else 2.4, 0.37 * Int32.toFloat64(id))) mark(pond, at, Kind.Wade) :: Nil else Nil

    /// 網の先が届く所。
    def ahead(at: Vec2.Vec2, heading: Vec2.Vec2): Vec2.Vec2 = { x = at#x + 0.95 * heading#x, y = at#y + 0.95 * heading#y }

    /// every 秒ごとの番が、この 1 コマの間に来たか。
    def isDue(now: Float64, dt: Float64, every: Float64, offset: Float64): Bool =
        Float64.floor((now + offset) / every) > Float64.floor((now - dt + offset) / every)
}
