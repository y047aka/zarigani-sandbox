/// 池で働く人たちの姿。どこへ向かって歩いているかだけを持ち、捕獲の計算には関わらない。
mod Folk {
    use Pond.{Env, Pond}
    use Site.{Footing, Shore}
    use Skill.Skill
    use Village.Village
    use fge::{Num, Vec2}

    pub enum Role with Eq, Order, ToString { case Me case Netter case Digger case Child case Elder }

    pub type alias Person = { role = Role, id = Int32, pond = Int32, at = Vec2.Vec2, goal = Vec2.Vec2, heading = Vec2.Vec2, isMoving = Bool }

    def spot(k: Int32, p: Pond): Vec2.Vec2 = let t = Site.tile(k, p#chart); { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }

    /// その日に池にいる人と、向かう所。
    def goals(pond: Int32, e: Env, p: Pond): List[(Role, Int32, Vec2.Vec2)] =
        let d = Pond.dayOf(e, p);
        let has = s -> Set.memberOf(s, e#known);
        let netter = if (has(Skill.NetSquad)) Work.clubSpot(d, e) |> Option.map(k -> (Role.Netter, 10, spot(k, p))) |> Option.toList else Nil;
        let digger = if (has(Skill.BurrowSquad)) Work.digSpot(d, p) |> Option.map(k -> (Role.Digger, 20, spot(k, p))) |> Option.toList else Nil;
        let trapper =
            if (not has(Skill.TrapSquad) or Water.isDrained(e#regime)) Nil
            else {
                let ks = Set.toList(Map.keysOf(p#traps));
                List.nth(Int32.modulo(e#day * 3, Int32.max(1, List.length(ks))), ks) |> Option.map(k -> (Role.Elder, 30, besides(spot(k, p)))) |> Option.toList
            };
        netter ::: digger ::: trapper ::: visitors(e, d, p) |> List.map(x -> { let (r, i, at) = x; (r, i + 100 * pond, at) })

    def besides(at: Vec2.Vec2): Vec2.Vec2 = { x = at#x + 0.6, y = at#y + 0.3 }

    /// 日曜の親子教室と、池干しの日に集まる人。
    def visitors(e: Env, d: Field.Day, p: Pond): List[(Role, Int32, Vec2.Vec2)] =
        let hasClass = Set.memberOf(Skill.SundayClass, e#known) and Cal.within(151, 272, Cal.doyOf(e#day)) and Int32.modulo(e#day, 7) < 2 and not Water.isDrained(e#regime);
        let isHarvest = match e#regime {
            case Water.Regime.Dry(n) => n < 14
            case _ => false
        };
        let shore = List.filter(k -> Site.tile(k, d#chart)#shore != Shore.Offshore, Site.cells(d#chart));
        let open = List.filter(k -> match Field.footingAt(k, d) {
            case Footing.Exposed => true
            case Footing.Submerged(depth) => depth < 0.4
        }, Site.cells(d#chart));
        let line = (ks, n, jump) -> List.filterMap(i -> List.nth(Int32.modulo((i * jump + e#day / 7) * List.length(ks) / (n * jump), Int32.max(1, List.length(ks))), ks) |> Option.map(k -> (i, spot(k, p))), List.range(0, n));
        let role = i -> if (Int32.modulo(i, 3) == 2) Role.Elder else Role.Child;
        if (hasClass) List.map(x -> (role(fst(x)), 40 + fst(x), snd(x)), line(shore, 7, 1))
        else if (isHarvest) List.map(x -> (role(fst(x)), 40 + fst(x), snd(x)), line(open, 9, 1))
        else Nil

    /// 毎コマ、それぞれの行き先へ少しずつ歩かせる。
    pub def step(v: Village, dt: Float64, folk: List[Person]): List[Person] =
        let wanted = List.zip(List.range(0, List.length(v#ponds)), v#ponds) |> List.flatMap(x -> { let (i, p) = x; List.map(g -> (i, g), goals(i, Village.envOf(i, v), p)) });
        List.map(w -> {
            let (pond, (role, id, goal)) = w;
            match List.find(f -> f#id == id, folk) {
                case None => { role = role, id = id, pond = pond, at = goal, goal = goal, heading = { x = 0.0, y = 1.0 }, isMoving = false }
                case Some(f) => stride(dt, { goal = goal | f })
            }
        }, wanted)

    def stride(dt: Float64, f: Person): Person =
        let (dx, dy) = (f#goal#x - f#at#x, f#goal#y - f#at#y);
        let far = Num.sqrt(dx * dx + dy * dy);
        if (far < 0.05) { isMoving = false | f }
        else {
            // WhyNot: 速さを一定にしない。1 日で次の持ち場へ着けないと、いつまでも歩いている。
            let s = Float64.min(far, dt * Float64.max(1.6, far * 2.2));
            { at = { x = f#at#x + dx / far * s, y = f#at#y + dy / far * s }, heading = { x = dx / far, y = dy / far }, isMoving = true | f }
        }
}
