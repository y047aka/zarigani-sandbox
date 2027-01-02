/// 池での人の手：手・網・シャベルで探る、罠を置く・運ぶ・回収する、囲いを作る、仲間と親子教室の働き。
mod Work {
    use Catches.Means
    use Census.{Census, Class, Build, Phase}
    use Field.Day
    use Pond.{Env, Pond}
    use Site.{Footing, Shore}
    use Skill.Skill
    use Trap.Trap
    use fge::Sort

    pub enum Tool with Eq, ToString { case Hands case Net case Spade }

    def handTool(e: Env): Tool = if (Pond.knows(Skill.DipNetting, e)) Tool.Net else Tool.Hands

    // ---- 探る ----

    /// 道具が届くときの、（成体, 稚ザリと S）の捕れやすさ。
    def reach(t: Tool, f: Footing): Option[(Float64, Float64)] = match (t, f) {
        case (Tool.Hands, Footing.Exposed) => Some((0.6, 0.4))
        case (Tool.Hands, Footing.Submerged(d)) => if (d < 0.4) Some((0.35, 0.2)) else None
        case (Tool.Net, Footing.Exposed) => Some((0.7, 0.7))
        case (Tool.Net, Footing.Submerged(d)) => let r = if (d < 0.5) 0.5 else if (d < 1.0) 0.25 else 0.06; Some((r, r))
        case (Tool.Spade, Footing.Exposed) => Some((0.8, 0.8))
        case (Tool.Spade, Footing.Submerged(_)) => None
    }

    /// いまの道具が、マス k の底に届くか。
    pub def isInReach(k: Int32, d: Day, e: Env): Bool = Option.nonEmpty(reach(handTool(e), Field.footingAt(k, d)))

    def cap(t: Tool, e: Env): Float64 = match t {
        case Tool.Hands => 1.0
        case Tool.Net => if (Pond.knows(Skill.SkilledNetting, e)) 6.0 else 3.0
        case Tool.Spade => 3.0
    }

    /// 大きさによる捕れやすさ。手は小さいほどつかみにくい。
    def grip(t: Tool, cl: Class, big: Float64, small: Float64): Float64 = match cl {
        // WhyNot: 大きい稚ザリと同じにしない。網の目を抜け、指ではほとんどつかめない。
        case Class.Hatchling => small * (if (t == Tool.Hands) 0.2 else 0.4)
        case Class.Juvenile => small * (if (t == Tool.Hands) 0.6 else 1.0)
        case Class.Subadult => small * (if (t == Tool.Hands) 1.5 else 1.0)
        case Class.Adult(_, Phase.Active) => big
        case Class.Adult(_, Phase.InBurrow) => 0.0
        case Class.Adult(_, Phase.Brooding) => 0.3 * big
    }

    def dig(shore: Shore, cl: Class): Float64 = match cl {
        case Class.Adult(_, Phase.Active) => 0.64 * Crayfish.daytimeRest(shore)
        case Class.Adult(_, _) => 0.64
        case _ => 0.0
    }

    /// 同じマスを続けて探すと、ザリガニが隠れて捕れにくくなる（0.5 の、探った回数乗）。
    pub def ease(k: Int32, p: Pond): Float64 = Float64.pow({ base = 0.5 }, Map.getWithDefault(k, 0.0, p#wary))

    def calmDown(p: Pond): Pond = { wary = Map.map(v -> v * 0.25, p#wary) |> Map.filter(v -> v > 0.05) | p }

    pub def isDiggable(k: Int32, d: Day): Bool = Site.tile(k, d#chart)#shore != Shore.Offshore or not Field.isWet(k, d)

    /// 掘れば出てきそうな数。
    pub def burrowedAt(k: Int32, d: Day, p: Pond): Float64 =
        let t = Site.tile(k, p#chart);
        let c = Vector.get(k, p#patches)#cray;
        if (t#shore == Shore.Offshore and t#depth - d#drawdown >= 0.6) 0.0
        else Census.burrowed(c) + Census.brooding(c) + Crayfish.daytimeRest(t#shore) * Census.active(c)

    /// マス k を道具で探る。何匹捕れるかは抽選で決まる。
    def search(m: Means, tool: Tool, k: Int32, d: Day, e: Env, p: Pond): Pond =
        let foot = if (tool == Tool.Spade and isDiggable(k, d)) Footing.Exposed else Field.footingAt(k, d);
        match reach(tool, foot) {
            case None => p
            case Some((big, small)) =>
                let q = Vector.get(k, p#patches);
                let act = Crayfish.activity(p#law, Vector.get(k, d#warmth));
                let view = (1.0 - 0.5 * q#plant) * (0.5 + 0.5 * act) * Water.sight(p#turbidity);
                let shore = Site.tile(k, p#chart)#shore;
                let found = Census.map((cl, v) -> if (tool == Tool.Spade) v * dig(shore, cl) else v * grip(tool, cl, big, small) * view, q#cray);
                let hoped = Field.pick(cap(tool, e), ease(k, p), found);
                let (n, s0) = Dice.whole(Census.total(hoped), p#seed);
                let odds = List.map(cl -> (Census.get(cl, hoped), cl), Census.classes()) |> List.filter(x -> fst(x) > 0.0);
                let (patches, got, short, seed) = List.foldLeft((acc, _) -> {
                    let (ps, c, lack, s) = acc;
                    match Dice.weighted(odds, s) {
                        case (None, next) => (ps, c, lack, next)
                        case (Some(cl), next) => let (left, x) = Field.takeOne(k, cl, ps); (left, Census.update(cl, v -> v + 1.0, c), lack + x, next)
                    }
                }, (p#patches, Census.empty(), 0.0, s0), List.range(0, n));
                { patches = patches, seed = seed, wary = Map.insertWith((a, b) -> a + b, k, 1.0, p#wary) | p }
                    |> Pond.lost(0.0 - short) |> Pond.book(m, got) |> Pond.pin(k, Census.total(got))
        }

    /// 自分の人物が 1 マスを探る。巣穴があれば先に掘り、罠があれば回収する。
    pub def gather(k: Int32, d: Day, e: Env, p: Pond): Pond =
        // WhyNot: 掘った分で警戒させない。掘ったあとの網が、いつも半分になってしまう。
        let dug = if (Pond.knows(Skill.BurrowDigging, e) and isDiggable(k, d) and burrowedAt(k, d, p) >= 0.05)
                { wary = p#wary | search(Means.ByDigging, Tool.Spade, k, d, e, p) } else p;
        let tool = handTool(e);
        let netted = search(if (tool == Tool.Net) Means.ByNet else Means.ByHand, tool, k, d, e, dug);
        if (Water.isDrained(e#regime)) netted else haulAt(k, netted)

    // ---- 罠 ----

    pub def haulAt(k: Int32, p: Pond): Pond = match Map.get(k, p#traps) {
        case None => p
        case Some(t) => { traps = Map.insert(k, Trap.emptied(t), p#traps), caught = Catches.addTo(Means.ByTrap, t#inside, p#caught) | p } |> Pond.pin(k, Trap.held(t))
    }

    pub def haulAll(p: Pond): Pond = Set.foldLeft((acc, k) -> haulAt(k, acc), p, Map.keysOf(p#traps))

    def held(p: Pond): Float64 = Map.foldLeft((s, t) -> s + Trap.held(t), 0.0, p#traps)

    /// 2 つの池で分けるときの、この池の取り分。
    def portion(n: Int32, e: Env): Int32 =
        let part = people -> Int32.max(0, (2 * n * people + e#share#among) / (2 * Int32.max(1, e#share#among)));
        if (e#share#takesRest) n - part(e#share#among - e#share#here) else part(e#share#here)

    def cagesOwned(e: Env, p: Pond): Int32 = portion(Skill.cages(Pond.site(p), e#known), e)

    def isAlone(k: Int32, traps: Map[Int32, Trap], p: Pond): Bool = not List.exists(n -> Map.memberOf(n, traps), Site.tile(k, p#chart)#near)

    pub def sitingAt(k: Int32, d: Day): Float64 = match Field.footingAt(k, d) {
        case Footing.Exposed => 0.0
        case Footing.Submerged(depth) => Trap.siting(d#law, Vector.get(k, d#tiles)#shore, depth)
    }

    pub def canHold(k: Int32, d: Day, p: Pond): Bool = Field.isWet(k, d) and not Map.memberOf(k, p#traps) and not Field.isFenced(k, d)

    def gapSquared(a: Int32, b: Int32, p: Pond): Int32 =
        let (s, t) = (Site.tile(a, p#chart), Site.tile(b, p#chart));
        (s#x - t#x) * (s#x - t#x) + (s#y - t#y) * (s#y - t#y)

    /// 新しい罠を置く所。岸ぎわで、ほかの罠からいちばん遠いマス。
    def openSpot(d: Day, p: Pond): Option[Int32] =
        let apart = k -> Map.foldLeftWithKey((m, t, _) -> Int32.min(m, gapSquared(k, t, p)), 1000, p#traps);
        List.filter(k -> canHold(k, d, p), Pond.cells(p))
            |> List.map(k -> ((if (isAlone(k, p#traps, p)) 0 else 1, 0.0 - sitingAt(k, d), 0 - apart(k)), k))
            |> List.minimum |> Option.map(snd)

    /// 持っている数だけ罠を置き、道具の改良を行きわたらせる。
    pub def readyTraps(e: Env, p: Pond): Pond =
        let d = Pond.dayOf(e, p);
        let kind = if (Pond.knows(Skill.TwinRooms, e)) Trap.Kind.TwinRooms else Trap.Kind.Cage;
        let isFine = Pond.knows(Skill.FinerMesh, e);
        let missing = if (Water.isDrained(e#regime)) 0 else Int32.max(0, cagesOwned(e, p) - Map.size(p#traps));
        let placed = List.foldLeft((acc, _) -> match openSpot(d, acc) {
            case None => acc
            case Some(k) => { traps = Map.insert(k, Trap.fresh(kind, isFine), acc#traps) | acc }
        }, p, List.range(0, missing));
        { traps = Map.map(t -> { kind = kind, isFine = isFine | t }, placed#traps) | placed }

    /// 罠を別のマスへ運ぶ。入り具合の記録は、場所が変わるので始めからになる。
    pub def carry(k: Int32, dest: Int32, p: Pond): Pond = match Map.get(k, p#traps) {
        case None => p
        case Some(t) => { traps = Map.remove(k, p#traps) |> Map.insert(dest, { log = Nil | t }), shifted = Map.remove(k, p#shifted) | p }
    }

    /// 仲間を分け直したとき、持ちきれない罠を引き上げる。入りの少ない所から外す。
    pub def reallot(e: Env, p: Pond): Pond =
        let extra = Map.size(p#traps) - cagesOwned(e, p);
        let poor = Map.toList(p#traps) |> List.map(x -> (Census.total(Vector.get(fst(x), p#patches)#cray), fst(x))) |> Sort.sortStable |> List.take(Int32.max(0, extra)) |> List.map(snd);
        List.foldLeft((acc, k) -> { let q = haulAt(k, acc); { traps = Map.remove(k, q#traps) | q } }, p, poor) |> readyTraps(e)

    /// 水が引いた所の罠を、仲間が新しい水ぎわへ運ぶ。水が戻れば元の場所へ返す。
    def followWater(e: Env, p: Pond): Pond =
        if (Water.isDrained(e#regime)) p
        else {
            let d = Pond.dayOf(e, p);
            let home = Map.foldLeftWithKey((acc, now, back) ->
                if (canHold(back, d, acc)) relocate(now, back, { shifted = Map.remove(now, acc#shifted) | acc }) else acc, p, p#shifted);
            let stuck = List.filter(k -> not Field.isWet(k, d), Set.toList(Map.keysOf(home#traps)));
            List.foldLeft((acc, k) -> match List.filter(c -> canHold(c, d, acc), Pond.cells(acc)) |> List.map(c -> (gapSquared(k, c, acc), c)) |> List.minimum {
                case None => acc
                case Some((_, spot)) =>
                    let origin = Map.getWithDefault(k, k, acc#shifted);
                    let moved = relocate(k, spot, acc);
                    { shifted = Map.insert(spot, origin, Map.remove(k, moved#shifted)) | moved }
            }, home, stuck)
        }

    def relocate(k: Int32, dest: Int32, p: Pond): Pond = match Map.get(k, p#traps) {
        case None => p
        case Some(t) => { traps = Map.insert(dest, t, Map.remove(k, p#traps)) | p }
    }

    // ---- 囲い ----

    pub def buildFence(p: Pond): Pond =
        let crowd = plot -> List.count(k -> Map.memberOf(k, p#traps), plot);
        let off = plot -> List.head(plot) |> Option.map(k -> Int32.abs(2 * Site.tile(k, p#chart)#x + Site.plotWidth() - Site.cols())) |> Option.getWithDefault(99);
        match List.minimum(List.map(plot -> (crowd(plot), off(plot), plot), p#chart#plots)) {
            case None => p
            case Some((_, _, plot)) =>
                let planted = List.foldLeft((ps, k) -> Field.updateAt(k, q -> { plant = Float64.max(q#plant, Float64.min(Site.tile(k, p#chart)#ceiling, q#plant + 0.25)) | q }, ps), p#patches, plot);
                settle(plot, { patches = planted | p })
        }

    /// 囲いを、苗ごと別の浅場へ動かす。
    pub def moveFence(plot: List[Int32], p: Pond): Pond =
        let only = (a, b) -> List.filter(k -> not List.memberOf(k, b), a);
        let swapped = List.foldLeft((ps, pair) -> {
            let (a, b) = pair;
            let (pa, pb) = (Vector.get(a, ps)#plant, Vector.get(b, ps)#plant);
            Field.updateAt(b, q -> { plant = pa | q }, Field.updateAt(a, q -> { plant = pb | q }, ps))
        }, p#patches, List.zip(only(p#fence, plot), only(plot, p#fence)));
        settle(plot, { patches = swapped | p })

    /// 囲いの中の罠とザリガニを外へ出す。
    def settle(plot: List[Int32], p: Pond): Pond =
        let q = { fence = plot, patches = Field.keepOut(p#chart, plot, p#patches) | p };
        let free = acc -> List.filter(c -> Site.tile(c, p#chart)#shore != Shore.Offshore and not Map.memberOf(c, acc#traps) and not List.memberOf(c, plot), Pond.cells(p));
        List.foldLeft((acc, k) ->
            if (not Map.memberOf(k, acc#traps)) acc
            else match List.minimum(List.map(c -> (gapSquared(k, c, p), c), free(acc))) {
                case None => acc
                case Some((_, spot)) => carry(k, spot, acc)
            }, q, plot)

    /// 指した所にいちばん近い、囲いを置ける浅場。
    pub def plotNear(x: Float64, y: Float64, p: Pond): Option[List[Int32]] =
        let far = plot -> List.head(plot) |> Option.map(k -> {
            let t = Site.tile(k, p#chart);
            let (dx, dy) = (Int32.toFloat64(t#x) + 1.5 - x, Int32.toFloat64(t#y) + 1.0 - y);
            dx * dx + dy * dy
        }) |> Option.getWithDefault(9999.0);
        List.minimum(List.map(plot -> (far(plot), plot), p#chart#plots)) |> Option.filter(best -> fst(best) <= 9.0) |> Option.map(snd)

    // ---- 仲間 ----

    /// 1 日の、仲間たちの働き。
    pub def crew(e: Env, p: Pond): Pond =
        calmDown(p) |> readyTraps(e) |> followWater(e) |> club(e) |> bundles(e) |> digging(e) |> sundayClass(e) |> scouts(e) |> watch(e)

    def club(e: Env, p: Pond): Pond =
        if (not Pond.knows(Skill.NetSquad, e)) p
        else {
            let d = Pond.dayOf(e, p);
            match clubSpot(d, e) {
                case None => p
                case Some(k) => search(Means.ByClub, handTool(e), k, d, e, p)
            }
        }

    /// 網を持った仲間が、その日に探る浅場。
    def clubSpot(d: Day, e: Env): Option[Int32] =
        let spots = List.filter(k -> match Field.footingAt(k, d) {
            case Footing.Submerged(depth) => depth < 0.4
            case Footing.Exposed => false
        }, Site.cells(d#chart));
        List.nth(Int32.modulo(e#day * 11, Int32.max(1, List.length(spots))), spots)

    /// 人工水草を沈めておく、岸ぎわのマス。
    pub def bundleSpots(e: Env, p: Pond): List[Int32] =
        if (not Pond.knows(Skill.WeedBundles, e)) Nil
        else {
            let shallows = List.filter(k -> { let t = Site.tile(k, p#chart); t#shore != Shore.Offshore and t#depth < 0.8 and not List.memberOf(k, p#fence) }, Pond.cells(p));
            let n = portion(Skill.bundles(Pond.site(p)), e);
            List.filterMap(i -> List.nth(i * List.length(shallows) / Int32.max(1, n), shallows), List.range(0, n))
        }

    /// 2 週間に 1 度、人工水草を網で受けながら引き上げる。小さな個体がよく入っている。
    def bundles(e: Env, p: Pond): Pond =
        let spots = bundleSpots(e, p);
        if (List.isEmpty(spots) or Water.isDrained(e#regime)) p
        else {
            let d = Pond.dayOf(e, p);
            let hides = cl -> match cl {
                case Class.Hatchling => 0.4
                case Class.Juvenile => 0.4
                case Class.Subadult => 0.25
                case Class.Adult(Build.Medium, Phase.Active) => 0.03
                case _ => 0.0
            };
            let isDue = i -> Int32.modulo(e#day + i * 14 / Int32.max(1, List.length(spots)), 14) == 0;
            List.zip(List.range(0, List.length(spots)), spots)
                |> List.filter(x -> isDue(fst(x)) and Field.isWet(snd(x), d))
                |> List.foldLeft((acc, x) -> {
                    let k = snd(x);
                    let around = List.filter(c -> Field.isWet(c, d), k :: Site.tile(k, p#chart)#near);
                    let foundAt = c -> Census.map((cl, v) -> v * hides(cl) * (0.3 + 0.7 * d#activity), Vector.get(c, acc#patches)#cray);
                    let all = Census.sum(List.map(foundAt, around));
                    let fit = 40.0 / (40.0 + Census.total(all));
                    let left = List.foldLeft((ps, c) -> Field.updateAt(c, q -> { cray = Census.without(Census.scale(fit, foundAt(c)), q#cray) | q }, ps), acc#patches, around);
                    { patches = left | acc } |> Pond.book(Means.ByClub, Census.scale(fit, all)) |> Pond.pin(k, fit * Census.total(all))
                }, p)
        }

    def digging(e: Env, p: Pond): Pond =
        if (not Pond.knows(Skill.BurrowSquad, e)) p
        else {
            let d = Pond.dayOf(e, p);
            digSpot(d, p) |> Option.map(k -> search(Means.ByDigging, Tool.Spade, k, d, e, p)) |> Option.getWithDefault(p)
        }

    /// 掘れば、いちばん多く出てきそうなマス。
    pub def digSpot(d: Day, p: Pond): Option[Int32] =
        List.filter(k -> isDiggable(k, d) and burrowedAt(k, d, p) >= 0.05, Pond.cells(p))
            |> List.map(k -> (burrowedAt(k, d, p) * ease(k, p), k)) |> List.maximum |> Option.map(snd)

    pub def isClassDay(e: Env): Bool =
        Pond.knows(Skill.SundayClass, e) and Cal.isWeekStart(e#day) and Cal.within(151, 272, Cal.doyOf(e#day)) and not Water.isDrained(e#regime)

    def sundayClass(e: Env, p: Pond): Pond =
        if (not isClassDay(e)) p
        else {
            let d = Pond.dayOf(e, p);
            let rate = 0.08 * d#activity * Int32.toFloat64(e#share#here) / Int32.toFloat64(Int32.max(1, e#share#among));
            let taken = Vector.mapWithIndex((k, q) ->
                if (Site.tile(k, p#chart)#shore == Shore.Offshore or not Field.isWet(k, d)) Census.empty()
                else Census.map((cl, v) -> v * rate * grip(Tool.Net, cl, 1.0, 1.0), q#cray), p#patches);
            let q = { patches = Vector.zipWith((a, t) -> { cray = Census.without(t, a#cray) | a }, p#patches, taken) | p }
                |> Pond.book(Means.ByClass, Vector.foldLeft(Census.add, Census.empty(), taken));
            Vector.foldLeft((acc, x) -> Pond.pin(fst(x), snd(x), acc), q, Vector.mapWithIndex((k, t) -> (k, Census.total(t)), taken))
        }

    /// 週に 1 度、入りの悪い罠を 5 個まで、ザリガニの多い所へ移す。
    def scouts(e: Env, p: Pond): Pond =
        if (not Pond.knows(Skill.TrapScouts, e) or not Cal.isWeekStart(e#day) or Water.isDrained(e#regime) or Crayfish.activity(p#law, Cal.waterTemperature(e#day)) < 0.3) p
        else {
            let d = Pond.dayOf(e, p);
            let lure = Trap.lure(p#law);
            let tempted = Vector.map(q -> Census.total(Census.map((cl, v) -> v * lure(cl) * (if (Census.isAdult(cl)) 1.0 else 0.1), q#cray)), p#patches);
            let worth = Vector.mapWithIndex((k, t) -> sitingAt(k, d) * List.foldLeft((s, n) -> s + Vector.get(n, tempted), Vector.get(k, tempted), t#near), p#chart#tiles);
            List.foldLeft((acc, _) -> {
                let poorest = List.minimum(List.map(x -> (Vector.get(fst(x), worth), fst(x)), Map.toList(acc#traps)));
                match poorest {
                    case None => acc
                    case Some((poor, k)) =>
                        let others = Map.remove(k, acc#traps);
                        let best = List.filter(c -> Field.isWet(c, d) and not Map.memberOf(c, others) and isAlone(c, others, acc) and not List.memberOf(c, acc#fence), Pond.cells(acc))
                            |> List.map(c -> (Vector.get(c, worth), c)) |> List.maximum;
                        match best {
                            case Some((rich, dest)) => if (rich > 1.5 * poor and rich > 0.0) carry(k, dest, acc) else acc
                            case None => acc
                        }
                }
            }, p, List.range(0, Int32.min(5, Map.size(p#traps))))
        }

    /// 1 匹も捕れない日が続いているかを数える。探しても罠を置いてもいない日は数えない。
    def watch(e: Env, p: Pond): Pond =
        let effort = Catches.effort(p#caught);
        let sofar = Catches.byPeople(p#caught) + held(p);
        let looked = effort > p#quiet#effort and not Water.isDrained(e#regime) and Crayfish.activity(p#law, Cal.waterTemperature(e#day)) >= 0.3;
        { quiet = if (sofar - p#quiet#caught >= 0.5) { days = 0, caught = sofar, effort = effort }
                  else { days = p#quiet#days + (if (looked) 1 else 0), effort = effort | p#quiet } | p }
}
