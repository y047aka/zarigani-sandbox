/// 池を歩く自分の人物。位置は盤のマスの座標（マスの中心が整数）。
mod Walker {
    use Site.Chart
    use fge::{Num, Vec2}

    pub type alias Walker = {
        at = Vec2.Vec2, heading = Vec2.Vec2, isMoving = Bool, ahead = Option[Int32], rest = Float64, sinceSwing = Float64, hasWalked = Bool
    }

    /// 1 日（1 秒）に歩くマスの数。
    def speed(): Float64 = 0.75
    /// 探ったあと、次に探れるまでの日数。
    def pause(): Float64 = 0.5
    /// 歩いて入れる深さ（m）。
    pub def wadeable(): Float64 = 1.0

    def spotOf(k: Int32, c: Chart): Vec2.Vec2 = let t = Site.tile(k, c); { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }

    pub def start(c: Chart): Walker =
        let ks = Site.cells(c);
        let middle = List.foldLeft((s, k) -> s + spotOf(k, c)#x, 0.0, ks) / Int32.toFloat64(Int32.max(1, List.length(ks)));
        let best = List.minimum(List.map(k -> (Float64.abs(spotOf(k, c)#x - middle) + 20.0 * Float64.abs(Site.tile(k, c)#depth - 0.35), k), ks));
        { at = Option.map(x -> spotOf(snd(x), c), best) |> Option.getWithDefault(Vec2.zero()), heading = { x = 0.0, y = 1.0 },
          isMoving = false, ahead = None, rest = 0.0, sinceSwing = 9.0, hasWalked = false }

    pub def cellNear(p: Vec2.Vec2, c: Chart): Option[Int32] = Site.cellAt(Num.roundInt(p#x), Num.roundInt(p#y), c)

    /// way へ days ぶん歩く。探る番が来ていれば、進む先のマスも返す。
    pub def advance(c: Chart, isOpen: Int32 -> Bool, way: Vec2.Vec2, days: Float64, w: Walker): (Walker, Option[Int32]) =
        let size = Num.sqrt(way#x * way#x + way#y * way#y);
        let waited = { rest = Float64.max(0.0, w#rest - days), sinceSwing = Float64.min(9.0, w#sinceSwing + days), isMoving = false | w };
        if (size == 0.0) (waited, None)
        else {
            let (ux, uy) = (way#x / size, way#y / size);
            let s = days * speed();
            let canStand = q -> Option.exists(isOpen, cellNear(q, c));
            // WhyNot: 斜めに塞がれたら止まる、にしない。岸に沿って滑らせないと、入り組んだ岸で引っかかる。
            let steps = { x = w#at#x + ux * s, y = w#at#y + uy * s } :: { x = w#at#x + ux * s, y = w#at#y } :: { x = w#at#x, y = w#at#y + uy * s } :: Nil;
            let next = List.find(q -> (q#x != w#at#x or q#y != w#at#y) and canStand(q), steps);
            let at = Option.getWithDefault(w#at, next);
            let turning = Float64.min(1.0, days * 10.0);
            let moved = { at = at, isMoving = Option.nonEmpty(next), hasWalked = true,
                          heading = { x = Num.lerp(w#heading#x, ux, turning), y = Num.lerp(w#heading#y, uy, turning) } | waited };
            let ahead = cellNear({ x = at#x + ux, y = at#y + uy }, c);
            (moved, if (moved#rest > 0.0 or (not moved#isMoving and w#ahead == ahead)) None else ahead)
        }

    // WhyNot: 網を毎回振らない。せわしなく見えるので、2 回に 1 度だけ振って見せる。
    pub def searched(k: Int32, w: Walker): Walker =
        { ahead = Some(k), rest = pause(), sinceSwing = if (w#sinceSwing > 1.5 * pause()) 0.0 else w#sinceSwing | w }

    /// 水位が変わって立っていられなくなったら、いちばん近い所へ移る。
    pub def keepFooting(c: Chart, isOpen: Int32 -> Bool, w: Walker): Walker =
        if (Option.exists(isOpen, cellNear(w#at, c))) w
        else {
            let far = k -> { let s = spotOf(k, c); (s#x - w#at#x) * (s#x - w#at#x) + (s#y - w#at#y) * (s#y - w#at#y) };
            match List.minimum(List.map(k -> (far(k), k), List.filter(isOpen, Site.cells(c)))) {
                case None => w
                case Some((_, k)) => { at = spotOf(k, c) | w }
            }
        }
}
