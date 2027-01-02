/// 動かない風景（地面・木・石・田んぼ・堤の水門）の形。読み込みの時に 1 度だけ作る。
mod Land {
    use Shapes.Faces
    use Site.Site
    use fge::{Color, Mat4, Mesh3d, Mesh3dShapes, MultiMesh3d, Num, Scene3d, Texture3d, Vec2, Vec3}

    /// ground・paddy・rice・plants は季節の色を掛ける。fixed は掛けない。
    pub type alias Built = { paddy = Mesh3d.Mesh3d, rice = MultiMesh3d.MultiMesh3d, plants = List[(Plants.Tint, Scene3d.Material3d, MultiMesh3d.MultiMesh3d)], solid = Scene3d.Material3d, snow = Snow.Built, textures = List[Texture3d.Texture3d], fixed = List[MultiMesh3d.MultiMesh3d], ground = Ground.Built, brooks = List[Mesh3d.Mesh3d], burrows = List[(Site, Vector[Option[Mat4.Mat4]])] }

    pub def build(stage: Int32, plants: Plants.Built, plan: Option[Ground.Plan]): Built =
        let spots = growthOf(stage, plan);
        let area = areaOf(stage);
        let floor = Woods.floorOf(area#x0, area#z0, Int32.toFloat64(area#nx) * area#step, Int32.toFloat64(area#nz) * area#step, standing(spots));
        { paddy = Mesh3d.fromPolygons(paddies(stage, plan)), rice = rice(stage, plan),
          plants = List.map(p -> {
              (p#tint, p#material, scattered(p#mesh, Growth.Plant(p#kind), spots))
          }, plants#parts), solid = plants#solid, snow = Snow.build(),
          textures = plants#textures,
          fixed = scattered(Mesh3d.fromPolygons(rock()), Growth.Rock, spots)
              :: List.map(m -> MultiMesh3d.build(Mesh3d.fromPolygons(m), 1, _ -> Mat4.identity()), works(stage, plan)),
          ground = Ground.build(area, (x, z) -> {
              let (h, site, at) = heightAt(stage, plan, x, z);
              let w = match plan { case Some(g) => Ground.weightsOf(at, Stage.awayAt(site, at), g) case None => weightsAt(site, at) };
              (h, Vec3.v3(Ground.littered(floor(x, z), w#x), w#y, if (site == Site.Lake) 1.0 else 0.0))
          }),
          brooks = brooksOf(stage, plan),
          burrows = List.map(site -> (site, burrowsOf(stage, plan, site)), if (stage == 1) Site.Terrace :: Nil else if (stage == 2) Site.Valley :: Nil else Site.Fringe :: Site.Lake :: Nil) }

    // ---- 岸の巣穴 ----

    // WhyNot: 1 マスにいくつも並べない。小さな穴の集まりは、見るのがつらい人がいる。
    /// 岸に接するマスごとの、巣穴の置き場所。満水の水ぎわに、斜面の向きへ口を開ける。
    pub def burrowsOf(stage: Int32, plan: Option[Ground.Plan], site: Site): Vector[Option[Mat4.Mat4]] =
        let chart = Site.chart(site);
        Vector.map(t -> if (t#shore == Site.Shore.Offshore) None
            else {
                let ahead = outward(t#x, t#y, chart);
                let aside = 0.7 * (Shapes.scatter(t#x * 5 + 1, t#y * 3 + 1) - 0.5);
                let along = (out: Vec2.Vec2, d) -> Stage.toWorld(Stage.plotOf(site), { x = Int32.toFloat64(t#x) + d * out#x - aside * out#y, y = Int32.toFloat64(t#y) + d * out#y + aside * out#x }, 0.0);
                let isDry = (out, d) -> { let w = along(out, d); meshHeight(stage, plan, w#x, w#z) > w#y };
                // 流れ込みの真ん中では、正面に乾いた岸が無い。両わきの岸も探す
                List.findMap(out -> List.map(n -> 0.06 * Int32.toFloat64(n), List.range(0, 36)) |> List.find(isDry(out)) |> Option.map(d -> seated(stage, plan, along(out, d))),
                    ahead :: { x = 0.0 - ahead#y, y = ahead#x } :: { x = ahead#y, y = 0.0 - ahead#x } :: Nil)
            }, chart#tiles)

    /// マスから見た、岸の方角。斜めにだけ岸へ接するマスもあるので、8 方を見る。
    def outward(x: Int32, y: Int32, chart: Site.Chart): Vec2.Vec2 =
        let sides = List.filter(d -> Site.terrainOf(x + fst(d), y + snd(d), chart) != Site.Terrain.Water, (1, 0) :: (-1, 0) :: (0, 1) :: (0, -1) :: (1, 1) :: (-1, 1) :: (1, -1) :: (-1, -1) :: Nil);
        let sum = List.foldLeft((acc, d) -> Vec2.add(acc, { x = Int32.toFloat64(fst(d)), y = Int32.toFloat64(snd(d)) }), Vec2.zero(), sides);
        if (Vec2.isZeroApprox(sum)) { x = 1.0, y = 0.0 } else Vec2.normalized(sum)

    // WhyNot: heightAt をそのまま使わない。岸の段差は地面の網目より細かく、物が浮いたり埋まったりする。
    /// 描いている地面の面の高さ。網目の四隅から求める。
    def meshHeight(stage: Int32, plan: Option[Ground.Plan], x: Float64, z: Float64): Float64 =
        let a = areaOf(stage);
        let (gx, gz) = ((x - a#x0) / a#step, (z - a#z0) / a#step);
        let (ix, iz) = (Float64.floor(gx), Float64.floor(gz));
        let corner = (i, j) -> { let (h, _, _) = heightAt(stage, plan, a#x0 + (ix + i) * a#step, a#z0 + (iz + j) * a#step); h };
        Num.lerp(Num.lerp(corner(0.0, 0.0), corner(1.0, 0.0), gx - ix), Num.lerp(corner(0.0, 1.0), corner(1.0, 1.0), gx - ix), gz - iz)

    /// 物の上向きを、地面の面の向きに合わせて置く。
    def seated(stage: Int32, plan: Option[Ground.Plan], w: Vec3.Vec3): Mat4.Mat4 =
        let h = (dx, dz) -> meshHeight(stage, plan, w#x + dx, w#z + dz);
        let e = 0.2;
        let n = Vec3.normalized(Vec3.v3(h(-e, 0.0) - h(e, 0.0), 2.0 * e, h(0.0, -e) - h(0.0, e)));
        let a = Vec3.normalized(Vec3.v3(n#y, 0.0 - n#x, 0.0));
        let b = Vec3.cross(a, n);
        Mat4.mul(Mat4.translate(Vec3.v3(w#x, h(0.0, 0.0), w#z)), Mat4.ofLinearRows(Vec3.v3(a#x, n#x, b#x), Vec3.v3(a#y, n#y, b#y), Vec3.v3(a#z, n#z, b#z)))

    // ---- 流れる水 ----

    /// 池へ注ぐ流れと、池をつなぐ水路の水面。
    pub def brooksOf(stage: Int32, plan: Option[Ground.Plan]): List[Mesh3d.Mesh3d] =
        let on = (site, course) -> streamOf(stage, plan, site, if (Option.isEmpty(plan)) { deep = 0.22, half = 0.95, low = -99.0 } else { deep = 0.065, half = 0.7, low = -0.03 }, course);
        match plan {
            case Some(g) => on(Site.Terrace, Ground.courseOf(g)) |> Option.toList
            case None =>
                if (stage == 2) on(Site.Valley, Stage.courseOf(Site.Valley)) |> Option.toList
                else List.filterMap(identity, on(Site.Fringe, Stage.courseOf(Site.Fringe))
                    :: ribbon(0.46, _ -> 1.0, Vector.init(i -> ditchAt(culvert() * (1.0 - Int32.toFloat64(i) / 16.0)), 17)) :: Nil)
        }

    /// 谷底を下る流れの水面。deep は底からの深さ、half は幅の半分、low は下流の端の高さ（満水の水面から）。両わきは岸の地面の下に隠れる。
    def streamOf(stage: Int32, plan: Option[Ground.Plan], site: Site, size: { deep = Float64, half = Float64, low = Float64 }, way: List[Vec2.Vec2]): Option[Mesh3d.Mesh3d] =
        let lift = Stage.plotOf(site)#lift;
        let bed = List.map(at -> {
            let w = Stage.toWorld(Stage.plotOf(site), at, 0.0);
            let (h, _, _) = heightAt(stage, plan, w#x, w#z);
            Vec3.v3(w#x, h, w#z)
        }, way) |> List.toVector;
        let n = Vector.length(bed);
        let near = i -> Vector.get(Num.clampInt(0, n - 1, i), bed);
        // 段の角を前後とならして、水がなめらかに落ちるようにする。下流の端は池の水面のすぐ下へもぐらせる
        let course = Vector.init(i -> {
            let mean = List.foldLeft((s, d) -> s + near(i + d)#y, 0.0, List.range(-3, 4)) / 7.0;
            Vec3.v3(near(i)#x, Float64.max(lift + size#low, Num.clamp(near(i)#y + 0.6 * size#deep, near(i)#y + 1.7 * size#deep, mean + size#deep)), near(i)#z)
        }, n);
        // 池へ入る所では細くして、四角い端を見せない
        ribbon(size#half, i -> Num.clamp(0.1, 1.0, Int32.toFloat64(n - 1 - i) / 7.0), course)

    /// 曲がりに沿った帯。half は幅の半分で、thin は点ごとに掛ける割合。波の模様は池と同じく場面の座標で貼る。
    def ribbon(half: Float64, thin: Int32 -> Float64, course: Vector[Vec3.Vec3]): Option[Mesh3d.Mesh3d] =
        let n = Vector.length(course);
        let at = i -> Vector.get(Num.clampInt(0, n - 1, i), course);
        // 幅の向きは、前後の点を結んだ線に直角
        let side = (i, k) -> {
            let (a, b) = (at(i - 1), at(i + 1));
            let (dx, dz) = (b#x - a#x, b#z - a#z);
            let wide = k * half * thin(i) / Float64.max(0.001, Num.sqrt(dx * dx + dz * dz));
            Vec3.v3(at(i)#x - dz * wide, at(i)#y, at(i)#z + dx * wide)
        };
        let faces = List.map(i -> {
            let points = side(i, -1.0) :: side(i, 1.0) :: side(i + 1, 1.0) :: side(i + 1, -1.0) :: Nil;
            { points = points, uvs = List.map(Waters.uvAt, points), color = Color.rgb(1.0, 1.0, 1.0) }
        }, List.range(0, n - 1));
        if (n < 2) None else Mesh3d.fromTexturedPolygons(faces) |> Result.toOption

    /// 場面の (x, z) の高さと、そこが盤のどこか。
    def heightAt(stage: Int32, plan: Option[Ground.Plan], x: Float64, z: Float64): (Float64, Site, Vec2.Vec2) =
        let on = site -> {
            let p = Stage.plotOf(site);
            let at = Stage.toBoard(p, Vec3.v3(x, 0.0, z));
            (p#lift + Stage.groundAt(site, at) + (match plan { case Some(g) => Ground.riseAt(at, g) case None => 0.0 }), site, at)
        };
        if (stage == 1) on(Site.Terrace)
        else if (stage == 2) on(Site.Valley)
        else {
            // 2 つの池の境目。下の大きな池の奥は、里はずれの池のわきまで入り込む
            let over = z - 9.4 - 0.9 * Float64.max(0.0, x + 3.0);
            let (h, site, at) = if (over >= 1.0) on(Site.Fringe)
                else if (over <= -1.0) on(Site.Lake)
                else {
                    let (a, lake, p) = on(Site.Lake);
                    let (b, _, _) = on(Site.Fringe);
                    (Num.lerp(a, b, (over + 1.0) / 2.0), lake, p)
                };
            (dug(x, z, h), site, at)
        }

    /// 水路の通る所だけ、地面を水路の底まで下げる。堤の下は管でくぐる。
    def dug(x: Float64, z: Float64, h: Float64): Float64 =
        let t = (z - ditchAt(0.0)#z) / (ditchAt(1.0)#z - ditchAt(0.0)#z);
        let way = ditchAt(Num.clamp(0.0, culvert(), t));
        let aside = Float64.abs(x - way#x);
        if (t < -0.1 or t > culvert() or aside > 1.5) h
        else Float64.min(h, Num.lerp(way#y - 0.35, h, Num.clamp01((aside - 0.7) / 0.8)))

    def isWater(site: Site, at: Vec2.Vec2): Bool = at#y < 13.6 and Stage.awayAt(site, at) < 0.0

    /// 田んぼ。地図で高くした山すそには作らない。
    def isField(plan: Option[Ground.Plan], site: Site, at: Vec2.Vec2): Bool =
        Stage.isPaddy(site, at) and Option.forAll(g -> Ground.riseAt(at, g) < 0.05, plan)

    def areaOf(stage: Int32): Ground.Area = match stage {
        case 1 => { x0 = -14.0, z0 = -25.0, step = 1.0 / 3.0, nx = 126, nz = 126 }
        case 2 => { x0 = -44.0, z0 = -44.0, step = 0.5, nx = 140, nz = 152 }
        case _ => { x0 = -34.0, z0 = -52.0, step = 0.6, nx = 147, nz = 170 }
    }

    /// 地図の無い池の、土・泥の割合。堤の上の道と、手前の岸の林道が土になる。
    def weightsAt(site: Site, at: Vec2.Vec2): Vec2.Vec2 =
        let away = Stage.awayAt(site, at);
        let band = (lo, hi, v) -> Num.clamp01(2.0 * (v - lo) + 0.5) * Num.clamp01(2.0 * (hi - v) + 0.5);
        let crest = band(13.8, 14.8, at#y) * Num.clamp01(2.0 * (Site.damHalf(site) + 1.6 - Float64.abs(at#x - 11.5)));
        // 流れの底は、池の水面より高くても濡れている
        let bed = if (away < 0.15) 1.2 * Stage.streamShare(site, at) else 0.0;
        { x = Float64.max(crest, roadAt(site, at, band(Stage.roadStart(), Stage.roadEnd(), away))), y = Float64.max(bed, Ground.wetAt(at, away)) }

    /// 林道の、手前の岸での割合。堤の道につながり、そこより下へは続かない。
    def roadAt(site: Site, at: Vec2.Vec2, wide: Float64): Float64 =
        if (at#y > 14.8) 0.0 else wide * Num.clamp01(3.0 * Stage.nearAt(site, at) - 1.0)

    /// 田んぼの水面。地面の 1 枚に重ねて置く。
    def paddies(stage: Int32, plan: Option[Ground.Plan]): List[Mesh3d.Polygon] =
        let a = areaOf(stage);
        let step = 0.5;
        let (nx, nz) = (Num.roundInt(Int32.toFloat64(a#nx) * a#step / step), Num.roundInt((-8.0 - a#z0) / step));
        let corner = (ix, iz) -> {
            let (x, z) = (a#x0 + Int32.toFloat64(ix) * step, a#z0 + Int32.toFloat64(iz) * step);
            let (h, _, _) = heightAt(stage, plan, x, z);
            Vec3.v3(x, h, z)
        };
        List.flatMap(iz -> List.flatMap(ix -> {
            let (_, site, at) = heightAt(stage, plan, a#x0 + (Int32.toFloat64(ix) + 0.5) * step, a#z0 + (Int32.toFloat64(iz) + 0.5) * step);
            if (not isField(plan, site, at)) Nil
            else {
                let (p, q, r, s) = (corner(ix, iz), corner(ix, iz + 1), corner(ix + 1, iz + 1), corner(ix + 1, iz));
                let up = Vec3.v3(0.0, 1.0, 0.0);
                let c = Shapes.rgb(178, 194, 178);
                // WhyNot: 四角のまま渡さない。4 点が平らでないので、面が折れて見える所が決まらない。
                Shapes.facing(up, p :: q :: r :: Nil, c) :: Shapes.facing(up, p :: r :: s :: Nil, c) :: Nil
            }
        }, List.range(0, nx)), List.range(0, nz))

    // ---- 生えている物 ----

    /// 田んぼに並ぶ稲の株。
    def rice(stage: Int32, plan: Option[Ground.Plan]): MultiMesh3d.MultiMesh3d =
        let (halfX, z0) = if (stage == 1) (24, -41) else if (stage == 2) (48, -73) else (48, -86);
        let at = List.flatMap(iz -> List.filterMap(ix -> {
            let (x, z) = (Int32.toFloat64(ix) * 0.5 + 0.1 * Shapes.scatter(ix, iz), Int32.toFloat64(iz) * 0.6);
            let (h, site, p) = heightAt(stage, plan, x, z);
            if (isField(plan, site, p) and h - Stage.plotOf(site)#lift < 0.2) Some(Mat4.trs(Vec3.v3(x, h - 0.02, z), Vec3.v3(0.0, Num.tau() * Shapes.scatter(iz, ix), 0.0), Vec3.v3(0.55, 0.62, 0.55))) else None
        }, List.range(0 - halfX, halfX + 1)), List.range(z0, -14)) |> List.toVector;
        MultiMesh3d.build(Mesh3d.fromPolygons(blades(4, 0.7, 0.05, Shapes.rgb(170, 200, 110))), Vector.length(at), i -> Vector.get(i, at)) |> MultiMesh3d.withCastShadows(false)

    /// 上の池と下の池をつなぐ水路か、そのすぐわきか。
    def isDitch(x: Float64, z: Float64): Bool =
        let (top, foot) = (ditchAt(1.0)#z, ditchAt(0.0)#z);
        let t = (z - foot) / (top - foot);
        t > -0.3 and t < 1.3 and Float64.abs(ditchAt(Num.clamp01(t))#x - x) < 1.8

    enum Growth with Eq { case Plant(Plants.Kind), case Rock }

    /// 生える物の全部。林の木と、その外の草や茂み。
    def growthOf(stage: Int32, plan: Option[Ground.Plan]): List[(Growth, Mat4.Mat4)] =
        let blossom = cherries(stage, plan);
        // 桜のまわりは空けて、1 本ずつ見えるようにする
        let isClear = (gap, s: (Growth, Mat4.Mat4)) -> List.forAll(c -> { let d = Vec3.sub(Mat4.apply(snd(s), Vec3.zero()), Mat4.apply(snd(c), Vec3.zero())); Vec3.length(Vec3.v3(d#x, 0.0, d#z)) > gap }, blossom);
        blossom ::: List.filter(isClear(2.2), grove(stage, plan, true) ::: grove(stage, plan, false)) ::: List.filter(isClear(1.0), undergrowth(stage, plan))

    // WhyNot: 堤の上と外側の坂には植えない。根が堤を傷めるので、本物のため池でも木を植えない。
    // 林の中に混ぜず、田んぼの両わきの山すそと小屋のわきにだけ立てて、春の目印にする。
    /// 桜の木。
    def cherries(stage: Int32, plan: Option[Ground.Plan]): List[(Growth, Mat4.Mat4)] =
        List.mapWithIndex((i, spot) -> {
            let (site, x, y) = spot;
            let w = Stage.toWorld(Stage.plotOf(site), { x = x, y = y }, 0.0);
            let (h, _, _) = heightAt(stage, plan, w#x, w#z);
            let k = 1.0 + 0.2 * Shapes.scatter(i, 31 + stage);
            (Growth.Plant(Plants.Kind.Cherry), Mat4.trs(Vec3.v3(w#x, h - 0.04, w#z), Vec3.v3(0.0, Num.tau() * Shapes.scatter(i, 37 + stage), 0.0), Vec3.v3(k, k, k)))
        }, if (stage == 1) (Site.Terrace, 16.4, 10.2) :: (Site.Terrace, 17.0, 16.3) :: (Site.Terrace, 5.5, 16.4) :: Nil
           else if (stage == 2) (Site.Valley, 2.6, 13.9) :: (Site.Valley, 3.8, 16.8) :: (Site.Valley, 3.0, 19.6) :: (Site.Valley, 19.4, 16.8) :: (Site.Valley, 20.4, 19.4) :: Nil
           else (Site.Lake, 20.4, 13.9) :: (Site.Lake, 19.4, 16.8) :: (Site.Lake, 20.2, 19.6) :: (Site.Lake, 3.4, 16.8) :: (Site.Lake, 2.6, 19.4) :: Nil)

    /// 生える物を探す広さ（x0, x1, z0, z1）。
    def reachOf(stage: Int32): (Int32, Int32, Int32, Int32) =
        if (stage == 1) (-13, 27, -25, 16) else if (stage == 2) (-43, 25, -43, 31) else (-33, 53, -51, 49)

    // WhyNot: 抽選で間引かない。木の間に地面がのぞく。間隔を枝葉の広さにそろえると、葉がつながって 1 つの林に見える。
    /// 林の木。杉は列をそろえ、広葉樹は 1 列おきに半分ずらして、ばらつかせて植える。
    def grove(stage: Int32, plan: Option[Ground.Plan], isCedar: Bool): List[(Growth, Mat4.Mat4)] =
        let (x0, x1, z0, z1) = reachOf(stage);
        let (gapX, gapZ, stray, shift) = if (isCedar) (1.6, 1.6, 0.3, 0.0) else (2.1, 1.8, 0.7, 1.05);
        let count = (a, b, gap) -> Num.floorInt(Int32.toFloat64(b - a) / gap) + 1;
        List.flatMap(iz -> List.filterMap(ix -> {
            let s = k -> Shapes.scatter(ix * 7 + k, iz * 11 + stage);
            let x = Int32.toFloat64(x0) + Int32.toFloat64(ix) * gapX + shift * Int32.toFloat64(Int32.modulo(iz, 2)) + stray * (s(1) - 0.5);
            let z = Int32.toFloat64(z0) + Int32.toFloat64(iz) * gapZ + stray * (s(2) - 0.5);
            if (Woods.isCedarLand(stage, x, z) != isCedar or not isWooded(stage, plan, x, z)) None
            else {
                let (h, _, _) = heightAt(stage, plan, x, z);
                let k = if (isCedar) 0.8 + 0.28 * s(6) else 0.84 + 0.3 * s(6);
                let kind = if (isCedar) Plants.Kind.Cedar else Plants.Kind.Tree;
                Some((Growth.Plant(kind), Mat4.trs(Vec3.v3(x, h - 0.04, z), Vec3.v3(0.0, Num.tau() * s(3), 0.0), Vec3.v3(k, k * (0.9 + 0.3 * s(4)), k))))
            }
        }, List.range(0, count(x0, x1, gapX))), List.range(0, count(z0, z1, gapZ)))

    /// 林にしてよい所か。岸・道・田んぼ・小屋のまわりと、木が池を隠す所は空ける。
    def isWooded(stage: Int32, plan: Option[Ground.Plan], x: Float64, z: Float64): Bool =
        let (_, site, at) = heightAt(stage, plan, x, z);
        let away = Stage.awayAt(site, at);
        let (aside, beyond) = Stage.seenFrom(stage, x, z);
        Stage.isInView(stage, aside, beyond)
            and away > (if (at#y > 12.5) 2.2 else 1.3)
            and Option.forAll(g -> Ground.isOpen(at, g), plan)
            and not isField(plan, site, at)
            and not (site != Site.Terrace and roadAt(site, at, if (away < 3.0) 1.0 else 0.0) > 0.3)
            and not (stage == 3 and isDitch(x, z))
            and Option.forAll(q -> Vec2.distanceTo(at, q) > 2.0, hutAt(site))
            and not hides(stage, plan, x, z)

    // WhyNot: 池の手前に高い木を植えない。水ぎわが隠れる。
    /// 見ている向きの、木の影になる近さに水があるか。
    def hides(stage: Int32, plan: Option[Ground.Plan], x: Float64, z: Float64): Bool =
        List.exists(d -> {
            let (bx, bz) = Stage.beyond(stage, d, x, z);
            let (_, site, at) = heightAt(stage, plan, bx, bz);
            isWater(site, at) or (stage == 3 and isDitch(bx, bz)) or Option.exists(g -> Ground.isBrook(at, g), plan)
        // 1 つ目の池は手前の岸がせまい。水ぎわが見える限り、近くまで植える
        }, if (stage == 1) 1.2 :: 2.4 :: 3.4 :: 4.3 :: Nil else 1.2 :: 2.4 :: 3.6 :: 4.8 :: Nil)

    /// 小屋の建つ所。
    def hutAt(site: Site): Option[Vec2.Vec2] = match site {
        case Site.Terrace => Some({ x = 15.9, y = 12.9 })
        case Site.Valley => Some({ x = 5.4, y = 14.3 })
        case Site.Lake => Some({ x = 17.8, y = 14.3 })
        case Site.Fringe => None
    }

    /// 林の外の、草・茂み・ヨシ・石。
    def undergrowth(stage: Int32, plan: Option[Ground.Plan]): List[(Growth, Mat4.Mat4)] =
        let (x0, x1, z0, z1) = reachOf(stage);
        List.flatMap(iz -> List.filterMap(ix -> {
            let s = k -> Shapes.scatter(ix * 7 + k, iz * 11 + stage);
            let (x, z) = (Int32.toFloat64(ix) + 0.8 * (s(1) - 0.5), Int32.toFloat64(iz) + 0.8 * (s(2) - 0.5));
            let (h, site, at) = heightAt(stage, plan, x, z);
            let away = Stage.awayAt(site, at);
            let up = h - Stage.plotOf(site)#lift;
            let put = (kind, k) -> Some((kind, Mat4.trs(Vec3.v3(x, h - 0.04, z), Vec3.v3(0.0, Num.tau() * s(3), 0.0), Vec3.v3(k, k * (0.85 + 0.35 * s(4)), k))));
            if (Option.exists(g -> not Ground.isOpen(at, g), plan)) None
            else if (at#y > 13.2 and at#y < 17.4 and up < 1.2) (if (at#y > 15.2 and s(5) < 0.25) put(Growth.Plant(Plants.Kind.Grass), 0.8 + 0.4 * s(6)) else None)
            else if (isField(plan, site, at)) None
            // 林道の上と路肩には、何も植えない
            else if (site != Site.Terrace and roadAt(site, at, if (away > 0.75 and away < 2.6) 1.0 else 0.0) > 0.5) None
            else if (away < 0.0) None
            else if (away < 0.7) (if (s(5) < 0.3) put(Growth.Plant(Plants.Kind.Reed), 0.7 + 0.5 * s(6)) else if (s(5) < 0.42) put(Growth.Rock, 0.35 + 0.4 * s(6)) else None)
            else if (at#y > 13.0 and away < 3.0) (if (s(5) < 0.12) put(Growth.Plant(Plants.Kind.Bush), 0.6 + 0.4 * s(6)) else None)
            else if (stage == 3 and isDitch(x, z)) None
            // 林の中は、葉が地面をおおうので何も植えない
            else if (isWooded(stage, plan, x, z)) None
            else if (s(5) < 0.62 and s(5) > 0.5) put(Growth.Plant(Plants.Kind.Bush), 0.5 + 0.6 * s(6))
            else if (s(5) > 0.7 and s(5) < 0.86) put(Growth.Plant(Plants.Kind.Grass), 0.7 + 0.5 * s(6))
            else None
        }, List.range(x0, x1 + 1)), List.range(z0, z1 + 1))

    /// 生えている物のうちの木。
    def standing(spots: List[(Growth, Mat4.Mat4)]): List[Woods.Standing] =
        let tree = (m, reach, isCedar) -> Some({ at = Mat4.apply(m, Vec3.zero()), reach = reach * Vec3.length(Mat4.applyDir(m, Vec3.v3(1.0, 0.0, 0.0))), isCedar = isCedar });
        List.filterMap(s -> match s {
            case (Growth.Plant(Plants.Kind.Tree), m) => tree(m, 2.6, false)
            case (Growth.Plant(Plants.Kind.Cherry), m) => tree(m, 1.8, false)
            case (Growth.Plant(Plants.Kind.Cedar), m) => tree(m, 2.4, true)
            case _ => None
        }, spots)

    def scattered(mesh: Mesh3d.Mesh3d, kind: Growth, spots: List[(Growth, Mat4.Mat4)]): MultiMesh3d.MultiMesh3d =
        let at = List.filter(s -> fst(s) == kind, spots) |> List.map(snd) |> List.toVector;
        MultiMesh3d.build(mesh, Vector.length(at), i -> Vector.get(i, at))

    /// 根元を原点に置いた、細い葉の束。
    def blades(n: Int32, h: Float64, w: Float64, c: Color): Faces =
        List.flatMap(i -> {
            let a = Num.tau() * Int32.toFloat64(i) / Int32.toFloat64(n) + 0.7 * Shapes.scatter(i, 3);
            let (dx, dz) = (Num.sin(a), Num.cos(a));
            let tall = h * (0.7 + 0.5 * Shapes.scatter(i, 9));
            let root = 0.12;
            let tip = Vec3.v3(dx * (root + 0.35 * tall), tall, dz * (root + 0.35 * tall));
            let (l, r) = (Vec3.v3(dx * root - dz * w, 0.0, dz * root + dx * w), Vec3.v3(dx * root + dz * w, 0.0, dz * root - dx * w));
            Shapes.facing(Vec3.v3(dx, 0.4, dz), l :: r :: tip :: Nil, c) :: Shapes.facing(Vec3.v3(0.0 - dx, 0.4, 0.0 - dz), l :: r :: tip :: Nil, Shapes.shade(0.9, c)) :: Nil
        }, List.range(0, n))

    def rock(): Faces = Shapes.ball(6, Vec3.v3(1.2, 0.8, 1.0), Shapes.rgb(150, 148, 140))

    // ---- 人の作った物 ----

    def works(stage: Int32, plan: Option[Ground.Plan]): List[Faces] =
        if (stage == 1) sluice(Site.Terrace) :: hut(stage, plan, Site.Terrace) :: Nil
        else if (stage == 2) sluice(Site.Valley) :: hut(stage, plan, Site.Valley) :: Nil
        else sluice(Site.Lake) :: hut(stage, plan, Site.Lake) :: ditch() :: Nil

    /// 堤の内側に立つ、水を抜く水門。
    def sluice(site: Site): Faces =
        let p = Stage.plotOf(site);
        let base = Stage.toWorld(p, { x = 11.5 - 0.5 * Site.damHalf(site), y = 13.7 }, 0.0);
        let stone = Shapes.rgb(176, 172, 160);
        let iron = Shapes.rgb(84, 110, 120);
        let post = dx -> Mesh3dShapes.box(Vec3.v3(0.18, 1.5, 0.22), stone) |> Shapes.move(Vec3.v3(base#x + dx, base#y + 0.45, base#z));
        post(-0.45) ::: post(0.45)
            ::: (Mesh3dShapes.box(Vec3.v3(1.2, 0.16, 0.3), stone) |> Shapes.move(Vec3.v3(base#x, base#y + 1.25, base#z)))
            ::: (Mesh3dShapes.box(Vec3.v3(0.72, 0.9, 0.06), iron) |> Shapes.move(Vec3.v3(base#x, base#y + 0.2, base#z)))
            ::: (Shapes.lathe(8, (0.2, 0.0, iron) :: (0.2, 0.06, iron) :: (0.0, 0.07, iron) :: Nil) |> Shapes.move(Vec3.v3(base#x, base#y + 1.42, base#z)))

    /// 道具をしまう小屋。
    def hut(stage: Int32, plan: Option[Ground.Plan], site: Site): Faces =
        let at = hutAt(site) |> Option.getWithDefault(Vec2.zero());
        let q = Stage.toWorld(Stage.plotOf(site), at, 0.0);
        let (h0, _, _) = heightAt(stage, plan, q#x, q#z);
        let p = Vec3.v3(q#x, h0, q#z);
        let wall = Shapes.rgb(186, 148, 104);
        let roof = Shapes.rgb(96, 112, 132);
        let (w, d, h) = (1.8, 1.4, 1.25);
        let top = sx -> {
            let ridge = z -> Vec3.v3(p#x, p#y + h + 0.6, p#z + z);
            let eave = z -> Vec3.v3(p#x + sx * (w / 2.0 + 0.22), p#y + h - 0.08, p#z + z);
            let z = d / 2.0 + 0.2;
            Shapes.facing(Vec3.v3(sx, 1.0, 0.0), ridge(-z) :: ridge(z) :: eave(z) :: eave(-z) :: Nil, roof)
        };
        let gable = sz -> Shapes.facing(Vec3.v3(0.0, 0.0, sz),
            Vec3.v3(p#x - w / 2.0, p#y + h, p#z + sz * d / 2.0) :: Vec3.v3(p#x, p#y + h + 0.55, p#z + sz * d / 2.0) :: Vec3.v3(p#x + w / 2.0, p#y + h, p#z + sz * d / 2.0) :: Nil, wall);
        (Mesh3dShapes.box(Vec3.v3(w, h + 0.4, d), wall) |> Shapes.move(Vec3.v3(p#x, p#y + h / 2.0 - 0.2, p#z)))
            ::: (Mesh3dShapes.box(Vec3.v3(0.5, 0.95, 0.06), Shapes.rgb(110, 80, 58)) |> Shapes.move(Vec3.v3(p#x + 0.3, p#y + 0.45, p#z - d / 2.0 - 0.02)))
            ::: (top(-1.0) :: top(1.0) :: gable(-1.0) :: gable(1.0) :: Nil)

    /// 上の池から下の池へ下りる水路の、場面での通り道。0 が下の池・1 が上の池。
    pub def ditchAt(t: Float64): Vec3.Vec3 =
        let top = Stage.toWorld(Stage.plotOf(Site.Fringe), { x = 13.0, y = 13.0 }, -0.05);
        let foot = Stage.toWorld(Stage.plotOf(Site.Lake), { x = 5.6, y = 0.2 }, 0.06);
        Vec3.v3(Num.lerp(foot#x, top#x, t) + 0.35 * Num.sin(t * 5.0), Num.lerp(foot#y, top#y, t), Num.lerp(foot#z, top#z, t))

    /// 水路が堤の下の管へ入る所。ここより上流は地面の下を通る。
    def culvert(): Float64 = 0.64

    /// 水路の石積みと底。水面は brooks が張る。
    def ditch(): Faces =
        let n = 10;
        let at = i -> ditchAt(culvert() * Int32.toFloat64(i) / Int32.toFloat64(n));
        let stone = Shapes.rgb(168, 162, 148);
        List.flatMap(i -> {
            let (a, b) = (at(i), at(i + 1));
            let side = dx -> List.flatMap(k -> Shapes.stick(Vec3.v3(a#x + dx, a#y + k, a#z), Vec3.v3(b#x + dx, b#y + k, b#z), 0.24, Shapes.shade(0.9 + 0.2 * Shapes.scatter(i, 5), stone)), 0.06 :: -0.16 :: Nil);
            Shapes.facing(Vec3.v3(0.0, 1.0, 0.0), Vec3.v3(a#x - 0.5, a#y - 0.3, a#z) :: Vec3.v3(b#x - 0.5, b#y - 0.3, b#z) :: Vec3.v3(b#x + 0.5, b#y - 0.3, b#z) :: Vec3.v3(a#x + 0.5, a#y - 0.3, a#z) :: Nil, Shapes.rgb(120, 104, 78))
                :: side(-0.57) ::: side(0.57)
        }, List.range(0, n))
            // 管の口
            ::: { let m = ditchAt(culvert()); Shapes.stick(Vec3.v3(m#x - 0.7, m#y + 0.28, m#z), Vec3.v3(m#x + 0.7, m#y + 0.28, m#z), 0.34, stone) }
}
