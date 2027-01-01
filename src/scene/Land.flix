/// 動かない風景（地面・木・石・田んぼ・堤の水門）の形。読み込みの時に 1 度だけ作る。
mod Land {
    use Shapes.Faces
    use Site.Site
    use fge::{Color, Mat4, Mesh3d, Mesh3dShapes, MultiMesh3d, Num, Vec2, Vec3}

    /// turf と leaves は季節の色を掛ける。bed・paddy・fixed は掛けない。
    pub type alias Built = { turf = Mesh3d.Mesh3d, bed = Mesh3d.Mesh3d, paddy = Mesh3d.Mesh3d, rice = MultiMesh3d.MultiMesh3d, leaves = List[MultiMesh3d.MultiMesh3d], fixed = List[MultiMesh3d.MultiMesh3d], ground = Option[Ground.Built], brook = Option[Mesh3d.Mesh3d] }

    pub def build(stage: Int32, plan: Option[Ground.Plan]): Built =
        let ground = groundOf(stage, plan);
        let of = kind -> Mesh3d.fromPolygons(List.filter(g -> fst(g) == kind, ground) |> List.map(snd));
        let spots = growthOf(stage, plan);
        // 地図のある場面の草地と土は、ground の 1 枚が受け持つ
        let bare = kind -> if (Option.isEmpty(plan)) of(kind) else Mesh3d.fromPolygons(Nil);
        { turf = bare(Kind.Turf), bed = bare(Kind.Bed), paddy = of(Kind.Paddy), rice = rice(stage, plan),
          leaves = scattered(canopy(), 0, spots) :: scattered(pine(), 1, spots) :: scattered(bush(), 2, spots) :: scattered(tuft(), 3, spots) :: Nil,
          fixed = scattered(trunk(), 0, spots) :: scattered(trunk(), 1, spots) :: scattered(rock(), 4, spots) :: scattered(cane(), 5, spots)
              :: List.map(m -> MultiMesh3d.build(Mesh3d.fromPolygons(m), 1, _ -> Mat4.identity()), works(stage)),
          ground = Option.map(g -> Ground.build((x, z) -> { let (h, _, _) = heightAt(stage, plan, x, z); h }, at -> Site.radiusAt(Site.Terrace, at#x, Float64.min(at#y, 13.4)), (x, z) -> Stage.toBoard(Stage.plotOf(Site.Terrace), Vec3.v3(x, 0.0, z)), g), plan),
          brook = Option.flatMap(g -> brookOf(stage, g), plan) }

    /// 流れの水面。曲がりに沿った帯で、両わきは岸の地面の下に隠れる。波の模様は池と同じく場面の座標で貼る。
    def brookOf(stage: Int32, plan: Ground.Plan): Option[Mesh3d.Mesh3d] =
        let bed = List.map(at -> {
            let w = Stage.toWorld(Stage.plotOf(Site.Terrace), at, 0.0);
            let (h, _, _) = heightAt(stage, Some(plan), w#x, w#z);
            Vec3.v3(w#x, h, w#z)
        }, Ground.courseOf(plan)) |> List.toVector;
        let n = Vector.length(bed);
        let near = i -> Vector.get(Num.clampInt(0, n - 1, i), bed);
        // 段の角を前後とならして、水がなめらかに落ちるようにする。下流の端は池の水面のすぐ下へもぐらせる
        let course = Vector.init(i -> {
            let mean = List.foldLeft((s, d) -> s + near(i + d)#y, 0.0, List.range(-3, 4)) / 7.0;
            Vec3.v3(near(i)#x, Float64.max(-0.03, Num.clamp(near(i)#y + 0.04, near(i)#y + 0.11, mean + 0.065)), near(i)#z)
        }, n);
        let at = i -> Vector.get(Num.clampInt(0, n - 1, i), course);
        // 幅の向きは、前後の点を結んだ線に直角
        let side = (i, k) -> {
            let (a, b) = (at(i - 1), at(i + 1));
            let (dx, dz) = (b#x - a#x, b#z - a#z);
            // 池へ入る所では細くして、四角い端を見せない
            let half = k * 0.7 * Num.clamp(0.1, 1.0, Int32.toFloat64(n - 1 - i) / 7.0) / Float64.max(0.001, Num.sqrt(dx * dx + dz * dz));
            Vec3.v3(at(i)#x - dz * half, at(i)#y, at(i)#z + dx * half)
        };
        let faces = List.map(i -> {
            let points = side(i, -1.0) :: side(i, 1.0) :: side(i + 1, 1.0) :: side(i + 1, -1.0) :: Nil;
            { points = points, uvs = List.map(Waters.uvAt, points), color = Color.rgb(1.0, 1.0, 1.0) }
        }, List.range(0, n - 1));
        if (n < 2) None else Mesh3d.fromTexturedPolygons(faces) |> Result.toOption

    enum Kind with Eq { case Turf case Bed case Paddy }

    /// 場面の (x, z) の高さと、そこが盤のどこか。
    def heightAt(stage: Int32, plan: Option[Ground.Plan], x: Float64, z: Float64): (Float64, Site, Vec2.Vec2) =
        let on = site -> {
            let p = Stage.plotOf(site);
            let at = Stage.toBoard(p, Vec3.v3(x, 0.0, z));
            (p#lift + Stage.groundAt(site, at) + (match plan { case Some(g) => Ground.riseAt(at, g) case None => 0.0 }), site, at)
        };
        if (stage == 1) on(Site.Terrace)
        else if (stage == 2) on(Site.Valley)
        else if (z >= 9.6) on(Site.Fringe)
        else if (z <= 7.6) on(Site.Lake)
        else {
            let (a, site, at) = on(Site.Lake);
            let (b, _, _) = on(Site.Fringe);
            (Num.lerp(a, b, (z - 7.6) / 2.0), site, at)
        }

    def isWater(site: Site, at: Vec2.Vec2): Bool = at#y < 13.6 and Site.radiusAt(site, at#x, Float64.min(at#y, 13.4)) < 1.0

    /// 田んぼ。地図で高くした山すそには作らない。
    def isField(plan: Option[Ground.Plan], site: Site, at: Vec2.Vec2): Bool =
        Stage.isPaddy(site, at) and Option.forAll(g -> Ground.riseAt(at, g) < 0.05, plan) and (site != Site.Terrace or Float64.abs(at#x - 11.5) < 5.3)

    def groundOf(stage: Int32, plan: Option[Ground.Plan]): List[(Kind, Mesh3d.Polygon)] =
        // 棚田の池は、田んぼの所だけ作る。ほかは Ground の 1 枚が受け持つ
        let (x0, z0, nx, nz) = if (stage == 1) (-7.0, -27.0, 28, 38) else if (stage == 2) (-26.0, -37.0, 124, 114) else (-42.0, -32.0, 130, 150);
        let step = 0.5;
        let heights = Vector.init(i -> {
            let (ix, iz) = (Int32.modulo(i, nx + 1), i / (nx + 1));
            let (x, z) = (x0 + Int32.toFloat64(ix) * step, z0 + Int32.toFloat64(iz) * step);
            let (h, _, _) = heightAt(stage, plan, x, z);
            Vec3.v3(x + 0.12 * (Shapes.scatter(ix, iz) - 0.5), h, z + 0.12 * (Shapes.scatter(iz, ix + 7) - 0.5))
        }, (nx + 1) * (nz + 1));
        let corner = (ix, iz) -> Vector.get(iz * (nx + 1) + ix, heights);
        List.flatMap(iz -> List.flatMap(ix -> {
            let (a, b, c, d) = (corner(ix, iz), corner(ix, iz + 1), corner(ix + 1, iz + 1), corner(ix + 1, iz));
            let mid = Vec3.v3((a#x + c#x) / 2.0, (a#y + b#y + c#y + d#y) / 4.0, (a#z + c#z) / 2.0);
            let (kind, color) = paint(stage, plan, mid, Float64.max(a#y, Float64.max(b#y, Float64.max(c#y, d#y))) - Float64.min(a#y, Float64.min(b#y, Float64.min(c#y, d#y))));
            let tone = k -> Shapes.shade(0.95 + 0.1 * Shapes.scatter(ix * 3 + k, iz * 5 + 1), color);
            let up = Vec3.v3(0.0, 1.0, 0.0);
            // WhyNot: 四角のまま渡さない。4 点が平らでないので、面が折れて見える所が決まらない。
            (kind, Shapes.facing(up, a :: b :: c :: Nil, tone(0))) :: (kind, Shapes.facing(up, a :: c :: d :: Nil, tone(1))) :: Nil
        }, List.range(0, nx)), List.range(0, nz))

    def paint(stage: Int32, plan: Option[Ground.Plan], mid: Vec3.Vec3, rise: Float64): (Kind, Color) =
        let (_, site, at) = heightAt(stage, plan, mid#x, mid#z);
        let p = Stage.plotOf(site);
        let h = mid#y - p#lift;
        let mud = Shapes.rgb(150, 124, 88);
        let silt = Shapes.rgb(132, 118, 92);
        if (isWater(site, at) or (at#y >= 13.3 and at#y < 13.7 and h < 0.1)) (Kind.Bed, Color.mix(mud, silt, Num.clamp01(0.0 - h / 1.8)))
        else if (stage != 3 and isField(plan, site, at) or (site == Site.Lake and Stage.isPaddy(site, at))) (Kind.Paddy, Shapes.rgb(178, 194, 178))
        else if (at#y >= 13.9 and at#y < 14.9 and rise < 0.3) (Kind.Bed, Shapes.rgb(196, 170, 122))
        else if (h < 0.26 and Site.radiusAt(site, at#x, at#y) < 1.14 and at#y < 13.6) (Kind.Bed, Shapes.rgb(158, 134, 92))
        else (Kind.Turf, Color.mix(Shapes.rgb(150, 182, 92), Shapes.rgb(112, 152, 78), Num.clamp01(h / 4.0)))

    // ---- 生えている物 ----

    /// 田んぼに並ぶ稲の株。
    def rice(stage: Int32, plan: Option[Ground.Plan]): MultiMesh3d.MultiMesh3d =
        let (halfX, z1) = if (stage == 1) (14, -14) else if (stage == 2) (30, -7) else (30, -7);
        let at = List.flatMap(iz -> List.filterMap(ix -> {
            let (x, z) = (Int32.toFloat64(ix) * 0.5 + 0.1 * Shapes.scatter(ix, iz), Int32.toFloat64(iz) * 0.6);
            let (h, site, p) = heightAt(stage, plan, x, z);
            if (isField(plan, site, p) and h - Stage.plotOf(site)#lift < 0.2) Some(Mat4.trs(Vec3.v3(x, h - 0.02, z), Vec3.v3(0.0, Num.tau() * Shapes.scatter(iz, ix), 0.0), Vec3.v3(0.55, 0.62, 0.55))) else None
        }, List.range(0 - halfX, halfX + 1)), List.range(if (stage == 1) -40 else -60, z1)) |> List.toVector;
        MultiMesh3d.build(Mesh3d.fromPolygons(blades(4, 0.7, 0.05, Shapes.rgb(170, 200, 110))), Vector.length(at), i -> Vector.get(i, at)) |> MultiMesh3d.withCastShadows(false)

    /// 上の池と下の池をつなぐ水路か、そのすぐわきか。
    def isDitch(x: Float64, z: Float64): Bool =
        let (top, foot) = (ditchAt(1.0)#z, ditchAt(0.0)#z);
        let t = (z - foot) / (top - foot);
        t > -0.3 and t < 1.3 and Float64.abs(ditchAt(Num.clamp01(t))#x - x) < 1.8

    /// 種類（0 広葉樹・1 杉・2 茂み・3 草むら・4 石・5 ヨシ）と、置く所・向き・大きさ。
    def growthOf(stage: Int32, plan: Option[Ground.Plan]): List[(Int32, Mat4.Mat4)] =
        let (x0, x1, z0, z1) = if (stage == 1) (-27, 27, -26, 14) else if (stage == 2) (-25, 35, -36, 19) else (-41, 22, -31, 42);
        // 見ている向きの、ds だけ先のどこかに水がある所
        let hides = (ds, x, z) -> List.exists(d -> {
            let (bx, bz) = Stage.beyond(stage, d, x, z);
            let (_, site, at) = heightAt(stage, plan, bx, bz);
            isWater(site, at) or (stage == 3 and isDitch(bx, bz))
        }, ds);
        List.flatMap(iz -> List.filterMap(ix -> {
            let s = k -> Shapes.scatter(ix * 7 + k, iz * 11 + stage);
            let (x, z) = (Int32.toFloat64(ix) + 0.8 * (s(1) - 0.5), Int32.toFloat64(iz) + 0.8 * (s(2) - 0.5));
            let (h, site, at) = heightAt(stage, plan, x, z);
            let r = Site.radiusAt(site, at#x, Float64.min(at#y, 13.4));
            let up = h - Stage.plotOf(site)#lift;
            let put = (kind, k) -> Some((kind, Mat4.trs(Vec3.v3(x, h - 0.04, z), Vec3.v3(0.0, Num.tau() * s(3), 0.0), Vec3.v3(k, k * (0.85 + 0.35 * s(4)), k))));
            let isForest = up > (if (site == Site.Terrace) 1.9 else 1.0);
            if (Option.exists(g -> not Ground.isMeadow(at, g), plan)) None
            else if (at#y > 13.2 and at#y < 17.4 and up < 1.2) (if (at#y > 15.2 and s(5) < 0.25) put(3, 0.8 + 0.4 * s(6)) else None)
            else if (isField(plan, site, at)) None
            // WhyNot: 目の前の斜面に高い木を植えない。池と流れが隠れる。
            else if (stage == 1 and at#x < (if (at#y < 8.0) 12.0 else 7.0) and r >= 1.10) (if (s(5) < 0.07) put(2, 0.4 + 0.3 * s(6)) else if (s(5) < 0.3) put(3, 0.7 + 0.5 * s(6)) else None)
            else if (r < 1.0) None
            else if (r < 1.10) (if (s(5) < 0.3) put(5, 0.7 + 0.5 * s(6)) else if (s(5) < 0.42) put(4, 0.35 + 0.4 * s(6)) else None)
            else if (at#y > 13.0 and Float64.abs(at#x - 11.5) < 15.0) (if (s(5) < 0.12) put(2, 0.6 + 0.4 * s(6)) else None)
            // WhyNot: 池の手前に高い木を植えない。水ぎわが隠れる。
            else if (stage == 3 and isDitch(x, z)) None
            else if (stage != 1 and hides(1.5 :: 3.0 :: 4.5 :: 6.0 :: Nil, x, z)) (if (s(5) < 0.14) put(2, 0.4 + 0.3 * s(6)) else if (s(5) > 0.62) put(3, 0.7 + 0.5 * s(6)) else None)
            // 手前の林は、画面の下を埋めないようにまばらにする
            else if (stage != 1 and s(8) < 0.55 and hides(8.0 :: 11.0 :: 14.0 :: Nil, x, z)) (if (s(5) < 0.3) put(3, 0.7 + 0.5 * s(6)) else None)
            else if (isForest and s(5) < 0.5) put(if (s(7) < 0.42) 1 else 0, 0.75 + 0.6 * s(6))
            else if (r > 1.18 and s(5) > 0.93) put(0, 0.6 + 0.3 * s(6))
            else if (s(5) < 0.62 and s(5) > 0.5) put(2, 0.5 + 0.6 * s(6))
            else if (s(5) > 0.7 and s(5) < 0.86) put(3, 0.7 + 0.5 * s(6))
            else None
        }, List.range(x0, x1 + 1)), List.range(z0, z1 + 1))

    def scattered(faces: Faces, kind: Int32, spots: List[(Int32, Mat4.Mat4)]): MultiMesh3d.MultiMesh3d =
        let at = List.filter(s -> fst(s) == kind, spots) |> List.map(snd) |> List.toVector;
        MultiMesh3d.build(Mesh3d.fromPolygons(faces), Vector.length(at), i -> Vector.get(i, at))

    def canopy(): Faces =
        let c = Shapes.rgb(104, 146, 72);
        Shapes.move(Vec3.v3(0.0, 1.55, 0.0), Shapes.ball(7, Vec3.v3(1.7, 1.5, 1.7), c))
            ::: Shapes.move(Vec3.v3(0.42, 2.05, 0.15), Shapes.ball(6, Vec3.v3(1.05, 0.95, 1.05), Shapes.shade(1.12, c)))
            ::: Shapes.move(Vec3.v3(-0.5, 1.35, -0.25), Shapes.ball(6, Vec3.v3(1.0, 0.9, 1.0), Shapes.shade(0.92, c)))

    def pine(): Faces =
        let c = Shapes.rgb(74, 118, 72);
        let tier = (y, r, h, k) -> Shapes.lathe(7, (r, y, Shapes.shade(k * 0.8, c)) :: (r * 0.96, y + 0.06, Shapes.shade(k, c)) :: (0.0, y + h, c) :: Nil);
        tier(0.7, 0.85, 1.3, 0.92) ::: tier(1.4, 0.66, 1.2, 1.0) ::: tier(2.1, 0.46, 1.1, 1.1)

    def trunk(): Faces = Shapes.lathe(6, (0.17, -0.1, Shapes.rgb(112, 84, 60)) :: (0.12, 0.8, Shapes.rgb(112, 84, 60)) :: (0.09, 1.4, Shapes.rgb(112, 84, 60)) :: Nil)

    def bush(): Faces =
        let c = Shapes.rgb(118, 158, 80);
        Shapes.move(Vec3.v3(0.0, 0.25, 0.0), Shapes.ball(6, Vec3.v3(1.0, 0.75, 0.9), c))
            ::: Shapes.move(Vec3.v3(0.4, 0.2, 0.25), Shapes.ball(6, Vec3.v3(0.6, 0.5, 0.6), Shapes.shade(1.1, c)))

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

    def tuft(): Faces = blades(7, 0.42, 0.06, Shapes.rgb(150, 186, 90))

    def cane(): Faces = blades(9, 1.25, 0.05, Shapes.rgb(150, 160, 84))

    def rock(): Faces = Shapes.ball(6, Vec3.v3(1.2, 0.8, 1.0), Shapes.rgb(150, 148, 140))

    // ---- 人の作った物 ----

    def works(stage: Int32): List[Faces] =
        if (stage == 1) sluice(Site.Terrace) :: hut(Site.Terrace, { x = 18.0, y = 14.5 }) :: Nil
        else if (stage == 2) sluice(Site.Valley) :: hut(Site.Valley, { x = -2.0, y = 13.6 }) :: Nil
        else sluice(Site.Lake) :: hut(Site.Lake, { x = 25.0, y = 13.6 }) :: ditch() :: Nil

    /// 堤の内側に立つ、水を抜く水門。
    def sluice(site: Site): Faces =
        let p = Stage.plotOf(site);
        let base = Stage.toWorld(p, { x = 8.0, y = 13.7 }, 0.0);
        let stone = Shapes.rgb(176, 172, 160);
        let iron = Shapes.rgb(84, 110, 120);
        let post = dx -> Mesh3dShapes.box(Vec3.v3(0.18, 1.5, 0.22), stone) |> Shapes.move(Vec3.v3(base#x + dx, base#y + 0.45, base#z));
        post(-0.45) ::: post(0.45)
            ::: (Mesh3dShapes.box(Vec3.v3(1.2, 0.16, 0.3), stone) |> Shapes.move(Vec3.v3(base#x, base#y + 1.25, base#z)))
            ::: (Mesh3dShapes.box(Vec3.v3(0.72, 0.9, 0.06), iron) |> Shapes.move(Vec3.v3(base#x, base#y + 0.2, base#z)))
            ::: (Shapes.lathe(8, (0.2, 0.0, iron) :: (0.2, 0.06, iron) :: (0.0, 0.07, iron) :: Nil) |> Shapes.move(Vec3.v3(base#x, base#y + 1.42, base#z)))

    /// 道具をしまう小屋。
    def hut(site: Site, at: Vec2.Vec2): Faces =
        let p = Stage.toWorld(Stage.plotOf(site), at, Stage.groundAt(site, at));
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
        let top = Stage.toWorld(Stage.plotOf(Site.Fringe), { x = 15.0, y = 13.0 }, 0.02);
        let foot = Stage.toWorld(Stage.plotOf(Site.Lake), { x = 14.0, y = 0.6 }, 0.02);
        Vec3.v3(Num.lerp(foot#x, top#x, t) + 0.35 * Num.sin(t * 5.0), Num.lerp(foot#y, top#y, t), Num.lerp(foot#z, top#z, t))

    def ditch(): Faces =
        let n = 12;
        let at = i -> ditchAt(Int32.toFloat64(i) / Int32.toFloat64(n));
        let stone = Shapes.rgb(168, 162, 148);
        List.flatMap(i -> {
            let (a, b) = (at(i), at(i + 1));
            let side = (dx, dy) -> Shapes.stick(Vec3.v3(a#x + dx, a#y + dy, a#z), Vec3.v3(b#x + dx, b#y + dy, b#z), 0.24, Shapes.shade(0.9 + 0.2 * Shapes.scatter(i, 5), stone));
            Shapes.facing(Vec3.v3(0.0, 1.0, 0.0), Vec3.v3(a#x - 0.45, a#y + 0.5, a#z) :: Vec3.v3(b#x - 0.45, b#y + 0.5, b#z) :: Vec3.v3(b#x + 0.45, b#y + 0.5, b#z) :: Vec3.v3(a#x + 0.45, a#y + 0.5, a#z) :: Nil, Shapes.rgb(96, 146, 150))
                :: side(-0.55, 0.55) ::: side(0.55, 0.55)
        }, List.range(0, n))
}
