// WhyNot: World を読まない。View が写した In だけを受ける。
/// 池の様子から、1 コマぶんの 3D の場面を組む。
mod SceneView {
    use Folk.Role
    use Pond.{Env, Pond}
    use Shapes.scatter
    use Site.{Footing, Shore, Site}
    use Skill.Skill
    use Stage.Plot
    use fge::{Color, Mat4, Mesh3d, MultiMesh3d, Num, Scene3d, Vec2, Vec3}

    /// 持ち上げている罠（池・元のマス・いまの盤の点）と、置こうとしている囲いのマス。
    pub type alias Lifted = { trap = Option[(Int32, Int32, Vec2.Vec2)], plot = Option[(Int32, List[Int32])] }

    pub type alias In = {
        t = Float64, village = Village.Village, folk = List[Folk.Person], lifted = Lifted, aim = Option[(Int32, Int32)], ripples = List[Ripple.Mark], tint = Option[(Int32, Int32) -> Option[Color]],
        eye = Stage.Eye, look = LookDoc.Rec, tune = TuneDoc.Rec, land = Option[Land.Built], figures = Figures.Set3d, waters = Waters.Built
    }

    type alias Mesh = Mesh3d.Mesh3d
    type alias Many = MultiMesh3d.MultiMesh3d

    pub def sceneOf(v: In): Scene3d.Scene3dCmd =
        let l = v#look;
        let doy = Cal.doyOf(v#village#day);
        let snow = snowAt(doy);
        let sky = Color.mix(seasonSky(doy, l), Color.rgb(0.80, 0.85, 0.91), 0.85 * snow);
        let veil = (near, k) -> v#eye#distance * (1.0 - 0.06 * k * snow) + near * (1.0 - 0.35 * snow);
        let ponds = List.mapWithIndex((i, p) -> { i = i, p = p, plot = Stage.plotOf(Pond.site(p)), e = Village.envOf(i, v#village) }, v#village#ponds);
        let ground = match v#land {
            case None => Nil
            case Some(land) =>
                let soil = Scene3d.withMaterial(Ground.materialAt(meadowTint(doy), fallAt(doy), snow, levelsOf(ponds), land#ground), Scene3d.meshInstance(land#ground#mesh, Mat4.identity())) :: brooksOf(v, sky, land);
                // 田んぼは地面の 1 枚に重ねて置くので、わずかに浮かせる
                Scene3d.withTint(paddyTint(doy), Scene3d.meshInstance(land#paddy, Mat4.translate(Vec3.v3(0.0, 0.03, 0.0)))) :: soil
        };
        let plants = match v#land {
            case None => Nil
            case Some(land) => MultiMesh3d.withColors(_ -> riceTint(doy), land#rice) :: List.map(x -> { let (tint, material, m) = x; MultiMesh3d.withColors(plantTint(doy, tint), m) |> MultiMesh3d.withMaterial(seasoned(doy, snow, tint, material)) }, land#plants) ::: List.map(MultiMesh3d.withMaterial(frosted(snow, 0.0, 0.0, land#solid)), land#fixed)
        };
        { instances = (if (snow > 0.3) Option.map(land -> Snow.falling(v#t, v#eye, land#snow), v#land) |> Option.getWithDefault(Nil) else Nil) ::: ground ::: List.map(p -> waterOf(v, sky, p), ponds) ::: List.flatMap(p -> rings(v, p), ponds) ::: List.flatMap(p -> overlay(v, p), ponds), directionalLight = Some(sunOf(snow, { sunAzimuth = l#sunAzimuth + Stage.sunTurn(v#village#site) | l })),
          multiMeshes = List.filter(m -> MultiMesh3d.countOf(m) > 0, plants ::: List.flatMap(p -> pondOf(v, p) ::: splashes(v, p), ponds)),
          sky = Some(Scene3d.gradientSky(l#skyTop, sky, l#skyGround)), time = v#t, textures = v#waters#ripple ::: (Option.map(l1 -> l1#textures ::: l1#ground#textures, v#land) |> Option.getWithDefault(Nil)),
          environment = { ambient = Color.mix(l#ambient, Color.rgb(0.56, 0.62, 0.74), snow), hemisphere = l#hemisphere, toonSteps = 0, fog = Some({ color = sky, near = veil(l#fogNear, 1.0), far = veil(l#fogFar, 0.0) }), background = None }
          | Scene3d.scene(Stage.cameraOf(v#eye), World.size()) }

    def brooksOf(v: In, sky: Color, land: Land.Built): List[Scene3d.Instance3d] =
        List.map(m -> Scene3d.meshInstance(m, Mat4.identity()) |> Scene3d.withMaterial(Waters.brookAt(List.head(v#village#ponds) |> Option.map(p -> p#turbidity) |> Option.getWithDefault(0.0), sky, v#waters)) |> Scene3d.withInstanceCastShadows(false), land#brooks)

    // WhyNot: 太陽の向きと取り違えない。travel は光の進む向き（太陽の向きの逆）。
    def sunDirection(l: LookDoc.Rec): Vec3.Vec3 =
        let el = l#sunElevation * Num.pi() / 180.0;
        let az = l#sunAzimuth * Num.pi() / 180.0;
        Vec3.v3(0.0 - Num.cos(el) * Num.sin(az), 0.0 - Num.sin(el), Num.cos(el) * Num.cos(az))

    def sunOf(snow: Float64, l: LookDoc.Rec): Scene3d.DirectionalLight =
        { intensity = l#sunIntensity * (1.0 - 0.45 * snow), color = Color.mix(l#sunColor, Color.rgb(0.90, 0.95, 1.0), snow),
          shadow = if (l#shadowMapSize <= 0) None
                   else Some({ mapSize = l#shadowMapSize, strength = l#shadowStrength * (1.0 - 0.3 * snow), pcfRadius = 2, distance = l#shadowDistance, bias = 0.03, normalBias = 2.6 | Scene3d.directionalShadow() })
          | Scene3d.directionalLight(sunDirection(l)) }

    // ---- 季節の色 ----

    /// 1 年の 4 つの時期の色を、なめらかにつなぐ。日は 4 月下旬・7 月・11 月上旬・1 月下旬。
    def seasonal(doy: Int32, spring: Color, summer: Color, autumn: Color, winter: Color): Color =
        let keys = (25, winter) :: (110, spring) :: (195, summer) :: (265, summer) :: (312, autumn) :: (350, winter) :: (390, winter) :: Nil;
        let d = if (doy < 25) doy + 365 else doy;
        List.zip(keys, List.drop(1, keys)) |> List.find(x -> d <= fst(snd(x)))
            |> Option.map(x -> { let ((a, ca), (b, cb)) = x; Color.mix(ca, cb, Num.clamp01(Int32.toFloat64(d - a) / Int32.toFloat64(b - a))) })
            |> Option.getWithDefault(winter)

    /// start で 0 から増え始め、full から until まで 1、gone で 0 に戻る。日は通日で、年をまたぐ時は 365 を足して書く。
    def during(start: Float64, full: Float64, until: Float64, gone: Float64, doy: Int32): Float64 =
        let d = { let x = Int32.toFloat64(doy); if (x < start and x + 365.0 < gone) x + 365.0 else x };
        Float64.min(Num.clamp01((d - start) / (full - start)), Num.clamp01((gone - d) / (gone - until)))

    /// 新緑の鮮やかさ。6 月には夏の緑になる。
    def freshAt(doy: Int32): Float64 = during(78.0, 102.0, 130.0, 151.0, doy)
    /// 紅葉の深さ。
    def fallAt(doy: Int32): Float64 = during(272.0, 308.0, 328.0, 348.0, doy)
    /// 雪の深さ。12 月に積もり、2 月の終わりから解ける。
    pub def snowAt(doy: Int32): Float64 = during(335.0, 352.0, 415.0, 436.0, doy)
    /// 桜の花の咲いた割合。3 月の終わりに咲き、4 月の終わりに若葉へ替わる。
    pub def bloomAt(doy: Int32): Float64 = during(80.0, 88.0, 108.0, 118.0, doy)
    /// 広葉樹が葉を落とした割合。
    def bareAt(doy: Int32): Float64 = during(322.0, 350.0, 440.0, 464.0, doy)

    def frosted(snow: Float64, bare: Float64, bloom: Float64, m: Scene3d.Material3d): Scene3d.Material3d = Scene3d.withParamValues(("snow", snow) :: ("bare", bare) :: ("bloom", bloom) :: Nil, m)

    def seasoned(doy: Int32, snow: Float64, tint: Plants.Tint, m: Scene3d.Material3d): Scene3d.Material3d = match tint {
        case Plants.Tint.Broadleaf => frosted(snow, bareAt(doy), 0.0, m)
        case Plants.Tint.Blossom   => frosted(snow, during(322.0, 350.0, 437.0, 449.0, doy), bloomAt(doy), m)
        case Plants.Tint.Turf      => frosted(0.3 * snow, 0.0, 0.0, m)
        case _                     => frosted(snow, 0.0, 0.0, m)
    }

    def turfTint(doy: Int32): Color = Color.mix(yearly(doy), Color.rgb(1.08, 1.24, 0.78), 0.85 * freshAt(doy))

    def yearly(doy: Int32): Color = seasonal(doy, Color.rgb(1.0, 1.0, 0.92), Color.rgb(0.82, 0.96, 0.78), Color.rgb(1.22, 0.98, 0.66), Color.rgb(1.28, 1.08, 0.94))

    // WhyNot: 草むらと同じ明るさにしない。地面が木や池より目立ち、斜面の草の筋も気になる。
    /// 地面の緑の、季節の色。草むらより暗くする。
    def meadowTint(doy: Int32): Color = Shapes.shadeAny(0.7, turfTint(doy))

    def paddyTint(doy: Int32): Color = Color.mix(seasonal(doy, Color.rgb(0.50, 0.78, 0.98), Color.rgb(0.52, 0.80, 0.50), Color.rgb(0.98, 0.78, 0.44), Color.rgb(0.80, 0.64, 0.50)), Color.rgb(1.2, 1.17, 1.38), snowAt(doy))

    /// 田植えの若い緑から、秋の黄金色、冬の刈り株へ。
    def riceTint(doy: Int32): Color = seasonal(doy, Color.rgb(0.82, 1.08, 0.62), Color.rgb(0.62, 0.95, 0.48), Color.rgb(1.45, 1.05, 0.42), Color.rgb(0.95, 0.76, 0.62))

    /// i 番目の株に掛ける色。
    def plantTint(doy: Int32, tint: Plants.Tint): Int32 -> Color = match tint {
        case Plants.Tint.Broadleaf => i -> leafTint(doy, i)
        case Plants.Tint.Blossom   => _ -> Color.mix(Color.mix(seasonal(doy, Color.rgb(1.18, 1.16, 0.98), Color.rgb(0.86, 1.0, 0.82), Color.rgb(1.42, 0.77, 0.58), Color.rgb(1.05, 1.0, 1.0)), Color.rgb(1.06, 1.28, 0.8), freshAt(doy)), Color.rgb(1.0, 1.0, 1.0), bloomAt(doy))
        case Plants.Tint.Evergreen => i -> Shapes.shadeAny(0.9 + 0.2 * scatter(i, 5), seasonal(doy, Color.rgb(1.06, 1.06, 0.98), Color.rgb(0.94, 1.0, 0.92), Color.rgb(1.06, 1.0, 0.86), Color.rgb(1.12, 1.0, 0.98)))
        case Plants.Tint.Turf      => i -> Shapes.shadeAny(0.94 + 0.16 * scatter(i, 5), turfTint(doy))
        case Plants.Tint.Fixed     => _ -> Color.rgb(1.0, 1.0, 1.0)
    }

    def leafTint(doy: Int32, i: Int32): Color =
        let warm = scatter(i, 21);
        // WhyNot: 赤をザリガニの朱色に近づけない。池の生きものが探しにくくなる。
        let autumn = if (warm < 0.17) Color.rgb(1.26, 0.52, 0.62) else if (warm < 0.28) Color.rgb(1.42, 0.77, 0.58) else if (warm < 0.65) Color.rgb(1.5, 1.06, 0.48) else Color.rgb(1.15, 1.0, 0.8);
        let fresh = if (scatter(i, 23) < 0.5) Color.rgb(1.12, 1.32, 0.76) else Color.rgb(1.0, 1.24, 0.82);
        let base = seasonal(doy, Color.rgb(1.18, 1.16, 0.98), Color.rgb(0.86, 1.0, 0.82), autumn, Color.rgb(1.05, 1.0, 1.0));
        Shapes.shadeAny(0.92 + 0.16 * scatter(i, 5), Color.mix(base, fresh, freshAt(doy)))

    def seasonSky(doy: Int32, l: LookDoc.Rec): Color = Color.mix(l#skyHorizon, seasonal(doy, Color.rgb(0.98, 0.92, 0.90), Color.rgb(0.80, 0.92, 1.0), Color.rgb(1.0, 0.90, 0.76), Color.rgb(0.88, 0.92, 0.98)), 0.6)

    // ---- 池 ----

    type alias Place = { i = Int32, p = Pond, plot = Plot, e = Env }

    def waterY(o: Place): Float64 = Stage.waterHeight(Pond.drawdown(o#e, o#p))

    /// 1 つ目と 2 つ目の池の、いまの水面の高さ。池が 1 つなら同じ値。
    def levelsOf(ponds: List[Place]): (Float64, Float64) =
        let level = List.map(o -> o#plot#lift + waterY(o), ponds);
        (List.head(level) |> Option.getWithDefault(0.0), List.last(level) |> Option.getWithDefault(0.0))

    def waterOf(v: In, sky: Color, o: Place): Scene3d.Instance3d =
        let sheet = Map.get(Pond.site(o#p), v#waters#sheets) |> Option.getWithDefault(v#figures#pad);
        Scene3d.meshInstance(sheet, Mat4.translate(Vec3.v3(0.0, o#plot#lift + waterY(o), 0.0)))
            |> Scene3d.withMaterial(Waters.materialAt(o#p#turbidity, sky, v#waters)) |> Scene3d.withInstanceCastShadows(false)

    def many(mesh: Mesh, at: List[Mat4.Mat4]): Many =
        let rows = List.toVector(at);
        MultiMesh3d.build(mesh, Vector.length(rows), i -> Vector.get(i, rows))

    def put(o: Place, at: Vec2.Vec2, y: Float64, yaw: Float64, k: Float64): Mat4.Mat4 =
        Mat4.trs(Stage.toWorld(o#plot, at, y), Vec3.v3(0.0, yaw, 0.0), Vec3.v3(k, k, k))

    /// 盤の向きを、場面の向き（ラジアン）に直す。
    def yawOf(h: Vec2.Vec2): Float64 = Num.atan2(h#x, 0.0 - h#y)

    def cellAt(k: Int32, p: Pond): Vec2.Vec2 = let t = Site.tile(k, p#chart); { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }

    /// その点の池底（水より深ければ、水面のすぐ下）。
    def floorAt(o: Place, at: Vec2.Vec2, dip: Float64): Float64 = Float64.max(Stage.groundAt(Pond.site(o#p), at), waterY(o) - dip)

    // WhyNot: 水面の近くへ持ち上げない。深い所や濁った水では見えないのが正しく、見えない事が見つけにくさを伝える。
    /// ザリガニが歩く、池の底。
    def bedAt(o: Place, at: Vec2.Vec2): Float64 = Stage.groundAt(Pond.site(o#p), at) + 0.03

    def pondOf(v: In, o: Place): List[Many] =
        let d = Pond.dayOf(o#e, o#p);
        crayfish(v, o, d) ::: weeds(v, o, d) ::: traps(v, o) ::: people(v, o) ::: tools(v, o, d) ::: natives(v, o, d)

    // WhyNot: 計算の 1 匹を 1 匹のまま描かない。池じゅうが赤くなって、多い所と少ない所の差が見えない。
    /// 1 マスに見せる数。
    def shown(n: Float64, most: Int32, seed: Float64): Int32 =
        Int32.min(most, Num.floorInt(Num.sqrt(n) * 0.5 + 0.8 * seed))

    def crayfish(v: In, o: Place, d: Field.Day): List[Many] =
        let swarm = (most, countOf, k) -> {
            let warm = Crayfish.activity(d#law, Vector.get(k, d#warmth));
            let n = if (warm < 0.08) 0 else shown(countOf(Vector.get(k, o#p#patches)#cray) * warm, most, scatter(k, 31));
            List.map(i -> {
                let (a, b, c) = (scatter(k, i * 7 + most), scatter(k, i * 7 + most + 1), scatter(k, i * 7 + most + 2));
                // WhyNot: 速さに水温を掛けない。t が大きいほど、日が変わるたびに居場所が大きく飛ぶ。寒い間は、じっとさせる。
                let turn = (if (warm > 0.3) v#t else 0.0) * (0.12 + 0.2 * a) * (if (b < 0.5) 1.0 else -1.0) + Num.tau() * c;
                let r = 0.12 + 0.3 * b;
                let base = cellAt(k, o#p);
                let at = { x = base#x + 0.55 * (a - 0.5) + r * Num.sin(turn), y = base#y + 0.55 * (c - 0.5) - r * Num.cos(turn) };
                (at, turn + (if (b < 0.5) Num.pi() / 2.0 else 0.0 - Num.pi() / 2.0), a)
            }, List.range(0, n))
        };
        let adults = List.flatMap(swarm(2, Census.active), Pond.cells(o#p));
        let small = List.flatMap(swarm(2, c -> 0.35 * Census.immature(c)), Pond.cells(o#p));
        many(v#figures#adult, List.map(x -> { let (at, yaw, k) = x; put(o, at, bedAt(o, at), yaw, 0.52 + 0.2 * k) }, adults))
            :: many(v#figures#young, List.map(x -> { let (at, yaw, k) = x; put(o, at, bedAt(o, at), yaw, 0.3 + 0.14 * k) }, small)) :: Nil

    def weeds(v: In, o: Place, d: Field.Day): List[Many] =
        let spots = List.flatMap(k -> {
            let plant = Vector.get(k, o#p#patches)#plant;
            let n = if (plant < 0.04) 0 else 1 + Num.floorInt(plant * 3.6);
            List.map(i -> {
                let base = cellAt(k, o#p);
                ({ x = base#x + 0.9 * (scatter(k, i + 50) - 0.5), y = base#y + 0.9 * (scatter(k, i + 60) - 0.5) }, plant, k, i)
            }, List.range(0, n))
        }, Pond.cells(o#p));
        let stems = List.map(x -> { let (at, plant, k, i) = x; put(o, at, floorAt(o, at, 0.75), Num.tau() * scatter(i, k), 0.55 + 0.75 * plant) }, spots);
        let isWarm = Cal.waterTemperature(o#e#day) > 14.0;
        let floating = List.filter(x -> { let (_, plant, k, i) = x; isWarm and i == 0 and plant > 0.3 and Field.isWet(k, d) and scatter(k, 77) < plant }, spots);
        many(v#figures#weed, stems) :: many(v#figures#pad, List.map(x -> { let (at, plant, k, _) = x; put(o, at, waterY(o) + 0.03, Num.tau() * scatter(k, 9), 0.6 + 0.6 * plant) }, floating)) :: Nil

    // ---- 水の跡 ----

    /// 水の上で起きた跡だけを選ぶ。岸や干した底では、波もしぶきも立たない。
    def marksOf(v: In, o: Place): List[Ripple.Mark] =
        List.filter(m -> m#pond == o#i and Stage.groundAt(Pond.site(o#p), m#at) < waterY(o) - 0.02, v#ripples)

    def rings(v: In, o: Place): List[Scene3d.Instance3d] =
        List.map(m -> Waters.ringOf(m, Stage.toWorld(o#plot, m#at, waterY(o) + 0.03), v#waters), marksOf(v, o))

    /// 飛び散るしぶきと、捕まえた時に水から跳ね上がるザリガニ。
    def splashes(v: In, o: Place): List[Many] =
        let marks = List.map(m -> (seedOf(m), m), marksOf(v, o));
        let height = v#waters#look#splashHeight;
        let drops = List.flatMap(x -> {
            let (seed, m) = x;
            let (n, up) = match m#kind {
                case Ripple.Kind.Wade => (0, 0.0)
                case Ripple.Kind.Dip => (3, 1.7)
                case Ripple.Kind.Put => (5, 2.3)
                case Ripple.Kind.Catch(_) => (6, 2.9)
            };
            List.filterMap(i -> {
                let a = Num.tau() * (Int32.toFloat64(i) + scatter(i, seed)) / Int32.toFloat64(n);
                let rise = up * Num.sqrt(height) * (0.65 + 0.5 * scatter(i, seed + 1));
                let y = rise * m#age - 3.6 * m#age * m#age;
                let r = 0.12 + (0.35 + 0.5 * scatter(i, seed + 2)) * m#age;
                if (y < 0.0 or height <= 0.0) None
                else Some(put(o, { x = m#at#x + r * Num.sin(a), y = m#at#y + r * Num.cos(a) }, waterY(o) + y, a, 0.7 + 0.8 * scatter(i, seed + 3)))
            }, List.range(0, n))
        }, marks);
        let leaps = List.flatMap(x -> {
            let (seed, m) = x;
            let a = m#age / 0.75;
            match m#kind {
                case Ripple.Kind.Catch(n) if a < 1.0 => List.map(i -> {
                    let way = Num.tau() * scatter(i, seed + 5);
                    let at = { x = m#at#x + 0.45 * a * Num.sin(way), y = m#at#y + 0.45 * a * Num.cos(way) };
                    Mat4.trs(Stage.toWorld(o#plot, at, waterY(o) + 1.1 * Num.sin(Num.pi() * a)), Vec3.v3(1.2 - 3.0 * a, way, 0.0), Vec3.v3(0.55, 0.55, 0.55))
                }, List.range(0, Int32.min(3, n)))
                case _ => Nil
            }
        }, marks);
        let wet = Color.mix(Color.rgb(1.9, 2.0, 2.0), Color.rgb(1.7, 1.5, 1.2), o#p#turbidity);
        MultiMesh3d.withColors(_ -> wet, many(v#waters#drop, drops)) :: many(v#figures#adult, leaps) :: Nil

    /// 跡の場所から決まる、散らばり方の番号。
    def seedOf(m: Ripple.Mark): Int32 = Num.floorInt(37.0 * m#at#x + 91.0 * m#at#y)

    // ---- 罠と道具 ----

    def traps(v: In, o: Place): List[Many] =
        if (Water.isDrained(o#e#regime)) Nil
        else {
            let at = Map.toList(o#p#traps) |> List.map(x -> match v#lifted#trap {
                case Some((i, k, hand)) if i == o#i and k == fst(x) => (hand, 0.55, k)
                case _ => (cellAt(fst(x), o#p), 0.0, fst(x))
            });
            // 見回りの仲間がそばに立っている罠は、ゆっくり上げて下ろす
            let lifts = List.filterMap(f -> if (f#role == Role.Elder and f#pond == o#i) Option.map(k -> (k, Folk.lift(v#tune, f)), f#cell) else None, v#folk) |> List.toMap;
            let raised = k -> Map.getWithDefault(k, 0.0, lifts);
            many(v#figures#cage, List.map(x -> { let (p, up, k) = x; put(o, p, (if (up > 0.0) waterY(o) + up else floorAt(o, p, 0.42) + raised(k)), Num.tau() * scatter(k, 3), 1.0) }, at))
                :: many(v#figures#float, List.map(x -> { let (p, up, k) = x; put(o, { x = p#x + 0.3, y = p#y + 0.2 }, waterY(o) + up + 0.03 * Num.sin(v#t * 1.6 + Int32.toFloat64(k)), 0.0, 1.0) }, at)) :: Nil
        }

    /// 囲い（4×3 マス）のまわりの杭と網。
    def fenceOf(v: In, o: Place, plot: List[Int32], up: Float64): List[Many] = match List.head(plot) {
        case None => Nil
        case Some(k) =>
            let c = cellAt(k, o#p);
            let (w, h) = (Int32.toFloat64(Site.plotWidth()), Int32.toFloat64(Site.plotHeight()));
            let along = List.map(i -> (c#x + Int32.toFloat64(i), c#y - 0.5, 0.0), List.range(0, Site.plotWidth()))
                ::: List.map(i -> (c#x + Int32.toFloat64(i), c#y + h - 0.5, 0.0), List.range(0, Site.plotWidth()))
                ::: List.map(i -> (c#x - 0.5, c#y + Int32.toFloat64(i), Num.pi() / 2.0), List.range(0, Site.plotHeight()))
                ::: List.map(i -> (c#x + w - 0.5, c#y + Int32.toFloat64(i), Num.pi() / 2.0), List.range(0, Site.plotHeight()));
            let base = Float64.max(waterY(o), Stage.waterHeight(0.35)) + up;
            let posts = List.map(x -> { let (px, py, yaw) = x; if (yaw == 0.0) ({ x = px - 0.5, y = py }: Vec2.Vec2) else { x = px, y = py + 0.5 } }, along)
                ::: ({ x = c#x + w - 0.5, y = c#y - 0.5 } :: { x = c#x + w - 0.5, y = c#y + h - 0.5 } :: Nil);
            many(v#figures#stake, List.map(p -> put(o, p, base - 0.25, 0.0, 1.0), posts))
                :: many(v#figures#mesh, List.map(x -> { let (px, py, yaw) = x; put(o, { x = px, y = py }, base - 0.2, yaw, 1.0) }, along)) :: Nil
    }

    def tools(v: In, o: Place, d: Field.Day): List[Many] =
        let has = s -> Pond.knows(s, o#e);
        let fence = fenceOf(v, o, o#p#fence, 0.0) ::: (match v#lifted#plot {
            case Some((i, plot)) if i == o#i => fenceOf(v, o, plot, 0.5)
            case _ => Nil
        });
        let bundles = if (Water.isDrained(o#e#regime)) Nil else List.map(k -> { let at = cellAt(k, o#p); put(o, { x = at#x - 0.2, y = at#y - 0.15 }, floorAt(o, at, 0.45), 0.0, 1.0) }, Work.bundleSpots(o#e, o#p));
        let tubs = if (not has(Skill.RefugeTub)) Nil
            else List.map(dx -> { let at = { x = 11.0 + dx, y = 14.6 }; put(o, at, Stage.groundAt(Pond.site(o#p), at), dx, 1.0) }, 0.0 :: 1.3 :: Nil);
        // 巣穴の調査を習得すると、岸の巣穴が見える
        let holes = if (not has(Skill.BurrowSurvey)) Nil
            else Option.flatMap(land -> List.find(x -> fst(x) == Pond.site(o#p), land#burrows), v#land)
                |> Option.map(x -> List.filterMap(k -> if (isDugMost(k, d, o#p)) Vector.get(k, snd(x)) else None, Pond.cells(o#p)))
                |> Option.getWithDefault(Nil);
        // 水を下げている間だけ、池のまわりに波板を立てる
        let isLow = match o#e#regime { case Water.Regime.Full => false case _ => true };
        let boards = if (not has(Skill.SheetFence) or not isLow) Nil else rim(o);
        let canal = if (Pond.site(o#p) == Site.Fringe) channel(v, o) else Nil;
        fence ::: (many(v#figures#bundle, bundles) :: many(v#figures#tub, tubs) :: many(v#figures#hole, holes) :: many(v#figures#board, boards) :: canal)

    /// となりのどのマスよりも、巣穴の多いマスか。掘る目安になる所だけに穴を出す。
    def isDugMost(k: Int32, d: Field.Day, p: Pond): Bool =
        let n = Work.burrowedAt(k, d, p);
        n >= 4.0 and List.forAll(j -> { let m = Work.burrowedAt(j, d, p); m < n or (m == n and j > k) }, Site.tile(k, p#chart)#near)

    def rim(o: Place): List[Mat4.Mat4] =
        let edge = List.filter(k -> Site.tile(k, o#p#chart)#shore == Shore.Natural, Pond.cells(o#p));
        List.flatMap(k -> {
            let t = Site.tile(k, o#p#chart);
            let c = cellAt(k, o#p);
            let isLand = (dx, dy) -> Site.terrainOf(t#x + dx, t#y + dy, o#p#chart) == Site.Terrain.Land;
            let side = (dx, dy, yaw) -> if (isLand(dx, dy)) {
                let at = { x = c#x + 0.62 * Int32.toFloat64(dx), y = c#y + 0.62 * Int32.toFloat64(dy) };
                put(o, at, Stage.groundAt(Pond.site(o#p), at), yaw, 1.0) :: Nil
            } else Nil;
            side(0, -1, 0.0) ::: side(-1, 0, Num.pi() / 2.0) ::: side(1, 0, Num.pi() / 2.0)
        }, edge)

    /// 水路を上るザリガニと、入り口の手前の網。
    def channel(v: In, o: Place): List[Many] =
        let climbing = match o#p#canal {
            case None => Nil
            case Some(way) => List.take(24, way#climbers) |> List.map(c -> {
                let at = Land.ditchAt(Num.lerp(c#was, c#at, v#village#clock));
                Mat4.trs(Vec3.v3(at#x + 0.5 * (scatter(c#id, 1) - 0.5), at#y + 0.02, at#z), Vec3.v3(0.0, 0.3 * Num.sin(v#t * 2.2 + Int32.toFloat64(c#id)), 0.0), Vec3.v3(0.5, 0.5, 0.5))
            })
        };
        let gate = if (Pond.knows(Skill.CanalNet, o#e)) { let at = Land.ditchAt(Canal.netAt()); Mat4.trs(Vec3.v3(at#x, at#y - 0.05, at#z), Vec3.v3(0.0, 0.0, 0.0), Vec3.v3(1.2, 1.1, 1.0)) :: Nil } else Nil;
        many(v#figures#adult, climbing) :: many(v#figures#mesh, gate) :: Nil

    // ---- 人 ----

    def people(v: In, o: Place): List[Many] =
        let me = match v#village#walker {
            case Some(w) if o#i == 0 => { role = Role.Me, id = 1, pond = 0, at = w#at, goal = w#at, heading = w#heading, isMoving = w#isMoving, cell = None, stay = 0.0 } :: Nil
            case _ => Nil
        };
        let here = me ::: List.filter(f -> f#pond == o#i, v#folk);
        let pose = (f: Folk.Person) -> {
            let step = v#t * (if (f#role == Role.Me) 3.5 else 5.0) + Int32.toFloat64(f#id);
            let bob = if (f#isMoving) 0.06 * Float64.abs(Num.sin(step)) else 0.012 * Num.sin(v#t * 2.0 + Int32.toFloat64(f#id));
            let size = if (f#role == Role.Child) 0.8 else 1.08;
            Mat4.trs(Stage.toWorld(o#plot, f#at, floorAt(o, f#at, 0.42) + bob), Vec3.v3(0.0, yawOf(f#heading), if (f#isMoving) 0.07 * Num.sin(step) else 0.0), Vec3.v3(size, size, size))
        };
        let of = role -> List.filter(f -> f#role == role, here);
        let bodies = List.map(role -> many(Map.getWithDefault(role, v#figures#adult, v#figures#people), List.map(pose, of(role))), Role.Me :: Role.Netter :: Role.Digger :: Role.Child :: Role.Elder :: Nil);
        // 手に持つ物。動いていないときは、すくう・掘る動きをくり返す
        let swing = (f: Folk.Person) -> match (f#role, v#village#walker) {
            case (Role.Me, Some(w)) => if (w#sinceSwing < 0.5) Num.sin(w#sinceSwing / 0.5 * Num.pi()) else 0.0
            case _ => if (f#isMoving) 0.0 else 0.5 + 0.5 * Num.sin(v#t * 2.2 + Int32.toFloat64(f#id))
        };
        let hand = (f: Folk.Person) -> {
            let yaw = yawOf(f#heading);
            let p = Stage.toWorld(o#plot, f#at, floorAt(o, f#at, 0.42) + 0.58);
            let s = swing(f);
            Mat4.trs(Vec3.v3(p#x + 0.18 * Num.cos(yaw) + 0.25 * Num.sin(yaw), p#y, p#z - 0.18 * Num.sin(yaw) + 0.25 * Num.cos(yaw)), Vec3.v3(-0.95 + 1.45 * s, yaw + 0.25 - 0.4 * s, 0.0), Vec3.v3(1.0, 1.0, 1.0))
        };
        let hasNet = f -> f#role == Role.Netter or f#role == Role.Child or (f#role == Role.Me and Pond.knows(Skill.DipNetting, o#e));
        bodies ::: (many(v#figures#net, List.map(hand, List.filter(hasNet, here))) :: many(v#figures#spade, List.map(hand, of(Role.Digger))) :: Nil)

    // ---- 在来の生きもの ----

    def natives(v: In, o: Place, d: Field.Day): List[Many] =
        let share = n -> Natives.countOf(n, o#p#natives) / Float64.max(1.0, Natives.target(Pond.room(o#p), n));
        let deep = List.filter(k -> Site.tile(k, o#p#chart)#depth - d#drawdown > 0.25, Pond.cells(o#p)) |> List.toVector;
        let swim = (n, salt, pace) -> if (Vector.isEmpty(deep)) Nil else List.map(i -> {
            let c = cellAt(Vector.get(Num.floorInt(scatter(i / 4, salt) * Int32.toFloat64(Vector.length(deep) - 1)), deep), o#p);
            let a = v#t * pace * (0.7 + 0.5 * scatter(i / 4, salt + 1)) + 0.5 * Int32.toFloat64(Int32.modulo(i, 4)) + Num.tau() * scatter(i / 4, salt + 2);
            let r = 0.45 + 0.12 * Int32.toFloat64(Int32.modulo(i, 4));
            ({ x = c#x + r * Num.sin(a), y = c#y - r * Num.cos(a) }, a + Num.pi() / 2.0)
        }, List.range(0, n));
        let fish = swim(Num.floorInt(Float64.min(1.5, share(Natives.Native.Medaka)) * 28.0 * Num.sqrt(Pond.room(o#p))), 100, 0.45);
        let carp = swim(o#p#carp * 2, 140, 0.22);
        let doy = Cal.doyOf(o#e#day);
        let flying = if (doy < 140 or doy > 290) 0 else Num.floorInt(Float64.min(1.5, share(Natives.Native.Dragonfly)) * 12.0 * Num.sqrt(Pond.room(o#p)));
        let hover = List.map(i -> {
            let c = cellAt(Num.floorInt(scatter(i, 160) * Int32.toFloat64(Site.size(o#p#chart) - 1)), o#p);
            let a = v#t * (0.5 + 0.4 * scatter(i, 161)) + Num.tau() * scatter(i, 162);
            put(o, { x = c#x + 1.5 * Num.sin(a), y = c#y + 0.9 * Num.sin(2.0 * a) }, 1.0 + 0.5 * scatter(i, 163) + 0.12 * Num.sin(3.0 * a), a, 1.0)
        }, List.range(0, flying));
        // サギは、水を下げた冬の浅瀬に来る
        let shallows = List.filter(k -> match Field.footingAt(k, d) { case Footing.Submerged(depth) => depth < 0.3 case Footing.Exposed => false }, Pond.cells(o#p)) |> List.toVector;
        let birds = if (not Water.drawsEgrets(o#e#regime)) Nil
            else List.filterMap(i -> Vector.nth(Int32.modulo((o#e#day / 12 + 1) * (i * 13 + 5), Int32.max(1, Vector.length(shallows))), shallows) |> Option.map(k -> { let at = cellAt(k, o#p); put(o, at, floorAt(o, at, 0.3), Num.tau() * scatter(k, i), 1.15) }), List.range(0, 4));
        many(v#figures#fish, List.map(x -> { let (at, yaw) = x; put(o, at, floorAt(o, at, 0.08) + 0.02, yaw, 0.34) }, fish))
            :: many(v#figures#carp, List.map(x -> { let (at, yaw) = x; put(o, at, floorAt(o, at, 0.1) + 0.02, yaw, 0.95) }, everyOther(carp)))
            :: many(v#figures#dragonfly, hover) :: many(v#figures#egret, birds) :: Nil

    def everyOther(xs: List[a]): List[a] = List.mapWithIndex((i, x) -> (i, x), xs) |> List.filter(p -> Int32.modulo(fst(p), 2) == 0) |> List.map(snd)

    // ---- 重ねる情報 ----

    // WhyNot: MultiMesh3d で置かない。まとめ描きは半透明にならず、下の池が見えなくなる。
    def overlay(v: In, o: Place): List[Scene3d.Instance3d] = match v#tint {
        case None => Nil
        case Some(colorOf) =>
            let y = Float64.max(waterY(o), -0.3) + 0.06;
            List.filterMap(k -> colorOf(o#i, k) |> Option.map(c -> {
                let at = cellAt(k, o#p);
                Scene3d.meshInstance(v#figures#tile, put(o, at, Float64.max(y, Stage.groundAt(Pond.site(o#p), at) + 0.06), 0.0, 1.0)) |> Scene3d.withMaterial(if (v#aim == Some((o#i, k))) v#figures#solid else v#figures#glass) |> Scene3d.withTint(c)
            }), Pond.cells(o#p))
    }
}
