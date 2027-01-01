/// 文字のマス目の地図から作る、段々の地面。段の境目は丸く、草・土・石積みの境目はなだらかにつなぐ。
mod Ground {
    use Shapes.scatter
    use fge::{Color, Mesh3d, Num, Scene3d, ShaderDoc, Texture3d, Vec2, Vec3}
    use fge::ShaderDoc.{Axis3, BinOp, Field, Out, Shade, TexChan, UnOp}

    /// 地図から起こした割合（0〜1）。マスの境目をぼかしてある。floors は「何段目より上か」を段ごとに持つ。
    pub type alias Plan = { cols = Int32, rows = Int32, step = Float64, floors = List[Vector[Float64]], soil = Vector[Float64], stone = Vector[Float64], brook = Vector[Float64] }

    pub type alias Built = { mesh = Mesh3d.Mesh3d, material = Scene3d.Material3d, textures = List[Texture3d.Texture3d] }

    // ---- 地図を読む ----

    /// 地図の左上のマスの角（池の盤の上の点）。
    def corner(): Vec2.Vec2 = { x = -3.0, y = -8.0 }

    pub def planOf(r: GroundDoc.Rec): Plan =
        // 隣のマスとつなぐので、地図が空でも 2 マスは持つ
        let cols = List.foldLeft((n, s) -> Int32.max(n, String.length(s)), 2, r#levels);
        let rows = Int32.max(2, List.length(r#levels));
        let charAt = lines -> { let v = List.toVector(lines); (i, j) -> if (j < Vector.length(v) and i < String.length(Vector.get(j, v))) String.charAt(i, Vector.get(j, v)) else '.' };
        let levelAt = charAt(r#levels);
        let kindAt = charAt(r#kinds);
        let of = f -> blurred(cols, rows, Vector.init(n -> if (f(Int32.modulo(n, cols), n / cols)) 1.0 else 0.0, cols * rows));
        let level = (i, j) -> Char.digit(radix = 10, levelAt(i, j)) |> Option.getWithDefault(0);
        { cols = cols, rows = rows, step = r#stepHeight, floors = List.map(k -> blurred(cols, rows, of((i, j) -> level(i, j) >= k)), List.range(1, 10)) |> List.filter(Vector.exists(x -> x > 0.0)),
          soil = of((i, j) -> kindAt(i, j) == 'd'), stone = of((i, j) -> kindAt(i, j) == 's'), brook = of((i, j) -> kindAt(i, j) == 'w') }

    /// 隣のマスと混ぜて、角を丸める。
    def blurred(cols: Int32, rows: Int32, v: Vector[Float64]): Vector[Float64] =
        let at = (i, j) -> Vector.get(Num.clampInt(0, rows - 1, j) * cols + Num.clampInt(0, cols - 1, i), v);
        Vector.init(n -> {
            let (i, j) = (Int32.modulo(n, cols), n / cols);
            let row = y -> 0.25 * at(i - 1, y) + 0.5 * at(i, y) + 0.25 * at(i + 1, y);
            0.25 * row(j - 1) + 0.5 * row(j) + 0.25 * row(j + 1)
        }, cols * rows)

    /// 盤の上の点での割合。マスの中心の間をつなぐ。
    def sample(at: Vec2.Vec2, v: Vector[Float64], p: Plan): Float64 =
        let x = Num.clamp(0.0, Int32.toFloat64(p#cols) - 1.001, at#x - corner()#x - 0.5);
        let y = Num.clamp(0.0, Int32.toFloat64(p#rows) - 1.001, at#y - corner()#y - 0.5);
        let (i, j) = (Num.floorInt(x), Num.floorInt(y));
        let get = (a, b) -> Vector.get(b * p#cols + a, v);
        let (s, t) = (x - Int32.toFloat64(i), y - Int32.toFloat64(j));
        Num.lerp(Num.lerp(get(i, j), get(i + 1, j), s), Num.lerp(get(i, j + 1), get(i + 1, j + 1), s), t)

    // WhyNot: 段の境目は 1 度のぼかしで済ませない。斜めの境目に、マスの階段が残る。
    /// 段の高さ。段の間は急な斜面でつなぐ。
    pub def riseAt(at: Vec2.Vec2, p: Plan): Float64 =
        List.foldLeft((h, f) -> h + p#step * ease(0.4, 0.6, sample(at, f, p)), 0.0, p#floors) - 0.34 * ease(0.24, 0.5, sample(at, p#brook, p))

    /// 流れの真ん中を、上流から下流へ4 分の 1 マスずつ。流れの無い地図では空。
    pub def courseOf(p: Plan): List[Vec2.Vec2] =
        List.range(0, 4 * p#rows) |> List.filterMap(j -> {
            let y = corner()#y + 0.5 + 0.25 * Int32.toFloat64(j);
            let (sum, way) = List.foldLeft((acc, i) -> {
                let x = corner()#x + 0.5 + Int32.toFloat64(i);
                let w = sample({ x = x, y = y }, p#brook, p);
                (fst(acc) + w, snd(acc) + w * x)
            }, (0.0, 0.0), List.range(0, p#cols));
            if (sum > 0.6) Some({ x = way / sum, y = y }) else None
        })

    /// 木を植えてよい所か。道・流れ・石積みのほかなら、段の斜面にも立つ。
    pub def isOpen(at: Vec2.Vec2, p: Plan): Bool =
        sample(at, p#soil, p) < 0.15 and sample(at, p#brook, p) < 0.05 and sample(at, p#stone, p) < 0.3

    /// 草や茂みを植えてよい、平らな草地か。
    pub def isMeadow(at: Vec2.Vec2, p: Plan): Bool =
        sample(at, p#soil, p) < 0.25 and sample(at, p#brook, p) < 0.1 and List.forAll(f -> { let c = sample(at, f, p); c < 0.3 or c > 0.72 }, p#floors)

    def ease(lo: Float64, hi: Float64, x: Float64): Float64 = let t = Num.clamp01((x - lo) / (hi - lo)); t * t * (3.0 - 2.0 * t)

    // ---- 形 ----

    /// 地面を敷く所。(x0, z0) の角から、step おきに nx × nz マス。
    pub type alias Area = { x0 = Float64, z0 = Float64, step = Float64, nx = Int32, nz = Int32 }

    /// 地図のある池の、土・泥・石の割合。away は岸からの距離。
    pub def weightsOf(at: Vec2.Vec2, away: Float64, p: Plan): Vec3.Vec3 =
        // 0.9 までは湿った泥、その上は流れの底の、水を含んだ暗い土
        Vec3.v3(sample(at, p#soil, p), Float64.max(wetAt(at, away), 4.0 * (sample(at, p#brook, p) - 0.14)), sample(at, p#stone, p))

    /// 土の割合に、林床の濃さを重ねる。林床は、土の割合を負にして伝える（頂点の色に、ほかの空きが無い）。
    pub def littered(floor: Float64, w: Vec3.Vec3): Vec3.Vec3 = Vec3.v3(w#x - floor * (1.0 - Num.clamp01(4.0 * w#x)), w#y, w#z)

    /// 水ぎわの泥の割合。
    pub def wetAt(at: Vec2.Vec2, away: Float64): Float64 = if (at#y < 13.8) 0.85 * (1.0 - ease(0.0, 0.7, away)) else 0.0

    /// spotAt は場面の (x, z) の、高さと、土・泥・石の割合。割合は頂点の色に入れる。
    pub def build(area: Area, spotAt: (Float64, Float64) -> (Float64, Vec3.Vec3)): Built =
        let (x0, z0, step, nx, nz) = (area#x0, area#z0, area#step, area#nx, area#nz);
        let spot = n -> (x0 + step * Int32.toFloat64(Int32.modulo(n, nx + 1)), z0 + step * Int32.toFloat64(n / (nx + 1)));
        let count = (nx + 1) * (nz + 1);
        let (heights, weights) = Vector.init(n -> { let (x, z) = spot(n); spotAt(x, z) }, count) |> Vector.unzip;
        let h = (i, j) -> Vector.get(Num.clampInt(0, nz, j) * (nx + 1) + Num.clampInt(0, nx, i), heights);
        let normals = Vector.init(n -> {
            let (i, j) = (Int32.modulo(n, nx + 1), n / (nx + 1));
            Vec3.normalized(Vec3.v3(h(i - 1, j) - h(i + 1, j), 2.0 * step, h(i, j - 1) - h(i, j + 1)))
        }, count);
        let flat = (f: Int32 -> Vec3.Vec3) -> Vector.init(n -> { let q = f(n / 3); match Int32.modulo(n, 3) { case 0 => q#x case 1 => q#y case _ => q#z } }, count * 3);
        let indices = Vector.init(n -> {
            let quad = n / 6;
            let a = (quad / nx) * (nx + 1) + Int32.modulo(quad, nx);
            match Int32.modulo(n, 6) { case 0 => a case 1 => a + nx + 1 case 2 => a + nx + 2 case 3 => a case 4 => a + nx + 2 case _ => a + 1 }
        }, nx * nz * 6);
        let points = flat(n -> { let (x, z) = spot(n); Vec3.v3(x, Vector.get(n, heights), z) });
        let mesh = Mesh3d.fromArrays({ positions = points, normals = flat(n -> Vector.get(n, normals)), colors = flat(n -> Vector.get(n, weights)), indices = indices, skin = None })
            |> Result.getWithDefault(Mesh3d.fromPolygons(Nil));
        let grain = grainMap();
        { mesh = mesh, material = material(List.head(grain) |> Option.map(Texture3d.name) |> Option.getWithDefault("")), textures = grain }

    // ---- 塗り ----

    /// 草の季節の色を渡した材質。
    pub def materialAt(season: Color, b: Built): Scene3d.Material3d =
        Scene3d.withParamValues(("season_r", season#r) :: ("season_g", season#g) :: ("season_b", season#b) :: Nil, b#material)

    def k(x: Float64): Field = Field.Const(x)
    def add(a: Field, b: Field): Field = Field.Bin({ op = BinOp.Add, a = a, b = b })
    def mul(a: Field, b: Field): Field = Field.Bin({ op = BinOp.Mul, a = a, b = b })
    def invert(a: Field): Field = Field.Un({ op = UnOp.OneMinus, of = a })
    def ref(name: String): Field = Field.Ref(name)
    def rise(lo: Float64, hi: Float64, a: Field): Field = Field.Smoothstep({ lo = lo, hi = hi, of = a })

    /// 草・土・湿った泥・石積みを、頂点の割合と細かな模様で混ぜる。
    def material(grain: String): Scene3d.Material3d =
        let tex = chan -> Field.Sampler({ filter = ShaderDoc.FilterMode.Linear, of = Field.Tex({ name = grain, chan = chan }) });
        let ground = (sx, sz, chan) -> Field.At({ u = mul(Field.World({ axis = Axis3.X }), k(sx)), v = mul(Field.World({ axis = Axis3.Z }), k(sz)), of = tex(chan) });
        let weight = chan -> Field.VertexColor({ chan = chan });
        // 境目を模様で崩す。まっすぐな線や、三角形の形が見えなくなる
        let ragged = (w, lo, hi) -> rise(lo, hi, add(w, mul(add(ref("fine"), k(-0.5)), k(0.34))));
        let shared = ("large", ground(0.045, 0.05, TexChan.R)) :: ("fine", ground(0.21, 0.24, TexChan.G))
            :: ("blade", ground(0.27, 0.62, TexChan.G))
            :: ("wall", Field.Triplanar({ scale = 0.42, sharpness = 4.0, of = tex(TexChan.B) }))
            :: ("steep", rise(0.12, 0.34, invert(Field.Normal({ axis = Axis3.Y }))))
            :: ("soil", mul(ragged(weight(TexChan.R), 0.26, 0.4), invert(ref("steep")))) :: ("mud", ragged(weight(TexChan.G), 0.3, 0.6))
            :: ("litter", ragged(mul(weight(TexChan.R), k(-1.0)), 0.25, 0.85)) :: ("needles", rise(1.15, 1.75, mul(weight(TexChan.R), k(-1.0)))) :: ("brook", rise(0.95, 1.1, weight(TexChan.G)))
            :: ("stone", mul(ragged(add(weight(TexChan.B), mul(add(ref("large"), k(-0.5)), k(0.5))), 0.44, 0.56), rise(0.05, 0.16, invert(Field.Normal({ axis = Axis3.Y }))))) :: Nil;
        let blend = (a, b, by) -> Field.Blend({ a = a, b = b, by = by });
        // 1 つの色の明るい所と暗い所。c は R・G・B のどれか
        let color = (c, season) -> {
            let (shadeG, lightG, dryG, bankG, soilA, soilB, mudA, mudB, stoneA, stoneB, brook, leafA, leafB, needleA, needleB) = c;
            let meadow = mul(blend(blend(k(shadeG), k(lightG), rise(0.25, 0.75, ref("large"))), k(dryG), mul(rise(0.55, 0.85, ref("fine")), k(0.45))), add(k(0.84), mul(ref("blade"), k(0.32))));
            let grass = mul(blend(meadow, mul(k(bankG), add(k(0.78), mul(ref("blade"), k(0.5)))), mul(ref("steep"), k(0.8))), season);
            let fallen = mul(mul(blend(k(leafA), k(leafB), ref("fine")), season), add(k(0.8), mul(ref("blade"), k(0.4))));
            let needles = mul(blend(k(needleA), k(needleB), ref("fine")), add(k(0.8), mul(ref("large"), k(0.4))));
            let earth = mul(blend(k(soilA), k(soilB), ref("large")), add(k(0.8), mul(ref("fine"), k(0.4))));
            let wet = mul(blend(k(mudA), k(mudB), ref("large")), add(k(0.84), mul(ref("fine"), k(0.32))));
            let rock = mul(blend(k(stoneA), k(stoneB), ref("wall")), add(k(0.85), mul(ref("fine"), k(0.3))));
            blend(blend(blend(blend(grass, blend(fallen, needles, ref("needles")), mul(ref("litter"), k(0.8))), earth, ref("soil")), rock, ref("stone")), blend(wet, mul(k(brook), add(k(0.75), mul(ref("fine"), k(0.5)))), ref("brook")), ref("mud"))
        };
        let shade = Shade.Rgb({ r = color((0.40, 0.56, 0.68, 0.36, 0.64, 0.74, 0.46, 0.55, 0.24, 0.70, 0.43, 0.31, 0.45, 0.28, 0.40), Field.Param({ name = "season_r" })),
                                g = color((0.56, 0.69, 0.70, 0.49, 0.53, 0.62, 0.38, 0.45, 0.22, 0.66, 0.37, 0.40, 0.49, 0.28, 0.37), Field.Param({ name = "season_g" })),
                                b = color((0.27, 0.35, 0.42, 0.25, 0.37, 0.45, 0.26, 0.32, 0.15, 0.54, 0.26, 0.19, 0.25, 0.17, 0.21), Field.Param({ name = "season_b" })) });
        Scene3d.material({ name = "ground", cycleRate = 0.0, bindings = shared, out = Out.Fill({ shade = shade, alpha = k(1.0) }) }) |> Scene3d.withMetallicRoughness(0.0, 0.95)

    // ---- 模様 ----

    /// つなぎ目の出ない模様 1 枚。R は大きなむら、G は細かなざらつき、B は石の並び（目地が 0）。
    def grainMap(): List[Texture3d.Texture3d] =
        let n = 256;
        let wide = cloud(n, 4 :: 8 :: 16 :: Nil, 3);
        let fine = cloud(n, 16 :: 32 :: 64 :: 128 :: Nil, 5);
        let wall = stones(n);
        let byte = x -> Num.clampInt(0, 255, Num.roundInt(255.0 * x));
        let pixels = Vector.init(i ->
            Int32.bitwiseOr(Int32.leftShift(255, 24), Int32.bitwiseOr(Int32.leftShift(byte(Vector.get(i, wide)), 16), Int32.bitwiseOr(Int32.leftShift(byte(Vector.get(i, fine)), 8), byte(Vector.get(i, wall))))),
            n * n);
        Result.toOption(Texture3d.fromArgb(n, n, pixels)) |> Option.toList

    /// 格子の数ごとの乱数をなめらかにつないで、細かい物ほど弱く重ねる。
    def cloud(n: Int32, periods: List[Int32], seed: Int32): Vector[Float64] =
        let layers = List.mapWithIndex((i, p) -> (p, Vector.init(q -> scatter(Int32.modulo(q, p) + 17 * seed, q / p + 31 * p), p * p), 1.0 / (1.0 + 0.7 * Int32.toFloat64(i))), periods);
        let total = List.foldLeft((s, l) -> { let (_, _, a) = l; s + a }, 0.0, layers);
        Vector.init(i -> {
            let (x, y) = (Int32.modulo(i, n), i / n);
            let sum = List.foldLeft((s, l) -> {
                let (p, v, a) = l;
                let cell = n / p;
                let (cx, cy) = (x / cell, y / cell);
                let (fx, fy) = (ease(0.0, 1.0, Int32.toFloat64(x - cx * cell) / Int32.toFloat64(cell)), ease(0.0, 1.0, Int32.toFloat64(y - cy * cell) / Int32.toFloat64(cell)));
                let get = (a1, b1) -> Vector.get(Int32.modulo(b1, p) * p + Int32.modulo(a1, p), v);
                s + a * Num.lerp(Num.lerp(get(cx, cy), get(cx + 1, cy), fx), Num.lerp(get(cx, cy + 1), get(cx + 1, cy + 1), fx), fy)
            }, 0.0, layers);
            // 重ねると真ん中に寄るので、広げ直す
            Num.clamp01(0.5 + 1.7 * (sum / total - 0.5))
        }, n * n)

    /// 大きさのそろわない石の並び。目地で 0、石の上では石ごとの明るさ。
    def stones(n: Int32): Vector[Float64] =
        let (across, up) = (5, 7);
        // 石の中心（自分のマスからのずれ）と明るさは、先に石の数だけ決めておく
        let seeds = Vector.init(q -> {
            let (i, j) = (Int32.modulo(q, across), q / across);
            (0.5 * Int32.toFloat64(Int32.modulo(j, 2)) + 0.25 + 0.5 * scatter(i, j), 0.3 + 0.4 * scatter(j, i + 9), scatter(i + 3, j + 5))
        }, across * up);
        Vector.init(at -> {
            let x = Int32.toFloat64(Int32.modulo(at, n) * across) / Int32.toFloat64(n);
            let y = Int32.toFloat64((at / n) * up) / Int32.toFloat64(n);
            let (i, j) = (Num.floorInt(x), Num.floorInt(y));
            // 近い 2 つの石までの距離（2 乗）と、いちばん近い石の明るさ
            def nearest(c: Int32, a: Float64, b: Float64, tone: Float64): Float64 =
                if (c == 9) ease(0.03, 0.14, Num.sqrt(b) - Num.sqrt(a)) * (0.55 + 0.45 * tone)
                else {
                    let (di, dj) = (Int32.modulo(c, 3) - 1, c / 3 - 1);
                    let (sx, sy, t) = Vector.get(Int32.modulo(j + dj, up) * across + Int32.modulo(i + di, across), seeds);
                    let (dx, dy) = (Int32.toFloat64(i + di) + sx - x, Int32.toFloat64(j + dj) + sy - y);
                    let d = dx * dx + 1.3 * dy * dy;
                    if (d < a) nearest(c + 1, d, a, t) else nearest(c + 1, a, Float64.min(b, d), tone)
                };
            nearest(0, 99.0, 99.0, 0.0)
        }, n * n)
}
