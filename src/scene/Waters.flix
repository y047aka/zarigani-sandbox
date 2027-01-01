/// 池の水面の形と材質。材質は 1 つだけ作り、濁りと空の色は置く時に数で渡す。
mod Waters {
    use Site.Site
    use fge::{Color, Mat4, Mesh3d, Num, Scene3d, ShaderDoc, Texture3d, Vec2, Vec3}
    use fge::ShaderDoc.{Axis3, BinOp, Field, Out, Shade, TexChan, UnOp}

    pub type alias Built = { ripple = List[Texture3d.Texture3d], look = WaterDoc.Rec, material = Scene3d.Material3d, ring = Scene3d.Material3d, brook = Scene3d.Material3d, patch = Mesh3d.Mesh3d, drop = Mesh3d.Mesh3d, sheets = Map[Site, Mesh3d.Mesh3d] }

    pub def build(look: WaterDoc.Doc): Built =
        let ripple = rippleMap();
        { ripple = ripple, look = WaterDoc.rec(look), material = materialOf(WaterDoc.rec(look), nameOf(ripple), Course.Still), ring = ringMaterial(), brook = materialOf(WaterDoc.rec(look), nameOf(ripple), Course.Down), patch = patch(), drop = Mesh3d.fromPolygons(Shapes.ball(4, Vec3.v3(0.045, 0.065, 0.045), Color.rgb(1.0, 1.0, 1.0))),
          sheets = Map#{Site.Terrace => sheet(Site.Terrace, 7.0, 16.0, 2.6), Site.Valley => sheet(Site.Valley, 0.0, 20.6, -11.0),
                        Site.Fringe => sheet(Site.Fringe, 6.0, 16.6, 0.0), Site.Lake => sheet(Site.Lake, 2.4, 23.4, -8.8)} }

    /// 材質だけを look から作り直す。
    pub def painted(look: WaterDoc.Doc, w: Built): Built =
        { look = WaterDoc.rec(look), material = materialOf(WaterDoc.rec(look), nameOf(w#ripple), Course.Still), brook = materialOf(WaterDoc.rec(look), nameOf(w#ripple), Course.Down) | w }

    def nameOf(ripple: List[Texture3d.Texture3d]): String = List.head(ripple) |> Option.map(Texture3d.name) |> Option.getWithDefault("")

    /// 濁りと空の色を渡した水。
    pub def materialAt(turbidity: Float64, sky: Color, w: Built): Scene3d.Material3d = filled(turbidity, sky, w, w#material)

    // WhyNot: 池と同じ濁りにしない。濁るのはザリガニが底を荒らす池の中で、上流から来る水は少し澄んでいる。
    /// 池へ注ぐ流れの水。
    pub def brookAt(turbidity: Float64, sky: Color, w: Built): Scene3d.Material3d = filled(0.8 * turbidity, sky, w, w#brook)

    def filled(turbidity: Float64, sky: Color, w: Built, m: Scene3d.Material3d): Scene3d.Material3d =
        let l = w#look;
        let murk = Num.clamp01(turbidity);
        // 見つけやすさの計算と同じ透明度を使う。計算で見えにくい池は、絵でも底と生きものが見えない。
        let fade = l#loss / (Water.transparency(murk) / 100.0 * Stage.steep());
        let lost = Color.mix(l#clearLoss, l#murkyLoss, murk);
        let rgb = (name, c: Color) -> (name + "_r", c#r) :: (name + "_g", c#g) :: (name + "_b", c#b) :: Nil;
        Scene3d.withParamValues(("murk", murk) :: rgb("lost", { r = fade * lost#r, g = fade * lost#g, b = fade * lost#b })
            ::: rgb("body", bodyOf(l, murk)) ::: rgb("tint", Color.mix(l#clearTint, l#murkyTint, murk))
            ::: rgb("foam", Color.mix(l#clearFoam, l#murkyFoam, murk)) ::: rgb("sky", sky), m)

    // WhyNot: 澄んだ色と泥の色を直に混ぜない。濁りが取れていく途中が、ただ暗くなるだけに見える。
    /// 底の透ける暗い緑から、藻の緑を通って、泥の茶へ。
    def bodyOf(l: WaterDoc.Rec, murk: Float64): Color =
        let green = 0.35;
        if (murk < green) Color.mix(l#clearBody, l#algaeBody, murk / green) else Color.mix(l#algaeBody, l#murkyBody, Num.clamp01((murk - green) / 0.35))

    // ---- 人や網が立てる波 ----

    /// 広がりきるまでの半径（マス）。
    def reachOf(kind: Ripple.Kind): Float64 = match kind {
        case Ripple.Kind.Wade => 0.75
        case Ripple.Kind.Dip => 0.95
        case Ripple.Kind.Put => 1.2
        case Ripple.Kind.Catch(n) => Float64.min(1.7, 1.2 + 0.05 * Int32.toFloat64(n))
    }

    def powerOf(kind: Ripple.Kind): Float64 = match kind {
        case Ripple.Kind.Wade => 0.45
        case Ripple.Kind.Dip => 0.8
        case _ => 1.0
    }

    /// at（水面の点）から広がる輪。
    pub def ringOf(m: Ripple.Mark, at: Vec3.Vec3, w: Built): Scene3d.Instance3d =
        let a = Num.clamp01(m#age / Ripple.life(m#kind));
        let reach = reachOf(m#kind) * w#look#ringSize;
        let burst = match m#kind {
            case Ripple.Kind.Wade => 0.0
            case _ => Float64.max(0.0, 1.0 - 4.0 * a)
        };
        Scene3d.meshInstance(w#patch, Mat4.trs(at, Vec3.zero(), Vec3.v3(reach, 1.0, reach)))
            |> Scene3d.withMaterial(Scene3d.withParamValues(("front", 0.1 + 0.8 * Num.sqrt(a)) :: ("power", w#look#ringStrength * powerOf(m#kind) * (1.0 - a)) :: ("burst", w#look#ringStrength * burst) :: Nil, w#ring))
            |> Scene3d.withInstanceCastShadows(false)

    /// 輪を描く、水面と平らな 1 枚の板。
    def patch(): Mesh3d.Mesh3d =
        let up = Color.rgb(1.0, 1.0, 1.0);
        let at = (x, z) -> Vec3.v3(x, 0.0, z);
        let uv = (x, y) -> ({ x = x, y = y }: Vec2.Vec2);
        let points = at(-1.0, -1.0) :: at(-1.0, 1.0) :: at(1.0, 1.0) :: at(1.0, -1.0) :: Nil;
        Mesh3d.fromTexturedPolygons({ points = points, uvs = uv(0.0, 0.0) :: uv(0.0, 1.0) :: uv(1.0, 1.0) :: uv(1.0, 0.0) :: Nil, color = up } :: Nil)
            |> Result.getWithDefault(Mesh3d.fromPolygons({ points = points, color = up } :: Nil))

    /// 明るい山と暗い谷を並べた、二重の輪。真ん中には、入った時だけ白いあわを出す。
    def ringMaterial(): Scene3d.Material3d =
        let far = mul(Field.Radial({ cx = 0.5, cy = 0.5 }), k(2.0));
        let band = (behind, wide) -> invert(rise(0.0, wide, Field.Un({ op = UnOp.Abs, of = add(far, mul(add(param("front"), k(0.0 - behind)), k(-1.0))) })));
        let shared = ("light", Field.Bin({ op = BinOp.Max, a = band(0.0, 0.07), b = mul(band(0.24, 0.06), k(0.6)) }))
            :: ("dark", mul(Field.Bin({ op = BinOp.Max, a = band(0.09, 0.08), b = mul(band(0.32, 0.07), k(0.6)) }), k(0.45)))
            :: ("foam", mul(mul(invert(rise(0.05, 0.42, far)), k(0.7)), param("burst"))) :: Nil;
        let edge = invert(rise(0.85, 1.0, far));
        let shade = Field.Un({ op = UnOp.Sat, of = Field.Bin({ op = BinOp.Div, a = add(Field.Ref("light"), Field.Ref("foam")), b = add(add(Field.Ref("light"), Field.Ref("foam")), add(Field.Ref("dark"), k(0.001))) }) });
        let tone = (lo, hi) -> Field.Blend({ a = k(lo), b = k(hi), by = shade });
        let alpha = Field.Un({ op = UnOp.Sat, of = mul(edge, add(mul(param("power"), add(Field.Ref("light"), Field.Ref("dark"))), Field.Ref("foam"))) });
        Scene3d.material({ name = "ring", cycleRate = 0.0, bindings = shared, out = Out.Fill({ shade = Shade.Rgb({ r = tone(0.12, 0.86), g = tone(0.13, 0.93), b = tone(0.10, 0.95) }), alpha = alpha }) })
            |> Scene3d.withAlphaBlend(true)

    // ---- 材質 ----

    def k(x: Float64): Field = Field.Const(x)
    def add(a: Field, b: Field): Field = Field.Bin({ op = BinOp.Add, a = a, b = b })
    def mul(a: Field, b: Field): Field = Field.Bin({ op = BinOp.Mul, a = a, b = b })
    def invert(a: Field): Field = Field.Un({ op = UnOp.OneMinus, of = a })
    def param(name: String): Field = Field.Param({ name = name })
    def pow(a: Field, p: Float64): Field = Field.Pow({ of = a, p = p })
    def rise(lo: Float64, hi: Float64, a: Field): Field = Field.Smoothstep({ lo = lo, hi = hi, of = a })

    type alias Flow = { size = Float64, strength = Float64, move = Vec2.Vec2 }

    def layerOf(f: Flow): Scene3d.NormalLayer =
        { strength = f#strength, tiling = span() / f#size, scroll = Vec2.v2(f#move#x / f#size, f#move#y / f#size) }

    /// 流れる波の絵を、地面の座標で読む。stretch は横への引き伸ばし。
    def readFlow(ripple: String, stretch: Float64, f: Flow): Field =
        let along = (axis, speed, size) -> Field.Time({ scale = speed / size, offset = mul(Field.World({ axis = axis }), k(1.0 / size)) });
        Field.At({ u = along(Axis3.X, f#move#x, stretch * f#size), v = along(Axis3.Z, f#move#y, f#size), of = Field.Sampler({ filter = ShaderDoc.FilterMode.Linear, of = Field.Tex({ name = ripple, chan = TexChan.R }) }) })

    // WhyNot: Water3d.material を使わない。色と濁りが式の中の定数になり、濁りの段の数だけシェーダーができて、池が濁るたびに画面が引っかかる。
    /// 池の水は風でゆれ、流れの水は下流（場面の -z）へ進む。
    enum Course with Eq { case Still case Down }

    /// 澄んだ水から泥で濁った水まで、1 つで描く材質。流れの波は、細かくして流れの向きへ伸ばす。
    def materialOf(l: WaterDoc.Rec, ripple: String, course: Course): Scene3d.Material3d =
        let isBrook = course == Course.Down;
        let small = if (isBrook) 0.55 else 1.0;
        let wide = if (isBrook) 0.22 else 1.0;
        let broad = { size = small * l#rippleSize, strength = l#rippleStrength, move = if (isBrook) Vec2.v2(0.0, l#brookSpeed) else Vec2.v2(0.8 * l#rippleSpeed, 0.6 * l#rippleSpeed) };
        let fine = { size = small * l#fineSize, strength = l#fineStrength, move = if (isBrook) Vec2.v2(0.0, 1.4 * l#brookSpeed) else Vec2.v2(-0.7 * l#fineSpeed, 0.71 * l#fineSpeed) };
        // 向きの違う 2 つの波が打ち消し合う細い線。底では光の網に、水面では光の筋に見える
        let lines = (width, stretch, one, two) -> pow(invert(rise(0.0, width, Field.Un({ op = UnOp.Abs, of = add(add(readFlow(ripple, stretch, one), readFlow(ripple, stretch, two)), k(-1.0)) }))), 2.0);
        let bedWave = Field.Un({ op = UnOp.Abs, of = add(add(readFlow(ripple, 1.0, { size = l#webSize, strength = 0.0, move = Vec2.v2(0.12, 0.05) }), readFlow(ripple, 1.0, { size = 1.37 * l#webSize, strength = 0.0, move = Vec2.v2(-0.09, 0.08) })), k(-1.0)) });
        // 光の網は、細く明るい筋のまわりに、淡いにじみを持つ
        let band = width -> pow(invert(rise(0.0, width, Field.Ref("wave"))), 2.0);
        // 日の差し込む所。ゆっくり動いて、網が集まっては消える
        let pool = rise(0.38, 0.66, readFlow(ripple, 1.0, { size = l#poolSize, strength = 0.0, move = Vec2.v2(0.35, -0.22) }));
        // 網の筋を所々で切り、明るい所を走らせる。つながったままだと、水面にかいた線に見える
        let twinkle = rise(0.42, 0.68, readFlow(ripple, 1.0, { size = 0.9 * l#webSize, strength = 0.0, move = Vec2.v2(-0.3, -0.26) }));
        let silt = Field.Shift({ dx = Field.Time({ scale = 0.05, offset = k(0.0) }), dy = Field.Time({ scale = 0.02, offset = k(0.0) }), of = Field.Fbm({ octaves = 3, scale = 0.4, seed = 11 }) });
        let depth = Field.SceneDepthDifference({ vertical = true });
        let keep = c -> Field.Bin({ op = BinOp.PowPositive, a = k(0.36788), b = mul(Field.Ref("thick"), param("lost_" + c)) });
        let shared = ("cloud", mul(add(ShaderDoc.atWorld((Axis3.X, Axis3.Z), silt), k(-0.5)), mul(k(2.0 * l#cloud), param("murk"))))
            :: ("thick", mul(Field.SceneDepthDifference({ vertical = false }), add(k(1.0), Field.Ref("cloud"))))
            :: ("keep_r", keep("r")) :: ("keep_g", keep("g")) :: ("keep_b", keep("b"))
            :: ("rim", mul(invert(rise(0.0, Float64.max(0.001, l#foamWidth * Stage.steep()), depth)), k(if (l#foamWidth > 0.0) 0.45 else 0.0)))
            // 浅い岸では網がつぶれ、深い底には光が届かない
            :: ("wave", bedWave)
            :: ("sun", mul(mul(rise(0.05, 0.5, depth), pow(invert(param("murk")), 3.0)), add(k(0.12), mul(k(1.2), pool))))
            :: ("web", mul(mul(add(mul(mul(band(0.07), k(1.6)), twinkle), mul(k(0.5), band(0.45))), k(l#web)), Field.Ref("sun")))
            // WhyNot: 照り返しを太陽の反射に任せない。太陽がカメラの後ろにあり、反射した光が目に届かない。
            // さざ波の斜面が空を映す。遠くの水面のように横長の帯にして、その中だけに光の筋を走らせる
            :: ("sheen", mul(rise(0.5, 0.72, mul(add(readFlow(ripple, 3.0 * wide, { size = 1.6 * l#rippleSize | broad }), readFlow(ripple, 2.2 * wide, { size = 2.0 * l#fineSize | fine })), k(0.5))),
                             add(k(l#sheen), mul(mul(k(l#glint), invert(mul(param("murk"), k(0.6)))), lines(0.09, 4.0 * wide, broad, fine))))) :: Nil;
        // 泥の色は深いほど濃くなる。明るさの割合なので、画面の値へは 1/2.2 乗で直す
        let lit = c -> Field.Blend({ a = mul(mul(param("body_" + c), add(k(1.0), mul(Field.Ref("cloud"), k(0.25)))), pow(invert(Field.Ref("keep_" + c)), 0.4545)), b = param("foam_" + c), by = Field.Ref("rim") });
        let seen = (c, chan) -> {
            let bed = pow(mul(Field.SceneColor({ chan = chan, refraction = l#refraction, dx = k(0.0), dy = k(0.0) }), param("tint_" + c)), 2.2);
            let through = mul(mul(bed, mul(Field.Ref("keep_" + c), invert(Field.Ref("rim")))), add(k(1.0), Field.Ref("web")));
            // 深い所は底が見えないので、水そのものに差した光として足す
            // WhyNot: 白い光を足さない。水面の照り返しに見える。水そのものの色を明るくして足す。
            let glow = mul(mul(add(param("body_" + c), mul(param("foam_" + c), k(0.12))), k(l#shaft)), mul(add(Field.Ref("web"), mul(k(0.6), Field.Ref("sun"))), invert(Field.Ref("keep_" + c))));
            pow(add(add(through, glow), mul(pow(param("sky_" + c), 2.2), Field.Ref("sheen"))), 0.4545)
        };
        Scene3d.material({ name = if (isBrook) "brook" else "pond", cycleRate = 0.0, bindings = shared, out = Out.Fill({ shade = Shade.Rgb({ r = lit("r"), g = lit("g"), b = lit("b") }), alpha = k(1.0) }) })
            |> Scene3d.withEmission(Shade.Rgb({ r = seen("r", TexChan.R), g = seen("g", TexChan.G), b = seen("b", TexChan.B) }))
            |> Scene3d.withMetallicRoughness(0.0, l#roughness)
            |> Scene3d.withNormalLayers(ripple, layerOf(broad), Some(layerOf(fine)))
            // WhyNot: 画面の映り込み（ScreenSpace）を使わない。見下ろすカメラではほとんど映らず、岸の木を拾って斑点になり、描く負荷だけが増える。
            |> Scene3d.withWaves({ direction = Vec2.v2(0.6, 0.8) | Scene3d.waves(l#swellLength, l#swellHeight) })

    /// さざ波の模様 1 枚が池の上で占める幅の、もとになる長さ。
    def span(): Float64 = 40.0

    // WhyNot: 波の数を減らさない。2、3 本だと、同じ山が並んで格子に見える。
    /// つなぎ目の出ない、さざ波の法線の絵。向きと細かさの違う波を重ねる。
    def rippleMap(): List[Texture3d.Texture3d] =
        let n = 128;
        let waves = (2, 0, 1.14) :: (-2, 2, 0.71) :: (0, -3, 0.66) :: (2, 2, 0.71) :: (-3, -1, 0.61) :: (3, -2, 0.51) :: (-1, 4, 0.43) :: (-2, -4, 0.38) :: (5, 2, 0.3) :: (-5, 2, 0.3) :: (2, -5, 0.3) :: (2, 6, 0.24) :: (-6, -3, 0.22) :: (7, -1, 0.21) :: (-4, 6, 0.2) :: (-1, -8, 0.17) :: (6, 5, 0.18) :: (-9, 0, 0.15) :: (7, -7, 0.13) :: (0, 10, 0.13) :: Nil;
        let sines = Vector.init(i -> Num.sin(Num.tau() * Int32.toFloat64(i) / Int32.toFloat64(n)), n);
        let heights = Vector.init(i -> List.foldLeft((sum, w) -> {
            let (a, b, high) = w;
            sum + high * Vector.get(Int32.modulo(a * Int32.modulo(i, n) + b * (i / n) + 37 * a * b + 11 * a, n), sines)
        }, 0.0, waves), n * n);
        Result.toOption(Texture3d.normalFromHeights(n, n, heights)) |> Option.toList

    /// 場面の点での、さざ波の模様の座標。
    pub def uvAt(q: Vec3.Vec3): Vec2.Vec2 = { x = q#x / span(), y = q#z / span() }

    /// 盤の上の、波で揺れる格子の板。岸より外は地面の下に隠れる。
    def sheet(site: Site, x0: Float64, x1: Float64, y0: Float64): Mesh3d.Mesh3d =
        let p = Stage.plotOf(site);
        let at = (x, y) -> Stage.toWorld({ lift = 0.0 | p }, { x = x, y = y }, 0.0);
        let y1 = 13.75;
        let (nx, ny) = (Num.roundInt((x1 - x0) / 0.5), Num.roundInt((y1 - y0) / 0.5));
        let corner = (i, j) -> at(Num.lerp(x0, x1, Int32.toFloat64(i) / Int32.toFloat64(nx)), Num.lerp(y0, y1, Int32.toFloat64(j) / Int32.toFloat64(ny)));
        let white = Color.rgb(1.0, 1.0, 1.0);
        let faces = List.flatMap(j -> List.map(i -> corner(i, j) :: corner(i + 1, j) :: corner(i + 1, j + 1) :: corner(i, j + 1) :: Nil, List.range(0, nx)), List.range(0, ny));
        match Mesh3d.fromTexturedPolygons(List.map(pts -> { points = pts, uvs = List.map(uvAt, pts), color = white }, faces)) {
            case Ok(m) => m
            case Err(_) => Mesh3d.fromPolygons(List.map(pts -> { points = pts, color = white }, faces))
        }
}
