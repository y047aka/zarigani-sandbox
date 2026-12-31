/// 池の水面の形と材質。材質は 1 つだけ作り、濁りと空の色は置く時に数で渡す。
mod Waters {
    use Site.Site
    use fge::{Color, Mesh3d, Num, Scene3d, ShaderDoc, Texture3d, Vec2, Vec3}
    use fge::ShaderDoc.{Axis3, BinOp, Field, Out, Shade, TexChan, UnOp}

    pub type alias Built = { ripple = List[Texture3d.Texture3d], look = WaterDoc.Rec, material = Scene3d.Material3d, sheets = Map[Site, Mesh3d.Mesh3d] }

    pub def build(look: WaterDoc.Doc): Built =
        let ripple = rippleMap();
        { ripple = ripple, look = WaterDoc.rec(look), material = materialOf(WaterDoc.rec(look), nameOf(ripple)),
          sheets = Map#{Site.Terrace => sheet(Site.Terrace, 6.0, 17.0, 7.6), Site.Valley => sheet(Site.Valley, -1.0, 24.0, -0.8),
                        Site.Fringe => sheet(Site.Fringe, 4.6, 18.4, 6.4), Site.Lake => sheet(Site.Lake, -1.0, 24.0, -0.8)} }

    /// 材質だけを look から作り直す。
    pub def painted(look: WaterDoc.Doc, w: Built): Built =
        { look = WaterDoc.rec(look), material = materialOf(WaterDoc.rec(look), nameOf(w#ripple)) | w }

    def nameOf(ripple: List[Texture3d.Texture3d]): String = List.head(ripple) |> Option.map(Texture3d.name) |> Option.getWithDefault("")

    /// 濁りと空の色を渡した水。
    pub def materialAt(turbidity: Float64, sky: Color, w: Built): Scene3d.Material3d =
        let l = w#look;
        let murk = Num.clamp01(turbidity);
        // 見つけやすさの計算と同じ透明度を使う。計算で見えにくい池は、絵でも底と生きものが見えない。
        let fade = l#loss / (Water.transparency(murk) / 100.0 * Stage.steep());
        let lost = Color.mix(l#clearLoss, l#murkyLoss, murk);
        let rgb = (name, c: Color) -> (name + "_r", c#r) :: (name + "_g", c#g) :: (name + "_b", c#b) :: Nil;
        Scene3d.withParamValues(("murk", murk) :: rgb("lost", { r = fade * lost#r, g = fade * lost#g, b = fade * lost#b })
            ::: rgb("body", bodyOf(l, murk)) ::: rgb("tint", Color.mix(l#clearTint, l#murkyTint, murk))
            ::: rgb("foam", Color.mix(l#clearFoam, l#murkyFoam, murk)) ::: rgb("sky", sky), w#material)

    // WhyNot: 澄んだ色と泥の色を直に混ぜない。青緑と茶の間は灰色になり、池が死んで見える。
    /// 澄んだ青緑から、藻の緑を通って、泥の茶へ。
    def bodyOf(l: WaterDoc.Rec, murk: Float64): Color =
        let green = 0.35;
        if (murk < green) Color.mix(l#clearBody, l#algaeBody, murk / green) else Color.mix(l#algaeBody, l#murkyBody, Num.clamp01((murk - green) / 0.35))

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
    /// 澄んだ水から泥で濁った水まで、1 つで描く材質。
    def materialOf(l: WaterDoc.Rec, ripple: String): Scene3d.Material3d =
        let broad = { size = l#rippleSize, strength = l#rippleStrength, move = Vec2.v2(0.8 * l#rippleSpeed, 0.6 * l#rippleSpeed) };
        let fine = { size = l#fineSize, strength = l#fineStrength, move = Vec2.v2(-0.7 * l#fineSpeed, 0.71 * l#fineSpeed) };
        // 向きの違う 2 つの波が打ち消し合う細い線。底では光の網に、水面では光の筋に見える
        let lines = (wide, stretch, one, two) -> pow(invert(rise(0.0, wide, Field.Un({ op = UnOp.Abs, of = add(add(readFlow(ripple, stretch, one), readFlow(ripple, stretch, two)), k(-1.0)) }))), 2.0);
        let web = lines(0.07, 1.0, { size = l#webSize, strength = 0.0, move = Vec2.v2(0.12, 0.05) }, { size = 1.37 * l#webSize, strength = 0.0, move = Vec2.v2(-0.09, 0.08) });
        let silt = Field.Shift({ dx = Field.Time({ scale = 0.05, offset = k(0.0) }), dy = Field.Time({ scale = 0.02, offset = k(0.0) }), of = Field.Fbm({ octaves = 3, scale = 0.4, seed = 11 }) });
        let depth = Field.SceneDepthDifference({ vertical = true });
        let keep = c -> Field.Bin({ op = BinOp.PowPositive, a = k(0.36788), b = mul(Field.Ref("thick"), param("lost_" + c)) });
        let shared = ("cloud", mul(add(ShaderDoc.atWorld((Axis3.X, Axis3.Z), silt), k(-0.5)), mul(k(2.0 * l#cloud), param("murk"))))
            :: ("thick", mul(Field.SceneDepthDifference({ vertical = false }), add(k(1.0), Field.Ref("cloud"))))
            :: ("keep_r", keep("r")) :: ("keep_g", keep("g")) :: ("keep_b", keep("b"))
            :: ("rim", mul(invert(rise(0.0, Float64.max(0.001, l#foamWidth * Stage.steep()), depth)), k(if (l#foamWidth > 0.0) 0.45 else 0.0)))
            // 浅い岸では網がつぶれ、深い底には光が届かない
            :: ("web", mul(mul(web, k(l#web)), mul(rise(0.05, 0.5, depth), pow(invert(param("murk")), 2.0))))
            // WhyNot: 照り返しを太陽の反射に任せない。太陽がカメラの後ろにあり、反射した光が目に届かない。
            // さざ波の斜面が空を映す。遠くの水面のように横長の帯にして、その中だけに光の筋を走らせる
            :: ("sheen", mul(rise(0.5, 0.72, mul(add(readFlow(ripple, 3.0, { size = 1.6 * l#rippleSize | broad }), readFlow(ripple, 2.2, { size = 2.0 * l#fineSize | fine })), k(0.5))),
                             add(k(l#sheen), mul(mul(k(l#glint), invert(mul(param("murk"), k(0.6)))), lines(0.09, 4.0, broad, fine))))) :: Nil;
        // 泥の色は深いほど濃くなる。明るさの割合なので、画面の値へは 1/2.2 乗で直す
        let lit = c -> Field.Blend({ a = mul(mul(param("body_" + c), add(k(1.0), mul(Field.Ref("cloud"), k(0.25)))), pow(invert(Field.Ref("keep_" + c)), 0.4545)), b = param("foam_" + c), by = Field.Ref("rim") });
        let seen = (c, chan) -> {
            let bed = pow(mul(Field.SceneColor({ chan = chan, refraction = l#refraction, dx = k(0.0), dy = k(0.0) }), param("tint_" + c)), 2.2);
            let through = mul(mul(bed, mul(Field.Ref("keep_" + c), invert(Field.Ref("rim")))), add(k(1.0), Field.Ref("web")));
            pow(add(through, mul(pow(param("sky_" + c), 2.2), Field.Ref("sheen"))), 0.4545)
        };
        Scene3d.material({ name = "pond", cycleRate = 0.0, bindings = shared, out = Out.Fill({ shade = Shade.Rgb({ r = lit("r"), g = lit("g"), b = lit("b") }), alpha = k(1.0) }) })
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

    /// 盤の上の、波で揺れる格子の板。岸より外は地面の下に隠れる。
    def sheet(site: Site, x0: Float64, x1: Float64, y0: Float64): Mesh3d.Mesh3d =
        let p = Stage.plotOf(site);
        let at = (x, y) -> Stage.toWorld({ lift = 0.0 | p }, { x = x, y = y }, 0.0);
        let uv = (q: Vec3.Vec3) -> { x = q#x / span(), y = q#z / span() };
        let y1 = 13.75;
        let (nx, ny) = (Num.roundInt((x1 - x0) / 0.5), Num.roundInt((y1 - y0) / 0.5));
        let corner = (i, j) -> at(Num.lerp(x0, x1, Int32.toFloat64(i) / Int32.toFloat64(nx)), Num.lerp(y0, y1, Int32.toFloat64(j) / Int32.toFloat64(ny)));
        let white = Color.rgb(1.0, 1.0, 1.0);
        let faces = List.flatMap(j -> List.map(i -> corner(i, j) :: corner(i + 1, j) :: corner(i + 1, j + 1) :: corner(i, j + 1) :: Nil, List.range(0, nx)), List.range(0, ny));
        match Mesh3d.fromTexturedPolygons(List.map(pts -> { points = pts, uvs = List.map(uv, pts), color = white }, faces)) {
            case Ok(m) => m
            case Err(_) => Mesh3d.fromPolygons(List.map(pts -> { points = pts, color = white }, faces))
        }
}
