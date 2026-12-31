/// すりガラスの面。後ろの 3D の画面を、ぼかして透かす。
mod Glass {
    use fge::{Color, Num, PostStack, Rect2, Render, ShaderDoc, Vec2}
    use fge::PostStack.{CustomAt, CustomPass, Read}
    use fge::ShaderDoc.{Axis, BinOp, Field, FilterMode, Shade, TexChan, UnOp}

    /// ガラスの塗り方。white = 後ろが真っ黒な所の明るさ・depth = 後ろの明暗を通す強さ・hue = 後ろの色あいを通す強さ・round = 角の丸み・
    /// picked = 選んでいる印の緑のふちを付けるか。
    pub type alias Look = { white = Float64, depth = Float64, hue = Float64, round = Float64, picked = Bool }

    // ---- 画面をぼかした絵 ----

    /// 画面（design）の大きさ。
    def screen(): Vec2.Vec2 = { x = 1280.0, y = 720.0 }

    def softName(): String = "glass_soft"

    /// 画面の絵を小さくぼかしておく後がけ。面ごとにぼかさないので、面が増えても重くならない。
    // WhyNot: ぼかした絵で終わらない。後がけは最後の絵を画面へ出すので、元の絵をもう一度写す。
    pub def passes(): List[CustomPass] =
        let pass = (name, src, scale, field) -> { name = name, at = CustomAt.AfterViewTransform, reads = Read.Pass(src) :: Nil, scale = scale,
            spec = { name = name, cycleRate = 0.0, bindings = Nil,
                out = ShaderDoc.Out.Fill({ shade = Shade.Rgb({ r = field(src, TexChan.R), g = field(src, TexChan.G), b = field(src, TexChan.B) }), alpha = Field.Const(1.0) }) } };
        let blur = radius -> (src, chan) -> Field.Sampler({ filter = FilterMode.Linear, of = Field.TexBlur({ name = src, chan = chan,
            radius = { x = radius / screen()#x, y = radius / screen()#y }, taps = 32, amount = Field.Const(1.0) }) });
        let copy = (src, chan) -> Field.Tex({ name = src, chan = chan });
        // 1 回でぼかすと点が見えるので、2 回に分ける。
        // WhyNot: これより大きくぼかさない。木の明暗まで消えて 1 色になり、ぼけて見えず、ただの板に見える。
        pass("glass_near", PostStack.postName(), 0.25, blur(12.0)) ::
            pass(softName(), "glass_near", 0.25, blur(16.0)) ::
            pass("glass_clear", PostStack.postName(), 1.0, copy) :: Nil

    // ---- 面 ----

    def bin(op: BinOp, a: Field, b: Field): Field = Field.Bin({ op = op, a = a, b = b })

    def plus(a: Field, b: Field): Field = bin(BinOp.Add, a, b)

    def minus(a: Field, b: Field): Field = bin(BinOp.Sub, a, b)

    def times(a: Field, b: Field): Field = bin(BinOp.Mul, a, b)

    def num(x: Float64): Field = Field.Const(x)

    def param(name: String): Field = Field.Param({ name = name })

    def ref(name: String): Field = Field.Ref(name)

    /// ふちをなめらかにするために、面より大きく塗る幅。
    def outer(): Float64 = 1.0

    /// ガラスの塗り方。大きさや場所は値で渡し、どの面もこの 1 つで塗る。
    def spec(): ShaderDoc.Spec =
        let px = axis -> times(Field.Uv({ axis = axis }), Field.RectSize({ axis = axis }));
        let half = axis -> times(Field.RectSize({ axis = axis }), num(0.5));
        // 角の丸い箱のふちまでの距離（中が負）
        let side = axis -> plus(minus(Field.Un({ op = UnOp.Abs, of = minus(px(axis), half(axis)) }), minus(half(axis), num(outer()))), param("round"));
        let square = f -> { let p = bin(BinOp.Max, f, num(0.0)); times(p, p) };
        let edge = minus(plus(Field.Un({ op = UnOp.Sqrt, of = plus(square(ref("sx")), square(ref("sy"))) }), bin(BinOp.Min, bin(BinOp.Max, ref("sx"), ref("sy")), num(0.0))), param("round"));
        let step = (lo, hi, f) -> Field.Smoothstep({ lo = lo, hi = hi, of = f });
        let behind = chan -> Field.At({
            u = bin(BinOp.Div, plus(param("left"), px(Axis.U)), num(screen()#x)),
            v = bin(BinOp.Div, plus(param("top"), px(Axis.V)), num(screen()#y)),
            of = Field.Sampler({ filter = FilterMode.Linear, of = Field.Tex({ name = softName(), chan = chan }) }) });
        let gray = plus(times(ref("br"), num(0.3)), plus(times(ref("bg"), num(0.59)), times(ref("bb"), num(0.11))));
        let tone = (name, mark) -> {
            // 明るさを底上げして字を読みやすくし、明暗の差と色あいは残す。白を混ぜるだけだと、差まで薄れて板に見える
            let milky = plus(plus(times(ref("gray"), param("depth")), param("white")), times(minus(ref(name), ref("gray")), param("hue")));
            let clear = Field.Un({ op = UnOp.Sat, of = milky });
            let lit = plus(clear, times(ref("light"), minus(num(1.0), clear)));
            plus(times(lit, minus(num(1.0), ref("mark"))), times(num(mark), ref("mark")))
        };
        // ふちの内側の細い光。上と左上が明るい
        let rim = times(times(step(-2.0, -0.6, ref("edge")), num(0.42)), minus(num(1.0), times(Field.Uv({ axis = Axis.V }), num(0.55))));
        // ガラスの厚み。ふちへ寄るほど、少し白む
        let thick = times(square(step(-20.0, 0.0, ref("edge"))), num(0.08));
        // 左上から差す、ゆるい光
        let sheen = times(square(minus(num(1.0), times(plus(Field.Uv({ axis = Axis.U }), Field.Uv({ axis = Axis.V })), num(0.75)))), num(0.14));
        { name = "glass_pane", cycleRate = 0.0,
          bindings = ("sx", side(Axis.U)) :: ("sy", side(Axis.V)) :: ("edge", edge) :: ("inside", minus(num(1.0), step(-0.5, 0.5, ref("edge")))) :: ("light", bin(BinOp.Max, rim, plus(thick, sheen))) :: ("mark", times(param("picked"), step(-3.6, -2.6, ref("edge")))) ::
            ("br", behind(TexChan.R)) :: ("bg", behind(TexChan.G)) :: ("bb", behind(TexChan.B)) :: ("gray", gray) :: Nil,
          out = ShaderDoc.Out.Fill({ shade = Shade.Rgb({ r = tone("br", 28.0 / 255.0), g = tone("bg", 128.0 / 255.0), b = tone("bb", 76.0 / 255.0) }),
            alpha = ref("inside") }) }

    // WhyNot: 影を付けない。後ろの池から浮いて見え、池より目立ってしまう。
    /// ガラスを 1 枚。
    pub def pane(look: Look, rect: Rect2.Rect2): Render.PlacedItem =
        let out = outer();
        let at = { x = rect#position#x - out, y = rect#position#y - out };
        let size = { x = rect#size#x + 2.0 * out, y = rect#size#y + 2.0 * out };
        Render.shaderFill(spec(), { position = at, size = size }, 0.0, 0)
            |> Render.withShaderParams(Map#{ "left" => at#x, "top" => at#y, "round" => look#round, "white" => look#white, "depth" => look#depth, "hue" => look#hue, "picked" => if (look#picked) 1.0 else 0.0 })

    /// 森の上に置いた時の、ガラスの色。字の読みやすさを確かめるのに使う。
    // 森の色は、描き出した場面の HUD のまわりで測った平均
    pub def overForest(look: Look): Color =
        let (r, g, b) = (80.0, 115.0, 20.0);
        let gray = 0.3 * r + 0.59 * g + 0.11 * b;
        let tone = c -> Num.roundInt(Num.clamp(0.0, 255.0, gray * look#depth + 255.0 * look#white + (c - gray) * look#hue));
        Color.rgb8(tone(r), tone(g), tone(b))
}
