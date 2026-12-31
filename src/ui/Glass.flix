/// すりガラスの面。後ろの 3D の画面を、ぼかして透かす。
mod Glass {
    use fge::{Color, PostStack, Rect2, Render, ShaderDoc, Vec2}
    use fge::PostStack.{CustomAt, CustomPass, Read}
    use fge::ShaderDoc.{Axis, BinOp, Field, FilterMode, Shade, TexChan, UnOp}

    /// ガラスの濃さ。white = 白を混ぜる割合（大きいほど後ろが見えない）・round = 角の丸み・spread = 影の広がり・
    /// picked = 選んでいる印の緑のふちを付けるか。
    pub type alias Look = { white = Float64, round = Float64, spread = Float64, picked = Bool }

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
        pass("glass_wide", PostStack.postName(), 0.25, blur(30.0)) ::
            pass(softName(), "glass_wide", 0.25, blur(18.0)) ::
            pass("glass_clear", PostStack.postName(), 1.0, copy) :: Nil

    // ---- 面 ----

    def bin(op: BinOp, a: Field, b: Field): Field = Field.Bin({ op = op, a = a, b = b })

    def plus(a: Field, b: Field): Field = bin(BinOp.Add, a, b)

    def minus(a: Field, b: Field): Field = bin(BinOp.Sub, a, b)

    def times(a: Field, b: Field): Field = bin(BinOp.Mul, a, b)

    def num(x: Float64): Field = Field.Const(x)

    def param(name: String): Field = Field.Param({ name = name })

    def ref(name: String): Field = Field.Ref(name)

    /// 影の分だけ面より大きく塗る幅。
    def outer(spread: Float64): Float64 = spread * 1.6

    /// ガラスの塗り方。大きさや場所は値で渡し、どの面もこの 1 つで塗る。
    def spec(): ShaderDoc.Spec =
        let px = axis -> times(Field.Uv({ axis = axis }), Field.RectSize({ axis = axis }));
        let half = axis -> times(Field.RectSize({ axis = axis }), num(0.5));
        // 角の丸い箱のふちまでの距離（中が負）
        let side = axis -> plus(minus(Field.Un({ op = UnOp.Abs, of = minus(px(axis), half(axis)) }), minus(half(axis), param("outer"))), param("round"));
        let square = f -> { let p = bin(BinOp.Max, f, num(0.0)); times(p, p) };
        let edge = minus(plus(Field.Un({ op = UnOp.Sqrt, of = plus(square(ref("sx")), square(ref("sy"))) }), bin(BinOp.Min, bin(BinOp.Max, ref("sx"), ref("sy")), num(0.0))), param("round"));
        let step = (lo, hi, f) -> Field.Smoothstep({ lo = lo, hi = hi, of = f });
        let behind = chan -> Field.At({
            u = bin(BinOp.Div, plus(param("left"), px(Axis.U)), num(screen()#x)),
            v = bin(BinOp.Div, plus(param("top"), px(Axis.V)), num(screen()#y)),
            of = Field.Sampler({ filter = FilterMode.Linear, of = Field.Tex({ name = softName(), chan = chan }) }) });
        let gray = plus(times(ref("br"), num(0.3)), plus(times(ref("bg"), num(0.59)), times(ref("bb"), num(0.11))));
        // 後ろの色を少し鮮やかにしてから白を混ぜる。白だけを混ぜると、くすんだ灰色に見える
        let vivid = name -> Field.Un({ op = UnOp.Sat, of = plus(ref("gray"), times(minus(ref(name), ref("gray")), num(1.2))) });
        let tone = (name, mark) -> {
            let milky = plus(times(vivid(name), minus(num(1.0), param("white"))), param("white"));
            let lit = plus(milky, times(ref("rim"), minus(num(1.0), milky)));
            times(plus(times(lit, minus(num(1.0), ref("mark"))), times(num(mark), ref("mark"))), ref("inside"))
        };
        // ふちの内側の細い光。上と左上が明るい
        let rim = times(times(step(-2.2, -0.8, ref("edge")), num(0.9)), minus(num(1.0), times(Field.Uv({ axis = Axis.V }), num(0.55))));
        let shadow = times(square(minus(num(1.0), Field.Un({ op = UnOp.Sat, of = bin(BinOp.Div, bin(BinOp.Max, ref("edge"), num(0.0)), param("outer")) }))), num(0.2));
        { name = "glass_pane", cycleRate = 0.0,
          bindings = ("sx", side(Axis.U)) :: ("sy", side(Axis.V)) :: ("edge", edge) :: ("inside", minus(num(1.0), step(-0.5, 0.5, ref("edge")))) :: ("rim", rim) :: ("mark", times(param("picked"), step(-3.6, -2.6, ref("edge")))) ::
            ("br", behind(TexChan.R)) :: ("bg", behind(TexChan.G)) :: ("bb", behind(TexChan.B)) :: ("gray", gray) :: Nil,
          out = ShaderDoc.Out.Fill({ shade = Shade.Rgb({ r = tone("br", 28.0 / 255.0), g = tone("bg", 128.0 / 255.0), b = tone("bb", 76.0 / 255.0) }),
            alpha = bin(BinOp.Max, ref("inside"), shadow) }) }

    // WhyNot: 影を別の箱で敷かない。同じ重なりの中では描く順を選べず、ガラスの面と前後が入れ替わる。
    /// 影つきのガラスを 1 枚。
    pub def pane(look: Look, rect: Rect2.Rect2): Render.PlacedItem =
        let out = outer(look#spread);
        let at = { x = rect#position#x - out, y = rect#position#y - out };
        let size = { x = rect#size#x + 2.0 * out, y = rect#size#y + 2.0 * out };
        Render.shaderFill(spec(), { position = at, size = size }, 0.0, 0)
            |> Render.withShaderParams(Map#{ "left" => at#x, "top" => at#y, "outer" => out, "round" => look#round, "white" => look#white, "picked" => if (look#picked) 1.0 else 0.0 })

    /// 白を混ぜた後、いちばん暗い所の色。字の読みやすさを確かめるのに使う。
    pub def darkest(look: Look): Color = Color.mix(Color.rgb8(40, 56, 24), Color.rgb8(255, 255, 255), look#white)
}
