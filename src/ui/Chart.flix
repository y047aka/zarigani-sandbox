/// 積み上げ棒・折れ線・積み上げの面のグラフ。棒と線は 1 枚の面の絵として描き、数字と目盛りの字は UI の字で重ねる。
mod Chart {
    use fge::Ui.{Align, Gap, Role, Size, Surface, TextAlign, Variant}
    use World.Press
    use fge::{Color, Num, RawDraw, Render, Ui, Vec2}

    type alias Node = Ui.Node[Press]

    /// 棒 1 本。下から積む色と量。
    pub type alias Bar = List[(Color, Float64)]

    /// 1 つの期間。bars が 2 本以上なら、横に並べる。tap は、押したときに出す指示。
    pub type alias Column = { group = String, tick = String, bars = List[Bar], tap = Option[Press] }

    pub enum Plot {
        case Bars(List[Column])
        /// 期間ごとの値の折れ線。値の無い所で線が切れる。
        case Points(Color, List[(Column, Option[Float64])])
        /// 時間の推移の積み上げ。列は下の層から、値は古い順。
        case Areas(List[(Color, List[Float64])])
        /// 目盛りの無い小さな折れ線。goal は目標の値。
        case Spark(Color, Option[Float64], List[Float64])
    }

    pub type alias Chart = { name = String, size = Vec2.Vec2, top = Float64, picked = Option[Int32], plot = Plot }

    /// 押せる所だけがある、見えない面の名前。
    pub def clear(): String = "clear"

    def axis(): Float64 = 50.0
    def ticks(): Float64 = 38.0
    def cap(): Float64 = 20.0

    /// 目盛りの上端。x 以上で、半分にしても切りのよい数。
    pub def niceTop(x: Float64): Float64 =
        def climb(unit: Float64): Float64 =
            match List.find(k -> k * unit >= x, 1.0 :: 1.2 :: 1.6 :: 2.0 :: 3.0 :: 4.0 :: 5.0 :: 6.0 :: 8.0 :: 10.0 :: Nil) {
                case Some(k) => k * unit
                case None => climb(unit * 10.0)
            };
        climb(10.0)

    def amount(b: Bar): Float64 = List.foldLeft((s, part) -> s + snd(part), 0.0, b)

    /// 棒のグラフの上端。
    pub def topOf(cs: List[Column]): Float64 = niceTop(List.foldLeft((m, c) -> List.foldLeft((n, b) -> Float64.max(n, amount(b)), m, c#bars), 0.0, cs))

    type alias Frame = { left = Float64, top = Float64, width = Float64, height = Float64 }

    def frameOf(c: Chart): Frame = match c#plot {
        case Plot.Spark(_, _, _) => { left = 2.0, top = 4.0, width = c#size#x - 8.0, height = c#size#y - 8.0 }
        case Plot.Areas(_) => { left = axis(), top = 14.0, width = c#size#x - axis() - 6.0, height = c#size#y - 22.0 }
        case _ => { left = axis(), top = cap(), width = c#size#x - axis() - 6.0, height = c#size#y - cap() - ticks() }
    }

    def periods(c: Chart): List[Column] = match c#plot {
        case Plot.Bars(cs) => cs
        case Plot.Points(_, ps) => List.map(fst, ps)
        case _ => Nil
    }

    // WhyNot: 幅いっぱいに広げない。始めの数か月は、棒が 2・3 本だけの太い板になってしまう。
    def slot(c: Chart): Float64 =
        let cs = periods(c);
        let bars = List.foldLeft((m, x) -> Int32.max(m, List.length(x#bars)), 1, cs);
        Float64.min(if (bars > 1) 96.0 else 40.0, (frameOf(c))#width / Int32.toFloat64(Int32.max(1, List.length(cs))))

    // ---- 絵 ----

    pub def draw(at: Vec2.Vec2, c: Chart): List[Render.PlacedItem] =
        let f = frameOf(c);
        let base = at#y + f#top + f#height;
        let yOf = v -> base - f#height * Num.clamp01(v / Float64.max(0.0001, c#top));
        let left = at#x + f#left;
        let rule = Color.rgb8(206, 217, 209);
        let isSpark = match c#plot { case Plot.Spark(_, _, _) => true case _ => false };
        let grid = if (isSpark) piece(left, base, f#width, 1.0, rule, 2) :: Nil
            else List.map(k -> piece(left, yOf(c#top * k), f#width, 1.0, rule, 2), 0.0 :: 0.5 :: 1.0 :: Nil);
        let back = { at = at, item = RawDraw.box(c#size, Color.rgb8(255, 255, 255), 0) |> Render.rounded(12.0) |> Render.fade(0.55) };
        let mark = match c#picked {
            case Some(i) if not List.isEmpty(periods(c)) => piece(left + slot(c) * Int32.toFloat64(i), at#y + f#top, slot(c), f#height, Color.rgb8(216, 238, 224), 1) :: Nil
            case _ => Nil
        };
        let art = match c#plot {
            case Plot.Bars(cs) => List.flatten(List.mapWithIndex((i, x) -> drawColumn(left + slot(c) * Int32.toFloat64(i), slot(c), yOf, x), cs))
            case Plot.Points(color, ps) =>
                let spots = List.mapWithIndex((i, p) -> Option.map(v -> { x = left + slot(c) * (Int32.toFloat64(i) + 0.5), y = yOf(v) }, snd(p)), ps);
                let dot = p -> RawDraw.circleAt(p, 4.0, color, 4);
                joined(color, spots) ::: List.map(dot, List.filterMap(identity, spots))
            case Plot.Areas(layers) => drawAreas(left, f#width, yOf, layers)
            case Plot.Spark(color, goal, vs) =>
                let many = thinned(80, vs);
                let step = f#width / Int32.toFloat64(Int32.max(1, List.length(many) - 1));
                let spots = List.mapWithIndex((i, v) -> { x = left + step * Int32.toFloat64(i), y = yOf(v) }, many);
                let aim = Option.map(g -> dashes(left, yOf(g), f#width), goal) |> Option.getWithDefault(Nil);
                aim ::: joined(color, List.map(p -> Some(p), spots)) ::: (List.last(spots) |> Option.map(p -> RawDraw.circleAt(p, 4.0, color, 4)) |> Option.toList)
        };
        back :: mark ::: grid ::: art

    def piece(x: Float64, y: Float64, w: Float64, h: Float64, color: Color, z: Int32): Render.PlacedItem =
        { at = { x = x, y = y }, item = RawDraw.box({ x = Float64.max(0.5, w), y = Float64.max(0.5, h) }, color, z) }

    def dashes(left: Float64, y: Float64, w: Float64): List[Render.PlacedItem] =
        List.map(i -> piece(left + 10.0 * Int32.toFloat64(i), y, 6.0, 1.5, Color.rgb8(134, 148, 140), 2), List.range(0, Num.floorInt(w / 10.0)))

    def joined(color: Color, spots: List[Option[Vec2.Vec2]]): List[Render.PlacedItem] =
        List.zip(spots, List.drop(1, spots)) |> List.filterMap(pair -> match pair {
            case (Some(a), Some(b)) => Some(RawDraw.lineSeg(a, b, 2.0, color, 3))
            case _ => None
        })

    def drawColumn(x: Float64, width: Float64, yOf: Float64 -> Float64, c: Column): List[Render.PlacedItem] =
        let n = Int32.toFloat64(Int32.max(1, List.length(c#bars)));
        let inner = width * (if (n > 1.0) 0.86 else 0.72);
        let each = Float64.min(24.0, inner / n);
        let start = x + (width - each * n) / 2.0;
        let gap = if (n > 1.0) 1.0 else 0.0;
        List.flatten(List.mapWithIndex((i, b) -> {
            let (_, items) = List.foldLeft((acc, part) -> {
                let (sum, done) = acc;
                let (color, v) = part;
                let (low, high) = (yOf(sum), yOf(sum + v));
                // 層の間は 1px あける。それより薄い層は、つぶれないように、あけずに描く
                let h = if (low - high > 3.0) low - high - 1.0 else low - high;
                if (low - high < 0.4) (sum + v, done) else (sum + v, piece(start + each * Int32.toFloat64(i), high, each - gap, h, color, 3) :: done)
            }, (0.0, Nil), b);
            items
        }, c#bars))

    def drawAreas(left: Float64, width: Float64, yOf: Float64 -> Float64, layers: List[(Color, List[Float64])]): List[Render.PlacedItem] =
        let (_, items) = List.foldLeft((acc, layer) -> {
            let (floors, done) = acc;
            let (color, raw) = layer;
            let vs = thinned(60, raw);
            let under = if (List.isEmpty(floors)) List.map(_ -> 0.0, vs) else floors;
            let tops = List.zipWith((a, b) -> a + b, under, vs);
            let step = width / Int32.toFloat64(Int32.max(1, List.length(vs) - 1));
            let edges = List.zip(under, tops);
            let quads = List.zip(edges, List.drop(1, edges)) |> List.mapWithIndex((i, pair) -> {
                let ((a0, a1), (b0, b1)) = pair;
                let (xa, xb) = (left + step * Int32.toFloat64(i), left + step * Int32.toFloat64(i + 1));
                { at = Vec2.zero(), item = RawDraw.polygon({ x = xa, y = yOf(a1) } :: { x = xb, y = yOf(b1) } :: { x = xb, y = yOf(b0) } :: { x = xa, y = yOf(a0) } :: Nil, color, 3) }
            });
            (tops, quads ::: done)
        }, (Nil, Nil), layers);
        items

    /// 多すぎる点を、最後の点を残して等間隔に most 個ほどへ減らす。
    def thinned(most: Int32, vs: List[Float64]): List[Float64] =
        let n = List.length(vs);
        let every = Int32.max(1, (n + most - 1) / most);
        List.mapWithIndex((i, v) -> (i, v), vs) |> List.filter(x -> Int32.modulo(n - 1 - fst(x), every) == 0) |> List.map(snd)

    // ---- 部品 ----

    pub def view(c: Chart): Node =
        let f = frameOf(c);
        let base = f#top + f#height;
        let isSpark = match c#plot { case Plot.Spark(_, _, _) => true case _ => false };
        let plate = Ui.panel(Surface.Track, Ui.none()) |> Ui.variant(Variant.Custom(c#name)) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(c#size#x)) |> Ui.height(Size.Px(c#size#y));
        let marks = if (isSpark) Nil else List.map(k ->
            word(0.0, base - f#height * k - 10.0, axis() - 6.0, TextAlign.End, "${Num.roundInt(c#top * k)}"), 0.0 :: 0.5 :: 1.0 :: Nil);
        Ui.stack(plate :: marks ::: under(c) ::: peak(c) ::: taps(c)) |> Ui.width(Size.Px(c#size#x)) |> Ui.height(Size.Px(c#size#y))

    def place(x: Float64, y: Float64, n: Node): Node =
        n |> Ui.anchor(Align.Start, Align.Start) |> Ui.transform({ offset = { x = x, y = y }, rotate = 0.0, scale = 1.0, opacity = 1.0 })

    def word(x: Float64, y: Float64, w: Float64, align: TextAlign, s: String): Node =
        place(x, y, Ui.oneLine(Role.Custom("axis"), s) |> Ui.textAlign(align) |> Ui.width(Size.Px(w)))

    /// 期間の名前と、年の変わり目の名前。混み合うときは、期間の名前を間引く。
    def under(c: Chart): List[Node] =
        let f = frameOf(c);
        let w = slot(c);
        let cs = periods(c);
        let every = Int32.max(1, Num.floorInt(Float64.ceil(22.0 / Float64.max(0.1, w))));
        let y = f#top + f#height + 1.0;
        let at = i -> f#left + w * Int32.toFloat64(i);
        let names = List.mapWithIndex((i, x) -> (i, x#tick), cs) |> List.filter(x -> Int32.modulo(fst(x), every) == 0)
            |> List.map(x -> { let (i, s) = x; let room = Float64.max(26.0, w); word(at(i) + w / 2.0 - room / 2.0, y, room, TextAlign.Center, s) });
        let groups = List.mapWithIndex((i, x) -> (i, x#group), cs) |> List.foldLeft((acc, x) -> match acc {
            case (_, name) :: _ if name == snd(x) => acc
            case _ => x :: acc
        }, Nil);
        names ::: List.map(x -> { let (i, s) = x; word(Float64.min(at(i) + 4.0, c#size#x - 50.0), y + 17.0, 60.0, TextAlign.Start, s) }, groups)

    /// いちばん高い棒か、いちばん新しい点にだけ、数を書く。
    def peak(c: Chart): List[Node] =
        let f = frameOf(c);
        let w = slot(c);
        let put = (x, v, s) -> word(Float64.max(f#left - 6.0, x - 30.0), Float64.max(0.0, f#top + f#height * (1.0 - v / c#top) - 20.0), 60.0, TextAlign.Center, s) :: Nil;
        match c#plot {
            case Plot.Bars(cs) =>
                let all = List.flatten(List.mapWithIndex((i, x) -> {
                    let n = Int32.toFloat64(Int32.max(1, List.length(x#bars)));
                    let each = Float64.min(24.0, w * (if (n > 1.0) 0.86 else 0.72) / n);
                    List.mapWithIndex((k, b) -> (amount(b), f#left + w * (Int32.toFloat64(i) + 0.5) + each * (Int32.toFloat64(k) + 0.5 - n / 2.0)), x#bars)
                }, cs));
                let (v, x) = List.foldLeft((m, b) -> if (fst(b) > fst(m)) b else m, (0.0, 0.0), all);
                if (v < 0.5) Nil else put(x, v, "${Num.roundInt(v)}")
            case Plot.Points(_, ps) =>
                List.mapWithIndex((i, p) -> Option.map(v -> (i, v), snd(p)), ps) |> List.filterMap(identity) |> List.last
                    |> Option.map(x -> { let (i, v) = x; put(f#left + w * (Int32.toFloat64(i) + 0.5), v, tenths(v)) }) |> Option.getWithDefault(Nil)
            case _ => Nil
        }

    /// 小数第 1 位まで。
    pub def tenths(v: Float64): String = let n = Num.roundInt(v * 10.0); "${n / 10}.${Int32.modulo(n, 10)}"

    def taps(c: Chart): List[Node] =
        let f = frameOf(c);
        let w = slot(c);
        List.mapWithIndex((i, x) -> (i, x#tap), periods(c)) |> List.filterMap(x -> { let (i, tap) = x; Option.map(press ->
            place(f#left + w * Int32.toFloat64(i), 0.0, Ui.panel(Surface.Button, Ui.none()) |> Ui.variant(Variant.Custom(clear())) |> Ui.padding(Gap.None)
                |> Ui.onPress(press) |> Ui.width(Size.Px(w)) |> Ui.height(Size.Px(c#size#y)) |> Ui.key(Ui.Key.Item(c#name, i))), tap) })
}
