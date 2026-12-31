/// 画面の UI の見た目（色・書体・字の大きさ・余白）。画風に合わせて差し替える所はここだけ。
mod MenuTheme {
    use fge::Ui.{Role, Surface, Variant}
    use fge::UiTheme.{FaceInput, Slot}
    use fge::{Color, RawDraw, Render, Ui, UiTheme}

    def white(): Color = Color.rgb8(255, 255, 255)

    /// 目立たせる色はこの緑 1 色。白い字を載せても読める濃さ。
    def green(): Color = Color.rgb8(28, 128, 76)

    /// 選んでいる物の、うすい緑。
    def tint(): Color = Color.rgb8(208, 235, 217)

    // WhyNot: 大きさだけで差を付けない。題・見出し・押せる物・数字は太字にして、説明の字と見分ける。
    pub def build(inks: Map[String, Color]): UiTheme.Theme =
        let palette = UiTheme.palette({ ground = Color.rgb8(44, 66, 48), surface = white(), ink = Color.rgb8(30, 41, 36), accent = green() })
            |> UiTheme.withColor(Slot.Card, Color.rgb8(247, 250, 247))
            |> UiTheme.withColor(Slot.Item, Color.rgb8(242, 246, 242))
            |> UiTheme.withColor(Slot.Button, Color.rgb8(228, 236, 230))
            |> UiTheme.withColor(Slot.Track, Color.rgb8(218, 227, 220))
            // エンジンは、選んでいる面にこの色を 3 割の濃さで重ねる
            |> UiTheme.withColor(Slot.Accent, Color.rgb8(120, 200, 150))
            |> UiTheme.withColor(Slot.Fill, green())
            |> UiTheme.withColor(Slot.QuietInk, Color.rgb8(40, 53, 46));
        // fge font display: 下の 1 行は題名の書体と大きさ。fge font add が書き替える
        let display = { font = "strong", size = 58.0 };
        let text = (font, size, lines, ink) -> { font = font, size = size, lineHeight = lines, spacing = 0.0, isUppercase = false, ink = ink };
        let plain = (size, lines, ink) -> text("default", size, lines, ink);
        let strong = (size, lines) -> text("strong", size, lines, Slot.Ink);
        // fge font: 下の 1 行は fge font add が書き替える
        UiTheme.custom("default", 20.0, palette) |> UiTheme.scaledTo(720.0)
            |> UiTheme.withText(Role.Display, { spacing = 0.02 | text(display#font, display#size, 1.2, Slot.Ink) })
            |> UiTheme.withText(Role.Heading, strong(27.0, 1.35))
            |> UiTheme.withText(Role.Body, plain(20.0, 1.5, Slot.Ink))
            |> UiTheme.withText(Role.Caption, plain(18.0, 1.4, Slot.QuietInk))
            |> UiTheme.withText(Role.Button, strong(19.0, 1.2))
            |> UiTheme.withText(Role.Numeric, strong(20.0, 1.2))
            |> UiTheme.withText(Role.Custom("tag"), strong(18.0, 1.0))
            |> UiTheme.withText(Role.Custom("skill"), strong(16.5, 1.15))
            |> UiTheme.withText(Role.Custom("cost"), strong(14.0, 1.0))
            |> UiTheme.withText(Role.Custom("axis"), plain(15.0, 1.2, Slot.QuietInk))
            |> UiTheme.withText(Role.Custom("lead"), strong(21.0, 1.3))
            |> UiTheme.withText(Role.Custom("pop"), strong(28.0, 1.0))
            |> UiTheme.withGaps({ small = 6.0, medium = 12.0, large = 20.0 })
            |> UiTheme.withFace(ground(inks), face(inks, Map.empty()))
            |> UiTheme.withMark(ring)

    /// グラフの面の絵を、いま出している分だけ加えたテーマ。
    pub def withCharts(inks: Map[String, Color], charts: List[Chart.Chart], theme: UiTheme.Theme): UiTheme.Theme =
        if (List.isEmpty(charts)) theme else UiTheme.withFace(ground(inks), face(inks, List.map(c -> (c#name, c), charts) |> List.toMap), theme)

    /// 色の見本に使う面の色。名前から引く。
    pub def inks(): Map[String, Color] = Map.union(Reports.inks(), Layers.inks())

    /// 面の色。
    def ground(inks: Map[String, Color], f: FaceInput): Color =
        let p = f#palette;
        let plain = UiTheme.colorOf(match f#surface {
            case Surface.Window => Slot.Window
            case Surface.Card => Slot.Card
            case Surface.Item => Slot.Item
            case Surface.Track => Slot.Track
            case Surface.Fill => Slot.Fill
            case _ => Slot.Button
        }, p);
        let kind = match f#variant {
            case Variant.Primary => green()
            case Variant.Danger => Color.rgb8(196, 62, 48)
            case Variant.Quiet => Color.mix(plain, white(), 0.55)
            // 後ろがいちばん暗い所でも字が読める色を選ばせる
            case Variant.Custom("glass") => Glass.darkest(glassOf(f))
            case Variant.Custom("learned") => Color.rgb8(184, 224, 197)
            case Variant.Custom("later") => Color.mix(plain, white(), 0.8)
            case Variant.Custom("notice") => Glass.darkest(glassOf(f))
            case Variant.Custom("tag") => white()
            case Variant.Custom("value") => white()
            // WhyNot: 赤にしない。強い赤は、池のザリガニだけの色
            case Variant.Custom("full") => Color.rgb8(255, 200, 92)
            case Variant.Custom("rich") => tint()
            case Variant.Custom("poor") => Color.rgb8(250, 218, 208)
            case Variant.Custom("burrow") => Color.rgb8(240, 228, 208)
            case Variant.Custom(name) => Map.get(name, inks) |> Option.getWithDefault(plain)
            case Variant.Normal => plain
        };
        if (f#flags#disabled) Color.mix(kind, UiTheme.colorOf(Slot.Window, p), 0.6)
        else if (f#flags#pressed) Color.mix(kind, UiTheme.colorOf(Slot.Ink, p), 0.12)
        else if (f#flags#selected and f#surface != Surface.Card and f#variant != Variant.Primary) tint()
        else kind

    /// 面はどれも平らで、浮いている窓と札にだけ、やわらかい影を付ける。
    def face(inks: Map[String, Color], charts: Map[String, Chart.Chart], f: FaceInput): List[Render.PlacedItem] = match f#variant {
        case Variant.Custom(name) if name == Chart.clear() => Nil
        case Variant.Custom(name) => match Map.get(name, charts) {
            case Some(c) => Chart.draw(f#rect#position, c)
            case None => if (name == "stick" or name == "knob") disc(name, f) else board(inks, f)
        }
        case _ => board(inks, f)
    }

    /// 歩くスティックの丸。台は後ろの池が透け、つまみは濃い。
    def disc(name: String, f: FaceInput): List[Render.PlacedItem] =
        let size = f#rect#size;
        let (color, edge, alpha) = if (name == "knob") (white(), Color.rgb8(200, 214, 204), 0.95) else (white(), white(), 0.4);
        { at = f#rect#position, item = RawDraw.box(size, color, 0) |> Render.rounded(Float64.min(size#x, size#y) / 2.0) |> Render.outline(edge, 3.0) |> Render.fade(alpha) } :: Nil

    /// 角の丸み。大きい面ほど丸く、小さい札は両端を丸める。
    def roundOf(f: FaceInput): Float64 =
        let size = f#rect#size;
        let most = match f#surface {
            case Surface.Window => 20.0
            case Surface.Card => 16.0
            case Surface.Track => 4.0
            case Surface.Fill => 4.0
            case _ => 12.0
        };
        Float64.min(most, Float64.min(size#x, size#y) / 2.0)

    /// 後ろの池が透けるガラスの面か。
    def isGlass(v: Variant): Bool = v == Variant.Custom("glass") or v == Variant.Custom("notice")

    // WhyNot: 窓を、池の上の部品と同じ薄さにしない。字と図が多く、後ろの模様が読む邪魔になる。
    /// 面ごとのガラスの濃さ。
    def glassOf(f: FaceInput): Glass.Look =
        let isHud = isGlass(f#variant);
        let press = if (f#flags#pressed) 0.2 else 0.0;
        { white = (if (isHud) 0.7 else 0.84) + press, round = roundOf(f), spread = if (isHud) 9.0 else 16.0, picked = f#flags#selected }

    /// 押せる物や枠の地。ガラスの上では、緑がかった影を薄く重ねて凹みに見せる。
    def inset(f: FaceInput): Option[(Color, Float64)] =
        let flags = f#flags;
        if (f#variant != Variant.Normal or flags#selected or flags#pressed or flags#disabled) None
        else match f#surface {
            case Surface.Button => Some((white(), 0.62))
            case Surface.Item => Some((white(), 0.38))
            case Surface.Track => Some((Color.rgb8(20, 50, 32), 0.14))
            case _ => None
        }

    def board(inks: Map[String, Color], f: FaceInput): List[Render.PlacedItem] =
        let size = f#rect#size;
        let at = f#rect#position;
        let color = ground(inks, f);
        let whole = RawDraw.box(size, color, 0) |> Render.rounded(roundOf(f));
        match f#surface {
            // 色の帯の 1 こま。隣とつながって見えるように、角を丸めない
            case Surface.Track if size#x < 11.0 => { at = at, item = RawDraw.box({ x = size#x + 0.5, y = size#y }, color, 0) } :: Nil
            case Surface.Card =>
                let edge = if (f#flags#selected) (green(), 3.0) else (Color.rgb8(216, 225, 218), 1.5);
                if (isGlass(f#variant)) Glass.pane(glassOf(f), f#rect) :: Nil
                else { at = at, item = whole |> Render.fade(0.5) |> Render.outline(fst(edge), snd(edge)) } :: Nil
            case Surface.Window => Glass.pane(glassOf(f), f#rect) :: Nil
            case Surface.KeyCap => shadow(4.0, f) ::: { at = at, item = whole } :: Nil
            // WhyNot: 選んでいる時はガラスにしない。エンジンが選びの色を、形の分からない面には四角く重ねてしまう。
            case _ if isGlass(f#variant) and not f#flags#selected => Glass.pane(glassOf(f), f#rect) :: Nil
            // スキルの札は面の色で習得を表すので、選んでいる札はふちで示す
            case Surface.Button if f#flags#selected and f#variant != Variant.Normal => { at = at, item = whole |> Render.outline(green(), 3.0) } :: Nil
            case _ => match inset(f) {
                case Some((ink, alpha)) => { at = at, item = RawDraw.box(size, ink, 0) |> Render.rounded(roundOf(f)) |> Render.fade(alpha) } :: Nil
                case None => { at = at, item = whole } :: Nil
            }
        }

    // WhyNot: 濃い影を 1 枚だけ敷かない。ふちがくっきり出て、厚みのある板に見える。
    /// 面の下に落ちる影。薄い面を、少しずつ広げて重ねる。
    def shadow(spread: Float64, f: FaceInput): List[Render.PlacedItem] =
        let size = f#rect#size;
        let at = f#rect#position;
        let layer = k -> {
            let grow = spread * k;
            { at = { x = at#x - grow, y = at#y - grow + spread * 0.35 },
              item = RawDraw.box({ x = size#x + 2.0 * grow, y = size#y + 2.0 * grow }, Color.rgb8(16, 32, 22), 0) |> Render.rounded(roundOf(f) + grow) |> Render.fade(0.05) }
        };
        List.map(layer, 1.0 :: 0.75 :: 0.5 :: 0.25 :: 0.05 :: Nil)

    /// キーで選んでいる物の、外側の輪。
    def ring(f: FaceInput): List[Render.PlacedItem] =
        let size = f#rect#size;
        let at = f#rect#position;
        { at = { x = at#x - 4.0, y = at#y - 4.0 },
          item = RawDraw.box({ x = size#x + 8.0, y = size#y + 8.0 }, green(), 0) |> Render.fade(0.0) |> Render.rounded(roundOf(f) + 4.0) |> Render.outline(green(), 2.0) } :: Nil
}
