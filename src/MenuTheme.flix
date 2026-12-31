/// 画面の UI の見た目（色・書体・字の大きさ・余白）。画風に合わせて差し替える所はここだけ。
mod MenuTheme {
    use fge::Ui.{Role, Surface, Variant}
    use fge::UiTheme.{FaceInput, Slot}
    use fge::{Color, RawDraw, Render, Ui, UiTheme}

    // WhyNot: 大きさだけで差を付けない。題・見出し・押せる物・数字は太字にして、説明の字と見分ける。
    pub def build(inks: Map[String, Color]): UiTheme.Theme =
        let palette = UiTheme.palette({
            ground = Color.rgb8(58, 78, 52), surface = Color.rgb8(250, 244, 226),
            ink = Color.rgb8(62, 50, 40), accent = Color.rgb8(98, 156, 82) });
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
            case Variant.Primary => Color.rgb8(246, 196, 92)
            case Variant.Danger => Color.rgb8(228, 130, 104)
            case Variant.Quiet => Color.mix(plain, UiTheme.colorOf(Slot.Window, p), 0.6)
            case Variant.Custom("learned") => Color.rgb8(168, 208, 138)
            case Variant.Custom("later") => Color.mix(plain, UiTheme.colorOf(Slot.Window, p), 0.82)
            case Variant.Custom("notice") => Color.rgb8(255, 250, 236)
            case Variant.Custom("tag") => Color.rgb8(255, 250, 236)
            case Variant.Custom("value") => Color.rgb8(255, 226, 130)
            case Variant.Custom("full") => Color.rgb8(244, 150, 110)
            case Variant.Custom("rich") => Color.rgb8(178, 218, 142)
            case Variant.Custom("poor") => Color.rgb8(238, 178, 156)
            case Variant.Custom("burrow") => Color.rgb8(222, 196, 150)
            case Variant.Custom(name) => Map.get(name, inks) |> Option.getWithDefault(plain)
            case Variant.Normal => plain
        };
        if (f#flags#disabled) Color.mix(kind, UiTheme.colorOf(Slot.Window, p), 0.6)
        else if (f#flags#pressed) Color.mix(kind, UiTheme.colorOf(Slot.Ink, p), 0.15)
        else if (f#flags#selected and f#surface != Surface.Card) Color.mix(kind, Color.rgb8(246, 196, 92), 0.45)
        else kind

    /// 押せる物は下に厚みを、窓と札は細いふちを付ける。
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
        let (color, edge, alpha) = if (name == "knob") (Color.rgb8(255, 252, 242), Color.rgb8(214, 200, 172), 0.95) else (Color.rgb8(255, 252, 242), Color.rgb8(255, 252, 242), 0.4);
        { at = f#rect#position, item = RawDraw.box(size, color, 0) |> Render.rounded(Float64.min(size#x, size#y) / 2.0) |> Render.outline(edge, 3.0) |> Render.fade(alpha) } :: Nil

    def board(inks: Map[String, Color], f: FaceInput): List[Render.PlacedItem] =
        let size = f#rect#size;
        let at = f#rect#position;
        let color = ground(inks, f);
        let round = Float64.min(8.0, Float64.min(size#x, size#y) / 3.0);
        let edge = Color.mix(color, Color.rgb8(74, 52, 34), 0.45);
        let whole = (c, z) -> RawDraw.box(size, c, z) |> Render.rounded(round);
        match f#surface {
            // 色の帯の 1 こま。隣とつながって見えるように、角を丸めない
            case Surface.Track if size#x < 11.0 => { at = at, item = RawDraw.box({ x = size#x + 0.5, y = size#y }, color, 0) } :: Nil
            case Surface.Button if not f#flags#disabled =>
                { at = at, item = whole(edge, 0) } :: { at = at, item = RawDraw.box({ x = size#x, y = size#y - 4.0 }, color, 1) |> Render.rounded(round) } :: Nil
            case Surface.Window => { at = at, item = whole(color, 0) |> Render.outline(Color.rgb8(150, 116, 78), 3.0) } :: Nil
            case Surface.Card => { at = at, item = whole(color, 0) |> Render.outline(if (f#flags#selected) Color.rgb8(228, 150, 40) else Color.rgb8(190, 164, 122), if (f#flags#selected) 4.0 else 2.0) } :: Nil
            case Surface.KeyCap => { at = at, item = whole(color, 0) |> Render.outline(edge, 2.0) } :: Nil
            case _ => { at = at, item = whole(color, 0) } :: Nil
        }
}
