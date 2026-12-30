/// 画面の UI の見た目（色・書体・字の大きさ・余白）。画風に合わせて差し替える所はここだけ。
mod MenuTheme {
    use fge::Ui.{Role, Surface, Variant}
    use fge::UiTheme.{FaceInput, Slot}
    use fge::{Color, RawDraw, Render, Ui, UiTheme}

    // WhyNot: ドット絵の書体では、字の大きさを元の大きさの整数倍から外さない。字がにじむ。
    pub def build(): UiTheme.Theme =
        let palette = UiTheme.palette({
            ground = Color.rgb8(58, 78, 52), surface = Color.rgb8(250, 244, 226),
            ink = Color.rgb8(62, 50, 40), accent = Color.rgb8(98, 156, 82) });
        // fge font display: 下の 1 行は題名の書体と大きさ。fge font add が書き替える
        let display = { font = "default", size = 60.0 };
        let style = (size, lines, ink) -> { font = "default", size = size, lineHeight = lines, spacing = 0.0, isUppercase = false, ink = ink };
        // fge font: 下の 1 行は fge font add が書き替える
        UiTheme.customPixel("default", 10.0, palette)
            |> UiTheme.withText(Role.Display, { font = display#font, size = display#size, lineHeight = 1.2, spacing = 0.0, isUppercase = false, ink = Slot.Ink })
            |> UiTheme.withText(Role.Heading, style(30.0, 1.2, Slot.Ink))
            |> UiTheme.withText(Role.Body, style(20.0, 1.35, Slot.Ink))
            |> UiTheme.withText(Role.Caption, style(20.0, 1.25, Slot.QuietInk))
            |> UiTheme.withText(Role.Button, style(20.0, 1.2, Slot.Ink))
            |> UiTheme.withText(Role.Numeric, style(20.0, 1.2, Slot.Ink))
            |> UiTheme.withText(Role.Custom("tag"), style(20.0, 1.0, Slot.Ink))
            |> UiTheme.withText(Role.Custom("lead"), style(20.0, 1.2, Slot.Ink))
            |> UiTheme.withText(Role.Custom("pop"), style(30.0, 1.0, Slot.Ink))
            |> UiTheme.withGaps({ small = 6.0, medium = 12.0, large = 20.0 })
            |> UiTheme.withFace(ground, face)

    def ramp(name: String): Option[Color] =
        List.find(i -> name == "ramp${i}", List.range(0, 8)) |> Option.map(i -> Layers.ramp(World.Layer.Total, Int32.toFloat64(i) / 7.0))

    /// 面の色。
    def ground(f: FaceInput): Color =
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
            case Variant.Custom("notice") => Color.rgb8(255, 250, 236)
            case Variant.Custom("tag") => Color.rgb8(255, 250, 236)
            case Variant.Custom("full") => Color.rgb8(244, 150, 110)
            case Variant.Custom("rich") => Color.rgb8(178, 218, 142)
            case Variant.Custom("poor") => Color.rgb8(238, 178, 156)
            case Variant.Custom("burrow") => Color.rgb8(222, 196, 150)
            case Variant.Custom(name) => ramp(name) |> Option.getWithDefault(plain)
            case Variant.Normal => plain
        };
        if (f#flags#disabled) Color.mix(kind, UiTheme.colorOf(Slot.Window, p), 0.6)
        else if (f#flags#pressed) Color.mix(kind, UiTheme.colorOf(Slot.Ink, p), 0.15)
        else if (f#flags#selected and f#surface != Surface.Card) Color.mix(kind, Color.rgb8(246, 196, 92), 0.45)
        else kind

    /// 押せる物は下に厚みを、窓と札は細いふちを付ける。
    def face(f: FaceInput): List[Render.PlacedItem] =
        let size = f#rect#size;
        let at = f#rect#position;
        let color = ground(f);
        let round = Float64.min(8.0, Float64.min(size#x, size#y) / 3.0);
        let edge = Color.mix(color, Color.rgb8(74, 52, 34), 0.45);
        let whole = (c, z) -> RawDraw.box(size, c, z) |> Render.rounded(round);
        match f#surface {
            case Surface.Button if not f#flags#disabled =>
                { at = at, item = whole(edge, 0) } :: { at = at, item = RawDraw.box({ x = size#x, y = size#y - 4.0 }, color, 1) |> Render.rounded(round) } :: Nil
            case Surface.Window => { at = at, item = whole(color, 0) |> Render.outline(Color.rgb8(150, 116, 78), 3.0) } :: Nil
            case Surface.Card => { at = at, item = whole(color, 0) |> Render.outline(if (f#flags#selected) Color.rgb8(228, 150, 40) else Color.rgb8(190, 164, 122), if (f#flags#selected) 4.0 else 2.0) } :: Nil
            case Surface.KeyCap => { at = at, item = whole(color, 0) |> Render.outline(edge, 2.0) } :: Nil
            case _ => { at = at, item = whole(color, 0) } :: Nil
        }
}
