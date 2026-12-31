/// 画面の左下に出す、歩くためのスティック。丸い台の上のつまみを倒した向きへ、斜めも含めて歩く。
mod WalkPad {
    use fge::Ui.{Align, Size, Surface, Variant}
    use fge::{GamepadMap, NamedItems, Ui, Vec2}

    // WhyNot: ここだけを変えない。ブラウザ版の指の当たり（project.json の web.virtualPad.stick）が、同じ所に同じ大きさで重なる。
    /// 台の直径・つまみの直径・台の中心の、画面の左下の角からの距離（design px）。
    def base(): Float64 = 168.0
    def knob(): Float64 = 72.0
    def inset(): Float64 = 112.0

    /// つまみをいっぱいに倒した時の、中心からの距離。ブラウザ版の指の倒し方（直径の 0.4 倍）と同じ。
    def reach(): Float64 = base() * 0.4

    pub def key(): Ui.Key = Ui.Key.Name("walk:stick")

    /// 台の中心から見た、カーソルの向き（右と下が正・長さは 1 まで）。screen は画面の大きさ。中心の近くでは止まる。
    pub def wayTo(screen: Vec2.Vec2, cursor: Vec2.Vec2): Vec2.Vec2 =
        let raw = Vec2.sub(cursor, { x = inset(), y = screen#y - inset() });
        ofStick(GamepadMap.stickOf(GamepadMap.defaultDeadzone(), raw#x / reach(), raw#y / reach()))

    /// 上が正のスティックの値を、下が正の歩く向きにする。
    pub def ofStick(s: Vec2.Vec2): Vec2.Vec2 = { x = s#x, y = 0.0 - s#y }

    /// steer は今歩かせている向き。つまみがその向きへ寄る。margin は、画面の端から置く所までの余白。
    pub def view(margin: Float64, steer: Vec2.Vec2): Ui.Node[msg] =
        let lean = Vec2.limitLength(steer, 1.0);
        let disc = (name, side) -> Ui.panel(Surface.Item, Ui.row(Nil)) |> Ui.variant(Variant.Custom(name))
            |> Ui.padding(Ui.Gap.None) |> Ui.width(Size.Px(side)) |> Ui.height(Size.Px(side)) |> Ui.anchor(Align.Center, Align.Center);
        let side = 2.0 * (inset() - margin);
        Ui.stack(
            (disc("stick", base()) |> Ui.blockPointer |> Ui.key(key())) ::
            (disc("knob", knob()) |> Ui.transform({ offset = { x = lean#x * reach(), y = lean#y * reach() }, rotate = 0.0, scale = 1.0, opacity = 1.0 })) :: Nil)
            |> Ui.width(Size.Px(side)) |> Ui.height(Size.Px(side)) |> NamedItems.withUiName(ScreenPart.Kind.WalkPad)
}
