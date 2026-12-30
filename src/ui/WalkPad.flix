/// 画面の左下に出す、上下左右へ歩くボタン。指でもマウスでも、押している間だけ歩く。
mod WalkPad {
    use fge::Ui.{Align, Gap, Role, Size, Surface, Variant}
    use fge::{Dir4, NamedItems, Ui, Vec2}

    // WhyNot: ここだけを変えない。ブラウザ版の指の当たり（project.json の web.virtualPad）が、同じ所に同じ大きさで重なる。
    /// ボタン 1 つの辺と、ボタンの間（design px）。
    def side(): Float64 = 64.0
    def gap(): Float64 = 4.0

    def wayOf(d: Dir4.Dir4): Vec2.Vec2 = let (x, y) = Dir4.delta(d); { x = Int32.toFloat64(x), y = Int32.toFloat64(y) }

    pub def keyOf(d: Dir4.Dir4): Ui.Key = Ui.Key.Name("walk:${d}")

    /// 指かカーソルの下の部品から、歩く向き。ボタンの上でなければ止まる。
    pub def wayUnder(keys: List[Ui.Key]): Vec2.Vec2 =
        let under = List.toSet(keys);
        List.find(d -> Set.memberOf(keyOf(d), under), Dir4.all()) |> Option.map(wayOf) |> Option.getWithDefault(Vec2.zero())

    // WhyNot: Ui.button にしない。押した時に 1 回だけ届く部品なので、押し続けて歩けず、矢印キーの選びも止まってしまう。
    /// steer は今歩かせている向き。その向きのボタンが沈んで見える。
    pub def view(steer: Vec2.Vec2): Ui.Node[msg] =
        let isOn = d -> { let w = wayOf(d); w#x * steer#x + w#y * steer#y > 0.0 };
        // WhyNot: 左右を ◀ ▶ の字にしない。書体に無い字は空のボタンになるので、▲ を回して向きを作る。
        let arm = (d, turn) ->
            Ui.panel(Surface.Button, Ui.text(Role.Heading, "▲") |> Ui.textAlign(Ui.TextAlign.Center) |> Ui.transform({ offset = Vec2.zero(), rotate = turn, scale = 1.0, opacity = 1.0 }))
                |> Ui.variant(if (isOn(d)) Variant.Primary else Variant.Normal) |> Ui.padding(Gap.None)
                |> Ui.width(Size.Px(side())) |> Ui.height(Size.Px(side())) |> Ui.align(Align.Center) |> Ui.justify(Ui.Justify.Center)
                |> Ui.blockPointer |> Ui.key(keyOf(d));
        let sides = Ui.row(arm(Dir4.Dir4.Left, 0.75) :: arm(Dir4.Dir4.Right, 0.25) :: Nil) |> Ui.gap(Gap.Px(side() + 2.0 * gap()));
        // WhyNot: 十字の角を素通しにしない。指が角へずれた時に、その奥の池を押した事になってしまう。
        Ui.column(arm(Dir4.Dir4.Up, 0.0) :: sides :: arm(Dir4.Dir4.Down, 0.5) :: Nil)
            |> Ui.gap(Gap.Px(gap())) |> Ui.align(Align.Center) |> Ui.width(Size.Px(3.0 * side() + 2.0 * gap()))
            |> Ui.blockPointer |> NamedItems.withUiName(ScreenPart.Kind.WalkPad)
}
