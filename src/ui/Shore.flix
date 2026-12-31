/// メニューの「水辺」。在来の生きものと水草・透明度・コイの、始めからの推移。
mod Shore {
    use Chart.{Chart, Plot}
    use Pond.Pond
    use fge::Ui.{Align, Gap, Role, Size, Surface, TextAlign}
    use World.{Press, Session}
    use fge::{Color, Num, Ui}

    type alias Node = Ui.Node[Press]

    type alias Line = { name = String, color = Color, values = List[Float64], now = Float64, goal = Option[Float64], unit = String }

    def nativesOf(p: Pond): List[Line] =
        let weeks = List.reverse(p#weeks);
        let goals = List.map(g -> (g#label, g#target), Pond.goals(p)) |> List.toMap;
        List.map(n -> { name = Natives.name(n), color = Color.rgb8(42, 111, 151), values = List.map(w -> Natives.countOf(n, w#natives), weeks), now = Natives.countOf(n, p#natives), goal = Map.get(Natives.name(n), goals), unit = "" }, Natives.all())

    def waterOf(p: Pond): List[Line] =
        let weeks = List.reverse(p#weeks);
        let plantGoal = List.head(Pond.goals(p)) |> Option.map(g -> g#target);
        { name = "水草の被度", color = Color.rgb8(63, 143, 58), values = List.map(w -> 100.0 * w#plant, weeks), now = 100.0 * Pond.plantCover(p), goal = plantGoal, unit = "%" } ::
        { name = "透明度", color = Color.rgb8(56, 128, 170), values = List.map(w -> w#transparency, weeks), now = Pond.transparency(p), goal = None, unit = "cm" } ::
        { name = "コイ", color = Color.rgb8(178, 106, 30), values = List.map(w -> Int32.toFloat64(w#carp), weeks), now = Int32.toFloat64(p#carp), goal = None, unit = "" } :: Nil

    // WhyNot: 根絶が目標の池に、回復の目標の線を引かない。届かせる値だと取り違える。
    def linesOf(p: Pond, xs: List[Line]): List[Line] = if (Pond.site(p) == Site.Site.Terrace) List.map(x -> { goal = None | x }, xs) else xs

    def spark(x: Line): Chart =
        let high = List.foldLeft(Float64.max, Float64.max(x#now, Option.getWithDefault(0.0, x#goal)), x#values);
        { name = "spark ${x#name}", size = { x = 292.0, y = 46.0 }, top = Float64.max(1.0, high * 1.08), picked = None, plot = Plot.Spark(x#color, x#goal, x#values) }

    /// いま画面に出しているグラフ。
    pub def shown(s: Session): List[Chart] = List.head(List.drop(s#desk#pond, s#village#ponds)) |> Option.map(p -> List.map(spark, linesOf(p, nativesOf(p) ::: waterOf(p)))) |> Option.getWithDefault(Nil)

    pub def view(words: Words.Words, s: Session): Node = match List.head(List.drop(s#desk#pond, s#village#ponds)) {
        case None => Ui.none()
        case Some(p) =>
            let row = x -> {
                let isDone = Option.exists(g -> x#now >= g, x#goal);
                let aim = Option.map(g -> "目標 ${Num.roundInt(g)}${x#unit}${if (isDone) " 達成" else ""}", x#goal) |> Option.toList;
                Ui.row((Ui.oneLine(Role.Body, x#name) |> Ui.width(Size.Px(144.0))) :: Chart.view(spark(x)) ::
                    (Ui.column((Ui.oneLine(Role.Numeric, "${Num.floorInt(x#now)}${x#unit}")) :: List.map(line -> Ui.oneLine(Role.Custom("axis"), line), aim)) |> Ui.gap(Gap.None) |> Ui.textAlign(TextAlign.End) |> Ui.align(Align.Stretch) |> Ui.width(Size.Grow(1.0))) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Center)
            };
            let block = (name, xs) -> Ui.panel(Surface.Item, Ui.column(Ui.text(Role.Custom("lead"), name) :: List.map(row, linesOf(p, xs))) |> Ui.gap(Gap.Small) |> Ui.align(Align.Stretch)) |> Ui.padding(Gap.Medium);
            let (_, _, hint) = Reports.goalsOf(p);
            let picker = match Reports.pondPicker(words, s) { case Nil => Nil case bs => (Ui.row(bs) |> Ui.gap(Gap.Small)) :: Nil };
            let note = if (Pond.site(p) == Site.Site.Terrace) "始めからの、週ごとの推移です。" else "始めからの、週ごとの推移です。点線は回復の目標。${hint}";
            Ui.column(picker ::: (Ui.row(
                (block("在来の生きもの", nativesOf(p)) |> Ui.width(Size.Grow(1.0))) ::
                (Ui.column(block("水草・透明度・コイ", waterOf(p)) :: Ui.text(Role.Body, phaseText(p)) :: Ui.text(Role.Caption, note) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Stretch) |> Ui.width(Size.Grow(1.0))) :: Nil)
                |> Ui.gap(Gap.Large) |> Ui.align(Align.Start)) :: Nil) |> Ui.gap(Gap.Medium)
    }

    def phaseText(p: Pond): String = match Pond.phase(p) {
        case Pond.Stage.Teeming => "ザリガニが大繁殖しています。"
        case Pond.Stage.Declining => "ザリガニが減ってきました。"
        case Pond.Stage.Sparse => "ザリガニはわずかです。"
        case Pond.Stage.Gone => "ザリガニはいなくなりました。"
    }
}
