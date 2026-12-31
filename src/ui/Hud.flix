/// 遊んでいる間、池のまわりと池の上に出す物。
mod Hud {
    use Pond.Pond
    use Site.Site
    use Skill.Skill
    use fge::Ui.{Align, Gap, Role, Size, Surface, Variant}
    use Village.Village
    use World.{Layer, Panel, Press, Session, Tab}
    use fge::{Camera3d, NamedItems, Num, Sort, Ui, Vec2, Vec3}

    type alias Node = Ui.Node[Press]

    pub type alias In = { session = Session, camera = Camera3d.Camera3d, game = GameDoc.Rec }

    pub def view(h: In): List[Node] =
        let s = h#session;
        (status(s) |> Ui.anchor(Align.Start, Align.Start)) ::
            (catches(s) |> Ui.anchor(Align.End, Align.Start)) ::
            (notices(s) |> Ui.anchor(Align.Center, Align.Start)) ::
            (Ui.row(walkPad(s)) |> Ui.anchor(Align.Start, Align.End)) ::
            (controls(h) |> Ui.anchor(Align.End, Align.End)) :: Nil

    // ---- 左上：日付とスキル ----

    def status(s: Session): Node =
        let v = s#village;
        let (progress, more) = Village.nextPoint(v);
        let points = Village.pointsLeft(v);
        let water = Water.label(v#regime) |> Option.map(l -> Ui.text(Role.Caption, l)) |> Option.toList;
        let date = Ui.panel(Surface.Window, Ui.column(
            Ui.text(Role.Caption, "${StoryText.siteName(v#site)}　${Cal.yearOf(v#day)}年目") ::
            (Ui.row(Ui.text(Role.Heading, Cal.dayText(v#day)) :: Ui.text(Role.Body, "${Cal.seasonName(Cal.seasonOf(v#day))}　水温${Num.roundInt(Cal.waterTemperature(v#day))}℃") :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Medium)) ::
            (Ui.row((Ui.progressBar(progress) |> Ui.width(Size.Px(110.0)) |> Ui.height(Size.Px(10.0))) :: Ui.text(Role.Caption, "次の1ポイントまで ${more}匹") :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Small)) ::
            water) |> Ui.gap(Gap.Small));
        let skill = Ui.button(if (points > 0) "スキル　${points}ポイント" else "スキル", Press.Open(Panel.Menu(Tab.Skills)))
            |> Ui.variant(if (canLearn(v)) Variant.Primary else Variant.Normal);
        let info = Ui.button("情報", Press.ChooseLayer(not s#isChoosingLayer)) |> Ui.selected(s#layer != Layer.Bare or s#isChoosingLayer);
        Ui.column(
            (date |> Ui.blockPointer |> NamedItems.withUiName(ScreenPart.Kind.DateBoard)) ::
            (Ui.row((skill |> NamedItems.withUiName(ScreenPart.Kind.SkillButton)) :: (info |> NamedItems.withUiName(ScreenPart.Kind.LayerButton)) :: Nil) |> Ui.gap(Gap.Small)) ::
            layerBox(s)) |> Ui.gap(Gap.Small) |> Ui.align(Align.Start)

    def canLearn(v: Village): Bool = List.exists(k -> Village.refusalOf(k, v) == None, Skill.all())

    // ---- 右上：捕った数 ----

    def catches(s: Session): Node =
        let v = s#village;
        let weeks = weekly(v);
        let rest = List.mapWithIndex((i, p) -> Pond.estimate(Village.envOf(i, v), p), v#ponds) |> List.filterMap(identity);
        let guess = if (List.isEmpty(rest)) Nil
            else {
                let sum = Census.sum(rest);
                Ui.text(Role.Caption, "のこり　大人 ${rough(Census.adults(sum))}") :: Ui.text(Role.Caption, "　　　　子ども ${rough(Census.immature(sum))}") :: Nil
            };
        Ui.panel(Surface.Window, Ui.column(
            (Ui.row(Ui.text(Role.Caption, "捕獲") :: Ui.text(Role.Heading, "${Num.roundInt(Village.caught(v))}匹") :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Medium) |> Ui.justify(Ui.Justify.SpaceBetween)) ::
            bars(weeks) ::
            Ui.text(Role.Caption, "この1週間　${Num.roundInt(List.last(weeks) |> Option.getWithDefault(0.0))}匹") :: guess) |> Ui.gap(Gap.Small) |> Ui.minWidth(220.0))
            |> Ui.blockPointer |> NamedItems.withUiName(ScreenPart.Kind.CatchBoard)

    // WhyNot: 推定を 1 匹の位まで出さない。数え切ったように見えてしまう。
    pub def approximate(n: Float64): Int32 =
        if (n < 20.0) Num.roundInt(n)
        else if (n < 1000.0) 10 * Num.roundInt(n / 10.0)
        else if (n < 10000.0) 100 * Num.roundInt(n / 100.0)
        else 1000 * Num.roundInt(n / 1000.0)

    def rough(n: Float64): String = "約${approximate(n)}匹"

    /// 週ごとの捕獲。古い順に 12 週。
    def weekly(v: Village): List[Float64] =
        let totals = List.map(p -> List.map(w -> Catches.total(w#caught), p#weeks), v#ponds);
        let rows = List.map(ws -> List.toVector(List.take(12, ws)), totals);
        let at = i -> List.foldLeft((s, ws) -> s + (Vector.nth(i, ws) |> Option.getWithDefault(0.0)), 0.0, rows);
        let now = Village.caught(v);
        // 先頭は、まだ終わっていない週
        (now - at(0)) :: List.map(i -> at(i) - at(i + 1), List.range(0, 11)) |> List.map(n -> Float64.max(0.0, n)) |> List.reverse

    def bars(weeks: List[Float64]): Node =
        let top = List.foldLeft(Float64.max, 1.0, weeks);
        Ui.row(List.map(n -> Ui.panel(Surface.Fill, Ui.none()) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(14.0)) |> Ui.height(Size.Px(2.0 + 34.0 * n / top)), weeks))
            |> Ui.gap(Gap.Px(4.0)) |> Ui.align(Align.End) |> Ui.height(Size.Px(36.0))

    // ---- 上：知らせ ----

    def notices(s: Session): Node =
        Ui.column(List.map(n ->
            Ui.button((if (List.length(s#village#ponds) > 1) "${StoryText.siteName(n#told#site)}：" else "") + StoryText.headline(n#told#story), Press.Open(Panel.Told(n#told#site, n#told#story)))
                |> Ui.variant(Variant.Custom("notice")) |> Ui.appear |> Ui.key(Ui.Key.Item("notice", n#id)), s#notices))
            |> Ui.gap(Gap.Small) |> Ui.align(Align.Center) |> NamedItems.withUiName(ScreenPart.Kind.Notices)

    // ---- 下：操作 ----

    /// 歩く人のいる池でだけ出す。
    def walkPad(s: Session): List[Node] = Option.map(_ -> WalkPad.view(s#steer), s#village#walker) |> Option.toList

    // ---- 池に重ねる情報 ----

    /// 一覧か、いま重ねている情報の凡例。どちらも無ければ何も出さない。
    def layerBox(s: Session): List[Node] =
        if (s#isChoosingLayer) layerList(s) :: Nil else if (s#layer == Layer.Bare) Nil else legend(s) :: Nil

    def layerList(s: Session): Node =
        let wide = 218.0;
        let item = l -> match Layers.access(l, s#village) {
            case Layers.Access.Open => Ui.button(Layers.name(l), Press.Show(l)) |> Ui.selected(s#layer == l) |> Ui.width(Size.Px(wide)) |> Some
            case Layers.Access.Needs(k) => Ui.panel(Surface.Item, Ui.column(Ui.text(Role.Caption, Layers.name(l)) :: Ui.oneLine(Role.Custom("axis"), "「${SkillText.name(k)}」が必要") :: Nil) |> Ui.gap(Gap.None))
                |> Ui.padding(Gap.Small) |> Ui.width(Size.Px(wide)) |> Some
            case Layers.Access.Absent => None
        };
        let off = if (s#layer == Layer.Bare) Nil else (Ui.button("ふつうの表示にもどす", Press.Show(Layer.Bare)) |> Ui.variant(Variant.Quiet)) :: Nil;
        Ui.panel(Surface.Window, Ui.column(
            (Ui.wrapRow(List.filterMap(item, Layers.all())) |> Ui.gap(Gap.Small) |> Ui.width(Size.Px(2.0 * wide + 6.0))) :: off) |> Ui.gap(Gap.Small) |> Ui.align(Align.Stretch))
            |> Ui.padding(Gap.Medium) |> Ui.blockPointer |> NamedItems.withUiName(ScreenPart.Kind.LayerList)

    /// 色の帯と、両端と中ほどの値、読み方。
    def legend(s: Session): Node =
        let scale = Layers.scaleOf(s#layer, s#village);
        let chip = i -> Ui.panel(Surface.Track, Ui.none()) |> Ui.variant(Variant.Custom(Layers.inkName(s#layer, i))) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(10.0)) |> Ui.height(Size.Px(14.0));
        let mark = (x, align) -> Ui.oneLine(Role.Custom("axis"), Layers.format(s#layer, x)) |> Ui.textAlign(align) |> Ui.width(Size.Grow(1.0));
        Ui.panel(Surface.Window, Ui.column(
            (Ui.row(Ui.text(Role.Custom("lead"), Layers.name(s#layer)) :: Ui.spacer() :: (Ui.button("消す", Press.Show(Layer.Bare)) |> Ui.variant(Variant.Quiet)) :: Nil) |> Ui.align(Align.Center)) ::
            (Ui.row(List.map(chip, List.range(0, Layers.steps()))) |> Ui.gap(Gap.None)) ::
            Ui.row(mark(scale#low, Ui.TextAlign.Start) :: mark(scale#mid, Ui.TextAlign.Center) :: mark(scale#high, Ui.TextAlign.End) :: Nil) ::
            Ui.text(Role.Custom("axis"), Layers.note(s#layer)) :: Nil) |> Ui.gap(Gap.Small) |> Ui.align(Align.Stretch) |> Ui.width(Size.Px(10.0 * Int32.toFloat64(Layers.steps()))))
            |> Ui.padding(Gap.Medium) |> Ui.alignSelf(Align.Start) |> Ui.blockPointer |> NamedItems.withUiName(ScreenPart.Kind.LayerLegend)

    // WhyNot: 字の幅ちょうどに詰めない。ブラウザ版は、どの字も全角の幅とみなして並べるので、詰めると値が 2 行に折れる。
    /// 値の札の幅。
    def wideOf(line: String): Float64 = 18.0 * Int32.toFloat64(String.length(line)) + 10.0

    /// 指しているマスの値。
    def aimed(h: In): List[Node] =
        let s = h#session;
        let label = forM (
            (i, k) <- if (s#grip == World.Grip.Free) s#aim else None;
            p <- List.head(List.drop(i, s#village#ponds));
            line <- Layers.valueAt(s#layer, i, k, s#village);
            // 罠のあるマスでは、罠の数の札の上へ逃がす
            node <- over(h#camera, Stage.toWorld(Stage.plotOf(Pond.site(p)), cellPoint(k, p), if (Map.memberOf(k, p#traps)) 1.9 else 0.8), { x = wideOf(line) / 2.0, y = 24.0 }, tag("value", line, wideOf(line)) |> Ui.width(Size.Px(wideOf(line))))
        ) yield node |> Ui.key(Ui.Key.Item("value", i));
        Option.toList(label)

    // WhyNot: Ui.keyHints にしない。説明の細い字で出るので、草の絵の上で読みにくい。
    def hint(x: (String, String)): Node =
        let (name, action) = x;
        Ui.row(Ui.panel(Surface.KeyCap, Ui.text(Role.Custom("hint"), name)) :: Ui.text(Role.Custom("hint"), action) :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Small)

    def controls(h: In): Node =
        let s = h#session;
        let walk = if (Option.isEmpty(s#village#walker)) Nil else ("WASD", h#game#walkHint) :: Nil;
        let keys = if (List.exists(p -> not Map.isEmpty(p#traps), s#village#ponds)) walk ::: ("クリック", h#game#trapHint) :: Nil else walk;
        Ui.column(
            (Ui.row(List.map(hint, keys ::: ("M", h#game#menuHint) :: Nil)) |> Ui.gap(Gap.Medium)) ::
            Ui.button(h#game#menuHint, Press.Open(Panel.Menu(Tab.Report))) :: Nil)
            |> Ui.gap(Gap.Small) |> Ui.align(Align.End) |> NamedItems.withUiName(ScreenPart.Kind.Controls)

    // ---- 池の上の札 ----

    /// 場面の点の上に、部品の中心が来るように置く。
    def over(cam: Camera3d.Camera3d, p: Vec3.Vec3, half: Vec2.Vec2, n: Node): Option[Node] =
        Camera3d.worldToScreen(cam, World.size(), p) |> Option.map(at ->
            n |> Ui.anchor(Align.Start, Align.Start) |> Ui.transform({ offset = { x = at#x - half#x, y = at#y - half#y }, rotate = 0.0, scale = 1.0, opacity = 1.0 }))

    def cellPoint(k: Int32, p: Pond): Vec2.Vec2 = let t = Site.tile(k, p#chart); { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }

    pub def overPond(h: In): List[Node] =
        let v = h#session#village;
        let each = List.flatMap(x -> { let (i, p) = x; trapCounts(h, i, p) ::: burrowCounts(h, i, p) ::: nameplate(h, i, p) }, List.mapWithIndex((i, p) -> (i, p), v#ponds));
        each ::: aimed(h) ::: pops(h)

    def tag(name: String, s: String, w: Float64): Node =
        Ui.panel(Surface.KeyCap, Ui.text(Role.Custom("tag"), s) |> Ui.textAlign(Ui.TextAlign.Center)) |> Ui.variant(Variant.Custom(name)) |> Ui.padding(Gap.Px(4.0)) |> Ui.minWidth(w) |> Ui.align(Align.Center) |> Ui.justify(Ui.Justify.Center)

    def trapCounts(h: In, i: Int32, p: Pond): List[Node] =
        let v = h#session#village;
        let plot = Stage.plotOf(Pond.site(p));
        let rates = if (Set.memberOf(Skill.TrapLog, v#known)) notable(p) else Map.empty();
        if (Water.isDrained(v#regime)) Nil
        else List.filterMap(x -> {
            let (k, trap) = x;
            let count = Num.floorInt(Trap.held(trap));
            let label = match Map.get(k, rates) {
                case Some((look, rate)) => Some((look, "日に${oneDecimal(rate)}", 64.0))
                case None => if (count > 0) Some((if (Trap.fullness(trap) > 0.9) "full" else "tag", "${count}", 26.0)) else None
            };
            forM (
                (look, line, w) <- label;
                node <- over(h#camera, Stage.toWorld(plot, cellPoint(k, p), 0.95), { x = w / 2.0, y = 20.0 }, tag(look, line, w))
            ) yield node |> Ui.key(Ui.Key.Item("trap${i}", k))
        }, Map.toList(p#traps))

    /// 目立ってよく入る罠と、入りの悪い罠を 3 つずつ。
    def notable(p: Pond): Map[Int32, (String, Float64)] =
        let rows = Map.toList(p#traps) |> List.filterMap(x -> Trap.perDay(snd(x)) |> Option.map(r -> (r, fst(x)))) |> Sort.sortStable;
        let pick = (look, xs) -> List.map(x -> (snd(x), (look, fst(x))), List.take(3, xs));
        let best = List.last(rows) |> Option.map(fst) |> Option.getWithDefault(0.0);
        // よく入る罠でも 1 日に 0.1 匹なら、置き場所を比べる意味がない。
        if (best < 0.15) Map.empty() else List.toMap(pick("poor", rows) ::: pick("rich", List.reverse(rows)))

    def oneDecimal(r: Float64): String = let n = Num.roundInt(r * 10.0); "${n / 10}.${Int32.modulo(n, 10)}"

    /// 巣穴の多い所 6 つに、その数を出す。
    def burrowCounts(h: In, i: Int32, p: Pond): List[Node] =
        let v = h#session#village;
        if (not Set.memberOf(Skill.BurrowSurvey, v#known) or h#session#layer != Layer.Burrows) Nil
        else {
            let d = Pond.dayOf(Village.envOf(i, v), p);
            List.map(k -> (Work.burrowedAt(k, d, p), k), Pond.cells(p)) |> List.filter(x -> fst(x) >= 1.0) |> Sort.sortStable |> List.reverse |> List.take(6)
                |> List.filterMap(x -> over(h#camera, Stage.toWorld(Stage.plotOf(Pond.site(p)), cellPoint(snd(x), p), 0.4), { x = 14.0, y = 10.0 }, tag("burrow", "巣穴${Num.roundInt(fst(x))}", 28.0)))
        }

    /// 2 つの池の名札。仲間の人数を「+」で移す。
    def nameplate(h: In, i: Int32, p: Pond): List[Node] =
        let v = h#session#village;
        if (List.length(v#ponds) < 2) Nil
        else {
            let isUpper = i == 0;
            let here = if (isUpper) v#upperHelpers else Village.helpers() - v#upperHelpers;
            let next = if (isUpper) v#upperHelpers + 1 else v#upperHelpers - 1;
            let site = Pond.site(p);
            let entering = if (isUpper and Set.memberOf(Skill.InflowSurvey, v#known)) Ui.text(Role.Caption, "水路から ${Option.map(w -> w#entered, p#canal) |> Option.getWithDefault(0)}匹") :: Nil else Nil;
            let plate = Ui.panel(Surface.Card, Ui.column(
                (Ui.row(Ui.text(Role.Body, StoryText.siteName(site)) :: Ui.text(Role.Body, "仲間${here}人") ::
                    (Ui.button("+", Press.Allot(next)) |> Ui.enabled(here < Village.helpers())) :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Medium)) :: entering) |> Ui.gap(Gap.Small)) |> Ui.blockPointer;
            let at = Stage.toWorld(Stage.plotOf(site), if (isUpper) { x = 4.0, y = 16.5 } else { x = 1.0, y = 5.0 }, 1.0);
            over(h#camera, at, { x = 300.0, y = 30.0 }, if (isUpper) plate |> NamedItems.withUiName(ScreenPart.Kind.PondPlate) else plate |> Ui.key(Ui.Key.Item("plate", i))) |> Option.toList
        }

    /// 捕れた数が、その場所から浮き上がる。
    def pops(h: In): List[Node] =
        let ponds = List.toVector(h#session#village#ponds);
        List.filterMap(x -> {
            let (n, pop) = x;
            forM (
                p <- Vector.nth(pop#pond, ponds);
                at <- Camera3d.worldToScreen(h#camera, World.size(), Stage.toWorld(Stage.plotOf(Pond.site(p)), cellPoint(pop#cell, p), 1.1 + 0.9 * pop#age))
            ) yield Ui.text(Role.Custom("pop"), "+${pop#n}") |> Ui.anchor(Align.Start, Align.Start) |> Ui.key(Ui.Key.Item("pop", n))
                |> Ui.transform({ offset = { x = at#x - 16.0, y = at#y - 24.0 }, rotate = 0.0, scale = 1.0, opacity = Num.clamp01((1.6 - pop#age) * 2.0) })
        }, List.mapWithIndex((n, pop) -> (n, pop), List.take(24, h#session#pops)))
}
