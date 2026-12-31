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
            (Ui.row(walkPad(s) ::: layerBar(s) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.End) |> Ui.anchor(Align.Start, Align.End)) ::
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
        Ui.column(
            (date |> NamedItems.withUiName(ScreenPart.Kind.DateBoard)) ::
            (skill |> Ui.alignSelf(Align.Start) |> NamedItems.withUiName(ScreenPart.Kind.SkillButton)) :: Nil) |> Ui.gap(Gap.Small) |> Ui.blockPointer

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

    // ---- 下：重ねる情報と操作 ----

    /// 歩く人のいる池でだけ出す。
    def walkPad(s: Session): List[Node] = Option.map(_ -> WalkPad.view(s#steer), s#village#walker) |> Option.toList

    def layerBar(s: Session): Node =
        let legend = if (s#layer == Layer.Bare) Nil
            else {
                let (low, high) = Layers.scale(s#layer);
                let chip = i -> Ui.panel(Surface.Track, Ui.none()) |> Ui.variant(Variant.Custom("ramp${i}")) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(16.0)) |> Ui.height(Size.Px(12.0));
                (Ui.row(Ui.text(Role.Caption, low) :: (Ui.row(List.map(chip, List.range(0, 8))) |> Ui.gap(Gap.None)) :: Ui.text(Role.Caption, high) :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Small)) :: Nil
            };
        let need = match Layers.needs(s#layer) {
            case Some(k) if not Layers.isOpen(s#layer, s#village) => Ui.text(Role.Caption, "「${SkillText.name(k)}」を習得すると見える") :: Nil
            case _ => legend
        };
        let name = if (s#layer == Layer.Bare) "池に情報を重ねる" else Layers.name(s#layer);
        Ui.column(need ::: (Ui.button(name, Press.Show(World.nextLayer(s#layer))) :: Nil)) |> Ui.gap(Gap.Small) |> NamedItems.withUiName(ScreenPart.Kind.LayerBar)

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
        each ::: pops(h)

    def tag(name: String, s: String, w: Float64): Node =
        Ui.panel(Surface.KeyCap, Ui.text(Role.Custom("tag"), s) |> Ui.textAlign(Ui.TextAlign.Center)) |> Ui.variant(Variant.Custom(name)) |> Ui.padding(Gap.Px(4.0)) |> Ui.minWidth(w)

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
