/// 日を止めて読む窓。知らせの説明・冬の話し合い・季節のレポート・メニュー。
mod Panels {
    use Catches.Means
    use Pond.Pond
    use Site.Site
    use Skill.Skill
    use Story.Story
    use fge::Ui.{Align, Gap, Justify, Role, Size, Surface, Variant}
    use Village.Village
    use Water.Winter
    use World.{Layer, Panel, Press, Session, Tab}
    use fge::{NamedItems, Num, Sort, Ui}

    type alias Node = Ui.Node[Press]

    pub def view(panel: Panel, s: Session): Node = match panel {
        case Panel.Told(site, story) => told(site, story, s)
        case Panel.Winter => winter(s)
        case Panel.Season => season(s)
        case Panel.Menu(tab) => menu(tab, s)
    }

    def window(name: String, w: Float64, children: List[Node]): Node =
        Ui.panel(Surface.Window, Ui.column(children) |> Ui.gap(Gap.Large)) |> Ui.padding(Gap.Px(24.0)) |> Ui.width(Size.Px(w)) |> Ui.modal |> Ui.key(Ui.Key.Name(name))

    /// 閉じるボタンの列。次の池へ移れるときは、そのボタンも並べる。
    def footer(s: Session): Node =
        let onward = World.nextSite(s) |> Option.map(site -> Ui.button("${StoryText.siteName(site)}へ", Press.GoNext(site)) |> Ui.variant(Variant.Primary)) |> Option.toList;
        Ui.row(onward ::: (Ui.button("つづける", Press.Close) |> Ui.initialFocus) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.justify(Justify.End)

    def told(site: Site, story: Story, s: Session): Node =
        let onward = if (Story.isEnding(story)) footer(s) else Ui.row((Ui.button("つづける", Press.Close) |> Ui.initialFocus |> Ui.variant(Variant.Primary)) :: Nil) |> Ui.justify(Justify.End);
        window("told ${story}", 740.0,
            Ui.column(Ui.text(Role.Caption, StoryText.siteName(site)) :: Ui.text(Role.Heading, StoryText.headline(story)) :: Nil) ::
            (Ui.column(List.map(line -> Ui.text(Role.Body, line), StoryText.body(story))) |> Ui.gap(Gap.Medium)) ::
            onward :: Nil) |> Ui.onPress(Press.Close) |> NamedItems.withUiName(ScreenPart.Kind.StoryWindow)

    // ---- 冬の話し合い ----

    def winter(s: Session): Node =
        let v = s#village;
        let choice = (title, line, plan, isOpen, need) ->
            Ui.panel(Surface.Card, Ui.column(
                Ui.text(Role.Custom("lead"), title) :: Ui.text(Role.Caption, line) :: Ui.spacer() ::
                (if (isOpen) Ui.button("これにする", Press.Decide(plan)) else Ui.text(Role.Caption, need)) :: Nil) |> Ui.gap(Gap.Medium))
                |> Ui.padding(Gap.Px(16.0)) |> Ui.width(Size.Px(304.0)) |> Ui.height(Size.Px(270.0));
        window("winter", 1000.0,
            Ui.column(Ui.text(Role.Heading, "この冬、池の水をどうする？") :: Ui.text(Role.Caption, "春までのあいだの水位を、池を管理する人たちと決めます。") :: Nil) ::
            (Ui.row(
                choice("池干しと捕獲", "水を抜き、大勢で一度に捕る。水草の種が目をさまし、コイも除ける。罠はしばらく使えない。", Winter.DrainPond, Village.canDrain(v), "「池干しと捕獲」が要る") ::
                choice("冬の水位下げ", "途中まで下げて、サギを呼ぶ。罠は続けられ、魚は深い所で冬を越せる。", Winter.LowerWater, Village.canLower(v), "「冬の水位下げ」が要る") ::
                choice("このまま", "水を下げない。ザリガニは巣穴で冬を越す。", Winter.KeepWater, true, "") :: Nil) |> Ui.gap(Gap.Medium)) :: Nil)
            |> NamedItems.withUiName(ScreenPart.Kind.WinterWindow)

    // ---- 季節のレポート ----

    def season(s: Session): Node = match s#report {
        case None => Ui.none()
        case Some(r) =>
            window("season ${r#year} ${r#season}", 1080.0,
                (Ui.row(Ui.text(Role.Heading, "${r#year}年目・${Cal.seasonName(r#season)}のレポート") :: (if (r#isFinal) Ui.text(Role.Heading, starText(Village.stars(s#village))) :: Nil else Nil)) |> Ui.justify(Justify.SpaceBetween)) ::
                report(r) :: footer(s) :: Nil) |> Ui.onPress(Press.Close) |> NamedItems.withUiName(ScreenPart.Kind.SeasonWindow)
    }

    def starText(n: Int32): String = String.repeat(n, "★") + String.repeat(3 - n, "☆")

    def report(r: Village.Report): Node =
        Ui.row(List.map(p -> pondReport(List.length(r#ponds) > 1, p) |> Ui.width(Size.Grow(1.0)), r#ponds)) |> Ui.gap(Gap.Large)

    def pondReport(isNamed: Bool, r: Pond.Report): Node =
        let got = List.map(m -> (m, Census.total(Catches.got(m, r#caught))), Catches.all()) |> List.filter(x -> snd(x) >= 0.5) |> Sort.sortStableBy(x -> 0.0 - snd(x)) |> List.take(5);
        let top = List.foldLeft((m, x) -> Float64.max(m, snd(x)), 1.0, got);
        let all = Catches.total(r#caught);
        let line = x -> {
            let (m, n) = x;
            Ui.row((Ui.oneLine(Role.Caption, Catches.label(m)) |> Ui.width(Size.Px(130.0))) :: (Ui.progressBar(n / top) |> Ui.width(Size.Grow(1.0)) |> Ui.height(Size.Px(10.0))) ::
                (Ui.oneLine(Role.Caption, "${Num.roundInt(n)}匹") |> Ui.width(Size.Px(84.0)) |> Ui.textAlign(Ui.TextAlign.End)) :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Small)
        };
        let change = (label, before, after, unit) -> Ui.row((Ui.text(Role.Caption, label) |> Ui.width(Size.Px(130.0))) :: Ui.text(Role.Body, "${before} → ${after}${unit}") :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Small);
        let rest = match (r#start#remaining, r#end#remaining) {
            case (Some(a), Some(b)) => change("のこり推定", Num.roundInt(a), Num.roundInt(b), "匹") :: Nil
            case (None, Some(b)) => Ui.text(Role.Body, "のこり推定　${Hud.rough(b)}") :: Nil
            case _ => Nil
        };
        let entered = if (r#end#entered > r#start#entered) Ui.text(Role.Caption, "水路から ${r#end#entered - r#start#entered}匹が入ってきた") :: Nil else Nil;
        let yearAgo = Option.map(n -> Ui.text(Role.Caption, "1年前の同じ季節は ${Num.roundInt(n)}匹"), r#yearAgo) |> Option.toList;
        Ui.column(
            (if (isNamed) Ui.text(Role.Body, StoryText.siteName(r#site)) :: Nil else Nil) :::
            (Ui.text(Role.Body, "この季節に ${Num.roundInt(all)}匹を捕獲") :: yearAgo) :::
            ((Ui.column(List.map(line, got)) |> Ui.gap(Gap.Small)) ::
            change("水草の広がり", Num.roundInt(100.0 * r#start#plant), Num.roundInt(100.0 * r#end#plant), "%") ::
            change("水の透明度", Num.roundInt(r#start#transparency), Num.roundInt(r#end#transparency), "cm") :: rest ::: entered) :::
            List.map(t -> Ui.panel(Surface.Item, Ui.text(Role.Body, TroubleText.line(t))) |> Ui.padding(Gap.Small), r#troubles)) |> Ui.gap(Gap.Medium)

    // ---- メニュー ----

    def tabs(): List[(Tab, String)] = (Tab.Report, "レポート") :: (Tab.Skills, "スキル") :: (Tab.Waters, "水辺") :: (Tab.Events, "できごと") :: (Tab.Library, "資料") :: Nil

    def menu(tab: Tab, s: Session): Node =
        let bar = Ui.row(List.map(x -> { let (t, label) = x; Ui.button(label, Press.Open(Panel.Menu(t))) |> Ui.selected(t == tab) }, tabs()) :::
            (Ui.spacer() :: Ui.button("池をえらぶ", Press.BackToTitle) :: Ui.button("終わる", Press.AskQuit) :: Ui.button("とじる", Press.Close) :: Nil))
            |> Ui.gap(Gap.Small);
        let content = match tab {
            case Tab.Report => reports(s)
            case Tab.Skills => SkillTree.view(s)
            case Tab.Waters => waters(s)
            case Tab.Events => events(s)
            case Tab.Library => library(s)
        };
        Ui.panel(Surface.Window, Ui.column(bar :: (content |> Ui.height(Size.Grow(1.0))) :: Nil) |> Ui.gap(Gap.Large) |> Ui.align(Align.Stretch) |> Ui.height(Size.Percent(1.0)))
            |> Ui.padding(Gap.Px(20.0)) |> Ui.width(Size.Px(1232.0)) |> Ui.height(Size.Px(684.0)) |> Ui.modal |> Ui.onPress(Press.Close) |> Ui.key(Ui.Key.Name("menu")) |> NamedItems.withUiName(ScreenPart.Kind.Menu)

    def reports(s: Session): Node =
        let body = match s#report {
            case None => Ui.text(Role.Body, "季節が変わると、ここにレポートが届きます。") :: Nil
            case Some(r) => Ui.text(Role.Heading, "${r#year}年目・${Cal.seasonName(r#season)}のレポート") :: report(r) :: Nil
        };
        let onward = World.nextSite(s) |> Option.map(site -> Ui.button("${StoryText.siteName(site)}へ", Press.GoNext(site)) |> Ui.variant(Variant.Primary)) |> Option.toList;
        Ui.column(body ::: onward) |> Ui.gap(Gap.Large) |> Ui.align(Align.Start)

    def waters(s: Session): Node =
        let v = s#village;
        let pond = p -> {
            let goal = (g: Pond.Goal) -> Ui.row(
                (Ui.oneLine(Role.Caption, g#label) |> Ui.width(Size.Px(150.0))) ::
                (Ui.progressBar(Num.clamp01(g#now / g#target)) |> Ui.width(Size.Grow(1.0)) |> Ui.height(Size.Px(12.0))) ::
                (Ui.oneLine(Role.Caption, "${Num.floorInt(g#now)}／${Num.roundInt(g#target)}${g#unit}${if (Pond.isMet(g)) "●" else ""}") |> Ui.width(Size.Px(150.0)) |> Ui.textAlign(Ui.TextAlign.End)) :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Small);
            let others = Natives.Native.Funa :: Natives.Native.Loach :: Natives.Native.Snail :: Nil;
            Ui.column(
                Ui.text(Role.Heading, StoryText.siteName(Pond.site(p))) ::
                Ui.text(Role.Caption, if (Pond.site(p) == Site.Terrace) "この池の目標は、最後の1匹まで捕りきること。" else "すべてが目標に届くと、池がよみがえる。") ::
                List.map(goal, Pond.goals(p)) :::
                (Ui.text(Role.Body, "透明度 ${Num.roundInt(Pond.transparency(p))}cm　${phaseText(p)}") ::
                Ui.text(Role.Caption, String.intercalate("　", List.map(n -> "${Natives.name(n)} ${Num.floorInt(Natives.countOf(n, p#natives))}", others)) + (if (p#carp > 0) "　コイ ${p#carp}" else "")) :: Nil)) |> Ui.gap(Gap.Medium) |> Ui.width(Size.Grow(1.0))
        };
        Ui.column((Ui.row(List.map(pond, v#ponds)) |> Ui.gap(Gap.Large)) :: Nil)

    def phaseText(p: Pond): String = match Pond.phase(p) {
        case Pond.Stage.Teeming => "ザリガニが大繁殖"
        case Pond.Stage.Declining => "ザリガニが減ってきた"
        case Pond.Stage.Sparse => "ザリガニはわずか"
        case Pond.Stage.Gone => "ザリガニはいない"
    }

    def events(s: Session): Node =
        let rows = List.toVector(s#events);
        Ui.list("events", Vector.length(rows), i -> {
            let (day, t) = Vector.get(i, rows);
            Ui.button("${Cal.fullText(day)}　${StoryText.headline(t#story)}", Press.Open(Panel.Told(t#site, t#story)))
        })

    def library(s: Session): Node =
        let topics = Library.topics();
        let index = Ui.column(List.mapWithIndex((i, t) -> Ui.button(t#title, Press.Topic(i)) |> Ui.selected(i == s#topic), topics)) |> Ui.gap(Gap.Small) |> Ui.width(Size.Px(190.0));
        let page = match List.nth(s#topic, topics) {
            case None => Ui.none()
            case Some(t) => Ui.column(
                Ui.text(Role.Heading, t#title) ::
                List.map(f -> Ui.column(Ui.text(Role.Body, f#text) :: Ui.text(Role.Caption, "出典：${f#source}") :: Nil), t#facts) :::
                (if (List.isEmpty(t#game)) Nil else Ui.panel(Surface.Item, Ui.column(Ui.text(Role.Caption, "このゲームでは") :: List.map(line -> Ui.text(Role.Body, line), t#game)) |> Ui.gap(Gap.Small)) |> Ui.padding(Gap.Medium) :: Nil)) |> Ui.gap(Gap.Large)
        };
        Ui.row(index :: (page |> Ui.width(Size.Grow(1.0))) :: Nil) |> Ui.gap(Gap.Large) |> Ui.align(Align.Start)
}
