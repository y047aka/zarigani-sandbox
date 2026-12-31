/// 日を止めて読む窓。知らせの説明・冬の話し合い・季節のレポート・メニュー。
mod Panels {
    use Site.Site
    use Story.Story
    use fge::Ui.{Align, Gap, Justify, Role, Size, Surface, Variant}
    use Water.Winter
    use World.{Panel, Press, Session, Tab}
    use fge::{NamedItems, Ui}

    type alias Node = Ui.Node[Press]

    pub def view(words: Words.Words, panel: Panel, s: Session): Node = match panel {
        case Panel.Told(site, story) => told(words, site, story, s)
        case Panel.Winter => winter(s)
        case Panel.Season => season(words, s)
        case Panel.Menu(tab) => menu(words, tab, s)
    }

    /// いちばん上の窓に出ているグラフ。
    pub def charts(w: World.World): List[Chart.Chart] = match World.sessionOf(w) {
        case None => Nil
        case Some(s) => match s#panels {
            case Panel.Season :: _ => Reports.shown(1, s)
            case Panel.Menu(Tab.Report) :: _ => Reports.shown(s#desk#ago, s)
            case Panel.Menu(Tab.Waters) :: _ => Shore.shown(s)
            case _ => Nil
        }
    }

    def window(name: String, w: Float64, children: List[Node]): Node =
        Ui.panel(Surface.Window, Ui.column(children) |> Ui.gap(Gap.Large)) |> Ui.padding(Gap.Px(24.0)) |> Ui.width(Size.Px(w)) |> Ui.modal |> Ui.key(Ui.Key.Name(name))

    /// 閉じるボタンの列。次の池へ移れるときは、そのボタンも並べる。
    def footer(words: Words.Words, s: Session): Node =
        let onward = World.nextSite(s) |> Option.map(site -> Ui.button("${StoryText.siteName(words, site)}へ", Press.GoNext(site)) |> Ui.variant(Variant.Primary)) |> Option.toList;
        Ui.row(onward ::: (Ui.button("つづける", Press.Close) |> Ui.initialFocus) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.justify(Justify.End)

    def told(words: Words.Words, site: Site, story: Story, s: Session): Node =
        let onward = if (Story.isEnding(story)) footer(words, s) else Ui.row((Ui.button("つづける", Press.Close) |> Ui.initialFocus |> Ui.variant(Variant.Primary)) :: Nil) |> Ui.justify(Justify.End);
        window("told ${story}", 740.0,
            Ui.column(Ui.text(Role.Caption, StoryText.siteName(words, site)) :: Ui.text(Role.Heading, StoryText.headline(words, story)) :: Nil) ::
            (Ui.column(List.map(line -> Ui.text(Role.Body, line), StoryText.body(words, story))) |> Ui.gap(Gap.Medium)) ::
            onward :: Nil) |> Ui.onPress(Press.Close) |> NamedItems.withUiName(ScreenPart.Kind.StoryWindow)

    /// 終了の確認。
    pub def askQuit(g: GameDoc.Rec): Node =
        Ui.panel(Surface.Window, Ui.column(
            Ui.text(Role.Body, g#quitPrompt) ::
            (Ui.row(Ui.button(g#quitYes, Press.QuitYes) :: (Ui.button(g#quitNo, Press.QuitNo) |> Ui.variant(Variant.Primary) |> Ui.initialFocus) :: Nil) |> Ui.gap(Gap.Medium)) :: Nil)
            |> Ui.gap(Gap.Large) |> Ui.align(Align.Center)) |> Ui.padding(Gap.Px(28.0)) |> Ui.modal |> Ui.onPress(Press.QuitNo) |> Ui.key(Ui.Key.Name("quit"))
            |> NamedItems.withUiName(ScreenPart.Kind.QuitPrompt)

    // ---- 冬の話し合い ----

    def winter(s: Session): Node =
        let v = s#village;
        let choice = (title, line, plan, isOpen, need) ->
            Ui.panel(Surface.Card, Ui.column(
                Ui.text(Role.Custom("lead"), title) :: Ui.text(Role.Caption, line) :: Ui.spacer() ::
                (if (isOpen) Ui.button("これにする", Press.Decide(plan)) else Ui.text(Role.Caption, need)) :: Nil) |> Ui.gap(Gap.Medium))
                |> Ui.padding(Gap.Px(16.0)) |> Ui.width(Size.Px(309.0)) |> Ui.height(Size.Px(270.0));
        window("winter", 1000.0,
            Ui.column(Ui.text(Role.Heading, "この冬、池の水をどうする？") :: Ui.text(Role.Caption, "春までのあいだの水位を、池を管理する人たちと決めます。") :: Nil) ::
            (Ui.row(
                choice("池干しと捕獲", "水を抜き、大勢で一度に捕る。水草の種が目をさまし、コイも除ける。罠はしばらく使えない。", Winter.DrainPond, Village.canDrain(v), "「池干しと捕獲」が要る") ::
                choice("冬の水位下げ", "途中まで下げて、サギを呼ぶ。罠は続けられ、魚は深い所で冬を越せる。", Winter.LowerWater, Village.canLower(v), "「冬の水位下げ」が要る") ::
                choice("このまま", "水を下げない。ザリガニは巣穴で冬を越す。", Winter.KeepWater, true, "") :: Nil) |> Ui.gap(Gap.Medium)) :: Nil)
            |> NamedItems.withUiName(ScreenPart.Kind.WinterWindow)

    // ---- 季節のレポート ----

    /// 季節が終わった所で出す、その季節のレポート。
    def season(words: Words.Words, s: Session): Node = match Village.reportAgo(1, s#village) {
        case None => Ui.none()
        case Some(r) =>
            window("season ${r#year} ${r#season}", 1232.0,
                (Ui.row(Ui.text(Role.Heading, "${Reports.titleOf(1, r)}のレポート") :: (if (r#isFinal) Ui.text(Role.Heading, starText(Village.stars(s#village))) :: Nil else Nil) ::: Ui.spacer() :: Reports.pages(words, 1, s)) |> Ui.gap(Gap.Small) |> Ui.align(Align.Center)) ::
                Reports.view(words, 1, r, s) :: footer(words, s) :: Nil) |> NamedItems.withUiName(ScreenPart.Kind.SeasonWindow)
    }

    def starText(n: Int32): String = String.repeat(n, "★") + String.repeat(3 - n, "☆")

    // ---- メニュー ----

    def tabs(): List[(Tab, String)] = (Tab.Report, "レポート") :: (Tab.Skills, "スキル") :: (Tab.Waters, "水辺") :: (Tab.Events, "できごと") :: (Tab.Library, "資料") :: Nil

    def menu(words: Words.Words, tab: Tab, s: Session): Node =
        let bar = Ui.row(List.map(x -> { let (t, label) = x; Ui.button(label, Press.Open(Panel.Menu(t))) |> Ui.selected(t == tab) }, tabs()) :::
            (Ui.spacer() :: Ui.button("池をえらぶ", Press.BackToTitle) :: Ui.button("終わる", Press.AskQuit) :: Ui.button("とじる", Press.Close) :: Nil))
            |> Ui.gap(Gap.Small);
        let content = match tab {
            case Tab.Report => reports(words, s)
            case Tab.Skills => SkillTree.view(words, s)
            case Tab.Waters => Shore.view(words, s)
            case Tab.Events => events(words, s)
            case Tab.Library => library(words, s)
        };
        Ui.panel(Surface.Window, Ui.column(bar :: (content |> Ui.height(Size.Grow(1.0))) :: Nil) |> Ui.gap(Gap.Large) |> Ui.align(Align.Stretch) |> Ui.height(Size.Percent(1.0)))
            |> Ui.padding(Gap.Px(20.0)) |> Ui.width(Size.Px(1232.0)) |> Ui.height(Size.Px(684.0)) |> Ui.modal |> Ui.onPress(Press.Close) |> Ui.key(Ui.Key.Name("menu")) |> NamedItems.withUiName(ScreenPart.Kind.Menu)

    /// 次の池へ移れるときは、そのボタンも出す。
    def reports(words: Words.Words, s: Session): Node =
        let onward = World.nextSite(s) |> Option.map(site -> Ui.button("${StoryText.siteName(words, site)}へ", Press.GoNext(site)) |> Ui.variant(Variant.Primary) |> Ui.alignSelf(Align.End)) |> Option.toList;
        Ui.column(Reports.browse(words, s) :: onward) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Stretch)

    def events(words: Words.Words, s: Session): Node =
        let rows = List.toVector(s#events);
        Ui.list("events", Vector.length(rows), i -> {
            let (day, t) = Vector.get(i, rows);
            Ui.button("${Cal.fullText(day)}　${StoryText.headline(words, t#story)}", Press.Open(Panel.Told(t#site, t#story)))
        })

    def library(words: Words.Words, s: Session): Node =
        let topics = Library.topics(words);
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
