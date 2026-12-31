/// 表紙（池をえらぶ）と、池へ向かう場面の字。
mod TitleView {
    use Site.Site
    use fge::Ui.{Align, Gap, Role, Size, Surface, Variant}
    use World.{Press, Trip}
    use fge::{NamedItems, Num, Ui}

    type alias Node = Ui.Node[Press]

    pub def title(words: Words.Words, site: Site, g: GameDoc.Rec): List[Node] =
        let head = Ui.column(Ui.text(Role.Display, g#title) :: Ui.text(Role.Custom("lead"), g#lead) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Center) |> Ui.anchor(Align.Center, Align.Start) |> NamedItems.withUiName(ScreenPart.Kind.Title);
        let card = s -> {
            let isOn = s == site;
            Ui.panel(Surface.Card, Ui.column(
                Ui.text(Role.Heading, StoryText.siteName(words, s)) :: Ui.text(Role.Caption, StoryText.siteLead(words, s)) :: Ui.spacer() :: Ui.text(Role.Caption, StoryText.siteGoal(words, s)) ::
                (if (isOn) Ui.button(g#startLabel, Press.Depart) |> Ui.variant(Variant.Primary) |> Ui.initialFocus else Ui.button("ようすを見る", Press.Pick(s))) :: Nil) |> Ui.gap(Gap.Small))
                |> Ui.variant(Variant.Custom("glass")) |> Ui.selected(isOn) |> Ui.padding(Gap.Px(20.0)) |> Ui.width(Size.Px(360.0)) |> Ui.height(Size.Px(236.0)) |> Ui.key(Ui.Key.Name("card ${s}"))
        };
        let cards = Ui.row(card(Site.Terrace) :: card(Site.Valley) :: card(Site.Fringe) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.End) |> Ui.anchor(Align.Center, Align.End) |> NamedItems.withUiName(ScreenPart.Kind.StageCards);
        head :: cards :: Nil

    pub def travel(words: Words.Words, t: Trip, g: GameDoc.Rec): List[Node] =
        let done = Int32.toFloat64(t#day) / Int32.toFloat64(Pond.spinUpDays());
        (Ui.panel(Surface.Window, Ui.column(
            Ui.text(Role.Heading, StoryText.siteName(words, t#site)) :: Ui.text(Role.Body, g#travelLabel) ::
            (Ui.progressBar(Num.clamp01(done)) |> Ui.width(Size.Px(360.0)) |> Ui.height(Size.Px(10.0))) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Center))
            |> Ui.variant(Variant.Custom("glass")) |> Ui.padding(Gap.Px(20.0)) |> Ui.anchor(Align.Center, Align.End) |> NamedItems.withUiName(ScreenPart.Kind.Travel)) :: Nil
}
