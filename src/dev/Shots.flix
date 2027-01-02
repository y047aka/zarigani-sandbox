// WhyNot: 描き出しの物（HeadlessRender・HeadlessFont・java.io）を引かない — Game.app から engine_tools へつながり、ブラウザ版で組めなくなる。
/// 描き出しと確かめに使う場面。どれも自動で遊ぶ役（Rehearsal）が決まった日まで進めて作るので、何度作っても同じ絵になる。
mod Shots {
    use Site.Site
    use Story.Story
    use fge::Vec2

    // WhyNot: 場面の名前は project.json の shots（bin/fge render の使い方に出す写し。Go が JVM を起こさず読む）と assets/*.scenes.json の name にもある。足したらそちらへも足す。
    pub def names(): List[String] = List.map(fst, table())

    pub def worldOf(name: String, _res: Res.Res): Option[World.World] =
        List.find(p -> fst(p) == name, table()) |> Option.map(p -> { let (_, f) = p; f({ t = 2.0 | World.initial() }) })

    // WhyNot: 各場面は World を組む関数のまま持つ。SHOT で 1 枚だけ生成するときに、選ばれなかった場面を組まない。
    def table(): List[(String, World.World -> World.World)] =
        ("title", w -> w) ::
        ("travel", w -> List.foldLeft((acc, _) -> World.step(Rehearsal.steering(Vec2.zero()), 0.1, acc), World.press(World.Press.Depart, w), List.range(0, 35))) ::
        ("terrace", Rehearsal.playing(Site.Terrace, 40)) ::
        ("splash", w -> Rehearsal.walked({ x = 1.0, y = 0.0 }, 34, Rehearsal.playing(Site.Valley, 75, w))) ::
        ("valley", Rehearsal.playing(Site.Valley, 75)) ::
        ("valley_late", Rehearsal.playing(Site.Valley, 820)) ::
        ("fringe", Rehearsal.playing(Site.Fringe, 100)) ::
        ("fringe_clear", Rehearsal.playing(Site.Fringe, 1130)) ::
        ("winter_pond", Rehearsal.playing(Site.Valley, 215)) ::
        ("spring", Rehearsal.playing(Site.Valley, 345)) ::
        ("autumn", Rehearsal.playing(Site.Fringe, 193)) ::
        ("snow", Rehearsal.playing(Site.Terrace, 259)) ::
        ("layer", w -> World.press(World.Press.Show(World.Layer.Total), Rehearsal.playing(Site.Valley, 120, w))) ::
        ("layer_oxygen", w -> World.press(World.Press.Show(World.Layer.Oxygen), Rehearsal.playing(Site.Valley, 80, w))) ::
        ("layer_suitability", w -> World.press(World.Press.Show(World.Layer.Suitability), Rehearsal.playing(Site.Valley, 80, w))) ::
        ("layer_food", w -> World.press(World.Press.Show(World.Layer.Food), Rehearsal.playing(Site.Valley, 80, w))) ::
        ("layer_list", w -> World.press(World.Press.ChooseLayer(true), Rehearsal.playing(Site.Valley, 60, w))) ::
        ("skills", opening(World.Panel.Menu(World.Tab.Skills), Site.Fringe, 60)) ::
        ("report", opening(World.Panel.Season, Site.Valley, 123)) ::
        ("report_past", looking({ ago = 2, page = World.Page.Harvest, pond = 0, peek = Some(("chart-months", 14)) }, Site.Valley, 820)) ::
        ("report_sizes", looking({ ago = 0, page = World.Page.Sizes, pond = 0, peek = None }, Site.Valley, 820)) ::
        ("report_pond", looking({ ago = 0, page = World.Page.Pond, pond = 0, peek = None }, Site.Terrace, 200)) ::
        ("report_pair", looking({ ago = 1, page = World.Page.Harvest, pond = 0, peek = None }, Site.Fringe, 1130)) ::
        ("waters", opening(World.Panel.Menu(World.Tab.Waters), Site.Valley, 400)) ::
        ("story", opening(World.Panel.Told(Site.Terrace, Story.Welcome(Site.Terrace)), Site.Terrace, 0)) ::
        ("winter_talk", opening(World.Panel.Winter, Site.Valley, 168)) ::
        ("library", opening(World.Panel.Menu(World.Tab.Library), Site.Terrace, 10)) ::
        ("quit", w -> World.askQuit(Rehearsal.playing(Site.Terrace, 10, w))) ::
        Nil

    /// 池を進めてから、レポートの desk の所を開く。
    def looking(desk: World.Desk, site: Site, days: Int32, w: World.World): World.World =
        World.press(World.Press.Look(desk), opening(World.Panel.Menu(World.Tab.Report), site, days, w))

    /// 池を進めてから、窓を開いた所。
    def opening(panel: World.Panel, site: Site, days: Int32, w: World.World): World.World = World.press(World.Press.Open(panel), Rehearsal.playing(site, days, w))
}
