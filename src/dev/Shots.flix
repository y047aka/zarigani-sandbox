// WhyNot: 描き出しの物（HeadlessRender・HeadlessFont・java.io）を引かない — Game.app から engine_tools へつながり、ブラウザ版で組めなくなる。
/// 描き出しと確かめに使う場面。どれも自動で遊ぶ役（Rehearsal）が決まった日まで進めて作るので、何度作っても同じ絵になる。
mod Shots {
    use Site.Site

    // WhyNot: 場面の名前は project.json の shots（bin/fge render の使い方に出す写し。Go が JVM を起こさず読む）と assets/*.scenes.json の name にもある。足したらそちらへも足す。
    pub def names(): List[String] = List.map(fst, table())

    pub def worldOf(name: String, _res: Res.Res): Option[World.World] =
        List.find(p -> fst(p) == name, table()) |> Option.map(p -> { let (_, f) = p; f({ t = 2.0 | World.initial() }) })

    // WhyNot: 各場面は World を組む関数のまま持つ。SHOT で 1 枚だけ生成するときに、選ばれなかった場面を組まない。
    def table(): List[(String, World.World -> World.World)] =
        ("title", w -> w) ::
        ("terrace", Rehearsal.playing(Site.Terrace, 40)) ::
        ("valley", Rehearsal.playing(Site.Valley, 75)) ::
        ("valley_late", Rehearsal.playing(Site.Valley, 820)) ::
        ("fringe", Rehearsal.playing(Site.Fringe, 100)) ::
        ("fringe_clear", Rehearsal.playing(Site.Fringe, 1130)) ::
        Nil
}
