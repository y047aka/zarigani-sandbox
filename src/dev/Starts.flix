mod Starts {
    use Site.Site
    use fge::Resources

    /// 登録簿。先頭が起動の既定。
    pub def all(): List[Resources.Start[Res.Res, World.World]] =
        { name = "title", doc = "表紙（起動の既定）", args = Map.empty(), build = (_, w, _) -> Ok(w) } ::
        { name = "pond", doc = "池 site（terrace・valley・fringe）を、自動で遊ぶ役が days 日手入れした所", args = Map#{"site" => "terrace", "days" => "0"}, build = pond } :: Nil

    def pond(_res: Res.Res, w: World.World, args: Map[String, String]): Result[String, World.World] =
        forM (
            site <- siteOf(Map.getWithDefault("site", "", args));
            days <- Int32.fromString(Map.getWithDefault("days", "0", args)) |> Option.toOk("days は整数")
        ) yield Rehearsal.playing(site, days, w)

    def siteOf(name: String): Result[String, Site] = match name {
        case "terrace" => Ok(Site.Terrace)
        case "valley" => Ok(Site.Valley)
        case "fringe" => Ok(Site.Fringe)
        case _ => Err("site は terrace・valley・fringe（'${name}'）")
    }
}
