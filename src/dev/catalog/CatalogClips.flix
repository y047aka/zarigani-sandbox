/// カタログに載せる動く説明。1 本で 1 つの事だけを見せる。
mod CatalogClips {
    use RuleCatalog.Kind
    use Site.Site
    use World.Mouse
    use fge::{Camera3d, GameCatalog, Vec2}

    pub def all(): List[GameCatalog.Clip[World.World]] = List.map(rule, List.filter(hasClip, GameCatalog.Entry.all()))

    /// 動く説明のあるルールか。ほかは、止まった場面の絵で見せる。
    def hasClip(k: Kind): Bool = match k {
        case Kind.Light => false
        case Kind.Crew => false
        case Kind.Waters => false
        case Kind.Places => false
        case Kind.Feeding => false
        case Kind.Habit => false
        case Kind.Survival => false
        case Kind.Breeding => false
        case _ => true
    }

    def still(): World.Input = { way = Vec2.zero(), cursor = Vec2.zero(), mouse = Mouse.Up, isOnUi = false, wheel = 0.0, commands = Nil, tune = TuneDoc.rec(TuneDoc.defaults()), ecology = EcologyDoc.defaults() }

    /// 谷の池の、いちばん手前の罠が画面のどこにあるか。
    def trapSpot(w: World.World): Vec2.Vec2 = match World.sessionOf(w) |> Option.flatMap(s -> List.head(s#village#ponds)) {
        case None => Vec2.zero()
        case Some(p) =>
            let spot = List.last(Set.toList(Map.keysOf(p#traps))) |> Option.map(k -> Site.tile(k, p#chart));
            Option.flatMap(t -> Camera3d.worldToScreen(World.cameraOf(w), World.size(), Stage.toWorld(Stage.plotOf(Pond.site(p)), { x = Int32.toFloat64(t#x), y = Int32.toFloat64(t#y) }, 0.0)), spot) |> Option.getWithDefault(Vec2.zero())
    }

    def rule(k: Kind): GameCatalog.Clip[World.World] =
        let clip = (seconds, first, input) -> GameCatalog.stepClip({ name = GameCatalog.idOf(k), seconds = seconds, first = first, next = (tick, w) -> World.step(input(tick, w), 1.0 / 60.0, w) });
        let pond = (site, days) -> () -> Rehearsal.playing(site, days, World.initial());
        match k {
            case Kind.Walk => clip(3.0, pond(Site.Terrace, 20), (tick, _) -> { way = { x = if (tick < 90) 1.0 else -1.0, y = 0.0 } | still() })
            case Kind.Haul => clip(2.0, pond(Site.Valley, 40), (tick, w) -> { cursor = trapSpot(w), mouse = if (tick == 20) Mouse.Clicked else Mouse.Up | still() })
            case Kind.Move =>
                let from1 = trapSpot(pond(Site.Valley, 40)());
                clip(2.5, pond(Site.Valley, 40), (tick, _) -> {
                    let go = Float64.min(1.0, Float64.max(0.0, Int32.toFloat64(tick - 25) / 70.0));
                    { cursor = { x = from1#x + (640.0 - from1#x) * go, y = from1#y + (400.0 - from1#y) * go }, mouse = if (tick < 15) Mouse.Up else if (tick == 15) Mouse.Clicked else if (tick < 110) Mouse.Held else Mouse.Up | still() }
                })
            case Kind.Days => clip(4.0, pond(Site.Valley, 170), (_, _) -> still())
            case _ => clip(3.0, () -> World.press(World.Press.Show(World.Layer.Depth), pond(Site.Valley, 60)()), (tick, _) -> { cursor = { x = 520.0 + 2.5 * Int32.toFloat64(tick), y = 320.0 } | still() })
        }
}
