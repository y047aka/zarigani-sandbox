/// 遊びの状態と、入力から次の状態を作る規則。
mod World {
    use Pond.Pond
    use Site.Site
    use Skill.Skill
    use Story.Story
    use Village.{Report, Told, Village}
    use fge::{Camera3d, Num, Sort, Vec2, Vec3}

    pub type alias Input = { way = Vec2.Vec2, cursor = Vec2.Vec2, mouse = Mouse, isOnUi = Bool, wheel = Float64, commands = List[Command], tune = TuneDoc.Rec, ecology = EcologyDoc.Doc }

    /// 左のボタン。Clicked は部品の無い所を、OnStick は歩くスティックの上で押している間。ほかの部品の上で押した分は Held になる。
    pub enum Mouse with Eq, ToString { case Up case Clicked case OnStick case Held }

    /// キーで出す指示。
    pub enum Command with Eq, ToString { case ToggleMenu case OpenSkills case ToggleLayers }

    pub enum Quit with Eq, ToString { case Playing case Asking case Confirmed }

    pub enum Tab with Eq, Order, ToString { case Report case Skills case Waters case Events case Library }

    /// 池の上に重ねて見せる情報。
    pub enum Layer with Eq, Order, ToString { case Bare case Recent case Total case Warmth case Oxygen case Suitability case Food case Depth case Plants case TrapEase case Adults case Burrows }

    /// 開いている間、日が進まない窓。
    pub enum Panel with Eq, ToString {
        case Menu(Tab)
        case Winter
        case Told(Site, Story)
        case Season
    }

    pub enum Grip with Eq, ToString {
        case Free
        case Trap(Int32, Int32)
        case Fence(Int32)
        case Stick
    }

    /// レポートの右に出すグラフの組。
    pub enum Page with Eq, ToString { case Harvest case Sizes case Pond }

    /// レポートと水辺で、いま見ている所。ago は何季節前か（0 は途中経過）、pond は何番目の池か、peek は押したグラフの名前と、その何本目か。
    pub type alias Desk = { ago = Int32, page = Page, pond = Int32, peek = Option[(String, Int32)] }

    pub type alias Notice = { told = Told, left = Float64, id = Int32 }
    pub type alias Pop = { pond = Int32, cell = Int32, n = Int32, age = Float64 }

    pub type alias Session = {
        village = Village, panels = List[Panel], report = Option[Report], notices = List[Notice], events = List[(Int32, Told)],
        layer = Layer, isChoosingLayer = Bool, aim = Option[(Int32, Int32)], grip = Grip, pointer = Option[(Int32, Vec2.Vec2)], pops = List[Pop], folk = List[Folk.Person], ripples = List[Ripple.Mark],
        zoom = Float64, chosen = Skill, topic = Int32, desk = Desk, count = Int32,
        // aim は、部品の無い所で指しているマス（池と番号）
        steer = Vec2.Vec2 // キーかスティックで、今歩かせている向き
    }

    /// 3 年ほうっておいた池を作りながら、池へ向かう場面。
    pub type alias Trip = { site = Site, known = Set[Skill], points = Int32, day = Int32, ponds = List[Pond] }

    pub enum Screen {
        case Title(Village)
        case Travel(Trip)
        case Play(Session)
    }

    pub type alias World = { t = Float64, screen = Screen, quit = Quit }

    /// 画面の UI で押した物。
    pub enum Press {
        case Pick(Site)
        case Depart
        case Open(Panel)
        case Close
        case Choose(Skill)
        case Learn(Skill)
        case Decide(Water.Winter)
        case ChooseLayer(Bool)
        case Show(Layer)
        case Allot(Int32)
        case Topic(Int32)
        case Look(Desk)
        case GoNext(Site)
        case BackToTitle
        case AskQuit
        case QuitYes
        case QuitNo
    }

    // WhyNot: 片方だけ変えない。project.json の designWidth・designHeight と同じ値でないと、盤と窓がずれる。
    def width(): Float64 = 1280.0
    def height(): Float64 = 720.0
    pub def size(): Vec2.Vec2 = { x = width(), y = height() }

    pub def initial(): World = { t = 0.0, screen = Screen.Title(preview(Site.Terrace)), quit = Quit.Playing }

    def fresh(law: EcologyDoc.Doc, site: Site): List[Pond.Pond] = List.map(s -> Pond.untended(law, Site.chart(s), 7), Village.pondsOf(site))

    /// 表紙に見せる、手入れを始める前の池。
    def preview(site: Site): Village =
        Village.open(site, fresh(EcologyDoc.defaults(), site), Set#{}, 0)

    def depart(site: Site, known: Set[Skill], points: Int32, w: World): World =
        { screen = Screen.Travel({ site = site, known = known, points = points, day = 0, ponds = fresh(EcologyDoc.defaults(), site) }) | w }

    // ---- 読む ----

    pub def villageOf(w: World): Village = match w#screen {
        case Screen.Title(v) => v
        case Screen.Travel(t) => { day = t#day, ponds = t#ponds | preview(t#site) }
        case Screen.Play(s) => s#village
    }

    pub def sessionOf(w: World): Option[Session] = match w#screen {
        case Screen.Play(s) => Some(s)
        case _ => None
    }

    pub def screenName(w: World): String = match w#screen {
        case Screen.Title(_) => "Title"
        case Screen.Travel(_) => "Travel"
        case Screen.Play(_) => "Play"
    }

    /// 歩くボタンを押せる場面か（池にいて、窓も終了の確認も出ていない）。
    pub def isWalkable(w: World): Bool = w#quit == Quit.Playing and Option.exists(s -> List.isEmpty(s#panels) and not Option.isEmpty(s#village#walker), sessionOf(w))

    def isStopped(s: Session): Bool = not List.isEmpty(s#panels) or (match s#grip {
        case Grip.Free => false
        case Grip.Stick => false
        case _ => true
    })

    def plots(v: Village): List[Stage.Plot] = List.map(p -> Stage.plotOf(Pond.site(p)), v#ponds)

    /// 表紙で首を振る真ん中。棚田の池は、地面の端が入らない側へ寄せる。
    def titleSway(site: Site): Float64 = if (site == Site.Terrace) -0.15 else 0.0

    pub def eyeOf(w: World): Stage.Eye = match w#screen {
        case Screen.Title(v) => let e = Stage.eyeOf(v#site); { yaw = e#yaw + titleSway(v#site) + 0.17 * Num.sin(w#t * 0.12), distance = e#distance * 0.94, pitch = 0.70 | Stage.lowered(0.17 * e#distance, e) }
        case Screen.Travel(t) => let e = Stage.eyeOf(t#site); { yaw = e#yaw + 0.25 * (1.0 - Int32.toFloat64(t#day) / Int32.toFloat64(Pond.spinUpDays())), distance = e#distance * 0.9, pitch = 0.62 | e }
        case Screen.Play(s) =>
            let e = Stage.eyeOf(s#village#site);
            match s#village#walker {
                case Some(me) if s#zoom > 0.0 => Stage.closer(Stage.toWorld(Stage.plotOf(s#village#site), me#at, 0.0), s#zoom, e)
                case _ => e
            }
    }

    pub def cameraOf(w: World): Camera3d.Camera3d = Stage.cameraOf(eyeOf(w))

    // ---- 進める ----

    pub def step(input: Input, dt: Float64, w0: World): World =
        let w = { t = w0#t + dt | w0 };
        if (w#quit != Quit.Playing) w
        else match w#screen {
            case Screen.Title(_) => w
            case Screen.Travel(t) => travel(input#tune, if (t#day == 0) under(input#ecology, t) else t, w)
            case Screen.Play(s) => { screen = Screen.Play(play(input, w#t, dt, cameraOf(w), s)) | w }
        }

    def daysPerFrame(): Int32 = 12

    // WhyNot: 途中の池の値を差し替えない。始めの 3 年と手入れの年で値が違うと、どちらの値の結果か分からない。
    /// 読み込んだ生態の値で 3 年を始める。
    def under(law: EcologyDoc.Doc, t: Trip): Trip = { ponds = fresh(law, t#site) | t }

    def travel(tune: TuneDoc.Rec, t: Trip, w: World): World =
        let last = Int32.min(Pond.spinUpDays(), t#day + daysPerFrame());
        let ponds = List.map(p -> List.foldLeft((q, d) -> Pond.neglect(d, q), p, List.range(t#day + 1, last + 1)), t#ponds);
        if (last < Pond.spinUpDays()) { screen = Screen.Travel({ day = last, ponds = ponds | t }) | w }
        else { screen = Screen.Play(begin(tune, Village.open(t#site, ponds, t#known, t#points))) | w }

    def freshDesk(): Desk = { ago = 0, page = Page.Harvest, pond = 0, peek = None }

    pub def begin(tune: TuneDoc.Rec, v: Village): Session =
        { village = v, panels = Panel.Told(v#site, Story.Welcome(v#site)) :: Nil, report = None, notices = Nil, events = (0, { site = v#site, story = Story.Welcome(v#site) }) :: Nil,
          layer = Layer.Bare, isChoosingLayer = false, aim = None, grip = Grip.Free, pointer = None, pops = Nil, folk = Folk.step(tune, v, 0.0, Nil), ripples = Nil,
          zoom = 0.0, chosen = Skill.DipNetting, topic = 0, desk = freshDesk(), count = 0, steer = Vec2.zero() }

    def play(input: Input, now: Float64, dt: Float64, cam: Camera3d.Camera3d, s0: Session): Session =
        let s1 = List.foldLeft((s, c) -> obey(c, s), { pointer = pointed(cam, input#cursor, s0#village), zoom = Num.clamp(0.0, 1.0, s0#zoom + input#wheel * input#tune#wheelZoom) | s0 }, input#commands);
        let s2 = if (List.isEmpty(s1#panels)) steered(input, handle(input, { aim = if (input#isOnUi) None else cellUnder(s1) | s1 })) else { grip = Grip.Free, aim = None, steer = Vec2.zero() | s1 };
        if (isStopped(s2)) s2
        else {
            let aged = { pops = List.filter(p -> p#age < 1.6, List.map(p -> { age = p#age + dt | p }, s2#pops)),
                         notices = List.filter(n -> n#left > 0.0, List.map(n -> { left = n#left - dt | n }, s2#notices)),
                         folk = Folk.step(input#tune, s2#village, dt, s2#folk) | s2 };
            let next = advance(dt, walk(input#tune, aged#steer, dt, aged));
            { ripples = Ripple.step(now, dt, seen(s0), seen(next), next#ripples) | next }
        }

    def seen(s: Session): Ripple.Seen =
        { village = s#village, folk = s#folk, caught = List.filter(p -> p#age == 0.0, s#pops) |> List.map(p -> (p#pond, p#cell, p#n)) }

    def obey(c: Command, s: Session): Session = match (c, s#panels) {
        case (Command.ToggleMenu, Nil) => { desk = freshDesk(), panels = Panel.Menu(Tab.Report) :: Nil | s }
        case (Command.ToggleMenu, Panel.Menu(_) :: rest) => { panels = rest | s }
        case (Command.OpenSkills, Nil) => { panels = Panel.Menu(Tab.Skills) :: Nil | s }
        case (Command.OpenSkills, Panel.Menu(_) :: rest) => { panels = rest | s }
        case (Command.ToggleLayers, Nil) => { isChoosingLayer = not s#isChoosingLayer | s }
        case _ => s
    }

    // ---- マウス ----

    def pointed(cam: Camera3d.Camera3d, cursor: Vec2.Vec2, v: Village): Option[(Int32, Vec2.Vec2)] =
        List.zip(List.range(0, List.length(v#ponds)), plots(v))
            |> List.filterMap(x -> { let (i, plot) = x; Stage.pointAt(plot, cam, size(), cursor) |> Option.map(at -> (i, plot#site, at)) })
            |> List.find(x -> { let (_, on, at) = x; at#y < 15.0 and Stage.awayAt(on, at) < 2.0 }) |> Option.map(x -> { let (i, _, at) = x; (i, at) })

    def cellUnder(s: Session): Option[(Int32, Int32)] = s#pointer |> Option.flatMap(x -> {
        let (i, at) = x;
        List.nth(i, s#village#ponds) |> Option.flatMap(p -> Walker.cellNear(at, p#chart)) |> Option.map(k -> (i, k))
    })

    def trapUnder(s: Session): Option[(Int32, Int32)] = s#pointer |> Option.flatMap(x -> {
        let (i, at) = x;
        List.nth(i, s#village#ponds) |> Option.flatMap(p ->
            List.map(k -> { let t = Site.tile(k, p#chart); let (dx, dy) = (Int32.toFloat64(t#x) - at#x, Int32.toFloat64(t#y) - at#y); (dx * dx + dy * dy, k) }, Set.toList(Map.keysOf(p#traps)))
                |> List.minimum |> Option.filter(n -> fst(n) < 0.8) |> Option.map(n -> (i, snd(n))))
    })

    def handle(input: Input, s: Session): Session = match s#grip {
        case Grip.Free =>
            if (input#mouse == Mouse.OnStick) { grip = Grip.Stick | s }
            else if (input#mouse != Mouse.Clicked or Water.isDrained(s#village#regime)) s
            else match trapUnder(s) {
                case Some((i, k)) => { grip = Grip.Trap(i, k) | s }
                case None => match cellUnder(s) {
                    case Some((i, k)) if Option.exists(p -> List.memberOf(k, p#fence), List.nth(i, s#village#ponds)) => { grip = Grip.Fence(i) | s }
                    case _ => s
                }
            }
        case Grip.Trap(i, k) =>
            if (input#mouse != Mouse.Up) s
            else {
                let v = match cellUnder(s) {
                    case Some((j, dest)) => if (j == i and dest != k) Village.moveTrap(i, k, dest, s#village) else Village.haul(i, k, s#village)
                    case None => s#village
                };
                popped(i, s#village, { village = v, grip = Grip.Free | s })
            }
        case Grip.Fence(i) =>
            if (input#mouse != Mouse.Up) s
            else { village = Option.flatMap(plot -> Some(Village.moveFence(i, plot, s#village)), fenceDest(i, s)) |> Option.getWithDefault(s#village), grip = Grip.Free | s }
        case Grip.Stick => if (input#mouse == Mouse.Up) { grip = Grip.Free | s } else s
    }

    /// 歩かせる向き。キーと指のスティックが先で、無ければマウスでつかんだスティックの倒した向き。
    def steered(input: Input, s: Session): Session =
        if (s#grip == Grip.Stick) { aim = None, steer = if (Vec2.isZeroApprox(input#way)) WalkPad.wayTo(size(), input#cursor) else input#way | s }
        else { steer = input#way | s }

    /// 囲いを離すと置かれる浅場。
    pub def fenceDest(i: Int32, s: Session): Option[List[Int32]] = match (s#pointer, List.nth(i, s#village#ponds)) {
        case (Some((j, at)), Some(p)) if i == j => Work.plotNear(at#x, at#y, p)
        case _ => None
    }

    // ---- 歩く・日が進む ----

    def walk(tune: TuneDoc.Rec, way: Vec2.Vec2, days: Float64, s: Session): Session =
        let (v, got) = Village.walk(tune, Stage.wayOn(s#village#site, way), days, s#village);
        match got {
            case Some((k, n)) if n >= 1.0 => { village = v, pops = { pond = 0, cell = k, n = Num.roundInt(n), age = 0.0 } :: s#pops | s }
            case _ => { village = v | s }
        }

    /// 池 i で、前より捕れた分の数を、その場所に浮かべる。
    def popped(i: Int32, before: Village, s: Session): Session = match (List.nth(i, before#ponds), List.nth(i, s#village#ponds)) {
        case (Some(p), Some(q)) =>
            let gains = Map.toList(q#places) |> List.map(x -> (snd(x) - Map.getWithDefault(fst(x), 0.0, p#places), fst(x)))
                |> List.filter(x -> fst(x) >= 1.0) |> Sort.sortStable |> List.reverse |> List.take(8);
            { pops = List.map(x -> { pond = i, cell = snd(x), n = Num.roundInt(fst(x)), age = 0.0 }, gains) ::: s#pops | s }
        case _ => s
    }

    def advance(days: Float64, s: Session): Session =
        let v = { clock = s#village#clock + days | s#village };
        if (v#clock < 1.0) { village = v | s }
        else {
            let (next, told, report) = Village.step({ clock = v#clock - 1.0 | v });
            let popular = List.foldLeft((acc, i) -> popped(i, v, acc), { village = next | s }, List.range(0, List.length(next#ponds)));
            absorb(told, report, popular)
        }

    /// 起きた出来事を、知らせ・記録・窓に振り分ける。
    pub def absorb(told: List[Told], report: Option[Report], s: Session): Session =
        let (endings, news) = List.partition(t -> Story.isEnding(t#story), told);
        let noted = { events = List.map(t -> (s#village#day, t), told) ::: s#events, count = s#count + List.length(told),
                      notices = List.take(3, List.mapWithIndex((i, t) -> { told = t, left = 8.0, id = s#count + i }, news) ::: s#notices) | s };
        let windows = List.map(t -> Panel.Told(t#site, t#story), endings)
            ::: (if (Option.nonEmpty(report)) Panel.Season :: Nil else Nil)
            ::: (if (s#village#isWinterPlan and not List.memberOf(Panel.Winter, s#panels)) Panel.Winter :: Nil else Nil);
        { panels = s#panels ::: windows, desk = if (Option.nonEmpty(report)) freshDesk() else s#desk, report = if (Option.nonEmpty(report)) report else s#report | noted }

    // ---- 窓とボタン ----

    /// 手入れを終えて次の池へ移れるか。目標に届くか、最後の季節のレポートが出たら移れる。
    pub def nextSite(s: Session): Option[Site] =
        if (s#village#isDone or Option.exists(r -> r#isFinal, s#report) or Cal.yearOf(s#village#day) > Village.years(s#village#site)) Village.nextStage(s#village#site) else None

    pub def press(p: Press, w: World): World = match p {
        case Press.Pick(site) => { screen = Screen.Title(preview(site)) | w }
        case Press.Depart => let site = (villageOf(w))#site; depart(site, Skill.starting(site), Skill.costOf(Skill.starting(site)), w)
        case Press.GoNext(site) => match sessionOf(w) {
            case None => w
            case Some(s) => let (known, points) = Village.kit(s#village); depart(site, known, points, w)
        }
        case Press.BackToTitle => { screen = Screen.Title(preview((villageOf(w))#site)) | w }
        case Press.AskQuit => askQuit(w)
        case Press.QuitYes => if (w#quit == Quit.Asking) { quit = Quit.Confirmed | w } else w
        case Press.QuitNo => if (w#quit == Quit.Asking) { quit = Quit.Playing | w } else w
        case _ => match w#screen {
            case Screen.Play(s) => { screen = Screen.Play(tap(p, s)) | w }
            case _ => w
        }
    }

    def tap(p: Press, s: Session): Session = match p {
        case Press.Open(panel) => { desk = freshDesk(), panels = panel :: closeMenu(s#panels) | s }
        case Press.Close => close(s)
        case Press.Choose(k) => { chosen = k | s }
        case Press.Learn(k) => let (v, told) = Village.tryLearn(k, s#village); absorb(List.map(t -> { site = v#site, story = t }, told), None, { village = v | s })
        case Press.Decide(plan) => let (v, told) = Village.decideWinter(plan, s#village); absorb(List.map(t -> { site = v#site, story = t }, told), None, close({ village = v | s }))
        case Press.ChooseLayer(isOpen) => { isChoosingLayer = isOpen | s }
        case Press.Show(l) => { layer = l, isChoosingLayer = false | s }
        case Press.Allot(n) => { village = Village.allot(n, s#village) | s }
        case Press.Look(d) => { desk = d | s }
        case Press.Topic(i) => { topic = i | s }
        case _ => s
    }

    def closeMenu(ps: List[Panel]): List[Panel] = match ps {
        case Panel.Menu(_) :: rest => rest
        case _ => ps
    }

    // WhyNot: 冬の話し合いを Esc で消さない。閉じただけなら「水を下げない」と決めたことにして、次の冬まで聞かない。
    def close(s: Session): Session = match s#panels {
        case Panel.Winter :: rest => { panels = rest, village = { isWinterPlan = false | s#village } | s }
        case _ :: rest => { panels = rest | s }
        case Nil => s
    }

    pub def askQuit(w: World): World = if (w#quit == Quit.Playing) { quit = Quit.Asking | w } else w
    pub def isAskingQuit(w: World): Bool = w#quit == Quit.Asking
    pub def isQuitting(w: World): Bool = w#quit == Quit.Confirmed

    pub def mapSession(f: Session -> Session, w: World): World = match w#screen {
        case Screen.Play(s) => { screen = Screen.Play(f(s)) | w }
        case _ => w
    }
}
