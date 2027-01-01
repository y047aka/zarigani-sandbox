// 画面の移り変わりと、窓・入力のきまり。
mod TestWorld {
    use Site.Site
    use Skill.Skill
    use Story.Story
    use World.{Command, Mouse, Panel, Press, Session, Tab}
    use fge::{Vec2, Vec3}

    pub def still(): World.Input = { way = Vec2.zero(), cursor = Vec2.zero(), mouse = Mouse.Up, isOnUi = false, wheel = 0.0, commands = Nil, tune = TuneDoc.rec(TuneDoc.defaults()) }

    pub def playing(site: Site): World.World = Rehearsal.playing(site, 0, World.initial())

    pub def ran(seconds: Int32, input: World.Input, w: World.World): World.World = List.foldLeft((acc, _) -> World.step(input, 0.1, acc), w, List.range(0, seconds * 10))

    pub def session(f: Session -> a, w: World.World): Option[a] = Option.map(f, World.sessionOf(w))

    /// 歩いている人の、左からの位置。
    pub def walkerX(w: World.World): Option[Float64] = World.sessionOf(w) |> Option.flatMap(s -> s#village#walker) |> Option.map(me -> me#at#x)

    /// 出発すると 3 年の早送りを経て、説明の窓から始まる。
    @Test
    def testDepartLeadsToPlay(): Unit \ Assert =
        let w = ran(12, still(), World.press(Press.Depart, World.initial()));
        Assert.assertEq(expected = "Play", World.screenName(w));
        Assert.assertEq(expected = Some(Some(Panel.Told(Site.Terrace, Story.Welcome(Site.Terrace)))), session(s -> List.head(s#panels), w))

    /// 1 秒で 1 日。
    @Test
    def testOneSecondIsOneDay(): Unit \ Assert =
        Assert.assertEq(expected = Some(5), session(s -> s#village#day, ran(5, still(), World.step(still(), 0.05, playing(Site.Terrace)))))

    /// 窓を開いている間は、日が進まない。
    @Test
    def testPanelStopsTheDays(): Unit \ Assert =
        let w = World.press(Press.Open(Panel.Menu(Tab.Skills)), playing(Site.Valley));
        Assert.assertEq(expected = Some(0), session(s -> s#village#day, ran(4, still(), w)));
        Assert.assertEq(expected = Some(true), session(s -> List.isEmpty(s#panels), World.press(Press.Close, w)))

    /// メニューのキーは、開いて閉じる。冬の話し合いは、キーでは消えない。
    @Test
    def testMenuKeyToggles(): Unit \ Assert =
        let key = { commands = Command.ToggleMenu :: Nil | still() };
        let opened = World.step(key, 0.01, playing(Site.Valley));
        Assert.assertEq(expected = Some(Panel.Menu(Tab.Report) :: Nil), session(s -> s#panels, opened));
        Assert.assertEq(expected = Some(Nil), session(s -> s#panels, World.step(key, 0.01, opened)));
        Assert.assertEq(expected = Some(Panel.Winter :: Nil), session(s -> s#panels, World.step(key, 0.01, World.press(Press.Open(Panel.Winter), playing(Site.Valley)))))

    /// 押した向きへ歩く。棚田の池では、画面の上が盤の右。
    @Test
    def testWalkingUp(): Unit \ Assert =
        let w = playing(Site.Terrace);
        Assert.assertTrue(walkerX(ran(1, { way = { x = 0.0, y = -1.0 } | still() }, w)) > walkerX(w));
        Assert.assertTrue(walkerX(ran(1, { way = { x = 0.0, y = 1.0 } | still() }, w)) < walkerX(w))

    /// 習得は、窓を開いたままでもできる。
    @Test
    def testLearnInMenu(): Unit \ Assert =
        let w = World.press(Press.Learn(Skill.MoreCages), World.mapSession(s -> { village = { brought = 60 | s#village } | s }, playing(Site.Valley)));
        Assert.assertEq(expected = Some(true), session(s -> Set.memberOf(Skill.MoreCages, s#village#known), w))

    /// 終了の確認は、取り消せる。
    @Test
    def testQuitCanBeCancelled(): Unit \ Assert =
        let asked = World.askQuit(World.initial());
        Assert.assertTrue(World.isAskingQuit(asked));
        Assert.assertFalse(World.isQuitting(World.press(Press.QuitNo, asked)));
        Assert.assertTrue(World.isQuitting(World.press(Press.QuitYes, asked)))

    /// 次の池へは、習得したスキルを持っていける。
    @Test
    def testSkillsAreCarriedOn(): Unit \ Assert =
        let w = World.mapSession(s -> { village = { known = Set#{Skill.DipNetting}, brought = 9 | s#village } | s }, playing(Site.Terrace));
        Assert.assertEq(expected = Some((Site.Valley, true, 9)), session(s -> (s#village#site, Set.memberOf(Skill.DipNetting, s#village#known), s#village#brought), ran(12, still(), World.press(Press.GoNext(Site.Valley), w))))

    /// 棚田の池では、画面の右へ歩くと堤に近づく。
    @Test
    def testScreenRightLeadsToDamAtTerrace(): Unit \ Assert =
        Assert.assertTrue(Stage.wayOn(Stage.eyeOf(Site.Terrace)#yaw, { x = 1.0, y = 0.0 })#y > 0.9)

    /// 谷あいの池では、画面の左へ歩くと堤に近づく。
    @Test
    def testScreenLeftLeadsToDamAtValley(): Unit \ Assert =
        Assert.assertTrue(Stage.wayOn(Stage.eyeOf(Site.Valley)#yaw, { x = -1.0, y = 0.0 })#y > 0.8)

    /// 棚田の池の、堤ぎわと流れ込みの口を歩いている時の、目の方位。
    def yawAtDam(): Float64 = Stage.orbiting(Stage.toWorld(Stage.plotOf(Site.Terrace), { x = 11.5, y = 13.0 }, 0.0), Stage.eyeOf(Site.Terrace))#yaw
    def yawAtHead(): Float64 = Stage.orbiting(Stage.toWorld(Stage.plotOf(Site.Terrace), { x = 13.0, y = 4.0 }, 0.0), Stage.eyeOf(Site.Terrace))#yaw

    /// 画面の右（堤）へ歩くと、カメラは右へ回り込む。左（流れ込み）では反対へ回る。
    @Test
    def testCameraOrbitsTowardWalker(): Unit \ Assert =
        Assert.assertTrue(yawAtDam() < Stage.eyeOf(Site.Terrace)#yaw);
        Assert.assertTrue(yawAtHead() > Stage.eyeOf(Site.Terrace)#yaw)

    /// 池の外れまで離れても、地面の端が見える所までは回らない。
    @Test
    def testCameraOrbitStaysInRange(): Unit \ Assert =
        let far = Stage.orbiting(Vec3.v3(0.0, 0.0, -900.0), Stage.eyeOf(Site.Terrace));
        Assert.assertTrue(Float64.abs(far#yaw - Stage.eyeOf(Site.Terrace)#yaw) <= Stage.orbitMost())
}
