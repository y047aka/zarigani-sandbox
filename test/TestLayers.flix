// 池に重ねる情報の、見られる条件と、色と値の対応。
mod TestLayers {
    use Layers.Access
    use Site.Site
    use Skill.Skill
    use World.Layer

    def valley(): Village.Village = World.villageOf(Rehearsal.playing(Site.Valley, 30, World.initial()))

    def terrace(): Village.Village = World.villageOf(Rehearsal.playing(Site.Terrace, 0, World.initial()))

    /// 調査を習得できる池では、要るスキルを知らせる。
    @Test
    def testSurveyLayerNamesItsSkill(): Unit \ Assert =
        Assert.assertEq(expected = Access.Needs(Skill.BurrowSurvey), Layers.access(Layer.Burrows, valley()))

    /// まだ習得できない池では、一覧に出さない。
    @Test
    def testSurveyLayerIsAbsentAtTheFirstPond(): Unit \ Assert =
        Assert.assertEq(expected = Access.Absent, Layers.access(Layer.Burrows, terrace()))

    /// 罠の無い池では、罠の入りやすさを出さない。
    @Test
    def testTrapEaseNeedsTraps(): Unit \ Assert =
        Assert.assertEq(expected = Access.Absent, Layers.access(Layer.TrapEase, terrace()));
        Assert.assertEq(expected = Access.Open, Layers.access(Layer.TrapEase, valley()))

    /// 数えるものは、最大の 4 分の 1 が帯のまん中の色になる。
    @Test
    def testCountsReachTheMiddleColourAtAQuarter(): Unit \ Assert =
        let scale = Layers.scaleOf(Layer.Total, valley());
        Assert.assertEq(expected = 0.5, Layers.along(scale, scale#high / 4.0));
        Assert.assertEq(expected = 1.0, Layers.along(scale, scale#high))

    /// 値には単位が付く。冬の水温の幅は 0 度を下回ることがある。
    @Test
    def testValuesAreSpokenWithUnits(): Unit \ Assert =
        Assert.assertEq(expected = "-0.5℃", Layers.format(Layer.Warmth, -0.5));
        Assert.assertEq(expected = "1.2m", Layers.format(Layer.Depth, 1.2));
        Assert.assertEq(expected = "3か所", Layers.format(Layer.Burrows, 3.2))
}
