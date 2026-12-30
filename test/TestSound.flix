// 音が鳴る時と、流れる曲。
mod TestSound {
    use Site.Site
    use World.{Panel, Press, Tab}

    @Test
    def testMenuOpens(): Unit \ Assert =
        let w = TestWorld.playing(Site.Valley);
        Assert.assertEq(expected = Sound.Se.Open :: Nil, Sound.cuesOf({ before = w, after = World.press(Press.Open(Panel.Menu(Tab.Waters)), w) }))

    @Test
    def testNoChangeRingsNothing(): Unit \ Assert =
        let w = TestWorld.playing(Site.Valley);
        Assert.assertEq(expected = Nil, Sound.cuesOf({ before = w, after = w }))

    @Test
    def testSongFollowsTheScreen(): Unit \ Assert =
        Assert.assertEq(expected = Sound.Bgm.Satoyama, Sound.bgmOf(World.initial()));
        Assert.assertEq(expected = Sound.Bgm.Pond, Sound.bgmOf(TestWorld.playing(Site.Terrace)));
        Assert.assertEq(expected = Sound.Bgm.Winter, Sound.bgmOf(Rehearsal.playing(Site.Terrace, 230, World.initial())))
}
