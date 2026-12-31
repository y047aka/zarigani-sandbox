// 季節のレポートとグラフの元になる記録のきまり。
mod TestReport {
    use Pond.Pond
    use Site.Site
    use fge::Num

    /// 手入れを始めて 2 度目の夏まで、自動で遊んだ谷あいの池。
    def played(): World.World = Rehearsal.playing(Site.Valley, 460, World.initial())

    def valley(): Option[Pond] = List.head((World.villageOf(played()))#ponds)

    def day(): Int32 = (World.villageOf(played()))#day

    def sum(ps: List[Harvest.Period]): Int32 = Num.roundInt(List.foldLeft((s, x) -> s + Catches.total(x#caught), 0.0, ps))

    def all(ago: Int32, p: Pond): Int32 = Num.roundInt(Catches.total(Harvest.totalUntil(ago, p)))

    /// 月ごとの数を足すと、これまでの捕獲になる。
    @Test
    def testMonthsAddUp(): Unit \ Assert =
        Assert.assertEq(expected = Option.map(p -> all(0, p), valley()), Option.map(p -> sum(Harvest.months(0, day(), p)), valley()))

    /// 季節ごとの数を足すと、これまでの捕獲になる。
    @Test
    def testSeasonsAddUp(): Unit \ Assert =
        Assert.assertEq(expected = Option.map(p -> all(0, p), valley()), Option.map(p -> sum(Harvest.seasons(0, day(), p)), valley()))

    /// 前の季節のレポートのグラフは、その季節の終わりで止まる。
    @Test
    def testPastReportStopsAtItsSeason(): Unit \ Assert =
        Assert.assertEq(expected = Option.map(p -> all(2, p), valley()), Option.map(p -> sum(Harvest.months(2, day(), p)), valley()));
        Assert.assertEq(expected = Option.map(p -> all(2, p), valley()), Option.map(p -> sum(Harvest.seasons(2, day(), p)), valley()))

    /// 始めの季節までさかのぼれて、その先は無い。
    @Test
    def testReportsGoBackToTheFirst(): Unit \ Assert =
        let v = World.villageOf(played());
        let titleAt = ago -> Village.reportAgo(ago, v) |> Option.map(r -> (r#year, r#season));
        Assert.assertEq(expected = Some((1, Cal.Season.Spring)), titleAt(Village.seasonsClosed(v)));
        Assert.assertEq(expected = None, titleAt(Village.seasonsClosed(v) + 1))

    /// 目盛りの上端は、いちばん高い棒より低くならない。
    @Test
    def testScaleCoversTheTallest(): Unit \ Assert =
        Assert.assertEq(expected = 10.0, Chart.niceTop(3.0));
        Assert.assertEq(expected = 160.0, Chart.niceTop(130.0));
        Assert.assertEq(expected = 1000.0, Chart.niceTop(920.0))
}
