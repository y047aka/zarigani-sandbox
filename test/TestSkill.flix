// スキルの習得のきまり。
mod TestSkill {
    use Site.Site
    use Skill.Skill
    use fge::Rect2
    use Village.{Refusal, Village}

    def terrace(points: Int32): Village = Village.open(Site.Terrace, Pond.untended(EcologyDoc.defaults(), Site.chart(Site.Terrace), 7) :: Nil, Set#{}, points)

    /// 点が足りなければ断り、あと何点かを言う。
    @Test
    def testTooFewPointsAreRefused(): Unit \ Assert =
        Assert.assertEq(expected = Some(Refusal.NotEnoughPoints(1)), Village.refusalOf(Skill.DipNetting, terrace(Skill.cost(Skill.DipNetting) - 1)))

    /// 親のスキルが先に要る。
    @Test
    def testParentComesFirst(): Unit \ Assert =
        Assert.assertEq(expected = Some(Refusal.NeedsSkill(Skill.DipNetting)), Village.refusalOf(Skill.SkilledNetting, terrace(20)))

    /// 棚田の池では、地域のスキルは習えない。
    @Test
    def testLaterSkillsAreNotTaughtAtTerrace(): Unit \ Assert =
        Assert.assertEq(expected = Some(Refusal.NotTaughtHere(Site.Valley)), Village.refusalOf(Skill.SundayClass, terrace(20)))

    /// 習得すると、点が減って、使えるようになる。
    @Test
    def testLearningSpendsPoints(): Unit \ Assert =
        let (v, _) = Village.tryLearn(Skill.DipNetting, terrace(5));
        Assert.assertTrue(Set.memberOf(Skill.DipNetting, v#known));
        Assert.assertEq(expected = 5 - Skill.cost(Skill.DipNetting), Village.pointsLeft(v))

    /// 親はいつも子より先に並び、同じ所に 2 つ置かない。
    @Test
    def testTreeIsWellFormed(): Unit \ Assert =
        Assert.assertTrue(List.forAll(a -> List.forAll(b -> a == b or not Rect2.hasPoint((SkillTree.cardOf(a))#position, SkillTree.cardOf(b)), Skill.all()), Skill.all()));
        Assert.assertTrue(List.forAll(s -> Option.forAll(p -> Skill.isTaught(Skill.opensAt(s), p), (Skill.node(s))#parent), Skill.all()))
}
