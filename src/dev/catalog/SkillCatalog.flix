/// スキルの一覧。絵は、スキルの表の中のその札を切り出す。
mod SkillCatalog {
    use Skill.Skill
    use fge::GameCatalog

    pub def detail(k: Skill): GameCatalog.Detail =
        GameCatalog.detail(GameCatalog.shotPart("skills", SkillTree.cardOf(k)), SkillText.effect(WordsDoc.defaults(), k))
            |> GameCatalog.withFacts(GameCatalog.codeFact("Skill.node", "要るポイント", "${Skill.cost(k)}") :: Nil)
}
