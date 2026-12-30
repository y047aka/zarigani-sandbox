// WhyNot: 動きを Doc に出さない。外に出すのは「どのキーがどの操作か」だけ。
// WhyNot: 欄が空・知らない名前だけの時に空のまま使わない。その操作だけ既定へ落とし、書き間違いで操作不能を作らない。
mod KeysDoc {
    use fge::{DocField, DocSpec}
    use fge::GameEngine.Key

    // WhyNot: record のまま外へ出さない。型検査が record を展開しないため enum で包む。
    pub type alias Rec = { up = List[Key], down = List[Key], left = List[Key], right = List[Key], menu = List[Key], skills = List[Key], layer = List[Key], speed = List[Key] }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/player.keys.json", schema = "assets/keys.schema.json" })

    // WhyNot: assets/player.keys.json と別の割り当てにしない（同じ割り当てから出発する）。
    pub def defaults(): Doc = Doc.Doc(defaultRec())

    def defaultRec(): Rec =
        { up = Key.W :: Key.Up :: Nil, down = Key.S :: Key.Down :: Nil, left = Key.A :: Key.Left :: Nil, right = Key.D :: Key.Right :: Nil,
          menu = Key.M :: Nil, skills = Key.K :: Nil, layer = Key.L :: Nil, speed = Key.F :: Nil }

    def spec(): DocSpec.Spec[Rec] =
        DocSpec.make("keys", List#{
            DocField.keyList("up", r -> r#up, (v, r) -> { up = v | r }) |> DocField.label("奥へ歩く"),
            DocField.keyList("down", r -> r#down, (v, r) -> { down = v | r }) |> DocField.label("手前へ歩く"),
            DocField.keyList("left", r -> r#left, (v, r) -> { left = v | r }) |> DocField.label("左へ歩く"),
            DocField.keyList("right", r -> r#right, (v, r) -> { right = v | r }) |> DocField.label("右へ歩く"),
            DocField.keyList("menu", r -> r#menu, (v, r) -> { menu = v | r }) |> DocField.label("メニューを開く・閉じる"),
            DocField.keyList("skills", r -> r#skills, (v, r) -> { skills = v | r }) |> DocField.label("スキルを開く・閉じる"),
            DocField.keyList("layer", r -> r#layer, (v, r) -> { layer = v | r }) |> DocField.label("池に重ねる情報を切り替える"),
            DocField.keyList("speed", r -> r#speed, (v, r) -> { speed = v | r }) |> DocField.label("日の進む速さを切り替える")
        })
}
