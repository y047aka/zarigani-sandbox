mod GameDoc {
    use fge::{DocField, DocSpec}

    // WhyNot: record のまま外へ出さない。型検査が record を展開しないため enum で包む。
    pub type alias Rec = { title = String, lead = String, startLabel = String, walkHint = String, trapHint = String, menuHint = String, travelLabel = String, quitPrompt = String, quitYes = String, quitNo = String }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/zarigani.game.json", schema = "assets/game.schema.json" })

    // WhyNot: assets/zarigani.game.json と別の値にしない（同じ値から出発する）。
    pub def defaults(): Doc = Doc.Doc(defaultRec())

    def defaultRec(): Rec =
        { title = "ため池よみがえり大作戦",
          lead = "ザリガニに占められた池へ、生きものを呼びもどす",
          startLabel = "この池へ行く",
          walkHint = "歩く",
          trapHint = "罠を引き上げる・運ぶ",
          menuHint = "メニュー",
          travelLabel = "3年ほうっておかれた池へ向かっています",
          quitPrompt = "ゲームを終わりますか？　記録は残りません。",
          quitYes = "終わる",
          quitNo = "つづける" }

    def spec(): DocSpec.Spec[Rec] =
        DocSpec.make("game", List#{
            DocField.text("title", r -> r#title, (v, r) -> { title = v | r }) |> DocField.label("表紙の題"),
            DocField.text("lead", r -> r#lead, (v, r) -> { lead = v | r }) |> DocField.label("表紙の題の下の一言"),
            DocField.text("startLabel", r -> r#startLabel, (v, r) -> { startLabel = v | r }) |> DocField.label("始めるボタン"),
            DocField.text("walkHint", r -> r#walkHint, (v, r) -> { walkHint = v | r }) |> DocField.label("操作の案内: 歩く"),
            DocField.text("trapHint", r -> r#trapHint, (v, r) -> { trapHint = v | r }) |> DocField.label("操作の案内: 罠"),
            DocField.text("menuHint", r -> r#menuHint, (v, r) -> { menuHint = v | r }) |> DocField.label("操作の案内: メニュー"),
            DocField.text("travelLabel", r -> r#travelLabel, (v, r) -> { travelLabel = v | r }) |> DocField.label("池へ向かう場面の文言"),
            DocField.text("quitPrompt", r -> r#quitPrompt, (v, r) -> { quitPrompt = v | r }) |> DocField.label("終了の確認の文言"),
            DocField.text("quitYes", r -> r#quitYes, (v, r) -> { quitYes = v | r }) |> DocField.label("終了するボタン"),
            DocField.text("quitNo", r -> r#quitNo, (v, r) -> { quitNo = v | r }) |> DocField.label("遊びへ戻るボタン")
        })
}
