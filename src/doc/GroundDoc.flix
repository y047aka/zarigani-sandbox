/// 棚田の地面の地図の Doc。1 文字が 1 マス（池の盤の 1 マスと同じ大きさ）。上の行ほど奥。
mod GroundDoc {
    use fge::{DocField, DocSpec}

    pub type alias Rec = { stepHeight = Float64, levels = List[String], kinds = List[String] }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/zarigani.ground.json", schema = "assets/ground.schema.json" })

    // WhyNot: 地図の写しをここに置かない。読めない時は、平らな草地で続ける。
    pub def defaults(): Doc = Doc.Doc(defaultRec())

    def defaultRec(): Rec = { stepHeight = 0.15, levels = Nil, kinds = Nil }

    def spec(): DocSpec.Spec[Rec] =
        let map = DocField.group("地図");
        DocSpec.make("ground", List#{
            DocField.float("stepHeight", r -> r#stepHeight, (v, r) -> { stepHeight = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("1 目もりの高さ（m）") |> map,
            DocField.textList("levels", r -> r#levels, (v, r) -> { levels = v | r }) |> DocField.label("高さの目もり（0 から 9、続けて a から z。0 は池のまわりの高さ）") |> map,
            DocField.textList("kinds", r -> r#kinds, (v, r) -> { kinds = v | r }) |> DocField.label("地面（. は草、d は道、s は石。石はさかだけに出る）") |> map
        })
}
