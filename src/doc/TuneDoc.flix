/// 遊びながら調整する数（歩く速さ・仲間のはたらき方・音量）の Doc。池の計算の数は、出どころのある値なので入れない。
mod TuneDoc {
    use fge::{DocField, DocSpec}

    // WhyNot: record のまま外へ出さない。型検査が record を展開しないため enum で包む。
    pub type alias Rec = {
        walkSpeed = Float64, searchPause = Float64, crewPace = Float64, crewStay = Float64, haulStay = Float64, wheelZoom = Float64,
        bgmVolume = Float64, bgmReading = Float64
    }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/zarigani.tune.json", schema = "assets/tune.schema.json" })

    // WhyNot: assets/zarigani.tune.json と別の値にしない（同じ値から出発する）。
    pub def defaults(): Doc = Doc.Doc(defaultRec())

    def defaultRec(): Rec =
        { walkSpeed = 0.75, searchPause = 0.5, crewPace = 0.6, crewStay = 6.3, haulStay = 3.6, wheelZoom = 0.12, bgmVolume = 0.55, bgmReading = 0.32 }

    def spec(): DocSpec.Spec[Rec] =
        let me = DocField.group("自分");
        let crew = DocField.group("仲間");
        let sound = DocField.group("音");
        DocSpec.make("tune", List#{
            DocField.float("walkSpeed", r -> r#walkSpeed, (v, r) -> { walkSpeed = v | r }) |> DocField.range(0.1, 5.0) |> DocField.label("1 日（1 秒）に歩くマスの数") |> me,
            DocField.float("searchPause", r -> r#searchPause, (v, r) -> { searchPause = v | r }) |> DocField.range(0.05, 5.0) |> DocField.label("探ったあと、次に探れるまでの日数") |> me,
            DocField.float("wheelZoom", r -> r#wheelZoom, (v, r) -> { wheelZoom = v | r }) |> DocField.range(0.01, 1.0) |> DocField.label("ホイール 1 こまで寄る量（1 で寄りきる）") |> me,
            DocField.float("crewPace", r -> r#crewPace, (v, r) -> { crewPace = v | r }) |> DocField.range(0.1, 5.0) |> DocField.label("1 秒に歩くマスの数") |> crew,
            DocField.float("crewStay", r -> r#crewStay, (v, r) -> { crewStay = v | r }) |> DocField.range(0.5, 30.0) |> DocField.label("1 か所ではたらく秒") |> crew,
            DocField.float("haulStay", r -> r#haulStay, (v, r) -> { haulStay = v | r }) |> DocField.range(0.5, 30.0) |> DocField.label("罠 1 個のそばに立ち止まる秒") |> crew,
            DocField.float("bgmVolume", r -> r#bgmVolume, (v, r) -> { bgmVolume = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("BGM の大きさ") |> sound,
            DocField.float("bgmReading", r -> r#bgmReading, (v, r) -> { bgmReading = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("窓を読んでいる間の、BGM の大きさ") |> sound
        })
}
