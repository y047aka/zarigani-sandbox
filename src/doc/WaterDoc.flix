/// 水の見た目の Doc。澄んだ水と濁った水の 2 つの端を持ち、池の濁りに合わせて間をとる。
// WhyNot: ラベルに、ゲームの画面で使わない漢字を足さない。文字列の字は全部ブラウザ版のフォントの絵に入り、起動が遅くなる。
mod WaterDoc {
    use fge::{Color, DocField, DocSpec}

    pub type alias Rec = {
        clearBody = Color, clearTint = Color, clearLoss = Color, clearFoam = Color,
        murkyBody = Color, murkyTint = Color, murkyLoss = Color, murkyFoam = Color,
        loss = Float64, refraction = Float64, cloud = Float64, web = Float64, webSize = Float64, poolSize = Float64, shaft = Float64, foamWidth = Float64,
        roughness = Float64, sheen = Float64, glint = Float64, algaeBody = Color,
        rippleSize = Float64, rippleStrength = Float64, rippleSpeed = Float64,
        fineSize = Float64, fineStrength = Float64, fineSpeed = Float64,
        swellLength = Float64, swellHeight = Float64,
        ringSize = Float64, ringStrength = Float64, splashHeight = Float64, brookSpeed = Float64
    }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/zarigani.water.json", schema = "assets/water.schema.json" })

    pub def defaults(): Doc = Doc.Doc(defaultRec())

    def defaultRec(): Rec = {
        clearBody = Color.rgb(0.227, 0.294, 0.204), clearTint = Color.rgb(0.99, 1.0, 0.95), clearLoss = Color.rgb(0.5, 0.36, 0.45), clearFoam = Color.rgb(0.80, 0.90, 0.88),
        murkyBody = Color.rgb(0.43, 0.345, 0.225), murkyTint = Color.rgb(0.96, 0.84, 0.62), murkyLoss = Color.rgb(0.9, 1.0, 1.25), murkyFoam = Color.rgb(0.74, 0.63, 0.45),
        loss = 2.2, refraction = 0.006, cloud = 0.5, web = 1.8, webSize = 2.6, poolSize = 11.0, shaft = 0.07, foamWidth = 0.03,
        roughness = 0.68, sheen = 0.015, glint = 0.1, algaeBody = Color.rgb(0.29, 0.41, 0.24),
        rippleSize = 4.6, rippleStrength = 0.5, rippleSpeed = 0.22,
        fineSize = 2.7, fineStrength = 0.4, fineSpeed = 0.17,
        swellLength = 2.4, swellHeight = 0.006,
        ringSize = 0.8, ringStrength = 0.24, splashHeight = 0.45, brookSpeed = 0.5
    }

    def spec(): DocSpec.Spec[Rec] =
        let clear = DocField.group("澄んだ水");
        let murky = DocField.group("濁った水");
        let both = DocField.group("水の中と岸");
        let wave = DocField.group("波");
        let stir = DocField.group("人や網が立てる波");
        DocSpec.make("water", List#{
            DocField.hex("clearBody", r -> r#clearBody, (v, r) -> { clearBody = v | r }) |> DocField.label("水そのものの色（深い所ほど出る）") |> clear,
            DocField.hex("clearTint", r -> r#clearTint, (v, r) -> { clearTint = v | r }) |> DocField.label("透けた底にかかる色") |> clear,
            DocField.rgb("clearLoss", r -> r#clearLoss, (v, r) -> { clearLoss = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("深さで見えなくなる早さ（R・G・B）") |> clear,
            DocField.hex("clearFoam", r -> r#clearFoam, (v, r) -> { clearFoam = v | r }) |> DocField.label("岸のあわの色") |> clear,
            DocField.hex("algaeBody", r -> r#algaeBody, (v, r) -> { algaeBody = v | r }) |> DocField.label("濁りが中ほどのときの、藻の色") |> murky,
            DocField.hex("murkyBody", r -> r#murkyBody, (v, r) -> { murkyBody = v | r }) |> DocField.label("水そのものの色（深い所ほど出る）") |> murky,
            DocField.hex("murkyTint", r -> r#murkyTint, (v, r) -> { murkyTint = v | r }) |> DocField.label("透けた底にかかる色") |> murky,
            DocField.rgb("murkyLoss", r -> r#murkyLoss, (v, r) -> { murkyLoss = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("深さで見えなくなる早さ（R・G・B）") |> murky,
            DocField.hex("murkyFoam", r -> r#murkyFoam, (v, r) -> { murkyFoam = v | r }) |> DocField.label("岸のあわの色") |> murky,
            DocField.float("loss", r -> r#loss, (v, r) -> { loss = v | r }) |> DocField.range(0.2, 6.0) |> DocField.label("見えなくなる早さ（2 で、透明度の深さにある物がほぼ消える）") |> both,
            DocField.float("refraction", r -> r#refraction, (v, r) -> { refraction = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("水の中のゆらぎ") |> both,
            DocField.float("cloud", r -> r#cloud, (v, r) -> { cloud = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("濁りのむら（泥の多い所と少ない所の差）") |> both,
            DocField.float("web", r -> r#web, (v, r) -> { web = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("底にうつる光の網のつよさ（澄むほど出る）") |> both,
            DocField.float("webSize", r -> r#webSize, (v, r) -> { webSize = v | r }) |> DocField.range(0.5, 20.0) |> DocField.label("光の網の目の大きさ（マス）") |> both,
            DocField.float("poolSize", r -> r#poolSize, (v, r) -> { poolSize = v | r }) |> DocField.range(1.0, 40.0) |> DocField.label("光の集まる所の大きさ（マス）") |> both,
            DocField.float("shaft", r -> r#shaft, (v, r) -> { shaft = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("深い水の中に見える光のつよさ") |> both,
            DocField.float("foamWidth", r -> r#foamWidth, (v, r) -> { foamWidth = v | r }) |> DocField.range(0.0, 0.5) |> DocField.label("あわの出る深さ（m。0 で出さない）") |> both,
            DocField.float("roughness", r -> r#roughness, (v, r) -> { roughness = v | r }) |> DocField.range(0.02, 1.0) |> DocField.label("水面のざらつき（小さいほど、光が小さくまとまる）") |> wave,
            DocField.float("sheen", r -> r#sheen, (v, r) -> { sheen = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水面にうつる空の明るさ") |> wave,
            DocField.float("glint", r -> r#glint, (v, r) -> { glint = v | r }) |> DocField.range(0.0, 4.0) |> DocField.label("きらめきのつよさ") |> wave,
            DocField.float("rippleSize", r -> r#rippleSize, (v, r) -> { rippleSize = v | r }) |> DocField.range(0.5, 20.0) |> DocField.label("さざ波の大きさ（マス）") |> wave,
            DocField.float("rippleStrength", r -> r#rippleStrength, (v, r) -> { rippleStrength = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("さざ波のつよさ") |> wave,
            DocField.float("rippleSpeed", r -> r#rippleSpeed, (v, r) -> { rippleSpeed = v | r }) |> DocField.range(0.0, 2.0) |> DocField.label("さざ波のはやさ（1 秒にすすむマス）") |> wave,
            DocField.float("fineSize", r -> r#fineSize, (v, r) -> { fineSize = v | r }) |> DocField.range(0.3, 20.0) |> DocField.label("細かい波の大きさ（マス）") |> wave,
            DocField.float("fineStrength", r -> r#fineStrength, (v, r) -> { fineStrength = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("細かい波のつよさ") |> wave,
            DocField.float("fineSpeed", r -> r#fineSpeed, (v, r) -> { fineSpeed = v | r }) |> DocField.range(0.0, 2.0) |> DocField.label("細かい波のはやさ（1 秒にすすむマス）") |> wave,
            DocField.float("swellLength", r -> r#swellLength, (v, r) -> { swellLength = v | r }) |> DocField.range(0.5, 20.0) |> DocField.label("ゆるい波の長さ（m）") |> wave,
            DocField.float("swellHeight", r -> r#swellHeight, (v, r) -> { swellHeight = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("ゆるい波の高さ（m。0 でゆらさない）") |> wave,
            DocField.float("ringSize", r -> r#ringSize, (v, r) -> { ringSize = v | r }) |> DocField.range(0.2, 3.0) |> DocField.label("広がるまるい波の大きさ（1 が元の大きさ）") |> stir,
            DocField.float("ringStrength", r -> r#ringStrength, (v, r) -> { ringStrength = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("広がるまるい波のつよさ（0 で出さない）") |> stir,
            DocField.float("splashHeight", r -> r#splashHeight, (v, r) -> { splashHeight = v | r }) |> DocField.range(0.0, 3.0) |> DocField.label("しぶきの高さ（1 が元の高さ。0 で出さない）") |> stir,
            DocField.float("brookSpeed", r -> r#brookSpeed, (v, r) -> { brookSpeed = v | r }) |> DocField.range(0.0, 4.0) |> DocField.label("池へ入る水のはやさ（1 秒にすすむマス）") |> wave
        })
}
