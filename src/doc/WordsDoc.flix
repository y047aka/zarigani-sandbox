/// 長い文（池の説明・出来事・スキル・困りごと・資料）の Doc。欄は、text の各 mod が並べる既定の文から作る。
mod WordsDoc {
    use Words.{Text, Words}
    use fge::{DocField, DocSpec}

    pub def file(): DocRow.DocFile[Words] =
        DocRow.docFile(spec(), defaults(), identity, { doc = "assets/zarigani.words.json", schema = "assets/words.schema.json" })

    pub def defaults(): Words = Words.of(entries())

    def entries(): List[Words.Entry] = StoryText.entries() ::: SkillText.entries() ::: TroubleText.entries() ::: Library.entries()

    def spec(): DocSpec.Spec[Words] = DocSpec.make("words", List.map(fieldOf, entries()))

    def fieldOf(e: Words.Entry): DocField.DocField[Words] =
        let field = match e#text {
            case Text.One(_) => DocField.text(e#key, Words.line(e#key), Words.put(e#key))
            case Text.Many(_) => DocField.textList(e#key, Words.list(e#key), Words.putList(e#key))
        };
        field |> DocField.label(e#label) |> DocField.group(e#group)
}
