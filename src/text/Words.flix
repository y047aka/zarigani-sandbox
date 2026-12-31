/// 出来事・スキル・資料の文の束。中身は assets/zarigani.words.json から読み、ここは引き方だけを持つ。
mod Words {
    enum Words({ lines = Map[String, String], lists = Map[String, List[String]] })

    /// 1 つの文か、段落の並び。
    pub enum Text { case One(String) case Many(List[String]) }

    /// 文 1 つ。label と group は、編集の画面に出す見出しと組。
    pub type alias Entry = { key = String, label = String, group = String, text = Text }

    pub def one(key: String, label: String, group: String, s: String): Entry = { key = key, label = label, group = group, text = Text.One(s) }

    pub def many(key: String, label: String, group: String, xs: List[String]): Entry = { key = key, label = label, group = group, text = Text.Many(xs) }

    pub def of(entries: List[Entry]): Words =
        List.foldLeft((w, e) -> match e#text {
            case Text.One(s) => put(e#key, s, w)
            case Text.Many(xs) => putList(e#key, xs, w)
        }, Words.Words({ lines = Map.empty(), lists = Map.empty() }), entries)

    pub def put(key: String, s: String, w: Words): Words = { let Words.Words(r) = w; Words.Words({ lines = Map.insert(key, s, r#lines) | r }) }

    pub def putList(key: String, xs: List[String], w: Words): Words = { let Words.Words(r) = w; Words.Words({ lists = Map.insert(key, xs, r#lists) | r }) }

    pub def find(key: String, w: Words): Option[String] = { let Words.Words(r) = w; Map.get(key, r#lines) }

    // WhyNot: 無い文を空にしない。画面に「?鍵の名前」と出れば、書き忘れに気づく。
    pub def line(key: String, w: Words): String = find(key, w) |> Option.getWithDefault(missing(key))

    pub def list(key: String, w: Words): List[String] = { let Words.Words(r) = w; Map.getWithDefault(key, missing(key) :: Nil, r#lists) }

    def missing(key: String): String = "?${key}"

    /// 文の中の {name} を値に替える。
    pub def fill(name: String, value: String, s: String): String = String.replace(src = "{" + name + "}", dst = value, s)
}
