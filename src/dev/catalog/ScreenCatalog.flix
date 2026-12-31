/// 画面の部品の説明。
mod ScreenCatalog {
    use fge::GameCatalog
    use ScreenPart.Kind

    def words(keys: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/zarigani.game.json"), keys)

    pub def detail(k: Kind): GameCatalog.Detail = match k {
        case Kind.Title => GameCatalog.detail(GameCatalog.onScreen(), "表紙の題と、ゲームのひとこと。") |> GameCatalog.withFacts(words("title" :: "lead" :: Nil))
        case Kind.StageCards => GameCatalog.detail(GameCatalog.onScreen(), "3つの池から始める所をえらぶ札。えらぶと、後ろの景色がその池に替わる。") |> GameCatalog.withFacts(words("startLabel" :: Nil))
        case Kind.Travel => GameCatalog.detail(GameCatalog.onScreen(), "池へ向かう間、ほうっておかれた3年が早送りで流れる。") |> GameCatalog.withFacts(words("travelLabel" :: Nil))
        case Kind.DateBoard => GameCatalog.detail(GameCatalog.onScreen(), "池の名前、日付、季節、水温と、次のスキルポイントまでの進み。水を下げている間は、その日数も出る。")
        case Kind.SkillButton => GameCatalog.detail(GameCatalog.onScreen(), "スキルの表を開く。数字は残っているポイントで、習得できる物があると黄色くなる。")
        case Kind.CatchBoard => GameCatalog.detail(GameCatalog.onScreen(), "捕まえた数の合計と、12週分の棒。大きさを測る調査を習得すると、残っている数の推定も出る。")
        case Kind.Notices => GameCatalog.detail(GameCatalog.onScreen(), "池で起きたことの知らせ。8日で消え、押すと説明が読める。")
        case Kind.WalkPad => GameCatalog.detail(GameCatalog.onScreen(), "タブレット向けの、上下左右のボタン。押している間だけ歩く。歩く人のいない里の池では出ない。")
        case Kind.LayerButton => GameCatalog.detail(GameCatalog.onScreen(), "池に重ねる情報の一覧を開く。重ねている間は黄色くなる。")
        case Kind.LayerList => GameCatalog.detail(GameCatalog.onScreen(), "捕獲・水温・水深・水草・罠の入りやすさなどから、池に重ねる1つを選ぶ。成体と巣穴の数は、調査のスキルを習得すると選べる。")
        case Kind.LayerLegend => GameCatalog.detail(GameCatalog.onScreen(), "色と値の対応と、読み方。池のマスを指すと、そのマスの値が池の上に出る。")
        case Kind.Controls => GameCatalog.detail(GameCatalog.onScreen(), "今使えるキーと、メニューのボタン。") |> GameCatalog.withFacts(words("walkHint" :: "trapHint" :: "menuHint" :: Nil))
        case Kind.PondPlate => GameCatalog.detail(GameCatalog.onScreen(), "2つの池の名札。「+」を押すと、もう1つの池から仲間が1人移る。")
        case Kind.StoryWindow => GameCatalog.detail(GameCatalog.onScreen(), "できごとの説明。開いている間は日が進まない。")
        case Kind.WinterWindow => GameCatalog.detail(GameCatalog.onScreen(), "10月の中ごろに、冬の水位を決める。")
        case Kind.SeasonWindow => GameCatalog.detail(GameCatalog.onScreen(), "季節の変わり目に、池の変わりようの表と、捕獲のグラフ（大きさごと・手段ごと）を見せる。終わった季節の分は、メニューの「レポート」で読み返せる。")
        case Kind.Menu => GameCatalog.detail(GameCatalog.onScreen(), "レポート・スキル・水辺・できごと・資料を、上の札で切り替える。")
        case Kind.QuitPrompt => GameCatalog.detail(GameCatalog.onScreen(), "終わる前の確認。初めの選びは「つづける」。") |> GameCatalog.withFacts(words("quitPrompt" :: "quitYes" :: "quitNo" :: Nil))
    }
}
