/// ルールの名前と説明。動く説明の中身は CatalogClips に書く。
mod RuleCatalog {
    use fge::GameCatalog

    pub enum Kind with Eq, ToString { case Walk case Haul case Move case Crew case Days case Overlay case Light }

    instance GameCatalog.Entry[Kind] {
        pub def section(_: Kind): String = "ルール"
        pub def all(): List[Kind] = List#{Kind.Walk, Kind.Haul, Kind.Move, Kind.Crew, Kind.Days, Kind.Overlay, Kind.Light}
        pub def label(k: Kind): GameCatalog.Label = match k {
            case Kind.Walk => { name = "歩いて捕る", group = "捕獲" }
            case Kind.Haul => { name = "罠を引き上げる", group = "捕獲" }
            case Kind.Move => { name = "罠を運ぶ", group = "捕獲" }
            case Kind.Crew => { name = "仲間のはたらき", group = "捕獲" }
            case Kind.Days => { name = "日と季節", group = "時の流れ" }
            case Kind.Overlay => { name = "情報を重ねる", group = "見る" }
            case Kind.Light => { name = "光と空", group = "見る" }
        }
    }

    def keys(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/player.keys.json"), names)

    def tune(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/zarigani.tune.json"), names)

    def look(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/zarigani.look.json"), names)

    pub def detail(k: Kind): GameCatalog.Detail =
        let said = text -> GameCatalog.detail(GameCatalog.clip(GameCatalog.idOf(k)), text);
        match k {
            case Kind.Walk => said("池の中を歩くと、行く先のマスを探り、いるザリガニを捕まえる。にごりや深さで見つけやすさが変わる。") |> GameCatalog.withFacts(tune("walkSpeed" :: "searchPause" :: Nil) ::: keys("up" :: "down" :: "left" :: "right" :: Nil))
            case Kind.Haul => said("罠を押すと、中のザリガニがすべて捕獲に移る。15匹でいっぱいになると、引き上げるまで入らない。")
            case Kind.Move => said("罠をつまんで、別のマスへ運ぶ。運んでいる間は日が止まる。")
            case Kind.Crew => GameCatalog.detail(GameCatalog.shot("valley"), "仲間は、1か所でしばらくはたらいてから、次の持ち場へ一定の速さで歩く。") |> GameCatalog.withFacts(tune("crewPace" :: "crewStay" :: "haulStay" :: Nil))
            case Kind.Days => said("1秒で1日が進む。季節で水温が変わり、ザリガニの動きも、田んぼと木の色も変わる。冬は曲も替わる。窓を読んでいる間は、曲が小さくなる。") |> GameCatalog.withFacts(tune("bgmVolume" :: "bgmReading" :: Nil) ::: keys("menu" :: "skills" :: Nil))
            case Kind.Overlay => said("水温や深さ、罠の入りやすさを、マスごとの色で池に重ねる。マスを指すと、その値が出る。ホイールで寄って見られる。") |> GameCatalog.withFacts(tune("wheelZoom" :: Nil) ::: keys("layer" :: Nil))
            case Kind.Light => GameCatalog.detail(GameCatalog.shot("fringe_clear"), "太陽の向きと影、空と霞、画面全体の色。季節の色はこの上に掛かる。") |> GameCatalog.withFacts(look("sunColor" :: "ambient" :: "skyTop" :: "skyHorizon" :: "skyGround" :: "fog" :: "gain" :: "sunElevation" :: "sunAzimuth" :: "sunIntensity" :: "shadowStrength" :: "shadowDistance" :: "shadowMapSize" :: "hemisphere" :: "fogNear" :: "fogFar" :: "view" :: "exposure" :: "saturation" :: "bloom" :: "vignette" :: "fxaa" :: Nil))
        }
}
