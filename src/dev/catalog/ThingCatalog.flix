/// 池に出てくる生きものと道具。絵は、遊びの場面と同じ形（Figures）から撮る。
mod ThingCatalog {
    use fge::{GameCatalog, Mesh3d}

    pub enum Kind with Eq, ToString { case Adult case Young case Fish case Dragonfly case Egret case Carp case Net case Spade case Cage case Bundle case Tub case Board case Weed }

    instance GameCatalog.Entry[Kind] {
        pub def section(_: Kind): String = "生きものと道具"
        pub def all(): List[Kind] = List#{Kind.Adult, Kind.Young, Kind.Fish, Kind.Dragonfly, Kind.Egret, Kind.Carp, Kind.Net, Kind.Spade, Kind.Cage, Kind.Bundle, Kind.Tub, Kind.Board, Kind.Weed}
        pub def label(k: Kind): GameCatalog.Label = match k {
            case Kind.Adult => { name = "ザリガニ", group = "生きもの" }
            case Kind.Young => { name = "稚ザリ", group = "生きもの" }
            case Kind.Fish => { name = "メダカ", group = "在来の生きもの" }
            case Kind.Dragonfly => { name = "トンボ", group = "在来の生きもの" }
            case Kind.Egret => { name = "サギ", group = "生きもの" }
            case Kind.Carp => { name = "コイ", group = "生きもの" }
            case Kind.Net => { name = "たも網", group = "道具" }
            case Kind.Spade => { name = "シャベル", group = "道具" }
            case Kind.Cage => { name = "かご罠", group = "道具" }
            case Kind.Bundle => { name = "人工水草", group = "道具" }
            case Kind.Tub => { name = "ビオトープの容器", group = "道具" }
            case Kind.Board => { name = "波板", group = "道具" }
            case Kind.Weed => { name = "水草", group = "在来の生きもの" }
        }
    }

    def meshOf(k: Kind): Mesh3d.Mesh3d =
        let f = Figures.build();
        match k {
            case Kind.Adult => f#adult
            case Kind.Young => f#young
            case Kind.Fish => f#fish
            case Kind.Dragonfly => f#dragonfly
            case Kind.Egret => f#egret
            case Kind.Carp => f#carp
            case Kind.Net => f#net
            case Kind.Spade => f#spade
            case Kind.Cage => f#cage
            case Kind.Bundle => f#bundle
            case Kind.Tub => f#tub
            case Kind.Board => f#board
            case Kind.Weed => f#weed
        }

    pub def detail(k: Kind): GameCatalog.Detail =
        let seen = text -> GameCatalog.detail(GameCatalog.model({ parts = (meshOf(k), None) :: Nil, yaw = 0.7 | GameCatalog.modelParts() }), text);
        match k {
            case Kind.Adult => seen("アメリカザリガニの成体。水草を食べ、泥を巻き上げる。大きな個体ほど罠によく入る。")
            case Kind.Young => seen("巣穴から出てきたばかりの子。罠の網目を抜けるので、たも網や人工水草で捕る。")
            case Kind.Fish => seen("水草に卵を産む小さな魚。水草が戻ると、群れが増える。")
            case Kind.Dragonfly => seen("ヤゴが増えると、夏から秋に池の上を飛ぶ。")
            case Kind.Egret => seen("冬に水を下げると来て、浅瀬のザリガニを食べる。")
            case Kind.Carp => seen("ザリガニを食べるが、水をにごらせ、虫や貝も食べる。池干しのときだけ取りのぞける。")
            case Kind.Net => seen("歩いて探るときに使う。稚ザリもすくえる。")
            case Kind.Spade => seen("岸のきわや干上がった所で、巣穴を掘る。")
            case Kind.Cage => seen("餌で誘って捕る。浮きの色で、置いた所が分かる。改良すると、2部屋をつないだ連続捕獲装置になる。")
                |> GameCatalog.withFacts(List.map(GameCatalog.docFact("assets/zarigani.ecology.json"), "trap.smellReach" :: "trap.hatchling" :: "trap.juvenile" :: "trap.subadult" :: "trap.medium" :: "trap.large" :: "trap.brooding" :: "trap.fineYoung" :: "trap.fineMedium" :: "trap.shallow" :: "trap.middle" :: "trap.deep" :: "trap.scare" ::
                    "cage.adultRate" :: "cage.youngRate" :: "cage.adultCap" :: "cage.youngCap" :: "cage.capacity" :: "cage.pull" :: "cage.reach" :: "twin.adultRate" :: "twin.youngRate" :: "twin.adultCap" :: "twin.youngCap" :: "twin.capacity" :: "twin.pull" :: "twin.reach" :: Nil))
            case Kind.Bundle => seen("束ねた網。もぐりこんだ小さな個体を引き上げる。")
            case Kind.Tub => seen("水草を植えた容器。ヤゴとミズカマキリの避難先になる。")
            case Kind.Board => seen("水を下げる間、池のまわりに立てて、陸へ逃げるザリガニを止める。")
            case Kind.Weed => seen("ザリガニが減ると、池じゅうへ広がる。水を澄ませ、生きもののすみかになる。") |> GameCatalog.withFacts(List.map(GameCatalog.docFact("assets/zarigani.ecology.json"), "feeding.halfCover" :: "feeding.plantRate" :: Nil))
        }
}
