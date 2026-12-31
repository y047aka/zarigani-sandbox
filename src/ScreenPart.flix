/// 画面の部品の名前。人が指さす単位で分ける。描く所（MenuView と src/ui）と、カタログ（src/dev/catalog）が使う。
mod ScreenPart {
    use fge::GameCatalog

    pub enum Kind with Eq, ToString {
        case Title
        case StageCards
        case Travel
        case DateBoard
        case SkillButton
        case CatchBoard
        case Notices
        case WalkPad
        case LayerButton
        case LayerList
        case LayerLegend
        case Controls
        case PondPlate
        case StoryWindow
        case WinterWindow
        case SeasonWindow
        case Menu
        case QuitPrompt
    }

    instance GameCatalog.Entry[Kind] {
        pub def section(_: Kind): String = "画面の部品"
        pub def all(): List[Kind] = List#{Kind.Title, Kind.StageCards, Kind.Travel, Kind.DateBoard, Kind.SkillButton, Kind.CatchBoard, Kind.Notices, Kind.WalkPad, Kind.LayerButton, Kind.LayerList, Kind.LayerLegend, Kind.Controls, Kind.PondPlate, Kind.StoryWindow, Kind.WinterWindow, Kind.SeasonWindow, Kind.Menu, Kind.QuitPrompt}
        pub def label(k: Kind): GameCatalog.Label = match k {
            case Kind.Title => { name = "題", group = "表紙" }
            case Kind.StageCards => { name = "池をえらぶ札", group = "表紙" }
            case Kind.Travel => { name = "池へ向かう", group = "表紙" }
            case Kind.DateBoard => { name = "日付と水温", group = "遊びの画面" }
            case Kind.SkillButton => { name = "スキルのボタン", group = "遊びの画面" }
            case Kind.CatchBoard => { name = "捕獲の記録", group = "遊びの画面" }
            case Kind.Notices => { name = "できごとの知らせ", group = "遊びの画面" }
            case Kind.WalkPad => { name = "歩くボタン", group = "遊びの画面" }
            case Kind.LayerButton => { name = "情報のボタン", group = "遊びの画面" }
            case Kind.LayerList => { name = "池に重ねる情報の一覧", group = "遊びの画面" }
            case Kind.LayerLegend => { name = "重ねた情報の凡例", group = "遊びの画面" }
            case Kind.Controls => { name = "操作の案内とメニュー", group = "遊びの画面" }
            case Kind.PondPlate => { name = "池の名札", group = "遊びの画面" }
            case Kind.StoryWindow => { name = "できごとの説明", group = "窓" }
            case Kind.WinterWindow => { name = "冬の話し合い", group = "窓" }
            case Kind.SeasonWindow => { name = "季節のレポート", group = "窓" }
            case Kind.Menu => { name = "メニュー", group = "窓" }
            case Kind.QuitPrompt => { name = "終了の確認", group = "窓" }
        }
    }
}
