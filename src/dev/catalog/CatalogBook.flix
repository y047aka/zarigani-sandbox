/// カタログの入口（bin/fge catalog build が流す）。部品・ルール・生きもの・道具・スキルを足したら、名前の enum と sections へ足す。書き方は bin/fge guide カタログ。
// WhyNot: Game・DevHooks・View から呼ばない。描き出しの物を引くので、ブラウザ版で組めなくなる。
mod CatalogBook {
    use fge::{CatalogOut, GameCatalog, HeadlessLoad, Resources}

    def overview(): GameCatalog.Overview = {
        pitch = "アメリカザリガニに占められたため池で、捕って、調べて、仲間をふやし、水草と生きものを呼びもどす。",
        camera = GameCatalog.detail(GameCatalog.shot("valley"), "池を斜め上から見下ろす。ホイールで、歩いている自分に寄れる。"),
        pacing = GameCatalog.detail(GameCatalog.clip(GameCatalog.idOf(RuleCatalog.Kind.Days)), "1秒で1日。3年から5年をかけて、池の変わりようを見る。窓を読む間は止まる。"),
        controls = GameCatalog.detail(GameCatalog.shot("layer"), "WASD・矢印か、左下のスティックで歩く。罠は押すと引き上げ、つまむと運べる。M でメニュー、K でスキル、L で情報。"),
        winCondition = GameCatalog.detail(GameCatalog.shot("fringe_clear"), "棚田の池は根絶。谷の池は回復か根絶。里の2つの池は、両方の回復。"),
        loseCondition = GameCatalog.detail(GameCatalog.shot("report"), "ゲームオーバーはない。期限の年の春に、星0から3つで評価される。続けて手入れもできる。")
    }

    pub def write(): Unit \ IO =
        let res = run { HeadlessLoad.handle(Controls.loadDocs) } with Fs.FileRead.runWithIO;
        CatalogOut.write({
            title = GameDoc.rec(res#game)#title,
            overview = overview(),
            sections = List#{ GameCatalog.section(ScreenCatalog.detail), GameCatalog.section(RuleCatalog.detail), GameCatalog.section(ThingCatalog.detail), GameCatalog.section(SkillCatalog.detail) },
            screens = List#{
                { name = "表紙", howToOpen = "起動すると出る", shot = "title" },
                { name = "池へ向かう", howToOpen = "表紙で「この池へ行く」を選ぶ", shot = "travel" },
                { name = "棚田の小さな池", howToOpen = "表紙で「棚田の小さな池」へ行く", shot = "terrace" },
                { name = "谷あいのため池", howToOpen = "表紙で「谷あいのため池」へ行く", shot = "valley" },
                { name = "捕まえた瞬間", howToOpen = "水の中を歩いて、ザリガニをすくう", shot = "splash" },
                { name = "よみがえる谷の池", howToOpen = "谷の池の手入れを2年あまり続ける", shot = "valley_late" },
                { name = "2つの池", howToOpen = "表紙で「里はずれの池」へ行く", shot = "fringe" },
                { name = "澄んだ2つの池", howToOpen = "2つの池の手入れを3年続ける", shot = "fringe_clear" },
                { name = "水を下げた冬", howToOpen = "10月の話し合いで、水を下げると決める", shot = "winter_pond" },
                { name = "桜の咲く春", howToOpen = "4月の池", shot = "spring" },
                { name = "紅葉の秋", howToOpen = "11月の池", shot = "autumn" },
                { name = "雪の積もった冬", howToOpen = "12月の後半から2月の池", shot = "snow" },
                { name = "情報の一覧", howToOpen = "左上の「情報」か L キー", shot = "layer_list" },
                { name = "情報を重ねる", howToOpen = "情報の一覧から選ぶ", shot = "layer" },
                { name = "スキルの表", howToOpen = "左上のボタンか K キー", shot = "skills" },
                { name = "季節のレポート", howToOpen = "季節が変わると出る", shot = "report" },
                { name = "前の季節のレポート", howToOpen = "メニューの「レポート」で「前へ」", shot = "report_past" },
                { name = "大きさと残り", howToOpen = "レポートの「大きさと残り」", shot = "report_sizes" },
                { name = "目標と持ち物", howToOpen = "レポートの「目標と持ち物」", shot = "report_pond" },
                { name = "2つの池のレポート", howToOpen = "池が2つのとき、メニューの「レポート」", shot = "report_pair" },
                { name = "水辺", howToOpen = "メニューの「水辺」", shot = "waters" },
                { name = "できごとの説明", howToOpen = "池に着くと出る。知らせを押しても出る", shot = "story" },
                { name = "冬の話し合い", howToOpen = "10月の中ごろに出る", shot = "winter_talk" },
                { name = "資料", howToOpen = "メニューの「資料」", shot = "library" },
                { name = "終了の確認", howToOpen = "表紙の Esc か、ウィンドウの閉じるボタン", shot = "quit" }
            },
            clips = List.map(Resources.liftClip(res), CatalogClips.all())
        }, (_, _) -> Nil, Game.app(res))
}
