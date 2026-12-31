/// スキルの名前・効き目・もとになった話。文は Words から引き、ここには既定の文を置く。
mod SkillText {
    use fge::GameCatalog
    use Skill.Skill
    use Words.{Entry, Words}

    pub def name(s: Skill): String = GameCatalog.Entry.label(s)#name

    /// せまい札に入れる名前。言葉の切れ目で 2 行に分ける。
    pub def shortName(w: Words, s: Skill): List[String] = Words.list("skill${s}Card", w)

    /// 習得のボタンの言葉と、済んだ後の言葉。carp は池にいるコイの数。
    pub def deed(w: Words, s: Skill): String = Words.line(if (isBuilt(s)) "deedBuild" else if (Skill.carpOf(s) > 0) "deedRelease" else "deedLearn", w)

    pub def done(w: Words, carp: Int32, s: Skill): String =
        if (isBuilt(s)) Words.line("doneBuild", w)
        else if (Skill.carpOf(s) == 0) Words.line("doneLearn", w)
        else if (carp > 0) Words.fill("n", "${carp}", Words.line("doneCarp", w)) else Words.line("doneNoCarp", w)

    def isBuilt(s: Skill): Bool = s == Skill.WeedFence or s == Skill.RefugeTub

    pub def effect(w: Words, s: Skill): String = Words.line("skill${s}", w)

    /// 実際の池での話。
    pub def evidence(w: Words, s: Skill): Option[String] = Words.find("skill${s}Story", w)

    // ---- 既定の文 ----

    pub def entries(): List[Entry] =
        let deeds = (key, label, s) -> Words.one(key, label, "習得のボタン", s);
        effects() ::: List.map(k -> Words.many("skill${k}Card", "札の字（1 行ずつ）", groupOf(k), cardOf(k)), Skill.all()) ::: stories() :::
        deeds("deedBuild", "作るもの", "作る") :: deeds("deedRelease", "コイ", "放す") :: deeds("deedLearn", "ほかのスキル", "習得") ::
        deeds("doneBuild", "作った後", "作りました") :: deeds("doneLearn", "習得した後", "習得ずみ") ::
        deeds("doneCarp", "コイがいるとき（{n} に数が入る）", "池のコイ {n}匹") :: deeds("doneNoCarp", "コイがいないとき", "いまはいません") :: Nil

    def groupOf(k: Skill): String = "スキル ${name(k)}"

    /// 札の字の切り方。書いていないスキルは、名前をそのまま 1 行で出す。
    def cardOf(k: Skill): List[String] = match k {
        case Skill.BurrowSquad => "巣穴掘りを" :: "任せる" :: Nil
        case Skill.MoreCages => "罠を増やす" :: "I" :: Nil
        case Skill.ManyCages => "罠を増やす" :: "II" :: Nil
        case Skill.SundayClass => "日曜の" :: "親子教室" :: Nil
        case Skill.DrainingTogether => "池干しと" :: "捕獲" :: Nil
        case Skill.SizeSurvey => "大きさを" :: "測る調査" :: Nil
        case Skill.TrapLog => "罠ごとの" :: "記録" :: Nil
        case Skill.WinterLowering => "冬の" :: "水位下げ" :: Nil
        case Skill.InflowSurvey => "入ってくる" :: "道の調査" :: Nil
        case Skill.LandSurvey => "陸の移動の" :: "調査" :: Nil
        case Skill.RefugeTub => "避難" :: "ビオトープ" :: Nil
        case Skill.CarpRelease => "コイの放流" :: "I" :: Nil
        case Skill.MoreCarp => "コイの放流" :: "II" :: Nil
        case Skill.ManyCarp => "コイの放流" :: "III" :: Nil
        case Skill.CrowdedCarp => "コイの放流" :: "IV" :: Nil
        case _ => name(k) :: Nil
    }

    def effects(): List[Entry] =
        let line = (k, s) -> Words.one("skill${k}", "効き目", groupOf(k), s);
        line(Skill.DipNetting, "手づかみをやめて、たも網で探る。1回に3匹まで捕れ、稚ザリもすくえる。少し深い所にも入れる。") ::
        line(Skill.SkilledNetting, "網さばきが上達し、1回に6匹まで捕れる。") ::
        line(Skill.NetSquad, "たも網を持った仲間が、毎日1か所ずつ浅場を探る。腕前はあなたと同じ。") ::
        line(Skill.BurrowDigging, "岸のきわや干上がった所で、シャベルで巣穴を掘る。冬ごもりの個体や、卵を抱えたメスが捕れる。") ::
        line(Skill.BurrowSquad, "シャベルを持った仲間が、巣穴の多い所を毎日1か所ずつ掘る。") ::
        line(Skill.CageTrapping, "協力者が、かご罠を岸辺に置く。大きな個体ほどよく入る。15匹でいっぱいになる。押すと引き上げ、つまむと運べる。") ::
        line(Skill.MoreCages, "罠の数をふやす。1個の力は変わらないが、池の広い範囲で捕れる。") ::
        line(Skill.TrapSquad, "仲間が、すべての罠を毎日引き上げる。いっぱいで休む罠がなくなる。") ::
        line(Skill.ManyCages, "罠の数をさらにふやして、岸のすき間をうめる。") ::
        line(Skill.FinerMesh, "罠に5mm目の網を張る。逃げていた小さな個体も、罠に残るようになる。") ::
        line(Skill.TwinRooms, "明るい部屋で誘い、暗い部屋から出さない罠に作り変える。入口がいつも空いていて、続けて捕れる。") ::
        line(Skill.SundayClass, "6から9月の日曜に、親子が岸辺で釣りとたも網をする。大きな個体も稚ザリも捕れる。") ::
        line(Skill.DrainingTogether, "冬に水を抜き、残った水たまりでまとめて捕る。水草の種が目をさまし、コイも取りのぞける。10月の話し合いで選ぶ。") ::
        line(Skill.SizeSurvey, "捕った大きさと手間を記録し、残っている数を週に1回推定する。成体の分布も見られる。") ::
        line(Skill.WeedBundles, "束ねた網を岸ぎわに沈める。もぐりこんだ稚ザリや小さな個体を、2週間に1度引き上げる。") ::
        line(Skill.TrapLog, "罠ごとに、1日あたり何匹入ったかを記録して見せる。動かす罠を選ぶ目安になる。") ::
        line(Skill.TrapScouts, "週に1度、仲間が入りの悪い罠を5個まで、ザリガニの多い所へ移す。") ::
        line(Skill.BurrowSurvey, "岸を見て回り、巣穴の場所と数を調べる。掘る所を選ぶ目安になる。") ::
        line(Skill.WinterLowering, "冬の間、水を途中まで下げてサギを呼ぶ。罠も続けられ、魚は深い所で冬を越せる。10月の話し合いで選ぶ。") ::
        line(Skill.InflowSurvey, "水路から入ってくるザリガニを数える。") ::
        line(Skill.CanalNet, "水路の入り口の手前に網を張り、上ってくるザリガニの多くを捕る。") ::
        line(Skill.LandSurvey, "水を下げている間に、陸へ逃げたザリガニを数える。多くは、水が戻ると帰ってくる。") ::
        line(Skill.SheetFence, "水を下げるとき、池のまわりを波板で囲い、陸へ逃げるザリガニを内側で捕る。") ::
        line(Skill.WeedFence, "浅場の1か所を細かい網で囲い、水草の苗を植える。食べられずに育ち、池じゅうへ広がるもとになる。つまむと運べる。") ::
        line(Skill.RefugeTub, "池のそばに水草の容器を2つ置く。春から夏に、ヤゴとミズカマキリが少しずつ増える。") ::
        line(Skill.CarpRelease, "コイを放す。大きさを問わずザリガニを食べる。ただし水生昆虫や貝も食べ、水をにごらせる。取りのぞけるのは池干しのときだけ。") ::
        line(Skill.MoreCarp, "コイをさらに放す。食べる量がふえるぶん、水のにごりと、水草や虫への害も大きくなる。") ::
        line(Skill.ManyCarp, "コイをさらに放す。食べる量がふえるぶん、水のにごりと、水草や虫への害も大きくなる。") ::
        line(Skill.CrowdedCarp, "コイをさらに放す。食べる量がふえるぶん、水のにごりと、水草や虫への害も大きくなる。") :: Nil

    def stories(): List[Entry] =
        let line = (k, s) -> Words.one("skill${k}Story", "もとになった話", groupOf(k), s);
        line(Skill.TrapScouts, "農林水産省の手引は、捕れぐあいに合わせて罠の場所を見直すことをすすめています。") ::
        line(Skill.TrapLog, "農林水産省の手引は、罠の数や手間あたりに捕れた数を記録しながら続けることが大切だとしています。") ::
        line(Skill.WeedBundles, "農林水産省の実証調査では、罠では大型、人工水草では小型の個体がおもに捕れました。") ::
        line(Skill.BurrowSurvey, "宮城県の水田地帯では、巣穴は8月から9月下旬に増えます。") ::
        line(Skill.InflowSurvey, "宮城県のあるため池では、5か月に、流れ込みの網で1,024匹が捕れました。") ::
        line(Skill.CanalNet, "宮城県の、2つのため池をつなぐ水路では、網で1年に約1,500匹が捕れた年があります。") ::
        line(Skill.WinterLowering, "千葉市の舟田池では、冬の水位下げを続けると減り、1年休むとまた増えました。") ::
        line(Skill.DrainingTogether, "農林水産省の手引は、池干しを一斉捕獲の好機とする一方、天敵の魚が減って増えることもあるとしています。") ::
        line(Skill.LandSurvey, "ザリガニは陸も歩き、数百m離れた水辺へ移った例もあります。") ::
        line(Skill.SheetFence, "ため池の水を抜くとき、まわりをシートで囲って、広がるのを防いだ例があります。") ::
        line(Skill.WeedFence, "オランダの湖の実験では、囲って植えた水草は育ち、囲っただけの所は芽生えませんでした。") ::
        line(Skill.RefugeTub, "環境省の手引に、池の隣の容器をトンボが使った例があります。どれだけ増えるかは分かっていません。") ::
        line(Skill.SizeSurvey, "捕るほど同じ手間で捕れる数が減ることを使う「除去法」です。条件がそろわないと、大きく外れることもあります。") ::
        line(Skill.TwinRooms, "実際に使うには、都道府県の特別採捕許可が要ります。") :: Nil
}
