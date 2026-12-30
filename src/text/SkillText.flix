/// スキルの名前・効き目・もとになった話。
mod SkillText {
    use Skill.{Branch, Skill}

    pub def branch(b: Branch): String = match b {
        case Branch.Searching => "自分の手で"
        case Branch.Trapping => "罠"
        case Branch.Community => "地域"
        case Branch.Research => "調べる"
        case Branch.Restoring => "呼びもどす"
    }

    pub def name(s: Skill): String = match s {
        case Skill.DipNetting => "たも網"
        case Skill.SkilledNetting => "たも網の達人"
        case Skill.NetSquad => "網の仲間"
        case Skill.BurrowDigging => "巣穴掘り"
        case Skill.BurrowSquad => "掘る仲間"
        case Skill.CageTrapping => "かご罠"
        case Skill.MoreCages => "罠をふやす"
        case Skill.ManyCages => "罠をもっと"
        case Skill.TrapSquad => "罠の見回り"
        case Skill.FinerMesh => "細かい網目"
        case Skill.TwinRooms => "2部屋の罠"
        case Skill.SundayClass => "親子教室"
        case Skill.DrainingTogether => "池干しと捕獲"
        case Skill.SizeSurvey => "大きさの調査"
        case Skill.WeedBundles => "人工水草"
        case Skill.TrapLog => "罠ごとの記録"
        case Skill.TrapScouts => "罠の配置換え"
        case Skill.BurrowSurvey => "巣穴の調査"
        case Skill.WinterLowering => "冬の水位下げ"
        case Skill.InflowSurvey => "入る道の調査"
        case Skill.CanalNet => "水路の網"
        case Skill.LandSurvey => "陸の見回り"
        case Skill.SheetFence => "波板の囲い"
        case Skill.WeedFence => "水草の囲い"
        case Skill.RefugeTub => "ビオトープ"
        case Skill.Carp1 => "コイの放流"
        case Skill.Carp2 => "コイをふやす"
        case Skill.Carp3 => "コイをもっと"
        case Skill.Carp4 => "コイだのみ"
    }

    pub def effect(s: Skill): String = match s {
        case Skill.DipNetting => "手づかみをやめて、たも網で探る。1回に3匹まで捕れ、稚ザリもすくえる。少し深い所にも入れる。"
        case Skill.SkilledNetting => "網さばきが上達し、1回に6匹まで捕れる。"
        case Skill.NetSquad => "たも網を持った仲間が、毎日1か所ずつ浅場を探る。腕前はあなたと同じ。"
        case Skill.BurrowDigging => "岸のきわや干上がった所で、シャベルで巣穴を掘る。冬ごもりの個体や、卵を抱えたメスが捕れる。"
        case Skill.BurrowSquad => "シャベルを持った仲間が、巣穴の多い所を毎日1か所ずつ掘る。"
        case Skill.CageTrapping => "協力者が、かご罠を岸辺に置く。大きな個体ほどよく入る。15匹でいっぱいになる。押すと引き上げ、つまむと運べる。"
        case Skill.MoreCages => "罠の数をふやす。1個の力は変わらないが、池の広い範囲で捕れる。"
        case Skill.ManyCages => "罠の数をさらにふやして、岸のすき間をうめる。"
        case Skill.TrapSquad => "仲間が、すべての罠を毎日引き上げる。いっぱいで休む罠がなくなる。"
        case Skill.FinerMesh => "罠に5mm目の網を張る。逃げていた小さな個体も、罠に残るようになる。"
        case Skill.TwinRooms => "明るい部屋で誘い、暗い部屋から出さない罠に作り変える。入口がいつも空いていて、続けて捕れる。"
        case Skill.SundayClass => "6から9月の日曜に、親子が岸辺で釣りとたも網をする。大きな個体も稚ザリも捕れる。"
        case Skill.DrainingTogether => "冬に水を抜き、残った水たまりでまとめて捕る。水草の種が目をさまし、コイも取りのぞける。10月の話し合いで選ぶ。"
        case Skill.SizeSurvey => "捕った大きさと手間を記録し、残っている数を週に1回推定する。成体の分布も見られる。"
        case Skill.WeedBundles => "束ねた網を岸ぎわに沈める。もぐりこんだ稚ザリや小さな個体を、2週間に1度引き上げる。"
        case Skill.TrapLog => "罠ごとに、1日あたり何匹入ったかを記録して見せる。動かす罠を選ぶ目安になる。"
        case Skill.TrapScouts => "週に1度、仲間が入りの悪い罠を5個まで、ザリガニの多い所へ移す。"
        case Skill.BurrowSurvey => "岸を見て回り、巣穴の場所と数を調べる。掘る所を選ぶ目安になる。"
        case Skill.WinterLowering => "冬の間、水を途中まで下げてサギを呼ぶ。罠も続けられ、魚は深い所で冬を越せる。10月の話し合いで選ぶ。"
        case Skill.InflowSurvey => "水路から入ってくるザリガニを数える。"
        case Skill.CanalNet => "水路の入り口の手前に網を張り、上ってくるザリガニの多くを捕る。"
        case Skill.LandSurvey => "水を下げている間に、陸へ逃げたザリガニを数える。多くは、水が戻ると帰ってくる。"
        case Skill.SheetFence => "水を下げるとき、池のまわりを波板で囲い、陸へ逃げるザリガニを内側で捕る。"
        case Skill.WeedFence => "浅場の1か所を細かい網で囲い、水草の苗を植える。食べられずに育ち、池じゅうへ広がるもとになる。つまむと運べる。"
        case Skill.RefugeTub => "池のそばに水草の容器を2つ置く。春から夏に、ヤゴとミズカマキリが少しずつ増える。"
        case Skill.Carp1 => "コイを放す。大きさを問わずザリガニを食べる。ただし水生昆虫や貝も食べ、水をにごらせる。取りのぞけるのは池干しのときだけ。"
        case _ => "コイをさらに放す。食べる量がふえるぶん、水のにごりと、水草や虫への害も大きくなる。"
    }

    /// 実際の池での話。
    pub def evidence(s: Skill): Option[String] = match s {
        case Skill.TrapScouts => Some("農林水産省の手引は、捕れぐあいに合わせて罠の場所を見直すことをすすめています。")
        case Skill.TrapLog => Some("農林水産省の手引は、罠の数や手間あたりに捕れた数を記録しながら続けることが大切だとしています。")
        case Skill.WeedBundles => Some("農林水産省の実証調査では、罠では大型、人工水草では小型の個体がおもに捕れました。")
        case Skill.BurrowSurvey => Some("宮城県の水田地帯では、巣穴は8月から9月下旬に増えます。")
        case Skill.InflowSurvey => Some("宮城県のあるため池では、5か月に、流れ込みの網で1,024匹が捕れました。")
        case Skill.CanalNet => Some("宮城県の、2つのため池をつなぐ水路では、網で1年に約1,500匹が捕れた年があります。")
        case Skill.WinterLowering => Some("千葉市の舟田池では、冬の水位下げを続けると減り、1年休むとまた増えました。")
        case Skill.DrainingTogether => Some("農林水産省の手引は、池干しを一斉捕獲の好機とする一方、天敵の魚が減って増えることもあるとしています。")
        case Skill.LandSurvey => Some("ザリガニは陸も歩き、数百m離れた水辺へ移った例もあります。")
        case Skill.SheetFence => Some("ため池の水を抜くとき、まわりをシートで囲って、広がるのを防いだ例があります。")
        case Skill.WeedFence => Some("オランダの湖の実験では、囲って植えた水草は育ち、囲っただけの所は芽生えませんでした。")
        case Skill.RefugeTub => Some("環境省の手引に、池の隣の容器をトンボが使った例があります。どれだけ増えるかは分かっていません。")
        case Skill.SizeSurvey => Some("捕るほど同じ手間で捕れる数が減ることを使う「除去法」です。条件がそろわないと、大きく外れることもあります。")
        case Skill.TwinRooms => Some("実際に使うには、都道府県の特別採捕許可が要ります。")
        case _ => None
    }
}
