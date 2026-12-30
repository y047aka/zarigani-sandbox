/// 出来事の見出し（1 行の知らせ）と、押すと読める説明。
mod StoryText {
    use Natives.Native
    use Site.Site
    use Story.Story

    pub def siteName(site: Site): String = match site {
        case Site.Terrace => "棚田の小さな池"
        case Site.Valley => "谷あいのため池"
        case Site.Fringe => "里はずれの池"
        case Site.Lake => "下の大きな池"
    }

    pub def siteLead(site: Site): String = match site {
        case Site.Terrace => "はじめての池。自分の手でザリガニを捕りきり、根絶をめざす。"
        case Site.Valley => "広くて深い池。仲間と技をふやして、水草と生きものを呼びもどす。"
        case _ => "水路でつながる2つの池。仲間10人と罠を、どちらへ回すかを決める。"
    }

    pub def siteGoal(site: Site): String = match site {
        case Site.Terrace => "目標：根絶 ／ 3年"
        case Site.Valley => "目標：回復か根絶 ／ 5年"
        case _ => "目標：2つの池の回復 ／ 5年"
    }

    pub def headline(s: Story): String = match s {
        case Story.Welcome(site) => "${siteName(site)}へようこそ"
        case Story.FirstPoint => "スキルポイントがたまった"
        case Story.WinterDormancy => "冬：ザリガニは巣穴へ"
        case Story.SpringAwakening => "春：ザリガニが動きだす"
        case Story.BroodingInBurrows => "繁殖期：メスが巣穴で卵を抱えている"
        case Story.JuvenileRelease => "巣穴から稚ザリが出てきた"
        case Story.BroodReleased => "見つけそこねたメスが稚ザリを放った"
        case Story.Compensation => "大きな個体が減って、稚ザリが増えている"
        case Story.LowDensityReached => "ザリガニがめっきり減った"
        case Story.DrainingStarted => "池干しが始まった"
        case Story.LoweringStarted => "冬の水位下げが始まった"
        case Story.EgretsCome => "浅くなった池にサギが来た"
        case Story.SummerFalling => "田んぼに水を送り、池の水が減っていく"
        case Story.WinterTalkComing => "来月は、冬の水位を決める話し合い"
        case Story.Harvest(caught, _, _, _, _) => "池干しで${caught}匹を捕獲"
        case Story.SeedBankSprouts => "干した池底から水草が芽ぶいた"
        case Story.CatchRules => "捕まえたザリガニを、よそへ放してはいけない"
        case Story.CarpReleased => "コイを放した"
        case Story.PlantsReturning => "水草が戻ってきた"
        case Story.MurkyWater => "水がにごって、水草が育ちにくい"
        case Story.WaterClearing => "水が澄んできた"
        case Story.DragonflyBoom => "ヤゴが増えている"
        case Story.NativeReturned(n) => "${Natives.name(n)}が戻ってきた"
        case Story.NativeLost(n) => "${Natives.name(n)}が池からいなくなった"
        case Story.ClassOpened => "今年の親子教室が始まった"
        case Story.ClimbersCome => "水路を上ってくるザリガニが増えてきた"
        case Story.StragglersFound => "一斉に調べたら、まだ残っていた"
        case Story.EradicationAchieved => "池のザリガニがいなくなった！"
        case Story.EradicationConfirmed => "根絶を確かめた！"
        case Story.PondRecovered(site) => "${siteName(site)}が、回復の目標に届いた"
        case Story.EcosystemRecovered(Site.Valley) => "池がよみがえった！"
        case Story.EcosystemRecovered(_) => "2つの池がよみがえった！"
    }

    /// 段落のならび。
    pub def body(s: Story): List[String] = match s {
        case Story.Welcome(Site.Terrace) =>
            "棚田に水を送る小さな池です。アメリカザリガニが増えすぎて、水草はすっかりなくなりました。" ::
            "めざすのは根絶。池の中を歩くと、行く先のザリガニを探って捕まえます。捕った数はスキルポイントになります。" ::
            "卵から出てくる稚ザリは、ひと腹で数百匹。夏の終わりまでに、親をどれだけ減らせるかが勝負です。" :: Nil
        case Story.Welcome(Site.Valley) =>
            "谷をせき止めた、棚田の池の何倍も広くて深いため池です。水草は食べつくされ、メダカやゲンゴロウが姿を消しつつあります。" ::
            "ひとりでは捕りきれません。罠を置き、仲間をふやし、地域の行事も力にしましょう。罠は、押すと引き上げ、つまむと別の場所へ運べます。" ::
            "ザリガニを1匹残らず捕れなくても、少ないまま保てば、生きものは戻ってきます。" :: Nil
        case Story.Welcome(_) =>
            "里はずれの小さな池は、水路で下の大きな池につながっています。大きな池のザリガニが、水路を上って入ってきます。" ::
            "ここで捕るのは、地元の仲間たちです。あなたの役目は、10人の仲間と罠を2つの池にどう分け、どのスキルから身につけるかを決めること。" ::
            "池の名札の「+」を押すと、もう1つの池から仲間が1人移り、罠もいっしょに動きます。" :: Nil
        case Story.FirstPoint =>
            "捕まえた数がスキルポイントになりました。「スキル」を開いて、どこから伸ばすかを選びましょう。" ::
            "全部を身につけるのは大変です。いまの池に要るものから選びましょう。" :: Nil
        case Story.WinterDormancy =>
            "水温が10℃を下回ると、ザリガニは岸の巣穴や泥の中でじっと冬を越します。罠にはほとんど入りません。" ::
            "動かない冬は、巣穴を掘ったり、水を下げたりする好機です。" :: Nil
        case Story.SpringAwakening =>
            "水が温まり、ザリガニが巣穴から出てエサを探しはじめました。" ::
            "浅い岸辺によく集まります。罠も、岸の近くに置くとよく入ります。" :: Nil
        case Story.BroodingInBurrows =>
            "交尾を終えたメスは巣穴にこもり、100から400個ほどの卵を腹に抱えて守ります。" ::
            "こもったメスは罠に入りません。この時期に効くのは巣穴掘りです。" :: Nil
        case Story.JuvenileRelease =>
            "かえった子は、しばらく母親の腹につかまって育ち、やがて独り立ちします。" ::
            "ひと腹で数百匹。小さいうちは罠の網目を抜けるので、たも網や目の細かい罠で捕りましょう。" :: Nil
        case Story.BroodReleased =>
            "残っていたメスが巣穴で卵を抱えていて、稚ザリがいっせいに出てきました。" ::
            "親が数匹残るだけでも、ひと腹で数百匹に戻ります。減ってからも手をゆるめないことが大切です。" :: Nil
        case Story.Compensation =>
            "大きなザリガニは、小さな稚ザリを食べます。大きな個体ばかり捕ると、共食いが減って、稚ザリが生き残りやすくなることがあります。" ::
            "たも網や目の細かい罠を合わせて、小さい個体も捕りましょう。" :: Nil
        case Story.LowDensityReached =>
            "始めのころより、ずっと少なくなりました。メスが相手に出会えず、増える力も弱まっています。" ::
            "ただし、罠に入るのはおもに大きな個体です。残った小さな個体には、網や巣穴掘りを使いましょう。" :: Nil
        case Story.DrainingStarted =>
            "池の水を抜きはじめました。ザリガニや魚は、残った水たまりに集まります。" ::
            "一部のザリガニは湿った巣穴に逃げこみ、水がなくても生きのびます。" :: Nil
        case Story.LoweringStarted =>
            "水位をゆっくり下げ、2月の終わりまで低いままにします。3月に、田んぼで使う水をためます。" ::
            "深い所の水は残るので、魚や水生昆虫はそこで冬を越せます。" :: Nil
        case Story.EgretsCome =>
            "水ぎわに取りのこされたザリガニを、サギが食べています。食べた数も捕獲に数えます。" ::
            "千葉市の舟田池では、冬に水位を下げつづけるとザリガニが減り、1年休むとまた増えました。" :: Nil
        case Story.SummerFalling =>
            "田んぼへ水を送るので、夏のため池は水が減ります。浅い岸は干上がり、ザリガニは残った水へ移ります。" ::
            "岸の罠は、仲間が新しい水ぎわへ動かします。" :: Nil
        case Story.WinterTalkComing =>
            "10月の中ごろ、池を管理する人たちが、冬の間の水位を決めます。" ::
            "「池干しと捕獲」か「冬の水位下げ」を身につけていれば、そのときに選べます。" :: Nil
        case Story.Harvest(caught, stranded, carp, traps, _) => harvest(caught, stranded, carp, traps)
        case Story.SeedBankSprouts =>
            "池の底を干して日に当てると、泥の中で眠っていた水草の種が目をさまします。" ::
            "芽を食べるザリガニが少ないうちに、水草を根づかせましょう。" :: Nil
        case Story.CatchRules =>
            "アメリカザリガニは、2023年6月から「条件付特定外来生物」です。捕ることや家で飼うことは、許可なしでできます。" ::
            "野外に放すこと、売り買いすること、たくさんの人に配ることは、法律で禁止されています。" :: Nil
        case Story.CarpReleased =>
            "コイはザリガニを食べます。けれどコイも、もとからこの池にいた魚ではありません。水生昆虫や貝を食べ、水草を掘りかえして水をにごらせます。" ::
            "取りのぞけるのは、池干しのときだけです。" :: Nil
        case Story.PlantsReturning =>
            "食べられる量が減り、水草が育ってきました。メダカの産卵場所や、水生昆虫の足場、稚魚の隠れ家になります。" ::
            "池の変わりようを見た地域の人たちが、手伝いに来てくれました。スキルポイントが少し増えます。" :: Nil
        case Story.MurkyWater =>
            "ザリガニが底の泥を巻き上げ、泥を押さえる水草も切ってしまうので、水がにごります。" ::
            "光が届かないと水草は育たず、水はもっとにごります。この悪い流れを断つには、ザリガニを減らすことです。" :: Nil
        case Story.WaterClearing =>
            "ザリガニが活発な季節なのに、池の底が見えるようになってきました。" ::
            "水草が泥を押さえるので、水はさらに澄み、水草ももっと育ちます。池が自分で良くなりはじめました。" :: Nil
        case Story.DragonflyBoom =>
            "ザリガニを減らした池では、まずトンボのヤゴが増えることが知られています。" ::
            "トンボは飛んできて卵を産むので、食べる相手がいなくなると、すぐに戻ってきます。" :: Nil
        case Story.NativeReturned(n) => note(n) :: Nil
        case Story.NativeLost(n) =>
            (if (isFish(n)) "魚は、自分ではほかの池から移ってこられません。いちどいなくなると、なかなか戻りません。"
             else "池が良くなれば、まわりの水辺から飛んで戻ってくるかもしれません。") :: Nil
        case Story.ClassOpened =>
            "9月まで、日曜ごとに親子が岸辺でザリガニを捕ります。釣りには大きな個体が寄り、たも網には稚ザリが入ります。" ::
            "神奈川県の自然環境保全センターでも、訪れた人がザリガニを釣る催しを続けています。" :: Nil
        case Story.ClimbersCome =>
            "夏の終わりから秋に、下の大きな池からたくさんのザリガニが水路を上ってきます。" ::
            "宮城県のため池の水路でも、8から10月に網へ入る数がぐんと増えました。" :: Nil
        case Story.StragglersFound =>
            "捕れない日が続いたので、みんなで池じゅうを調べました。すると、まだ残っていました。" ::
            "巣穴にこもった個体や小さな稚ザリは、罠にも網にも入りにくいのです。ここでやめると、また増えてしまいます。" :: Nil
        case Story.EradicationAchieved =>
            "池の中のアメリカザリガニが、1匹もいなくなりました。" ::
            "実際の池では、捕れない年が何年も続くことを確かめて、はじめて根絶と言えます。まわりの水辺からの入りなおしにも気をつけましょう。" :: Nil
        case Story.EradicationConfirmed =>
            "捕れない日が続き、みんなで池じゅうを調べても、ザリガニは見つかりませんでした。" ::
            "ゲームでは短くしていますが、実際には、いないことを確かめるのに長い年月がかかります。" :: Nil
        case Story.PondRecovered(_) =>
            "水草、水の澄みぐあい、在来の生きものが、すべて目標に届きました。もう1つの池も届けば、2つの池がよみがえります。" ::
            "手を離したままにすると、また増えることがあります。" :: Nil
        case Story.EcosystemRecovered(_) =>
            "水草が茂り、メダカやヤゴ、水生昆虫が戻ってきました。" ::
            "ザリガニを完全にゼロにできなくても、少ないまま保てば、池は元気になります。このまま見守りつづけることもできます。" :: Nil
    }

    def harvest(caught: Int32, stranded: Int32, carp: Int32, traps: Int32): List[String] =
        let when = (n, line) -> if (n > 0) line :: Nil else Nil;
        "地域のみんなで一斉に捕まえ、${caught}匹が捕れました。" ::
        when(stranded, "干上がった浅場に取りのこされて死んだザリガニ（多くは稚ザリ）も、約${stranded}匹いました。") :::
        when(carp, "コイ${carp}匹も取りのぞきました。") :::
        when(traps, "罠${traps}個は引き上げてあります。水が戻ったら、元の場所に置きなおします。") :::
        ("巣穴や泥の中には、まだひそんでいます。干した池底を歩いて、水たまりや巣穴を探しましょう。" :: Nil)

    def isFish(n: Native): Bool = n == Native.Medaka or n == Native.Funa or n == Native.Loach

    def note(n: Native): String = match n {
        case Native.Medaka => "水草に卵を産む、小さな魚です。水草と、ゆるやかな流れが要ります。"
        case Native.Funa => "池の底ちかくで暮らす魚です。卵や稚魚が、ザリガニに食べられます。"
        case Native.Loach => "泥にもぐって暮らす魚です。卵や稚魚が、ザリガニに食べられます。"
        case Native.Dragonfly => "ヤゴは、水草や泥の中で小さな生きものを食べて育ちます。"
        case Native.DivingBeetle => "水草の茎に卵を産む、水生昆虫です。水草が戻らないと、暮らせません。"
        case Native.WaterScorpion => "細長い前脚で獲物をとらえる、水生昆虫です。水草を足場にします。"
        case Native.Snail => "池の底で藻を食べて暮らします。底の泥が落ちついた池に増えます。"
    }
}
