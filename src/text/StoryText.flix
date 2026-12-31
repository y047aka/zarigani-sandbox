/// 出来事の見出し（1 行の知らせ）と、押すと読める説明。文は Words から引き、ここには既定の文を置く。
mod StoryText {
    use Natives.Native
    use Site.Site
    use Story.Story
    use Words.{Entry, Words}

    pub def siteName(w: Words, site: Site): String = Words.line("site${site}", w)

    pub def siteLead(w: Words, site: Site): String = Words.line("site${site}Lead", w)

    pub def siteGoal(w: Words, site: Site): String = Words.line("site${site}Goal", w)

    /// 文を引く名前。同じ文を使う出来事は、同じ名前になる。
    def nameOf(s: Story): String = match s {
        case Story.Welcome(site) => "Welcome${site}"
        case Story.Harvest(_, _, _, _, _) => "Harvest"
        case Story.NativeReturned(_) => "NativeReturned"
        case Story.NativeLost(_) => "NativeLost"
        case Story.PondRecovered(_) => "PondRecovered"
        case Story.EcosystemRecovered(Site.Valley) => "EcosystemRecovered"
        case Story.EcosystemRecovered(_) => "BothRecovered"
        case plain => "${plain}"
    }

    pub def headline(w: Words, s: Story): String =
        let line = Words.line("story${nameOf(s)}", w);
        match s {
            case Story.Welcome(site) => Words.fill("site", siteName(w, site), line)
            case Story.PondRecovered(site) => Words.fill("site", siteName(w, site), line)
            case Story.NativeReturned(n) => Words.fill("native", Natives.name(n), line)
            case Story.NativeLost(n) => Words.fill("native", Natives.name(n), line)
            case Story.Harvest(caught, _, _, _, _) => Words.fill("caught", "${caught}", line)
            case _ => line
        }

    /// 段落のならび。
    pub def body(w: Words, s: Story): List[String] = match s {
        case Story.Harvest(caught, stranded, carp, traps, _) => harvest(w, caught, stranded, carp, traps)
        case Story.NativeReturned(n) => Words.line("native${n}", w) :: Nil
        case Story.NativeLost(n) => Words.line(if (isFish(n)) "nativeLostFish" else "nativeLostInsect", w) :: Nil
        case _ => Words.list("story${nameOf(s)}Body", w)
    }

    def harvest(w: Words, caught: Int32, stranded: Int32, carp: Int32, traps: Int32): List[String] =
        let line = (key, n) -> Words.fill("n", "${n}", Words.line(key, w));
        let when = (key, n) -> if (n > 0) line(key, n) :: Nil else Nil;
        line("harvestCaught", caught) :: when("harvestStranded", stranded) ::: when("harvestCarp", carp) ::: when("harvestTraps", traps) ::: (Words.line("harvestLast", w) :: Nil)

    def isFish(n: Native): Bool = n == Native.Medaka or n == Native.Funa or n == Native.Loach

    // ---- 既定の文 ----

    pub def entries(): List[Entry] = sites() ::: List.flatten(stories()) ::: harvests() ::: natives()

    def story(name: String, headline: String, body: List[String]): List[Entry] =
        Words.one("story${name}", "見出し", "できごと ${name}", headline) :: Words.many("story${name}Body", "説明の段落", "できごと ${name}", body) :: Nil

    /// 説明の文が、起きた事で変わるもの。
    def bare(name: String, headline: String): List[Entry] = Words.one("story${name}", "見出し", "できごと ${name}", headline) :: Nil

    def sites(): List[Entry] =
        Words.one("siteTerrace", "名前", "池", "棚田の小さな池") :: Words.one("siteTerraceLead", "説明", "池", "はじめての池。自分の手でザリガニを捕りきり、根絶をめざす。") :: Words.one("siteTerraceGoal", "目標", "池", "目標：根絶 ／ 3年") ::
        Words.one("siteValley", "名前", "池", "谷あいのため池") :: Words.one("siteValleyLead", "説明", "池", "広くて深い池。仲間と技をふやして、水草と生きものを呼びもどす。") :: Words.one("siteValleyGoal", "目標", "池", "目標：回復か根絶 ／ 5年") ::
        Words.one("siteFringe", "名前", "池", "里はずれの池") :: Words.one("siteFringeLead", "説明", "池", "水路でつながる2つの池。仲間10人と罠を、どちらへ回すかを決める。") :: Words.one("siteFringeGoal", "目標", "池", "目標：2つの池の回復 ／ 5年") ::
        Words.one("siteLake", "名前", "池", "下の大きな池") :: Nil

    def harvests(): List[Entry] =
        let line = (key, label, s) -> Words.one(key, label, "できごと Harvest", s);
        line("harvestCaught", "捕れた数（{n} に数が入る）", "地域のみんなで一斉に捕まえ、{n}匹が捕れました。") ::
        line("harvestStranded", "干上がって死んだ数", "干上がった浅場に取りのこされて死んだザリガニ（多くは稚ザリ）も、約{n}匹いました。") ::
        line("harvestCarp", "取りのぞいたコイの数", "コイ{n}匹も取りのぞきました。") ::
        line("harvestTraps", "引き上げた罠の数", "罠{n}個は引き上げてあります。水が戻ったら、元の場所に置きなおします。") ::
        line("harvestLast", "終わりの一言", "巣穴や泥の中には、まだひそんでいます。干した池底を歩いて、水たまりや巣穴を探しましょう。") :: Nil

    def natives(): List[Entry] =
        let line = (key, label, s) -> Words.one(key, label, "在来の生きもの", s);
        line("nativeMedaka", Natives.name(Native.Medaka), "水草に卵を産む、小さな魚です。水草と、ゆるやかな流れが要ります。") ::
        line("nativeFuna", Natives.name(Native.Funa), "池の底ちかくで暮らす魚です。卵や稚魚が、ザリガニに食べられます。") ::
        line("nativeLoach", Natives.name(Native.Loach), "泥にもぐって暮らす魚です。卵や稚魚が、ザリガニに食べられます。") ::
        line("nativeDragonfly", Natives.name(Native.Dragonfly), "ヤゴは、水草や泥の中で小さな生きものを食べて育ちます。") ::
        line("nativeDivingBeetle", Natives.name(Native.DivingBeetle), "水草の茎に卵を産む、水生昆虫です。水草が戻らないと、暮らせません。") ::
        line("nativeWaterScorpion", Natives.name(Native.WaterScorpion), "細長い前脚で獲物をとらえる、水生昆虫です。水草を足場にします。") ::
        line("nativeSnail", Natives.name(Native.Snail), "池の底で藻を食べて暮らします。底の泥が落ちついた池に増えます。") ::
        line("nativeLostFish", "魚がいなくなったとき", "魚は、自分ではほかの池から移ってこられません。いちどいなくなると、なかなか戻りません。") ::
        line("nativeLostInsect", "虫や貝がいなくなったとき", "池が良くなれば、まわりの水辺から飛んで戻ってくるかもしれません。") :: Nil

    def stories(): List[List[Entry]] =
        story("WelcomeTerrace", "{site}へようこそ",
            "棚田に水を送る小さな池です。アメリカザリガニが増えすぎて、水草はすっかりなくなりました。" ::
            "めざすのは根絶。池の中を歩くと、行く先のザリガニを探って捕まえます。捕った数はスキルポイントになります。" ::
            "卵から出てくる稚ザリは、ひと腹で数百匹。夏の終わりまでに、親をどれだけ減らせるかが勝負です。" :: Nil) ::
        story("WelcomeValley", "{site}へようこそ",
            "谷をせき止めた、棚田の池の何倍も広くて深いため池です。水草は食べつくされ、メダカやゲンゴロウが姿を消しつつあります。" ::
            "ひとりでは捕りきれません。罠を置き、仲間をふやし、地域の行事も力にしましょう。罠は、押すと引き上げ、つまむと別の場所へ運べます。" ::
            "ザリガニを1匹残らず捕れなくても、少ないまま保てば、生きものは戻ってきます。" :: Nil) ::
        story("WelcomeFringe", "{site}へようこそ",
            "里はずれの小さな池は、水路で下の大きな池につながっています。大きな池のザリガニが、水路を上って入ってきます。" ::
            "ここで捕るのは、地元の仲間たちです。あなたの役目は、10人の仲間と罠を2つの池にどう分け、どのスキルから習得するかを決めること。" ::
            "池の名札の「+」を押すと、もう1つの池から仲間が1人移り、罠もいっしょに動きます。" :: Nil) ::
        story("FirstPoint", "スキルポイントがたまった",
            "捕まえた数がスキルポイントになりました。「スキル」を開いて、どこから伸ばすかを選びましょう。" ::
            "全部を習得するのは大変です。いまの池に要るものから選びましょう。" :: Nil) ::
        story("WinterDormancy", "冬：ザリガニは巣穴へ",
            "水温が10℃を下回ると、ザリガニは岸の巣穴や泥の中でじっと冬を越します。罠にはほとんど入りません。" ::
            "動かない冬は、巣穴を掘ったり、水を下げたりする好機です。" :: Nil) ::
        story("SpringAwakening", "春：ザリガニが動きだす",
            "水が温まり、ザリガニが巣穴から出てエサを探しはじめました。" ::
            "浅い岸辺によく集まります。罠も、岸の近くに置くとよく入ります。" :: Nil) ::
        story("BroodingInBurrows", "繁殖期：メスが巣穴で卵を抱えている",
            "交尾を終えたメスは巣穴にこもり、100から400個ほどの卵を腹に抱えて守ります。" ::
            "こもったメスは罠に入りません。この時期に効くのは巣穴掘りです。" :: Nil) ::
        story("JuvenileRelease", "巣穴から稚ザリが出てきた",
            "かえった子は、しばらく母親の腹につかまって育ち、やがて独り立ちします。" ::
            "ひと腹で数百匹。小さいうちは罠の網目を抜けるので、たも網や目の細かい罠で捕りましょう。" :: Nil) ::
        story("BroodReleased", "見つけそこねたメスが稚ザリを放った",
            "残っていたメスが巣穴で卵を抱えていて、稚ザリがいっせいに出てきました。" ::
            "親が数匹残るだけでも、ひと腹で数百匹に戻ります。減ってからも手をゆるめないことが大切です。" :: Nil) ::
        story("Compensation", "大きな個体が減って、稚ザリが増えている",
            "大きなザリガニは、小さな稚ザリを食べます。大きな個体ばかり捕ると、共食いが減って、稚ザリが生き残りやすくなることがあります。" ::
            "たも網や目の細かい罠を合わせて、小さい個体も捕りましょう。" :: Nil) ::
        story("LowDensityReached", "ザリガニがめっきり減った",
            "始めのころより、ずっと少なくなりました。メスが相手に出会えず、増える力も弱まっています。" ::
            "ただし、罠に入るのはおもに大きな個体です。残った小さな個体には、網や巣穴掘りを使いましょう。" :: Nil) ::
        story("DrainingStarted", "池干しが始まった",
            "池の水を抜きはじめました。ザリガニや魚は、残った水たまりに集まります。" ::
            "一部のザリガニは湿った巣穴に逃げこみ、水がなくても生きのびます。" :: Nil) ::
        story("LoweringStarted", "冬の水位下げが始まった",
            "水位をゆっくり下げ、2月の終わりまで低いままにします。3月に、田んぼで使う水をためます。" ::
            "深い所の水は残るので、魚や水生昆虫はそこで冬を越せます。" :: Nil) ::
        story("EgretsCome", "浅くなった池にサギが来た",
            "水ぎわに取りのこされたザリガニを、サギが食べています。食べた数も捕獲に数えます。" ::
            "千葉市の舟田池では、冬に水位を下げつづけるとザリガニが減り、1年休むとまた増えました。" :: Nil) ::
        story("SummerFalling", "田んぼに水を送り、池の水が減っていく",
            "田んぼへ水を送るので、夏のため池は水が減ります。浅い岸は干上がり、ザリガニは残った水へ移ります。" ::
            "岸の罠は、仲間が新しい水ぎわへ動かします。" :: Nil) ::
        story("WinterTalkComing", "来月は、冬の水位を決める話し合い",
            "10月の中ごろ、池を管理する人たちが、冬の間の水位を決めます。" ::
            "「池干しと捕獲」か「冬の水位下げ」を習得していれば、そのときに選べます。" :: Nil) ::
        bare("Harvest", "池干しで{caught}匹を捕獲") ::
        story("SeedBankSprouts", "干した池底から水草が芽ぶいた",
            "池の底を干して日に当てると、泥の中で眠っていた水草の種が目をさまします。" ::
            "芽を食べるザリガニが少ないうちに、水草を根づかせましょう。" :: Nil) ::
        story("CatchRules", "捕まえたザリガニを、よそへ放してはいけない",
            "アメリカザリガニは、2023年6月から「条件付特定外来生物」です。捕ることや家で飼うことは、許可なしでできます。" ::
            "野外に放すこと、売り買いすること、たくさんの人に配ることは、法律で禁止されています。" :: Nil) ::
        story("CarpReleased", "コイを放した",
            "コイはザリガニを食べます。けれどコイも、もとからこの池にいた魚ではありません。水生昆虫や貝を食べ、水草を掘りかえして水をにごらせます。" ::
            "取りのぞけるのは、池干しのときだけです。" :: Nil) ::
        story("PlantsReturning", "水草が戻ってきた",
            "食べられる量が減り、水草が育ってきました。メダカの産卵場所や、水生昆虫の足場、稚魚の隠れ家になります。" ::
            "池の変わりようを見た地域の人たちが、手伝いに来てくれました。スキルポイントが少し増えます。" :: Nil) ::
        story("MurkyWater", "水がにごって、水草が育ちにくい",
            "ザリガニが底の泥を巻き上げ、泥を押さえる水草も切ってしまうので、水がにごります。" ::
            "光が届かないと水草は育たず、水はもっとにごります。この悪い流れを断つには、ザリガニを減らすことです。" :: Nil) ::
        story("WaterClearing", "水が澄んできた",
            "ザリガニが活発な季節なのに、池の底が見えるようになってきました。" ::
            "水草が泥を押さえるので、水はさらに澄み、水草ももっと育ちます。池が自分で良くなりはじめました。" :: Nil) ::
        story("DragonflyBoom", "ヤゴが増えている",
            "ザリガニを減らした池では、まずトンボのヤゴが増えることが知られています。" ::
            "トンボは飛んできて卵を産むので、食べる相手がいなくなると、すぐに戻ってきます。" :: Nil) ::
        bare("NativeReturned", "{native}が戻ってきた") ::
        bare("NativeLost", "{native}が池からいなくなった") ::
        story("ClassOpened", "今年の親子教室が始まった",
            "9月まで、日曜ごとに親子が岸辺でザリガニを捕ります。釣りには大きな個体が寄り、たも網には稚ザリが入ります。" ::
            "神奈川県の自然環境保全センターでも、訪れた人がザリガニを釣る催しを続けています。" :: Nil) ::
        story("ClimbersCome", "水路を上ってくるザリガニが増えてきた",
            "夏の終わりから秋に、下の大きな池からたくさんのザリガニが水路を上ってきます。" ::
            "宮城県のため池の水路でも、8から10月に網へ入る数がぐんと増えました。" :: Nil) ::
        story("StragglersFound", "一斉に調べたら、まだ残っていた",
            "捕れない日が続いたので、みんなで池じゅうを調べました。すると、まだ残っていました。" ::
            "巣穴にこもった個体や小さな稚ザリは、罠にも網にも入りにくいのです。ここでやめると、また増えてしまいます。" :: Nil) ::
        story("EradicationAchieved", "池のザリガニがいなくなった！",
            "池の中のアメリカザリガニが、1匹もいなくなりました。" ::
            "実際の池では、捕れない年が何年も続くことを確かめて、はじめて根絶と言えます。まわりの水辺からの入りなおしにも気をつけましょう。" :: Nil) ::
        story("EradicationConfirmed", "根絶を確かめた！",
            "捕れない日が続き、みんなで池じゅうを調べても、ザリガニは見つかりませんでした。" ::
            "ゲームでは短くしていますが、実際には、いないことを確かめるのに長い年月がかかります。" :: Nil) ::
        story("PondRecovered", "{site}が、回復の目標に届いた",
            "水草、水の澄みぐあい、在来の生きものが、すべて目標に届きました。もう1つの池も届けば、2つの池がよみがえります。" ::
            "手を離したままにすると、また増えることがあります。" :: Nil) ::
        story("EcosystemRecovered", "池がよみがえった！",
            "水草が茂り、メダカやヤゴ、水生昆虫が戻ってきました。" ::
            "ザリガニを完全にゼロにできなくても、少ないまま保てば、池は元気になります。このまま見守りつづけることもできます。" :: Nil) ::
        story("BothRecovered", "2つの池がよみがえった！",
            "水草が茂り、メダカやヤゴ、水生昆虫が戻ってきました。" ::
            "ザリガニを完全にゼロにできなくても、少ないまま保てば、池は元気になります。このまま見守りつづけることもできます。" :: Nil) :: Nil
}
