/// 季節のレポート。左に池の変わりよう、右に捕獲のグラフ。
mod Reports {
    use Catches.{Catches, Means}
    use Chart.{Chart, Plot}
    use Harvest.Bulk
    use Pond.Pond
    use Site.Site
    use Skill.Skill
    use fge::Ui.{Align, Gap, Role, Size, Surface, TextAlign, Variant}
    use World.{Page, Press, Session}
    use fge::{Color, Num, Sort, Ui}

    type alias Node = Ui.Node[Press]

    def leftWidth(): Float64 = 400.0
    def chartWidth(): Float64 = 760.0

    // WhyNot: これより高くしない。凡例が 2 行になり、下に「次の池へ」のボタンも出る時に、縦に収まらない。
    /// 縦に 2 枚並べるグラフの高さ。
    def chartHeight(): Float64 = 148.0

    pub def titleOf(ago: Int32, r: Village.Report): String = "${r#year}年目・${Cal.seasonName(r#season)}${if (ago == 0) "（途中）" else ""}"

    /// メニューの「レポート」。「前へ」「次へ」で、終わった季節へさかのぼる。
    pub def browse(words: Words.Words, s: Session): Node =
        let d = s#desk;
        let turn = (label, ago) -> Ui.button(label, Press.Look({ ago = ago, peek = None, page = if (d#page == Page.Pond and ago > 0) Page.Harvest else d#page | d }))
            |> Ui.enabled(ago >= 0 and ago <= Village.seasonsClosed(s#village));
        match Village.reportAgo(d#ago, s#village) {
            case None => Ui.none()
            case Some(r) => Ui.column(
                (Ui.row(turn("前へ", d#ago + 1) :: (Ui.oneLine(Role.Heading, titleOf(d#ago, r)) |> Ui.textAlign(TextAlign.Center) |> Ui.width(Size.Px(250.0))) :: turn("次へ", d#ago - 1) :: Ui.spacer() :: pages(words, d#ago, s)) |> Ui.gap(Gap.Small) |> Ui.align(Align.Center))
                    :: view(words, d#ago, r, s) :: Nil) |> Ui.gap(Gap.Medium)
        }

    /// グラフの切り替えと、2 つの池のどちらを見るか。
    pub def pages(words: Words.Words, ago: Int32, s: Session): List[Node] =
        let d = s#desk;
        let page = (p, label) -> Ui.button(label, Press.Look({ page = p, peek = None | d })) |> Ui.selected(d#page == p);
        let shown = page(Page.Harvest, "捕獲した数") :: page(Page.Sizes, "大きさと残り") :: (if (ago == 0) page(Page.Pond, "目標と持ち物") :: Nil else Nil);
        match pondPicker(words, s) {
            case Nil => shown
            case ponds => ponds ::: Ui.spacer() :: shown
        }

    /// くわしく見る池を選ぶ。池が 1 つなら出さない。
    pub def pondPicker(words: Words.Words, s: Session): List[Node] =
        let ponds = s#village#ponds;
        if (List.length(ponds) < 2) Nil
        else List.mapWithIndex((i, p) -> Ui.button(StoryText.siteName(words, Pond.site(p)), Press.Look({ pond = i, peek = None | s#desk })) |> Ui.selected(s#desk#pond == i), ponds)

    pub def view(words: Words.Words, ago: Int32, r: Village.Report, s: Session): Node =
        Ui.row((summary(words, r, s) |> Ui.width(Size.Px(leftWidth()))) :: (right(ago, s) |> Ui.width(Size.Px(chartWidth()))) :: Nil) |> Ui.gap(Gap.Large) |> Ui.align(Align.Start)

    // ---- 左：季節のはじめと終わり ----

    def summary(words: Words.Words, r: Village.Report, s: Session): Node =
        let knows = k -> Set.memberOf(k, s#village#known);
        let rs = r#ponds;
        let isPair = List.length(rs) > 1;
        let cell = line -> Ui.oneLine(Role.Body, line) |> Ui.textAlign(TextAlign.End) |> Ui.width(Size.Grow(1.0));
        let head = line -> Ui.oneLine(Role.Caption, line) |> Ui.textAlign(TextAlign.End) |> Ui.width(Size.Grow(1.0));
        let row = (label, cells) -> Ui.row((Ui.oneLine(Role.Caption, label) |> Ui.width(Size.Px(if (isPair) 92.0 else 116.0))) :: cells) |> Ui.gap(if (isPair) Gap.Px(2.0) else Gap.Small) |> Ui.align(Align.Center);
        let arrow = () -> Ui.text(Role.Caption, "→") |> Ui.textAlign(TextAlign.Center) |> Ui.width(Size.Px(24.0));
        // WhyNot: 2 つの池を並べるときは、本文の大きさにせず、間も空けない。1 つの欄に入りきらず、終わりの値が「…」になる。
        let both = line -> Ui.oneLine(Role.Caption, line) |> Ui.textAlign(TextAlign.End) |> Ui.width(Size.Grow(1.0));
        let change = (label, unit, f: Pond.Mark -> String) -> row(label, List.flatMap(x ->
            if (isPair) both("${f(x#start)}→${f(x#end)}${unit}") :: Nil else cell(f(x#start) + unit) :: arrow() :: cell(f(x#end) + unit) :: Nil, rs));
        let top = if (isPair) row("", List.map(x -> head(StoryText.siteName(words, x#site)), rs))
            else row("", List.flatMap(x -> head(Cal.dayText(x#start#day)) :: arrow() :: head(Cal.dayText(x#end#day)) :: Nil, rs));
        let percent = v -> "${Num.roundInt(100.0 * v)}";
        let left = m -> Option.map(n -> "${Hud.approximate(n)}", m#remaining) |> Option.getWithDefault("？");
        let table = top :: change("池の回復", "%", m -> percent(m#recovery)) :: change("水草", "%", m -> percent(m#plant)) :: change("透明度", "cm", m -> "${Num.roundInt(m#transparency)}") ::
            (if (List.exists(x -> Option.nonEmpty(x#end#remaining), rs)) change("のこり推定", "匹", left) :: Nil else Nil);
        let sum = f -> List.foldLeft((n, x) -> n + f(x), 0.0, rs);
        let caught = sum(x -> Catches.total(x#caught));
        let eaten = sum(x -> Catches.byAnimals(x#caught));
        let entered = List.foldLeft((n, x) -> n + x#end#entered - x#start#entered, 0, rs);
        let strayed = Num.roundInt(sum(x -> x#end#strayed - x#start#strayed));
        let small = line -> Ui.text(Role.Caption, line);
        let notes = Ui.text(Role.Body, "この${Cal.seasonName(r#season)}に ${Num.roundInt(caught)}匹を捕獲") ::
            (if (eaten >= 0.5) small("うち、コイ・サギによる捕食 ${Num.roundInt(eaten)}匹") :: Nil else Nil) :::
            (if (knows(Skill.InflowSurvey) and entered > 0) small("水路を上って池に入った ${entered}匹") :: Nil else Nil) :::
            (if (knows(Skill.LandSurvey) and strayed > 0) small("陸へ逃げた ${strayed}匹") :: Nil else Nil);
        let focus = List.head(List.drop(s#desk#pond, rs));
        let said = Option.map(x -> changes(r#season, x) ::: troubles(words, isPair, x), focus) |> Option.getWithDefault(Nil);
        Ui.column((Ui.panel(Surface.Item, Ui.column(table) |> Ui.gap(Gap.Px(9.0)) |> Ui.align(Align.Stretch)) |> Ui.padding(Gap.Medium)) :: (Ui.column(notes) |> Ui.gap(Gap.Small)) :: said) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Stretch)

    /// 前の年の同じ季節と比べて分かること。
    def changes(season: Cal.Season, r: Pond.Report): List[Node] =
        let now = Num.roundInt(Catches.total(r#caught));
        let before = match r#yearAgo {
            case Some(n) if n >= 0.5 or now > 0 => Ui.text(Role.Caption, "前の年の${Cal.seasonName(season)}は${Num.roundInt(n)}匹、今年は${now}匹。") :: Nil
            case _ => Nil
        };
        let plants = if (r#end#plant >= r#start#plant + 0.03) Ui.text(Role.Caption, "水草が増えました。水草はトンボのヤゴやメダカのすみかになります。") :: Nil else Nil;
        before ::: plants

    def troubles(words: Words.Words, isNamed: Bool, r: Pond.Report): List[Node] =
        if (List.isEmpty(r#troubles)) Nil
        else {
            let each = t -> Ui.column(Ui.text(Role.Custom("lead"), TroubleText.headline(words, t)) :: Ui.text(Role.Caption, TroubleText.explanation(words, t)) :: Nil) |> Ui.gap(Gap.Small) |> Ui.align(Align.Stretch);
            let head = if (isNamed) "${StoryText.siteName(words, r#site)}の困りごと" else "池の困りごと";
            (Ui.panel(Surface.Item, Ui.column(Ui.text(Role.Caption, head) :: List.map(each, r#troubles)) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Stretch)) |> Ui.padding(Gap.Medium)) :: Nil
        }

    // ---- 右：グラフ ----

    def right(ago: Int32, s: Session): Node = match List.head(List.drop(s#desk#pond, s#village#ponds)) {
        case None => Ui.none()
        case Some(p) => match s#desk#page {
            case Page.Pond => possessions(p, s)
            case Page.Harvest =>
                let total = Harvest.totalUntil(ago, p);
                if (Catches.total(total) < 0.5) Ui.text(Role.Body, "まだ捕獲の記録がありません。")
                else Ui.column(titled("大きさごと（月別）", None) :: List.map(Chart.view, monthly(ago, p, s) :: Nil) ::: legend(bulkCounts(Harvest.everyone(total))) ::
                    titled("手段ごと（季節別）", Some("左から 稚ザリ・S・M・L・抱卵メス")) :: List.map(Chart.view, seasonal(ago, p, s) :: Nil) ::: legend(meansCounts(total)) ::
                    Ui.text(Role.Caption, spoken(ago, p, s)) :: Nil) |> Ui.gap(Gap.Px(8.0))
            case Page.Sizes =>
                let now = List.last(Harvest.surveys(ago, p));
                let rest = match now {
                    case None => Ui.text(Role.Caption, "「${SkillText.name(Skill.SizeSurvey)}」を習得すると、残りの推定が出ます。") :: Nil
                    case Some(c) => (if (List.length(Harvest.surveys(ago, p)) < 2) Ui.text(Role.Caption, "推移のグラフは、記録が2週分たまると出ます。") else Chart.view(surveyed(ago, p))) ::
                        legend(List.map(b -> (bulkName(b), bulkColor(b), Int32.toFloat64(Hud.approximate(Harvest.countOf(b, c)))), Harvest.bulks())) :: Nil
                };
                Ui.column(titled("平均の大きさ（月別、全長cm）", Some("稚ザリ2と3.5・S5・M7・L9cmに換算した目安")) :: Chart.view(lengths(ago, p, s)) :: Ui.text(Role.Caption, spokenLength(ago, p, s)) ::
                    titled("残りの推定（週別）", Option.map(c -> "約${Hud.approximate(Census.total(c))}匹", now)) :: rest) |> Ui.gap(Gap.Px(8.0))
        }
    }

    def titled(name: String, note: Option[String]): Node =
        Ui.row(Ui.text(Role.Custom("lead"), name) :: List.map(line -> Ui.text(Role.Caption, line), Option.toList(note))) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Center)

    /// 色の見本を兼ねて、これまでの合計を並べる。0 匹のものは出さない。
    def legend(counts: List[(String, Color, Float64)]): Node =
        let item = x -> {
            let (name, _, n) = x;
            Ui.row((Ui.panel(Surface.Track, Ui.none()) |> Ui.variant(Variant.Custom("ink ${name}")) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(12.0)) |> Ui.height(Size.Px(12.0))) ::
                Ui.text(Role.Custom("axis"), "${name} ${Num.roundInt(n)}") :: Nil) |> Ui.gap(Gap.Px(4.0)) |> Ui.align(Align.Center)
        };
        Ui.wrapRow(List.map(item, List.filter(x -> { let (_, _, n) = x; n >= 0.5 }, counts))) |> Ui.gap(Gap.Px(12.0))

    def bulkName(b: Bulk): String = match b {
        case Bulk.Juvenile => "稚ザリ"
        case Bulk.Small => "S"
        case Bulk.Medium => "M"
        case Bulk.Large => "L"
        case Bulk.Brooding => "抱卵メス"
    }

    // 大きいほど濃い赤。抱卵メスだけ、大きさの並びの外なので青。
    def bulkColor(b: Bulk): Color = match b {
        case Bulk.Juvenile => Color.rgb8(224, 149, 128)
        case Bulk.Small => Color.rgb8(200, 90, 72)
        case Bulk.Medium => Color.rgb8(154, 42, 36)
        case Bulk.Large => Color.rgb8(90, 12, 16)
        case Bulk.Brooding => Color.rgb8(59, 111, 181)
    }

    // WhyNot: 順番や色を思いつきで変えない。隣り合う色が、色の見え方の違いによらず見分けられる並びにしてある。
    def meansColor(m: Means): Color = match m {
        case Means.ByHand => Color.rgb8(37, 125, 224)
        case Means.ByNet => Color.rgb8(244, 114, 48)
        case Means.ByClub => Color.rgb8(0, 184, 148)
        case Means.ByDigging => Color.rgb8(242, 166, 0)
        case Means.ByTrap => Color.rgb8(238, 127, 172)
        case Means.ByClass => Color.rgb8(0, 138, 23)
        case Means.ByDraining => Color.rgb8(106, 76, 226)
        case Means.ByCanal => Color.rgb8(236, 70, 71)
        case Means.ByCarp => Color.rgb8(0, 150, 168)
        case Means.ByEgrets => Color.rgb8(138, 168, 0)
    }

    /// 凡例の見本の色。名前から引く。
    pub def inks(): Map[String, Color] =
        List.toMap(List.map(b -> ("ink ${bulkName(b)}", bulkColor(b)), Harvest.bulks()) ::: List.map(m -> ("ink ${Catches.label(m)}", meansColor(m)), Catches.all()))

    def bulkCounts(c: Census.Census): List[(String, Color, Float64)] = List.map(b -> (bulkName(b), bulkColor(b), Harvest.countOf(b, c)), Harvest.bulks())

    def meansCounts(c: Catches): List[(String, Color, Float64)] = List.map(m -> (Catches.label(m), meansColor(m), Census.total(Catches.got(m, c))), Catches.all())

    // WhyNot: 続けて遊んで長くなっても全部は描かない。棒が細くなって読めないので、新しい 5 年と少しだけにする。
    def recent(most: Int32, ps: List[Harvest.Period]): List[Harvest.Period] = List.drop(Int32.max(0, List.length(ps) - most), ps)

    def monthsOf(ago: Int32, p: Pond, s: Session): List[Harvest.Period] = recent(64, Harvest.months(ago, s#village#day, p))

    def seasonsOf(ago: Int32, p: Pond, s: Session): List[Harvest.Period] = recent(22, Harvest.seasons(ago, s#village#day, p))

    def tapOf(name: String, i: Int32, s: Session): Option[Press] = Some(Press.Look({ peek = Some((name, i)) | s#desk }))

    def pickedOf(name: String, s: Session): Option[Int32] = s#desk#peek |> Option.filter(x -> fst(x) == name) |> Option.map(snd)

    def monthColumn(name: String, bars: List[Chart.Bar], i: Int32, m: Harvest.Period, s: Session): Chart.Column =
        { group = "${Cal.yearOf(m#lastDay)}年目", tick = "${Cal.monthOf(m#lastDay)}", bars = bars, tap = tapOf(name, i, s) }

    def monthly(ago: Int32, p: Pond, s: Session): Chart =
        let bar = m -> { let c = Harvest.everyone(m#caught); List.map(b -> (bulkColor(b), Harvest.countOf(b, c)), Harvest.bulks()) };
        let cs = List.mapWithIndex((i, m) -> monthColumn("chart-months", bar(m) :: Nil, i, m, s), monthsOf(ago, p, s));
        { name = "chart-months", size = { x = chartWidth(), y = chartHeight() }, top = Chart.topOf(cs), picked = pickedOf("chart-months", s), plot = Plot.Bars(cs) }

    def seasonal(ago: Int32, p: Pond, s: Session): Chart =
        let bars = c -> List.map(b -> List.map(m -> (meansColor(m), Harvest.countOf(b, Catches.got(m, c))), Catches.all()), Harvest.bulks());
        let cs = List.mapWithIndex((i, r) -> { group = "${Cal.seasonYearOf(r#lastDay)}年目", tick = Cal.seasonName(Cal.seasonOf(r#lastDay)), bars = bars(r#caught), tap = tapOf("chart-seasons", i, s) }, seasonsOf(ago, p, s));
        { name = "chart-seasons", size = { x = chartWidth(), y = chartHeight() }, top = Chart.topOf(cs), picked = pickedOf("chart-seasons", s), plot = Plot.Bars(cs) }

    def lengths(ago: Int32, p: Pond, s: Session): Chart =
        let ps = List.mapWithIndex((i, m) -> (monthColumn("chart-lengths", Nil, i, m, s), Harvest.meanLength(Harvest.everyone(m#caught))), monthsOf(ago, p, s));
        { name = "chart-lengths", size = { x = chartWidth(), y = 166.0 }, top = 10.0, picked = pickedOf("chart-lengths", s), plot = Plot.Points(Color.rgb8(28, 128, 76), ps) }

    def surveyed(ago: Int32, p: Pond): Chart =
        let cs = Harvest.surveys(ago, p);
        let top = Chart.niceTop(List.foldLeft((m, c) -> Float64.max(m, Census.total(c)), 0.0, cs));
        { name = "chart-surveys", size = { x = chartWidth(), y = 166.0 }, top = top, picked = None, plot = Plot.Areas(List.map(b -> (bulkColor(b), List.map(Harvest.countOf(b), cs)), Harvest.bulks())) }

    /// いま画面に出しているグラフ。面の絵を描くとき（MenuTheme）に名前で引く。
    pub def shown(ago: Int32, s: Session): List[Chart] = match List.head(List.drop(s#desk#pond, s#village#ponds)) {
        case None => Nil
        case Some(p) => match s#desk#page {
            case Page.Pond => Nil
            case Page.Harvest => monthly(ago, p, s) :: seasonal(ago, p, s) :: Nil
            case Page.Sizes => lengths(ago, p, s) :: surveyed(ago, p) :: Nil
        }
    }

    // ---- 押した棒の説明 ----

    def monthName(m: Harvest.Period): String = "${Cal.yearOf(m#lastDay)}年目の${Cal.monthOf(m#lastDay)}月"

    def spoken(ago: Int32, p: Pond, s: Session): String =
        let listed = (name, c) -> {
            let parts = List.filter(x -> { let (_, _, n) = x; n >= 0.5 }, c) |> List.map(x -> { let (label, _, n) = x; "${label}${Num.roundInt(n)}" });
            let sum = Num.roundInt(List.foldLeft((t, x) -> { let (_, _, n) = x; t + n }, 0.0, c));
            "${name}：${sum}匹${if (List.isEmpty(parts)) "" else "（${String.intercalate("・", parts)}）"}"
        };
        let said = match s#desk#peek {
            case Some(("chart-months", i)) => List.head(List.drop(i, monthsOf(ago, p, s))) |> Option.map(m -> listed(monthName(m), bulkCounts(Harvest.everyone(m#caught))))
            case Some(("chart-seasons", i)) => List.head(List.drop(i, seasonsOf(ago, p, s))) |> Option.map(r -> listed("${Cal.seasonYearOf(r#lastDay)}年目の${Cal.seasonName(Cal.seasonOf(r#lastDay))}", meansCounts(r#caught)))
            case _ => None
        };
        Option.getWithDefault("棒を押すと、その時の内訳が読めます。${if (ago == 0) "右端はまだ途中です。" else ""}", said)

    def spokenLength(ago: Int32, p: Pond, s: Session): String =
        let said = match s#desk#peek {
            case Some(("chart-lengths", i)) => List.head(List.drop(i, monthsOf(ago, p, s))) |> Option.map(m -> match Harvest.meanLength(Harvest.everyone(m#caught)) {
                case Some(v) => "${monthName(m)}：平均 約${Chart.tenths(v)}cm"
                case None => "${monthName(m)}：捕獲なし"
            })
            case _ => None
        };
        Option.getWithDefault("点を押すと、その月の平均が読めます。抱卵メスは、MかLの大きさで計算しています。", said)

    // ---- 右：目標と、いまの池と、持ち物 ----

    pub def goalsOf(p: Pond): (String, List[Pond.Goal], String) =
        if (Pond.site(p) == Site.Terrace)
            ("根絶の目標", { label = "1匹も捕れない日", now = if (Set.memberOf(Story.Story.EradicationConfirmed, p#told)) Int32.toFloat64(Pond.quietDays()) else Int32.toFloat64(Int32.min(p#quiet#days, Pond.quietDays())), target = Int32.toFloat64(Pond.quietDays()), unit = "日" } :: Nil,
             "この日数に届いたら、みんなで一斉に調べます。見つからなければ根絶です。ザリガニが動く季節に、探るか罠を置いた日だけを数えます。")
        else ("生態系回復の目標", Pond.goals(p),
              if (Pond.site(p) == Site.Valley) "すべて達成すると、この池はよみがえります。ザリガニの根絶でもクリアです。" else "両方の池ですべて達成すると、2つの池がよみがえります。")

    def possessions(p: Pond, s: Session): Node =
        let v = s#village;
        let knows = k -> Set.memberOf(k, v#known);
        let isPair = List.length(v#ponds) > 1;
        let (name, goals, hint) = goalsOf(p);
        let goal = (g: Pond.Goal) -> Ui.row(
            (Ui.oneLine(Role.Body, g#label) |> Ui.width(Size.Px(170.0))) ::
            (Ui.progressBar(Num.clamp01(g#now / g#target)) |> Ui.width(Size.Grow(1.0)) |> Ui.height(Size.Px(12.0))) ::
            (Ui.oneLine(Role.Body, "${Num.floorInt(g#now)} / ${Num.roundInt(g#target)}${g#unit}") |> Ui.width(Size.Px(130.0)) |> Ui.textAlign(TextAlign.End)) ::
            (Ui.text(Role.Caption, if (Pond.isMet(g)) "達成" else "") |> Ui.width(Size.Px(40.0))) :: Nil) |> Ui.align(Align.Center) |> Ui.gap(Gap.Medium);
        let warm = Cal.waterTemperature(v#day);
        let act = Crayfish.activity(p#law, warm);
        let lively = if (act > 0.8) "活発" else if (act > 0.3) "やや鈍い" else "ほぼ休眠";
        let clear = Pond.transparency(p);
        let looks = if (clear < 30.0) "泥色" else if (clear < 60.0) "濁っている" else if (clear < 100.0) "やや澄んでいる" else "底まで見える";
        let sight = Water.sight(p#turbidity);
        let seen = if (sight < 0.9) "低い" else if (sight < 1.2) "ふつう" else "高い";
        let twins = Map.count((_, t) -> t#kind == Trap.Kind.TwinRooms, p#traps);
        let traps = Map.size(p#traps);
        let trapLine = if (traps == 0) Nil else "罠 ${traps}個${if (twins > 0) "（うち2部屋 ${twins}個）" else ""}" :: Nil;
        let mine = if (isPair) "この池に来ている仲間 ${if (s#desk#pond == 0) v#upperHelpers else Village.helpers() - v#upperHelpers}人" :: Nil
            else (if (knows(Skill.DipNetting)) "たも網：歩く先を探る" else "手掴み：歩く先を探る") :: (if (knows(Skill.BurrowDigging)) "シャベル：池のふちと、水の引いた所で掘る" :: Nil else Nil);
        let block = (title, lines) -> Ui.panel(Surface.Item, Ui.column(Ui.text(Role.Custom("lead"), title) :: lines) |> Ui.gap(Gap.Px(9.0)) |> Ui.align(Align.Stretch)) |> Ui.padding(Gap.Medium);
        let says = List.map(line -> Ui.text(Role.Body, line));
        Ui.column(
            block(name, List.map(goal, goals) ::: Ui.text(Role.Caption, hint) :: Nil) ::
            (Ui.row(
                (block("いまの池", says("水温 ${Num.roundInt(warm)}℃（ザリガニは${lively}）" :: "${Water.label(v#regime) |> Option.getWithDefault("満水")}・水は${looks}" :: "見つけやすさは${seen}" :: Nil)) |> Ui.width(Size.Grow(1.0))) ::
                (block("持ち物", says(mine ::: trapLine)) |> Ui.width(Size.Grow(1.0))) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Start)) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Stretch)
}
