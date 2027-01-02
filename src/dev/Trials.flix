/// 生態の計算を、文献の実測や、値を変えた計算と比べる（bin/fge task trials・sensitivity）。
mod Trials {
    use Census.{Build, Census, Class, Phase}
    use Site.Site
    use fge::Num

    // ---- 値を変えて比べる ----

    /// 1 通りの値での結果。adults と young は、ほうっておいた池の 4〜6 年目の平均の匹数。mortality は成体の自然死亡（1 年あたりの瞬間率）。
    /// bigAdults と bigYoung は成体だけを、allAdults と allYoung は全部の大きさを、毎日 1% ずつ 3 年捕った時に残る割合。
    type alias Outcome = {
        adults = Float64, young = Float64, mortality = Float64, length = Float64,
        bigAdults = Float64, bigYoung = Float64, allAdults = Float64, allYoung = Float64
    }

    /// 1 年ぶんの平均の匹数（成体・子ども）と、終わりの池。catchOf は、その日に捕る分。
    def yearOf(year: Int32, catchOf: Census -> Census, p0: Pond.Pond): ((Float64, Float64), Pond.Pond) =
        let (a, y, p) = List.foldLeft((acc, n) -> {
            let (adults, young, q) = acc;
            let next = Pond.neglect(365 * year + n, q) |> taking(catchOf);
            let c = Pond.census(next);
            (adults + Census.adults(c), young + Census.immature(c), next)
        }, (0.0, 0.0, p0), List.range(1, 366));
        ((a / 365.0, y / 365.0), p)

    def taking(catchOf: Census -> Census, p: Pond.Pond): Pond.Pond =
        { patches = Vector.map(q -> { cray = Census.without(catchOf(q#cray), q#cray) | q }, p#patches) | p }

    def years(first: Int32, until: Int32, catchOf: Census -> Census, p0: Pond.Pond): (List[(Float64, Float64)], Pond.Pond) =
        List.foldLeft((acc, y) -> { let (rows, p) = acc; let (row, next) = yearOf(y, catchOf, p); (row :: rows, next) }, (Nil, p0), List.range(first, until))

    def mean(f: ((Float64, Float64)) -> Float64, rows: List[(Float64, Float64)]): Float64 =
        List.foldLeft((s, r) -> s + f(r), 0.0, rows) / Int32.toFloat64(Int32.max(1, List.length(rows)))

    def nothing(_: Census): Census = Census.empty()

    def daily(c: Census): Census = Census.scale(0.01, c)

    def dailyAdults(c: Census): Census = Census.map((cl, v) -> if (Census.isAdult(cl)) 0.01 * v else 0.0, c)

    def outcomeOf(seed: Int32, law: EcologyDoc.Doc): Outcome =
        let (_, grown) = years(0, 3, nothing, Pond.untended(law, Site.chart(Site.Valley), seed));
        let (rows, last) = years(3, 6, nothing, grown);
        let (adults, young) = (mean(fst, rows), mean(snd, rows));
        let under = catchOf -> List.take(1, fst(years(3, 6, catchOf, grown)));
        let (big, all) = (under(dailyAdults), under(daily));
        { adults = adults, young = young, mortality = (last#tally#adultsDied - grown#tally#adultsDied) / 3.0 / Float64.max(1.0, adults),
          length = Rehearsal.lengthAfter(law, foodOf(last), 290),
          bigAdults = mean(fst, big) / adults, bigYoung = mean(snd, big) / young, allAdults = mean(fst, all) / adults, allYoung = mean(snd, all) / young }

    /// 1 マスあたりの底の餌（g）。
    def foodOf(p: Pond.Pond): Float64 = Vector.foldLeft((s, q) -> s + q#food, 0.0, p#patches) / Int32.toFloat64(Vector.length(p#patches))

    /// 振る値。設計書の 6 節の「試す幅」。
    def ranges(): List[(String, String, String, Float64, Float64)] =
        ("成長の K", "growth", "rate", 0.8, 1.5) ::
        ("長さの上限", "growth", "maxLength", 58.0, 80.0) ::
        ("ふだんの死亡", "death", "base", 0.00175, 0.00375) ::
        ("体重と死亡の関係", "death", "massPower", 0.2, 0.4) ::
        ("混み合いの死亡", "death", "crowd", 0.0, 0.00003) ::
        ("空腹の死亡", "death", "hunger", 0.002, 0.008) ::
        ("低酸素の死亡（稚ザリ）", "death", "youngAirless", 0.015, 0.15) ::
        ("共食いの率", "predation", "cannibalism", 0.0007, 0.006) ::
        ("水草の隠れ場所", "predation", "refuge", 0.0, 8.0) ::
        ("食べる量", "feeding", "appetite", 0.015, 0.06) ::
        ("底の餌の入る量", "feeding", "bottomInput", 0.5 * EcologyDoc.rec(EcologyDoc.defaults())#feeding#bottomInput, 2.0 * EcologyDoc.rec(EcologyDoc.defaults())#feeding#bottomInput) ::
        ("半分足りる餌の量", "feeding", "halfFed", 0.5 * EcologyDoc.rec(EcologyDoc.defaults())#feeding#halfFed, 2.0 * EcologyDoc.rec(EcologyDoc.defaults())#feeding#halfFed) ::
        ("無事に放せる割合", "breeding", "success", 0.2, 0.8) ::
        ("1 日に動く割合（成体）", "movement", "adultStep", 0.3, 0.9) ::
        ("好む水温の上の端", "habitat", "warmEnd", 25.0, 29.0) ::
        ("酸素の必要量（成体）", "habitat", "olderOxygen", 1.0, 3.0) ::
        ("泥が使う酸素", "water", "demand", 0.5, 3.0) ::
        ("昼夜の水温の差", "water", "daySwing", 0.0, 5.0) :: Nil

    /// 値を 1 つずつ変えて、結果がどれだけ動くかを書き出す。始めの 6 行は、くじだけを変えた時のばらつき。
    pub def sensitivity(): Unit \ IO =
        let law = EcologyDoc.defaults();
        let runs = List.map(seed -> ("くじ ${seed}", seed, law), List.range(7, 13)) :::
            List.flatMap(r -> { let (name, group, key, low, high) = r; ("${name} ${low}", 7, EcologyDoc.withValue(group, key, low, law)) :: ("${name} ${high}", 7, EcologyDoc.withValue(group, key, high, law)) :: Nil }, ranges());
        println("条件 | 成体 | 子ども | 死亡/年 | 翌2月mm | 成体だけ捕る: 成体・子ども | 全部捕る: 成体・子ども");
        shared(x -> { let (name, seed, doc) = x; (name, outcomeOf(seed, doc)) }, runs)
            |> List.forEach(x -> {
                let (name, r) = x;
                let pct = v -> "${Num.roundInt(100.0 * v)}%";
                println("${name} | ${Num.roundInt(r#adults)} | ${Num.roundInt(r#young)} | ${pct(r#mortality)} | ${Num.roundInt(10.0 * r#length)}/10 | ${pct(r#bigAdults)}・${pct(r#bigYoung)} | ${pct(r#allAdults)}・${pct(r#allYoung)}")
            })

    /// 手分けして計算する。結果の並びは xs と同じ。
    def shared(f: a -> b, xs: List[a]): List[b] = match xs {
        case Nil => Nil
        case x :: Nil => f(x) :: Nil
        case _ =>
            let (left, right) = List.splitAt(List.length(xs) / 2, xs);
            par (a <- shared(f, left); b <- shared(f, right)) yield a ::: b
    }

    // ---- 文献の実測と比べる ----

    /// 罠に入りうる大きさ（S と、動いている M・L）の数。
    def trappable(c: Census): Float64 = Census.active(c) + Census.get(Class.Subadult, c)

    /// 4 年ほうっておいた谷あいの池の、罠に入りうる大きさの密度（1m² あたり。6 月の終わり）。
    pub def wildDensity(): Float64 =
        let chart = Site.chart(Site.Valley);
        let day = List.find(d -> Cal.doyOf(d) == 180, List.range(1095, 1461)) |> Option.getWithDefault(1095);
        let p = List.foldLeft((q, d) -> Pond.neglect(d, q), Pond.untended(EcologyDoc.defaults(), chart, 7), List.range(1, day + 1));
        trappable(Pond.census(p)) / (6.25 * Int32.toFloat64(Site.size(chart)))

    /// 岸に近い、1m より浅い所へ、なるべく離して n 台の装置を置く。
    def devices(n: Int32, d: Field.Day, p: Pond.Pond): List[Int32] =
        let shallow = List.filter(k -> match Field.footingAt(k, d) { case Site.Footing.Submerged(z) => z > 0.2 and z < 1.0 case _ => false }, Pond.cells(p));
        let apart = (a, b) -> { let (s, t) = (Site.tile(a, p#chart), Site.tile(b, p#chart)); let (x, y) = (s#x - t#x, s#y - t#y); x * x + y * y };
        List.foldLeft((chosen, _) -> {
            let worth = k -> List.foldLeft((m, c) -> Int32.min(m, apart(k, c)), 10000, chosen);
            match List.maximum(List.map(k -> (worth(k), k), shallow)) { case None => chosen case Some((_, k)) => k :: chosen }
        }, List.take(1, shallow), List.range(1, n))

    /// 罠を試す日。5 月 20 日。
    def trialDay(): Int32 = List.find(d -> Cal.doyOf(d) == 140, List.range(1460, 1826)) |> Option.getWithDefault(1460)

    def wildAtTrial(): Pond.Pond =
        List.foldLeft((p, d) -> Pond.neglect(d, p), Pond.untended(EcologyDoc.defaults(), Site.chart(Site.Valley), 7), List.range(1, trialDay()))

    /// 罠を週に 1 度空にして 1 年。week・season・harvest は 1 週・3 週・5 か月（21 週）までの捕獲。rest・adults は 3 週後の罠に入りうる数と、1 年後の成体。どれも始めに対する割合で、week だけは罠 1 台の匹数。
    pub type alias Haul = { week = Float64, season = Float64, rest = Float64, harvest = Float64, adults = Float64 }

    def haulOf(kind: Trap.Kind, n: Int32, law: EcologyDoc.Doc, wild: Pond.Pond): Haul =
        let start = trialDay();
        let sites = devices(n, Pond.dayOf(Pond.wild(start), wild), wild);
        let set = { law = law, traps = List.toMap(List.map(k -> (k, Trap.fresh(kind, false)), sites)) | wild };
        let weeks = List.scanLeft((acc, week) -> {
            let (sum, p) = acc;
            let q = List.foldLeft((r, d) -> Pond.neglect(d, r), p, List.range(start + 7 * week, start + 7 * week + 7));
            (sum + Map.foldLeft((s, t) -> s + Trap.held(t), 0.0, q#traps), { traps = Map.map(Trap.emptied, q#traps) | q })
        }, (0.0, set), List.range(0, 52)) |> List.toVector;
        let (caught, there) = (w -> fst(Vector.get(w, weeks)), w -> Pond.census(snd(Vector.get(w, weeks))));
        let all = trappable(there(0));
        { week = caught(1) / Int32.toFloat64(n), season = caught(3) / all, rest = trappable(there(3)) / all, harvest = caught(21) / all,
          adults = Census.adults(there(52)) / Census.adults(there(0)) }

    pub def deviceHaul(): Haul = haulOf(Trap.Kind.TwinRooms, 4, EcologyDoc.defaults(), wildAtTrial())

    def haulLine(h: Haul): String =
        let pct = v -> "${Num.roundInt(100.0 * v)}%";
        "1 週めに 1 台 ${Num.roundInt(h#week)}匹・3 週で ${pct(h#season)} を捕獲（残り ${pct(h#rest)}）・5 か月で ${pct(h#harvest)} を捕獲・1 年後の成体 ${pct(h#adults)}"

    /// 罠の値を変えて比べる。
    pub def trapSweep(): Unit \ IO =
        let law = EcologyDoc.defaults();
        let wild = wildAtTrial();
        let w = (g, k, v, d) -> EcologyDoc.withValue(g, k, v, d);
        let rows = (Trap.Kind.TwinRooms, "装置 標準", law) :: (Trap.Kind.Cage, "かご 標準", law) ::
            List.flatMap(x -> (Trap.Kind.TwinRooms, "装置 ${x#name} ${x#low}", w(x#group, x#key, x#low, law)) :: (Trap.Kind.TwinRooms, "装置 ${x#name} ${x#high}", w(x#group, x#key, x#high, law)) :: Nil,
                { name = "におい", group = "trap", key = "smellReach", low = 0.0, high = 8.0 } ::
                { name = "寄せる強さ", group = "twin", key = "pull", low = 6.0, high = 24.0 } ::
                { name = "小さな成体", group = "trap", key = "medium", low = 0.03, high = 1.0 } ::
                { name = "成体の入る強さ", group = "twin", key = "adultRate", low = 0.4, high = 1.6 } ::
                { name = "稚ザリと S の入る強さ", group = "twin", key = "youngRate", low = 0.0075, high = 0.045 } :: Nil);
        shared(x -> { let (kind, name, doc) = x; (name, haulOf(kind, 4, doc, wild)) }, rows)
            |> List.forEach(x -> println("${fst(x)} | ${haulLine(snd(x))}"))

    /// 合わせるのに使っていない実測と、計算の結果を並べる。
    pub def write(): Unit \ IO =
        let one = v -> "${Num.roundInt(v)}";
        println("罠に入りうる大きさの密度 ${Num.roundInt(100.0 * wildDensity())}/100 匹/m²");
        let wild = wildAtTrial();
        shared(kind -> haulOf(kind, 4, EcologyDoc.defaults(), wild), Trap.Kind.TwinRooms :: Trap.Kind.Cage :: Nil)
            |> List.zip("連続捕獲装置 4 台" :: "かご罠 4 個" :: Nil) |> List.forEach(x -> println("${fst(x)} | ${haulLine(snd(x))}"));
        let x = Rehearsal.dayAndNight(Site.Valley, 200);
        println("7 月、1m より深い所の広さ ${one(100.0 * Int32.toFloat64(Vector.count(identity, x#deep)) / Int32.toFloat64(Vector.length(x#deep)))}%、そこにいる動ける成体 昼${one(100.0 * Rehearsal.shareAt(x#deep, x#day))}%・夜${one(100.0 * Rehearsal.shareAt(x#deep, x#night))}%");
        println("月ごとに生まれた数（6 年目）: " + String.intercalate(" ", birthsByMonth()))

    def birthsByMonth(): List[String] =
        let start = List.find(d -> Cal.doyOf(d) == 1, List.range(1825, 2200)) |> Option.getWithDefault(1825);
        let days = List.scanLeft((p, d) -> Pond.neglect(d, p), Pond.untended(EcologyDoc.defaults(), Site.chart(Site.Valley), 7), List.range(1, start + 366)) |> List.toVector;
        let born = d -> Vector.get(d, days)#tally#born;
        List.map(m -> "${m + 1}月${Num.roundInt(born(start + 365 * (m + 1) / 12) - born(start + 365 * m / 12))}", List.range(0, 12))
}
