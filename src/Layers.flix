/// 池の上に重ねる情報（捕獲・水温・酸素・すみやすさ・餌・水深・水草・罠の入りやすさ・成体・巣穴）の値と色。
/// 見せるのは、池の計算が実際に使っている値か、記録した数だけ。
mod Layers {
    use Pond.Pond
    use Skill.Skill
    use Village.Village
    use World.Layer
    use fge::{Color, Num}

    /// 見られるかどうか。
    pub enum Access with Eq, ToString {
        case Open
        /// この調査を習得すると見られる。
        case Needs(Skill)
        /// この池では使わない。
        case Absent
    }

    /// 色の幅。低い端・中ほど・高い端の値。
    pub type alias Scale = { low = Float64, mid = Float64, high = Float64 }

    /// 一覧に並べる順。
    pub def all(): List[Layer] =
        Layer.Recent :: Layer.Total :: Layer.Warmth :: Layer.Oxygen :: Layer.Suitability :: Layer.Food :: Layer.Depth :: Layer.Plants :: Layer.TrapEase :: Layer.Adults :: Layer.Burrows :: Nil

    pub def name(l: Layer): String = match l {
        case Layer.Bare => "重ねない"
        case Layer.Recent => "捕獲（30日）"
        case Layer.Total => "捕獲（累計）"
        case Layer.Warmth => "水温"
        case Layer.Oxygen => "底の酸素"
        case Layer.Suitability => "すみやすさ"
        case Layer.Food => "底の餌"
        case Layer.Depth => "水深"
        case Layer.Plants => "水草"
        case Layer.TrapEase => "罠の入りやすさ"
        case Layer.Adults => "成体の数"
        case Layer.Burrows => "巣穴の数"
    }

    /// 読み方のひとこと。
    pub def note(l: Layer): String = match l {
        case Layer.Bare => ""
        case Layer.Recent => "この30日に、そのマスで捕獲した数です。罠の分は、回収したときに数えます。"
        case Layer.Total => "この池で始めてから、そのマスで捕獲した数です。罠の分は、回収したときに数えます。"
        case Layer.Warmth => "浅い所ほど早く温まり、早く冷えます。色は、池の平均との差です。"
        case Layer.Oxygen => "夜明けに、底の水にとけている酸素です。2mg/Lより少ない所は茶色です。"
        case Layer.Suitability => "成体にとって、昼の水温・酸素・隠れ場所がどれだけ良いかです。"
        case Layer.Food => "底にたまった落ち葉や、小さな動物の量です。食べられると減り、暖かいほど早く戻ります。"
        case Layer.Depth => "いまの水位での深さです。"
        case Layer.Plants => "水草が水面をおおう割合です。"
        case Layer.TrapEase => "岸ぎわを1とした、入りやすさです。"
        case Layer.Adults => "巣穴の中のものも入れた、MとLの推定数です。"
        case Layer.Burrows => "そのマスにある巣穴の数です。"
    }

    pub def access(l: Layer, v: Village): Access =
        let survey = k -> if (Set.memberOf(k, v#known)) Access.Open else if (Skill.isTaught(v#site, k)) Access.Needs(k) else Access.Absent;
        match l {
            case Layer.TrapEase => if (List.exists(p -> not Map.isEmpty(p#traps), v#ponds)) Access.Open else Access.Absent
            case Layer.Adults => survey(Skill.SizeSurvey)
            case Layer.Burrows => survey(Skill.BurrowSurvey)
            case _ => Access.Open
        }

    /// マスごとの値。水の無いマスと、1 匹もいないマスには値が無い。
    def reading(l: Layer, e: Pond.Env, p: Pond): Int32 -> Option[Float64] =
        let d = Pond.dayOf(e, p);
        let ratings = if (l == Layer.Suitability) Pond.suitability(e, d, p) else Vector.empty();
        let counted = n -> if (n >= 0.5) Some(n) else None;
        let wet = (k, f) -> match Field.footingAt(k, d) {
            case Site.Footing.Exposed => None
            case Site.Footing.Submerged(depth) => Some(f(depth))
        };
        k -> match l {
            case Layer.Bare => None
            case Layer.Recent => counted(List.foldLeft((s, m) -> s + Map.getWithDefault(k, 0.0, m), 0.0, p#recent))
            case Layer.Total => counted(Map.getWithDefault(k, 0.0, p#places))
            case Layer.Warmth => wet(k, _ -> Vector.get(k, d#warmth))
            case Layer.Oxygen => wet(k, _ -> snd(Pond.bottomOxygen(k, e, d, p)))
            case Layer.Suitability => wet(k, _ -> 100.0 * Vector.get(k, ratings)#olderDay)
            case Layer.Food => wet(k, _ -> Vector.get(k, p#patches)#food)
            case Layer.Depth => wet(k, identity)
            case Layer.Plants => wet(k, _ -> 100.0 * Vector.get(k, p#patches)#plant)
            case Layer.TrapEase => wet(k, _ -> Work.sitingAt(k, d))
            case Layer.Adults => counted(Census.adults(Vector.get(k, p#patches)#cray))
            case Layer.Burrows => counted(Work.burrowedAt(k, d, p))
        }

    // WhyNot: 数えるものの色を、0 から最大まで均等に割らない。多いマスに引っぱられて、残りが同じ色に見えてしまう。
    /// 池ぜんぶで同じ色の幅。数えるものは、中ほどの色が最大の 4 分の 1。
    pub def scaleOf(l: Layer, v: Village): Scale =
        let most = least -> {
            let top = List.foldLeft((m, x) -> {
                let (i, p) = x;
                let at = reading(l, Village.envOf(i, v), p);
                List.foldLeft((n, k) -> Float64.max(n, at(k) |> Option.getWithDefault(0.0)), m, Pond.cells(p))
            }, least, List.mapWithIndex((i, p) -> (i, p), v#ponds));
            { low = 0.0, mid = top / 4.0, high = top }
        };
        match l {
            case Layer.Warmth => let mean = Cal.waterTemperature(v#day); { low = mean - 2.5, mid = mean, high = mean + 2.5 }
            case Layer.Oxygen => { low = 0.0, mid = 2.0, high = 10.0 }
            case Layer.Suitability => { low = 0.0, mid = 50.0, high = 100.0 }
            case Layer.Food => { low = 0.0, mid = 4.0, high = 12.0 }
            case Layer.Depth => { low = 0.0, mid = 1.0, high = 3.0 }
            case Layer.Plants => { low = 0.0, mid = 50.0, high = 100.0 }
            case Layer.TrapEase => { low = 0.0, mid = 0.5, high = 1.0 }
            case Layer.Adults => most(4.0)
            case Layer.Burrows => most(4.0)
            case _ => most(8.0)
        }

    /// 値を、単位の付いた字にする。
    pub def format(l: Layer, x: Float64): String = match l {
        case Layer.Warmth => "${tenths(x)}℃"
        case Layer.Oxygen => "${tenths(x)}mg/L"
        case Layer.Food => "${tenths(x)}g"
        case Layer.Depth => "${tenths(x)}m"
        case Layer.Suitability => "${Num.roundInt(x)}%"
        case Layer.Plants => "${Num.roundInt(x)}%"
        case Layer.TrapEase => "${tenths(x)}倍"
        case Layer.Burrows => "${Num.roundInt(x)}か所"
        case _ => "${Num.roundInt(x)}匹"
    }

    /// 小数第 1 位まで。冬の水温の幅は 0℃ を下回ることがある。
    def tenths(x: Float64): String =
        let n = Num.roundInt(Float64.abs(x) * 10.0);
        "${if (x < 0.0 and n > 0) "-" else ""}${n / 10}.${Int32.modulo(n, 10)}"

    /// マスごとの色。値の無いマスは塗らない。
    pub def colorOf(l: Layer, v: Village): Option[(Int32, Int32) -> Option[Color]] =
        if (l == Layer.Bare or access(l, v) != Access.Open) None
        else {
            let scale = scaleOf(l, v);
            let rows = List.mapWithIndex((i, p) -> reading(l, Village.envOf(i, v), p), v#ponds) |> List.toVector;
            Some((i, k) -> (Vector.get(i, rows))(k) |> Option.map(x -> ramp(l, along(scale, x))))
        }

    /// 指しているマスの値の字。水温・酸素・すみやすさは、昼と夜の両方を出す。
    pub def valueAt(l: Layer, i: Int32, k: Int32, v: Village): Option[String] =
        if (l == Layer.Bare or access(l, v) != Access.Open) None
        else List.head(List.drop(i, v#ponds)) |> Option.map(p -> {
            let e = Village.envOf(i, v);
            let d = Pond.dayOf(e, p);
            let both = x -> "昼${format(l, fst(x))}・夜${format(l, snd(x))}";
            (reading(l, e, p))(k) |> Option.map(x -> match l {
                case Layer.Warmth => both(Pond.dayAndNight(k, d))
                case Layer.Oxygen => both(Pond.bottomOxygen(k, e, d, p))
                case Layer.Suitability => let r = Vector.get(k, Pond.suitability(e, d, p)); both((100.0 * r#olderDay, 100.0 * r#olderNight))
                case _ => format(l, x)
            }) |> Option.getWithDefault("なし")
        })

    /// 値の、色の帯の上の場所（0 から 1）。
    pub def along(s: Scale, x: Float64): Float64 =
        Num.clamp01(if (x <= s#mid) 0.5 * (x - s#low) / Float64.max(0.0001, s#mid - s#low) else 0.5 + 0.5 * (x - s#mid) / Float64.max(0.0001, s#high - s#mid))

    /// 凡例の帯の、i 番目の色の名前。
    pub def inkName(l: Layer, i: Int32): String = "ramp ${l} ${i}"

    pub def steps(): Int32 = 27

    /// 凡例の帯の色。名前から引く。
    pub def inks(): Map[String, Color] =
        List.toMap(List.flatMap(l -> List.map(i -> (inkName(l, i), ramp(l, Int32.toFloat64(i) / Int32.toFloat64(steps() - 1))), List.range(0, steps())), all()))

    /// 量は 1 つの色あいの濃さで、水温は平均をはさんだ青と赤、酸素は 2mg/L をはさんだ茶と青緑で表す。
    def ramp(l: Layer, x: Float64): Color =
        let c = Color.rgb8;
        let colors = match l {
            case Layer.Warmth => c(23, 87, 172) :: c(106, 171, 241) :: c(239, 239, 239) :: c(240, 134, 120) :: c(184, 38, 38) :: Nil
            case Layer.Oxygen => c(112, 62, 20) :: c(206, 152, 92) :: c(240, 238, 230) :: c(116, 188, 180) :: c(14, 104, 104) :: Nil
            case Layer.Suitability => c(250, 242, 200) :: c(214, 178, 52) :: c(92, 68, 8) :: Nil
            case Layer.Food => c(244, 236, 222) :: c(168, 140, 104) :: c(74, 52, 30) :: Nil
            case Layer.Depth => c(204, 227, 253) :: c(81, 156, 237) :: c(14, 61, 126) :: Nil
            case Layer.Plants => c(233, 245, 214) :: c(110, 180, 80) :: c(20, 82, 36) :: Nil
            case Layer.TrapEase => c(240, 232, 250) :: c(160, 122, 210) :: c(74, 38, 128) :: Nil
            case Layer.Adults => c(253, 226, 220) :: c(230, 104, 90) :: c(122, 16, 22) :: Nil
            case Layer.Burrows => c(246, 232, 208) :: c(178, 122, 66) :: c(78, 44, 18) :: Nil
            case _ => c(255, 236, 208) :: c(240, 134, 40) :: c(128, 48, 8) :: Nil
        };
        let last = List.length(colors) - 1;
        let at = Num.clamp01(x) * Int32.toFloat64(last);
        let i = Int32.min(last - 1, Num.floorInt(at));
        match List.drop(i, colors) {
            case a :: b :: _ => Color.mix(a, b, at - Int32.toFloat64(i))
            case _ => c(255, 255, 255)
        }
}
