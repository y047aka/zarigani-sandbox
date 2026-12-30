/// 池の上に重ねる情報（捕れた所・水温・深さ・水草・罠の入りやすさ・成体・巣穴）の値と色。
mod Layers {
    use Pond.Pond
    use Skill.Skill
    use Village.Village
    use World.Layer
    use fge::{Color, Num}

    pub def name(l: Layer): String = match l {
        case Layer.Bare => "重ねない"
        case Layer.Recent => "捕れた所（30日）"
        case Layer.Total => "捕れた所（全期間）"
        case Layer.Warmth => "水温"
        case Layer.Depth => "水の深さ"
        case Layer.Plants => "水草"
        case Layer.TrapEase => "罠の入りやすさ"
        case Layer.Adults => "成体の分布（推定）"
        case Layer.Burrows => "巣穴"
    }

    /// 調査をまだ習得していなくて見られないとき、要るスキル。
    pub def needs(l: Layer): Option[Skill] = match l {
        case Layer.Adults => Some(Skill.SizeSurvey)
        case Layer.Burrows => Some(Skill.BurrowSurvey)
        case _ => None
    }

    pub def isOpen(l: Layer, v: Village): Bool = Option.forAll(s -> Set.memberOf(s, v#known), needs(l))

    /// 色の両端の意味。
    pub def scale(l: Layer): (String, String) = match l {
        case Layer.Warmth => ("5℃", "30℃")
        case Layer.Depth => ("0m", "1.5m")
        case Layer.Plants => ("なし", "いっぱい")
        case Layer.TrapEase => ("入りにくい", "入りやすい")
        case _ => ("少ない", "多い")
    }

    /// マスごとの色。値の無いマスは塗らない。
    pub def colorOf(l: Layer, v: Village): Option[(Int32, Int32) -> Option[Color]] =
        if (l == Layer.Bare or not isOpen(l, v)) None
        else {
            let rows = List.mapWithIndex((i, p) -> valuesOf(l, Village.envOf(i, v), p), v#ponds) |> List.toVector;
            Some((i, k) -> let x = Vector.get(k, Vector.get(i, rows)); if (x <= 0.001) None else Some(ramp(l, x)))
        }

    def valuesOf(l: Layer, e: Pond.Env, p: Pond): Vector[Float64] =
        let d = Pond.dayOf(e, p);
        let raw = f -> Vector.init(f, Site.size(p#chart));
        let relative = f -> { let xs = raw(f); let top = Vector.foldLeft(Float64.max, 0.0001, xs); Vector.map(x -> Num.sqrt(x / top), xs) };
        match l {
            case Layer.Recent => relative(k -> List.foldLeft((s, m) -> s + Map.getWithDefault(k, 0.0, m), 0.0, p#recent))
            case Layer.Total => relative(k -> Map.getWithDefault(k, 0.0, p#places))
            case Layer.Warmth => raw(k -> Num.clamp(0.01, 1.0, (Vector.get(k, d#warmth) - 5.0) / 25.0))
            case Layer.Depth => raw(k -> match Field.footingAt(k, d) {
                case Site.Footing.Exposed => 0.0
                case Site.Footing.Submerged(depth) => Num.clamp(0.02, 1.0, depth / 1.5)
            })
            case Layer.Plants => raw(k -> Vector.get(k, p#patches)#plant)
            case Layer.TrapEase => raw(k -> if (Field.isWet(k, d)) Num.clamp01(Work.sitingAt(k, d)) else 0.0)
            case Layer.Adults => relative(k -> Census.adults(Vector.get(k, p#patches)#cray))
            case Layer.Burrows => relative(k -> Work.burrowedAt(k, d, p))
            case Layer.Bare => raw(_ -> 0.0)
        }

    /// 0〜1 の値の色。
    pub def ramp(l: Layer, x: Float64): Color =
        let (a, b, c) = match l {
            case Layer.Depth => (Color.rgb(0.80, 0.94, 0.95), Color.rgb(0.30, 0.66, 0.86), Color.rgb(0.10, 0.22, 0.56))
            case Layer.Plants => (Color.rgb(0.93, 0.93, 0.66), Color.rgb(0.52, 0.76, 0.36), Color.rgb(0.08, 0.42, 0.20))
            case Layer.Warmth => (Color.rgb(0.30, 0.52, 0.88), Color.rgb(0.95, 0.88, 0.52), Color.rgb(0.88, 0.26, 0.16))
            case _ => (Color.rgb(0.98, 0.92, 0.60), Color.rgb(0.96, 0.58, 0.24), Color.rgb(0.70, 0.10, 0.16))
        };
        if (x < 0.5) Color.mix(a, b, x * 2.0) else Color.mix(b, c, x * 2.0 - 1.0)
}
