/// 池にもともといた生きもの 7 種。ザリガニと水草とコイの加減で増えたり減ったりする。
mod Natives {
    use fge::Num

    pub enum Native with Eq, Order, ToString { case Medaka case Funa case Loach case DivingBeetle case WaterScorpion case Dragonfly case Snail }

    // WhyNot: フナを Eaten にしない。成魚は大きくて食べられず、減るのは卵と稚魚だけ。
    enum Threat { case Eaten(Float64) case BroodOnly(Float64) }

    enum Return { case Never case Trickle(Float64) case Visit(Float64) }

    type alias Life = {
        start = Float64, target = Float64, growth = Float64, capacity = Float64, plants = Float64,
        first = Int32, last = Int32, threat = Threat, carp = Float64, refuge = Float64, back = Return, drained = Float64
    }

    pub def all(): List[Native] =
        Native.Medaka :: Native.Funa :: Native.Loach :: Native.DivingBeetle :: Native.WaterScorpion :: Native.Dragonfly :: Native.Snail :: Nil

    // WhyNot: 数は谷あいのため池の広さで書く。ほかの池では広さの割合を掛ける。
    def life(n: Native): Life = match n {
        case Native.Medaka => { start = 60.0, target = 300.0, growth = 0.035, capacity = 1500.0, plants = 0.9, first = 120, last = 250, threat = Threat.Eaten(0.004), carp = 0.002, refuge = 12.0, back = Return.Never, drained = 0.92 }
        case Native.Funa => { start = 70.0, target = 150.0, growth = 0.05, capacity = 300.0, plants = 0.5, first = 100, last = 170, threat = Threat.BroodOnly(0.35), carp = 0.0005, refuge = 20.0, back = Return.Never, drained = 0.92 }
        case Native.Loach => { start = 40.0, target = 150.0, growth = 0.02, capacity = 600.0, plants = 0.3, first = 130, last = 220, threat = Threat.Eaten(0.0025), carp = 0.002, refuge = 15.0, back = Return.Never, drained = 0.92 }
        case Native.DivingBeetle => { start = 0.0, target = 6.0, growth = 0.025, capacity = 60.0, plants = 0.9, first = 130, last = 230, threat = Threat.Eaten(0.006), carp = 0.003, refuge = 3.0, back = Return.Visit(0.034), drained = 0.85 }
        case Native.WaterScorpion => { start = 6.0, target = 20.0, growth = 0.02, capacity = 150.0, plants = 0.95, first = 130, last = 230, threat = Threat.Eaten(0.004), carp = 0.002, refuge = 5.0, back = Return.Visit(0.006), drained = 0.85 }
        case Native.Dragonfly => { start = 80.0, target = 1000.0, growth = 0.05, capacity = 3000.0, plants = 0.5, first = 120, last = 270, threat = Threat.Eaten(0.006), carp = 0.003, refuge = 40.0, back = Return.Trickle(1.0), drained = 0.6 }
        case Native.Snail => { start = 150.0, target = 600.0, growth = 0.02, capacity = 2000.0, plants = 0.3, first = 140, last = 240, threat = Threat.Eaten(0.0035), carp = 0.006, refuge = 30.0, back = Return.Never, drained = 0.75 }
    }

    pub def initial(room: Float64): Map[Native, Float64] =
        List.map(n -> (n, life(n)#start * room), all()) |> List.toMap

    pub def startOf(room: Float64, n: Native): Float64 = life(n)#start * room

    pub def target(room: Float64, n: Native): Float64 = Float64.ceil(life(n)#target * room)

    pub def countOf(n: Native, m: Map[Native, Float64]): Float64 = Map.getWithDefault(n, 0.0, m)

    /// 池干しで減ったあとの数。
    pub def afterDraining(m: Map[Native, Float64]): Map[Native, Float64] = Map.mapWithKey((n, v) -> v * life(n)#drained, m)

    /// 魚は自力で戻れない。虫は飛んで戻れる。
    pub def canFlyBack(n: Native): Bool = match life(n)#back {
        case Return.Never => false
        case _ => true
    }

    pub type alias Pressure = {
        room = Float64, doy = Int32, activity = Float64, density = Float64, carp = Float64, plants = Float64, hasWater = Bool,
        sheltered = Native -> Float64, nearby = Map[Native, Float64]
    }

    /// 1 日ぶん進める。きょう飛んで戻ってきた種も返す。
    pub def step(p: Pressure, m: Map[Native, Float64], seed0: Dice.Seed): (Map[Native, Float64], List[Native], Dice.Seed) =
        List.foldLeft((acc, n) -> {
            let (now, arrived, seed) = acc;
            let (v, isNew, next) = stepOne(p, n, countOf(n, now), seed);
            (Map.insert(n, v, now), if (isNew) n :: arrived else arrived, next)
        }, (m, Nil, seed0), all())

    def stepOne(p: Pressure, n: Native, count: Float64, seed: Dice.Seed): (Float64, Bool, Dice.Seed) =
        let l = life(n);
        let habitat = 1.0 - l#plants + l#plants * Float64.min(1.0, p#plants / 0.35);
        let capacity = Float64.max(1.0, l#capacity * p#room * habitat);
        let isBreeding = p#hasWater and Cal.within(l#first, l#last, p#doy);
        let (eaten, brood) = match l#threat {
            case Threat.Eaten(c) => (c, 1.0)
            case Threat.BroodOnly(k) => (0.0, Float64.exp(0.0 - k * p#density * p#activity))
        };
        let growth = if (isBreeding) l#growth * brood * count * (1.0 - count / capacity) else 0.0;
        let exposure = if (count <= 0.0) 0.0 else count * count / (count + l#refuge * p#room);
        let lost = (eaten * p#density + l#carp * p#carp) * p#activity * exposure + 0.0007 * count;
        let (coming, isNew, next) = if (isBreeding) comeBack(p, n, count, habitat, seed) else (0.0, false, seed);
        let gift = p#sheltered(n);
        let v = count + growth - lost + coming + gift;
        (if (v < 1.0 and coming <= 0.0 and gift <= 0.0) 0.0 else Float64.max(0.0, v), isNew, next)

    def comeBack(p: Pressure, n: Native, count: Float64, habitat: Float64, seed: Dice.Seed): (Float64, Bool, Dice.Seed) = match life(n)#back {
        case Return.Never => (0.0, false, seed)
        case Return.Trickle(k) => (k * p#room * habitat, false, seed)
        case Return.Visit(chance) =>
            let (u, next) = Dice.roll(seed);
            let k = if (countOf(n, p#nearby) >= 2.0) 8.0 * chance else chance;
            if (habitat > 0.6 and p#density < 1.5 and count < target(p#room, n) and u < k) (2.0, count < 1.0, next)
            else (0.0, false, next)
    }

    pub def name(n: Native): String = match n {
        case Native.Medaka => "メダカ"
        case Native.Funa => "フナ"
        case Native.Loach => "ドジョウ"
        case Native.DivingBeetle => "ゲンゴロウ"
        case Native.WaterScorpion => "ミズカマキリ"
        case Native.Dragonfly => "ヤゴ（トンボ）"
        case Native.Snail => "マルタニシ"
    }
}
