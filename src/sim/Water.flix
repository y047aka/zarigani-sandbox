/// 水位の変え方と、水の濁り。
mod Water {
    use Site.{Site, Footing}
    use fge::Num

    pub enum Regime with Eq, ToString {
        case Full
        case Draining(Int32)
        case Dry(Int32)
        case Refilling(Int32)
        case Lowering(Int32)
        case Low(Int32)
        case Raising(Int32)
    }

    pub enum Winter with Eq, Order, ToString { case LowerWater case DrainPond case KeepWater }

    pub enum Turn with Eq, ToString { case DryReached case RefillComplete case LevelRestored }

    def drainDays(): Int32 = 5
    def dryDays(): Int32 = 21
    def refillDays(): Int32 = 25
    def lowerDays(): Int32 = 10
    def raiseDays(): Int32 = 20
    def partway(): Float64 = 0.5

    /// 農業用水を使わない 10 月中旬〜2 月。
    pub def isWinterSeason(doy: Int32): Bool = Cal.within(288, 59, doy)

    pub def advance(doy: Int32, r: Regime): (Regime, Option[Turn]) = match r {
        case Regime.Full => (Regime.Full, None)
        case Regime.Draining(d) => if (d + 1 >= drainDays()) (Regime.Dry(0), Some(Turn.DryReached)) else (Regime.Draining(d + 1), None)
        case Regime.Dry(d) => if (d + 1 >= dryDays()) (Regime.Refilling(0), None) else (Regime.Dry(d + 1), None)
        case Regime.Refilling(d) => if (d + 1 >= refillDays()) (Regime.Full, Some(Turn.RefillComplete)) else (Regime.Refilling(d + 1), None)
        case Regime.Lowering(d) => if (d + 1 >= lowerDays()) (Regime.Low(0), None) else (Regime.Lowering(d + 1), None)
        case Regime.Low(d) => if (isWinterSeason(doy)) (Regime.Low(d + 1), None) else (Regime.Raising(0), None)
        case Regime.Raising(d) => if (d + 1 >= raiseDays()) (Regime.Full, Some(Turn.LevelRestored)) else (Regime.Raising(d + 1), None)
    }

    def share(d: Int32, days: Int32): Float64 = Int32.toFloat64(d) / Int32.toFloat64(days)

    def drawdown(site: Site, r: Regime): Float64 =
        let deep = Site.maxDrawdown(site);
        match r {
            case Regime.Full => 0.0
            case Regime.Draining(d) => deep * share(d, drainDays())
            case Regime.Dry(_) => deep
            case Regime.Refilling(d) => deep * (1.0 - share(d, refillDays()))
            case Regime.Lowering(d) => partway() * deep * share(d, lowerDays())
            case Regime.Low(_) => partway() * deep
            case Regime.Raising(d) => partway() * deep * (1.0 - share(d, raiseDays()))
        }

    def irrigated(site: Site, doy: Int32): Float64 =
        let d = Int32.toFloat64(doy);
        Site.summerDrop(site) * Num.clamp01(Float64.min((d - 165.0) / 40.0, (265.0 - d) / 30.0))

    /// 満水からどれだけ下がっているか（m）。
    pub def level(site: Site, doy: Int32, r: Regime): Float64 = Float64.max(drawdown(site, r), irrigated(site, doy))

    /// 池干しで抜いている間と、干している間。
    pub def isEmptying(r: Regime): Bool = match r {
        case Regime.Draining(_) => true
        case Regime.Dry(_) => true
        case _ => false
    }

    /// 池干しの最中（水抜き・干し上げ・注水）。罠は引き上げてある。
    pub def isDrained(r: Regime): Bool = match r {
        case Regime.Refilling(_) => true
        case _ => isEmptying(r)
    }

    pub def drawsEgrets(r: Regime): Bool = match r {
        case Regime.Low(_) => true
        case _ => isDrained(r)
    }

    pub def startDraining(r: Regime): Regime = match r {
        case Regime.Low(_) => Regime.Draining(3)
        case _ => Regime.Draining(0)
    }

    pub def label(r: Regime): Option[String] = match r {
        case Regime.Full => None
        case Regime.Draining(d) => Some("水抜き中 ${d}/${drainDays()}日")
        case Regime.Dry(d) => Some("池干し中 ${d}/${dryDays()}日")
        case Regime.Refilling(d) => Some("注水中 ${d}/${refillDays()}日")
        case Regime.Lowering(d) => Some("水位を下げ中 ${d}/${lowerDays()}日")
        case Regime.Low(_) => Some("冬の低い水位（2月末まで）")
        case Regime.Raising(d) => Some("水位を戻し中 ${d}/${raiseDays()}日")
    }

    pub type alias Murk = { regime = Regime, activity = Float64, density = Float64, mudHalf = Float64, carp = Float64, plants = Float64 }

    /// 1 日たった濁りと、泥の締まり具合。
    pub def murkier(m: Murk, turbidity: Float64, settled: Float64): (Float64, Float64) =
        let target = match m#regime {
            case Regime.Draining(_) => 0.9
            case Regime.Dry(_) => turbidity
            case Regime.Refilling(_) => 0.7
            case _ => Num.clamp(0.05, 1.0,
                0.35 * (1.0 - 0.6 * settled) + 0.6 * m#activity * m#density / (m#density + m#mudHalf)
                    + 0.35 * m#carp / (m#carp + 3.0) - 0.55 * m#plants)
        };
        (turbidity + 0.04 * (target - turbidity), Float64.max(0.0, settled - 1.0 / 1095.0))

    /// 透明度（cm）。
    pub def transparency(turbidity: Float64): Float64 = 15.0 + 135.0 * Float64.pow({ base = 1.0 - turbidity }, 1.5)

    /// 手や網で探すときの見つけやすさ。
    pub def sight(turbidity: Float64): Float64 = Num.clamp(0.6, 1.75, 0.5 + transparency(turbidity) / 120.0)

    /// 池の底まで届く光。
    pub def light(turbidity: Float64, f: Footing): Float64 = match f {
        case Footing.Submerged(d) => Num.clamp(0.05, 1.0, 1.0 - turbidity * (0.4 + 0.9 * d))
        case Footing.Exposed => 1.0
    }
}
