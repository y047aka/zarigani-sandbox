/// 季節のレポートに載せる、池の困りごと。次の手を考える手がかりになる。
mod Trouble {
    use Cal.Season

    enum Trouble with Eq, Order, ToString {
        case MothersHidden case BareAutumn case ShootsEaten case StillMany case DeepOnesLeft case SmallOnesLeft case InsectsFading case HardToFind
    }

    pub type alias Signs = {
        season = Season, days = Int32, caught = Float64, adultsShare = Float64, adultsTrend = Float64,
        shallows = Float64, deeper = Float64, largeShare = Float64, broodingPeak = Float64,
        plant = Float64, plantGrowth = Float64, scorpions = Float64, scorpionsLost = Float64
    }

    pub def all(): List[Trouble] =
        Trouble.MothersHidden :: Trouble.BareAutumn :: Trouble.ShootsEaten :: Trouble.StillMany ::
        Trouble.DeepOnesLeft :: Trouble.SmallOnesLeft :: Trouble.InsectsFading :: Trouble.HardToFind :: Nil

    /// この 3 季節に出していないものから、2 つまで。
    pub def pickTwo(recent: List[Trouble], s: Signs): List[Trouble] =
        List.filter(t -> isArising(s, t) and not List.memberOf(t, recent), all()) |> List.take(2)

    def isArising(s: Signs, t: Trouble): Bool = match t {
        case Trouble.MothersHidden => (s#season == Season.Summer or s#season == Season.Autumn) and s#broodingPeak >= 10.0
        case Trouble.BareAutumn => s#season == Season.Autumn and s#plant < 0.06
        case Trouble.ShootsEaten => (s#season == Season.Spring or s#season == Season.Summer) and s#plant < 0.1 and s#plantGrowth < 0.01 and s#adultsShare >= 0.4
        case Trouble.StillMany => s#caught >= 0.7 * Int32.toFloat64(s#days) and s#adultsTrend >= 0.9 and s#adultsShare >= 0.5
        case Trouble.DeepOnesLeft => s#adultsShare >= 0.2 and s#deeper >= 0.85 * s#shallows
        case Trouble.SmallOnesLeft => s#adultsShare < 0.8 and s#adultsShare > 0.05 and s#largeShare <= 0.25
        case Trouble.InsectsFading => s#scorpions > 0.0 and s#scorpions < 4.0 and s#scorpionsLost >= 0.3 and s#plant < 0.1
        case Trouble.HardToFind => s#adultsShare > 0.0 and s#adultsShare <= 0.25
    }
}
