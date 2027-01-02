/// 暦と水温。day は 5 月 1 日からの日数、doy は 1 月 1 日を 0 とした通日。
mod Cal {
    use fge::Num

    pub enum Season with Eq, Order, ToString { case Spring case Summer case Autumn case Winter }

    def startOffset(): Int32 = 120

    pub def doyOf(day: Int32): Int32 = Int32.modulo(day + startOffset(), 365)

    pub def yearOf(day: Int32): Int32 = day / 365 + 1

    // WhyNot: 3・4 月を前の年のままにしない。季節のレポートは「春夏秋冬」で 1 年と数える。
    pub def seasonYearOf(day: Int32): Int32 =
        let m = monthOf(day);
        if (m == 3 or m == 4) yearOf(day) + 1 else yearOf(day)

    def monthStarts(): Vector[Int32] = Vector#{0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334}

    pub def monthOf(day: Int32): Int32 =
        let doy = doyOf(day);
        Vector.count(s -> s <= doy, monthStarts())

    def dayOfMonth(day: Int32): Int32 = doyOf(day) - Vector.get(monthOf(day) - 1, monthStarts()) + 1

    pub def seasonOf(day: Int32): Season = match monthOf(day) {
        case 3 => Season.Spring
        case 4 => Season.Spring
        case 5 => Season.Spring
        case 6 => Season.Summer
        case 7 => Season.Summer
        case 8 => Season.Summer
        case 9 => Season.Autumn
        case 10 => Season.Autumn
        case 11 => Season.Autumn
        case _ => Season.Winter
    }

    pub def seasonName(s: Season): String = match s {
        case Season.Spring => "春"
        case Season.Summer => "夏"
        case Season.Autumn => "秋"
        case Season.Winter => "冬"
    }

    pub def isSeasonStart(day: Int32): Bool = day > 0 and seasonOf(day) != seasonOf(day - 1)

    pub def isMonthStart(day: Int32): Bool = day > 0 and monthOf(day) != monthOf(day - 1)

    pub def isWeekStart(day: Int32): Bool = Int32.modulo(day, 7) == 0

    /// first > last なら年をまたぐ期間。
    pub def within(first: Int32, last: Int32, doy: Int32): Bool =
        if (first <= last) doy >= first and doy <= last else doy >= first or doy <= last

    /// deeper は、池の平均の深さよりどれだけ深いか（m）。深い所ほど季節の変化が小さく、遅れる。
    // WhyNot: 深い所を、平均より暖かくしない。冷えていく季節は、表面で冷えた水が沈んで、上下が混ざる。
    pub def waterTemperatureAt(deeper: Float64, day: Int32): Float64 =
        let t = seasonalAt(deeper, day);
        if (deeper <= 0.0) t else Float64.min(t, seasonalAt(0.0, day))

    def seasonalAt(deeper: Float64, day: Int32): Float64 =
        let doy = Int32.toFloat64(doyOf(day));
        16.0 - 11.0 * (1.0 - 0.15 * deeper) * Num.cos(2.0 * Num.pi() * (doy - 25.0 - 12.0 * deeper) / 365.0)

    pub def waterTemperature(day: Int32): Float64 = waterTemperatureAt(0.0, day)

    pub def dayText(day: Int32): String = "${monthOf(day)}月${dayOfMonth(day)}日"

    pub def fullText(day: Int32): String = "${yearOf(day)}年目 ${dayText(day)}"
}
