/// 下の大きな池から里はずれの池へ、水路を上ってくるザリガニ。
mod Canal {
    use Census.{Census, Class, Build, Phase}

    /// at は水路の下の端を 0、池の入口を 1 とした位置。
    pub type alias Climber = { id = Int32, was = Float64, at = Float64 }

    pub type alias Canal = { climbers = List[Climber], due = Float64, count = Int32, entered = Int32 }

    pub def quiet(): Canal = { climbers = Nil, due = 0.0, count = 0, entered = 0 }

    /// 網を仕掛ける所。
    pub def netAt(): Float64 = 0.6

    /// 急に増え始める 8 月 1 日。
    pub def rushDoy(): Int32 = 212

    /// 1 年に上ろうとする 2000 匹の、時期ごとの割合（1 日あたり）と歩みの速さ。
    def season(doy: Int32): (Float64, Float64) =
        if (doy >= 91 and doy < 213) (0.2 / 122.0, 0.12)
        else if (doy >= 213 and doy < 305) (0.75 / 92.0, 0.15)
        else (0.05 / 151.0, 0.1)

    /// 1 日ぶん進め、池に入ったものと網に入ったものを返す。crowd は下の池の混みぐあい（始めを 1）。
    pub def step(doy: Int32, activity: Float64, crowd: Float64, stopping: Float64, c: Canal): (Canal, List[Climber], List[Climber]) =
        let (share, pace) = season(doy);
        let vigor = Float64.min(1.0, 1.5 * activity);
        let due = c#due + 2000.0 * share * vigor * crowd;
        let fresh = Float64.truncateToInt32(Float64.floor(due));
        let (netted, free) = List.partition(k -> k#at >= netAt() and k#was < netAt()
            and Int32.toFloat64(Int32.modulo(k#id * 37, 100)) < 100.0 * stopping, c#climbers);
        let (inside, still) = List.partition(k -> k#at >= 1.0, free);
        let walk = k -> { was = k#at, at = Float64.min(1.0, k#at + pace * vigor * (0.75 + 0.125 * Int32.toFloat64(Int32.modulo(k#id * 3, 5)))) | k };
        let born = List.map(i -> { id = c#count + i, was = 0.0, at = 0.0 }, List.range(1, fresh + 1));
        ({ climbers = List.map(walk, still) ::: born, due = due - Int32.toFloat64(fresh), count = c#count + fresh, entered = c#entered + List.length(inside) }, inside, netted)

    pub def censusOf(doy: Int32, cs: List[Climber]): Census =
        let one = k ->
            if (doy >= 244 and doy < 335 and Int32.modulo(k#id, 3) == 0) Class.Adult(Build.Large, Phase.Brooding)
            else if (Int32.modulo(k#id, 2) == 0) Class.Adult(Build.Large, Phase.Active)
            else Class.Adult(Build.Medium, Phase.Active);
        Census.sum(List.map(k -> Census.only(one(k), 1.0), cs))
}
