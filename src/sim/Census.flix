/// 1 マス（または網の中・池全体）のザリガニを、大きさと状態の区分ごとに数えたもの。期待値なので端数を持つ。
mod Census {
    // WhyNot: record にしない。1 日に数千回読み書きするので、欄を探さない直の引数で持つ。
    /// 小さい稚ザリ, 大きい稚ザリ, S, M の（活動中・巣穴・抱卵）, L の（活動中・巣穴・抱卵）
    enum Census with Eq {
        case Of(Float64, Float64, Float64, Float64, Float64, Float64, Float64, Float64, Float64)
    }

    pub enum Build with Eq, Order, ToString { case Medium case Large }

    // WhyNot: Active と InBurrow を 1 つにしない。罠と網で捕れるのは動いている個体だけで、巣穴の個体は掘らないと捕れない。
    pub enum Phase with Eq, Order, ToString { case Active case InBurrow case Brooding }

    pub enum Class with Eq, Order, ToString {
        /// 独り立ちしたばかりの小さい稚ザリ。画面では、次の Juvenile と合わせて「稚ザリ」と呼ぶ。
        case Hatchling
        case Juvenile
        case Subadult
        case Adult(Build, Phase)
    }

    pub def empty(): Census = Census.Of(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0)

    pub def classes(): List[Class] =
        Class.Hatchling :: Class.Juvenile :: Class.Subadult ::
        Class.Adult(Build.Medium, Phase.Active) :: Class.Adult(Build.Medium, Phase.InBurrow) :: Class.Adult(Build.Medium, Phase.Brooding) ::
        Class.Adult(Build.Large, Phase.Active) :: Class.Adult(Build.Large, Phase.InBurrow) :: Class.Adult(Build.Large, Phase.Brooding) :: Nil

    pub def get(cl: Class, c: Census): Float64 =
        let Census.Of(h, j, s, ma, mb, me, la, lb, le) = c;
        match cl {
            case Class.Hatchling => h
            case Class.Juvenile => j
            case Class.Subadult => s
            case Class.Adult(Build.Medium, Phase.Active) => ma
            case Class.Adult(Build.Medium, Phase.InBurrow) => mb
            case Class.Adult(Build.Medium, Phase.Brooding) => me
            case Class.Adult(Build.Large, Phase.Active) => la
            case Class.Adult(Build.Large, Phase.InBurrow) => lb
            case Class.Adult(Build.Large, Phase.Brooding) => le
        }

    pub def map(f: (Class, Float64) -> Float64, c: Census): Census =
        let Census.Of(h, j, s, ma, mb, me, la, lb, le) = c;
        Census.Of(f(Class.Hatchling, h), f(Class.Juvenile, j), f(Class.Subadult, s),
            f(Class.Adult(Build.Medium, Phase.Active), ma), f(Class.Adult(Build.Medium, Phase.InBurrow), mb), f(Class.Adult(Build.Medium, Phase.Brooding), me),
            f(Class.Adult(Build.Large, Phase.Active), la), f(Class.Adult(Build.Large, Phase.InBurrow), lb), f(Class.Adult(Build.Large, Phase.Brooding), le))

    pub def update(cl: Class, f: Float64 -> Float64, c: Census): Census = map((k, v) -> if (k == cl) f(v) else v, c)

    pub def only(cl: Class, n: Float64): Census = update(cl, _ -> n, empty())

    pub def add(a: Census, b: Census): Census =
        let Census.Of(a1, a2, a3, a4, a5, a6, a7, a8, a9) = a;
        let Census.Of(b1, b2, b3, b4, b5, b6, b7, b8, b9) = b;
        Census.Of(a1 + b1, a2 + b2, a3 + b3, a4 + b4, a5 + b5, a6 + b6, a7 + b7, a8 + b8, a9 + b9)

    /// a から b を引く。0 を下回らない。
    pub def without(b: Census, a: Census): Census =
        let Census.Of(a1, a2, a3, a4, a5, a6, a7, a8, a9) = a;
        let Census.Of(b1, b2, b3, b4, b5, b6, b7, b8, b9) = b;
        let m = (x, y) -> Float64.max(0.0, x - y);
        Census.Of(m(a1, b1), m(a2, b2), m(a3, b3), m(a4, b4), m(a5, b5), m(a6, b6), m(a7, b7), m(a8, b8), m(a9, b9))

    pub def scale(k: Float64, c: Census): Census = map((_, v) -> k * v, c)

    pub def sum(cs: List[Census]): Census = List.foldLeft(add, empty(), cs)

    pub def total(c: Census): Float64 = immature(c) + adults(c)

    pub def immature(c: Census): Float64 =
        let Census.Of(h, j, s, _, _, _, _, _, _) = c;
        h + j + s

    pub def adults(c: Census): Float64 = active(c) + burrowed(c) + brooding(c)

    pub def active(c: Census): Float64 =
        let Census.Of(_, _, _, ma, _, _, la, _, _) = c;
        ma + la

    pub def burrowed(c: Census): Float64 =
        let Census.Of(_, _, _, _, mb, _, _, lb, _) = c;
        mb + lb

    pub def brooding(c: Census): Float64 =
        let Census.Of(_, _, _, _, _, me, _, _, le) = c;
        me + le

    pub def adultsOf(b: Build, c: Census): Float64 =
        get(Class.Adult(b, Phase.Active), c) + get(Class.Adult(b, Phase.InBurrow), c) + get(Class.Adult(b, Phase.Brooding), c)

    pub def isAdult(cl: Class): Bool = match cl {
        case Class.Adult(_, _) => true
        case _ => false
    }
}
