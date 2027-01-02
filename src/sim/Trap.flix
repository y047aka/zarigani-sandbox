/// 餌で誘うかご罠と、2 部屋につないだ罠。
mod Trap {
    use Census.{Census, Class, Build}
    use Site.Shore
    use fge::Sort

    pub enum Kind with Eq, ToString { case Cage case TwinRooms }

    /// log は最近 7 日に入った数（新しい順）。いっぱいで休んだ日は入れない。
    pub type alias Trap = { kind = Kind, isFine = Bool, inside = Census, log = List[Float64] }

    // WhyNot: 2 部屋の罠にも scare を付けない。入口の部屋がいつも空くので、小さな個体も怖がらない。
    type alias Spec = { adultQ = Float64, youngQ = Float64, adultCap = Float64, youngCap = Float64, capacity = Float64, scare = Bool, pull = Float64, reach = Int32 }

    def spec(k: Kind): Spec = match k {
        case Kind.Cage => { adultQ = 1.0, youngQ = 0.06, adultCap = 20.0, youngCap = 10.0, capacity = 15.0, scare = true, pull = 5.0, reach = 0 }
        case Kind.TwinRooms => { adultQ = 0.8, youngQ = 0.015, adultCap = 60.0, youngCap = 40.0, capacity = 200.0, scare = false, pull = 12.0, reach = 1 }
    }

    pub def fresh(kind: Kind, isFine: Bool): Trap = { kind = kind, isFine = isFine, inside = Census.empty(), log = Nil }

    pub def held(t: Trap): Float64 = Census.total(t#inside)

    pub def fullness(t: Trap): Float64 = held(t) / spec(t#kind)#capacity

    pub def emptied(t: Trap): Trap = { inside = Census.empty() | t }

    /// 1 日の終わり。きょう入った数を記録する。
    pub def fill(inside: Census, t: Trap): Trap =
        let log = if (fullness(t) > 0.9) t#log else List.take(7, (Census.total(inside) - held(t)) :: t#log);
        { inside = inside, log = log | t }

    pub def perDay(t: Trap): Option[Float64] =
        if (List.length(t#log) < 3) None
        else Some(List.foldLeft((a, b) -> a + b, 0.0, t#log) / Int32.toFloat64(List.length(t#log)))

    /// 餌の匂いが届くマスの、罠からのずれ。
    pub def catchment(t: Trap): List[(Int32, Int32)] =
        let r = spec(t#kind)#reach;
        List.flatMap(dy -> List.map(dx -> (dx, dy), List.range(0 - r, r + 1)), List.range(0 - r, r + 1))
            |> Sort.sortStableBy(d -> Int32.abs(fst(d)) + Int32.abs(snd(d)))

    /// 置き場所の良さ。岸ぎわがいちばんよく、沖は深いほど悪い。
    pub def siting(shore: Shore, depth: Float64): Float64 = match shore {
        case Shore.Offshore => if (depth < 0.5) 0.5 else if (depth < 1.0) 0.3 else 0.15
        case _ => 1.0
    }

    /// 周りの個体を寄せる強さ（1 で寄せない）。
    pub def attraction(activity: Float64, place: Float64, t: Trap): Float64 =
        if (spec(t#kind)#capacity - held(t) < 0.5) 1.0 else 1.0 + spec(t#kind)#pull * activity * place

    // WhyNot: M を L と同じだけ誘わない。成熟したての小さな成体は、餌の罠にほとんど入らない。
    pub def lure(cl: Class): Float64 = match cl {
        case Class.Hatchling => 0.05
        case Class.Juvenile => 0.25
        case Class.Subadult => 2.5
        case Class.Adult(b, Census.Phase.Active) => if (b == Build.Medium) 0.03 else 1.0
        case Class.Adult(_, Census.Phase.InBurrow) => 0.0
        case Class.Adult(b, Census.Phase.Brooding) => 0.3 * (if (b == Build.Medium) 0.03 else 1.0)
    }

    def mesh(t: Trap, cl: Class): Float64 =
        if (not t#isFine) 1.0
        else match cl {
            case Class.Adult(Build.Medium, _) => 2.5
            case Class.Adult(Build.Large, _) => 1.0
            case _ => 1.9
        }

    /// 1 マスの個体のうち、きょう入る数。inside はいま中にいる数、k は活発さ×置き場所。
    pub def enter(k: Float64, inside: Census, here: Census, t: Trap): Census =
        let s = spec(t#kind);
        let left = Float64.max(0.0, s#capacity - Census.total(inside));
        let willing = Census.map((cl, v) ->
            v * (1.0 - Float64.exp(0.0 - lure(cl) * (if (Census.isAdult(cl)) s#adultQ else s#youngQ) * mesh(t, cl) * k)), here);
        let bigOnes = Census.adults(willing);
        let bigIn = Float64.min(Float64.min(s#adultCap, left), bigOnes);
        let calm = if (s#scare) Float64.exp(0.0 - (bigIn + Census.adults(inside)) / 3.0) else 1.0;
        let small = Census.immature(willing) * calm;
        let smallIn = Float64.min(Float64.min(s#youngCap, left - bigIn), small);
        let share = (part, whole) -> if (whole > 0.0) part / whole else 0.0;
        Census.map((cl, v) -> if (Census.isAdult(cl)) v * share(bigIn, bigOnes) else v * calm * share(smallIn, small), willing)
}
