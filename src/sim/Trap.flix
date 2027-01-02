/// 餌で誘うかご罠と、2 部屋につないだ罠。
mod Trap {
    use Census.{Census, Class, Build}
    use Site.Shore
    use fge::Sort

    pub enum Kind with Eq, ToString { case Cage case TwinRooms }

    /// log は最近 7 日に入った数（新しい順）。いっぱいで休んだ日は入れない。
    pub type alias Trap = { kind = Kind, isFine = Bool, inside = Census, log = List[Float64] }

    // WhyNot: かご罠と連続捕獲装置を別の record にしない。どちらも同じ欄で、使う側は種類を知らなくてよい。
    def spec(law: EcologyDoc.Doc, k: Kind): EcologyDoc.Cage = match k {
        case Kind.Cage => EcologyDoc.rec(law)#cage
        case Kind.TwinRooms => EcologyDoc.rec(law)#twin
    }

    pub def fresh(kind: Kind, isFine: Bool): Trap = { kind = kind, isFine = isFine, inside = Census.empty(), log = Nil }

    pub def held(t: Trap): Float64 = Census.total(t#inside)

    pub def fullness(law: EcologyDoc.Doc, t: Trap): Float64 = held(t) / spec(law, t#kind)#capacity

    pub def emptied(t: Trap): Trap = { inside = Census.empty() | t }

    /// 1 日の終わり。きょう入った数を記録する。
    pub def fill(law: EcologyDoc.Doc, inside: Census, t: Trap): Trap =
        let log = if (fullness(law, t) > 0.9) t#log else List.take(7, (Census.total(inside) - held(t)) :: t#log);
        { inside = inside, log = log | t }

    pub def perDay(t: Trap): Option[Float64] =
        if (List.length(t#log) < 3) None
        else Some(List.foldLeft((a, b) -> a + b, 0.0, t#log) / Int32.toFloat64(List.length(t#log)))

    /// 罠に直に入るマスの、罠からのずれ。
    pub def catchment(law: EcologyDoc.Doc, t: Trap): List[(Int32, Int32)] =
        let r = spec(law, t#kind)#reach;
        List.flatMap(dy -> List.map(dx -> (dx, dy), List.range(0 - r, r + 1)), List.range(0 - r, r + 1))
            |> Sort.sortStableBy(d -> Int32.abs(fst(d)) + Int32.abs(snd(d)))

    /// 置き場所の良さ。岸ぎわがいちばんよく、沖は深いほど悪い。
    pub def siting(law: EcologyDoc.Doc, shore: Shore, depth: Float64): Float64 = match shore {
        case Shore.Offshore =>
            let r = EcologyDoc.rec(law)#trap;
            if (depth < 0.5) r#shallow else if (depth < 1.0) r#middle else r#deep
        case _ => 1.0
    }

    /// 餌のにおいで寄せる強さ。いっぱいの罠は寄せない。
    pub def scent(law: EcologyDoc.Doc, activity: Float64, place: Float64, t: Trap): Float64 =
        let s = spec(law, t#kind);
        if (s#capacity - held(t) < 0.5) 0.0 else s#pull * activity * place

    // WhyNot: 小さな成体を、罠に入らないものとしない。英国の別の種ではほとんど入らないが、この種では頭胸甲長 27mm 程度から多く捕れる。
    /// 大きさごとの入りやすさ。
    pub def lure(law: EcologyDoc.Doc): Class -> Float64 =
        let r = EcologyDoc.rec(law)#trap;
        cl -> match cl {
            case Class.Hatchling => r#hatchling
            case Class.Juvenile => r#juvenile
            case Class.Subadult => r#subadult
            case Class.Adult(b, Census.Phase.Active) => if (b == Build.Medium) r#medium else r#large
            case Class.Adult(_, Census.Phase.InBurrow) => 0.0
            case Class.Adult(b, Census.Phase.Brooding) => r#brooding * (if (b == Build.Medium) r#medium else r#large)
        }

    def mesh(law: EcologyDoc.Doc, t: Trap, cl: Class): Float64 =
        if (not t#isFine) 1.0
        else match cl {
            case Class.Adult(Build.Medium, _) => EcologyDoc.rec(law)#trap#fineMedium
            case Class.Adult(Build.Large, _) => 1.0
            case _ => EcologyDoc.rec(law)#trap#fineYoung
        }

    /// 1 マスの個体のうち、きょう入る数。inside はいま中にいる数、k は活発さ×置き場所。
    pub def enter(law: EcologyDoc.Doc, k: Float64, inside: Census, here: Census, t: Trap): Census =
        let s = spec(law, t#kind);
        let tempt = lure(law);
        let left = Float64.max(0.0, s#capacity - Census.total(inside));
        let willing = Census.map((cl, v) ->
            v * (1.0 - Float64.exp(0.0 - tempt(cl) * (if (Census.isAdult(cl)) s#adultRate else s#youngRate) * mesh(law, t, cl) * k)), here);
        let bigOnes = Census.adults(willing);
        let bigIn = Float64.min(Float64.min(s#adultCap, left), bigOnes);
        // WhyNot: 連続捕獲装置では小さな個体を減らさない。入口の部屋がいつも空くので、怖がらない。
        let calm = if (t#kind == Kind.Cage) Float64.exp(0.0 - (bigIn + Census.adults(inside)) / EcologyDoc.rec(law)#trap#scare) else 1.0;
        let small = Census.immature(willing) * calm;
        let smallIn = Float64.min(Float64.min(s#youngCap, left - bigIn), small);
        let share = (part, whole) -> if (whole > 0.0) part / whole else 0.0;
        Census.map((cl, v) -> if (Census.isAdult(cl)) v * share(bigIn, bigOnes) else v * calm * share(smallIn, small), willing)
}
