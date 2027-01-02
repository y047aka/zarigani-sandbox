/// 1 マスのザリガニの 1 日：巣穴への出入り、育つ・死ぬ、産卵と孵化。
mod Crayfish {
    use Census.{Census, Class, Build, Phase}
    use Site.{Footing, Shore}
    use fge::Num

    pub type alias Habitat = {
        temperature = Float64, activity = Float64, doy = Int32, footing = Footing, shore = Shore,
        plant = Float64, carp = Float64, isFalling = Bool
    }

    /// 水温による動きの活発さ。
    pub def activity(law: EcologyDoc.Doc, t: Float64): Float64 =
        let a = EcologyDoc.rec(law)#activity;
        if (t < a#stillBelow) a#stillLevel
        else if (t < a#fullFrom) a#stillLevel + (1.0 - a#stillLevel) * (t - a#stillBelow) / (a#fullFrom - a#stillBelow)
        else if (t <= a#hotAbove) 1.0
        else Float64.max(a#hotLevel, 1.0 - (t - a#hotAbove) * a#hotSlope)

    def isNearBank(h: Habitat): Bool = h#shore != Shore.Offshore

    pub def burrow(law: EcologyDoc.Doc, h: Habitat, c: Census): Census =
        let b = EcologyDoc.rec(law)#burrow;
        let cold = if (h#temperature < b#coldBelow) b#coldRate else if (h#temperature < b#coolBelow) b#coolRate else 0.0;
        let drying = match h#footing {
            case Footing.Exposed => if (isNearBank(h)) b#dryBank else b#dryBed
            case Footing.Submerged(d) => if (h#isFalling and d < b#fallingDepth) b#fallingRate else 0.0
        };
        let goingIn = Float64.min(0.9, cold * (if (isNearBank(h)) 1.0 else b#offshore) + drying);
        let out = match h#footing {
            case Footing.Exposed => 0.0
            case Footing.Submerged(_) => if (h#temperature >= b#coolBelow and not h#isFalling) b#leaving * h#activity else 0.0
        };
        let Census.Of(j, s, ma, mb, me, la, lb, le) = c;
        let flow = (active, hidden) -> active * goingIn - hidden * out;
        let (m, l) = (flow(ma, mb), flow(la, lb));
        Census.Of(j, s, ma - m, mb + m, me, la - l, lb + l, le)

    // WhyNot: 大きさごとの死ぬ割合を関数にしない。マスごとに毎日通る所で、関数を作り直す手間が 3 年の早送りを目に見えて遅くする。
    /// 1 日の育ちと死。コイに食べられた分と、ほかの原因で死んだ数も返す。
    pub def demography(law: EcologyDoc.Doc, h: Habitat, c: Census): (Census, Census, Float64) =
        let eco = EcologyDoc.rec(law);
        let (g, x, e) = (eco#growth, eco#death, eco#predation);
        let act = h#activity;
        let (big, young) = (Census.adults(c), Census.immature(c));
        let isWet = h#footing != Footing.Exposed;
        let Census.Of(j, s, ma, mb, me, la, lb, le) = c;
        // 育つ
        let warmth = Num.clamp01((h#temperature - g#startsAt) / (g#fullAt - g#startsAt));
        let (up1, up2, up3) = (j * warmth / g#juvenileDays, s * warmth / g#subadultDays, ma * warmth / g#mediumDays);
        // 1 日に死ぬ割合
        let shelter = 1.0 + e#refuge * h#plant;
        let (still, eaten) = (x#youngBase + x#youngActive * act, e#cannibalism * act * big / shelter);
        let (crowded, dry) = (x#youngCrowd * act * young / shelter, if (isWet) 0.0 else x#youngDry);
        let toll = if (isWet) e#carp * act * h#carp else 0.0;
        let hunger = x#hunger * act / (1.0 + x#hungerPlant * h#plant + x#hungerPrey * young / (big + 1.0));
        let jostling = x#adultCrowd * act * big;
        let hidden = x#burrowBase + (if (isWet) 0.0 else if (isNearBank(h)) x#burrowDryBank else x#burrowDryBed);
        let ofJuvenile = toll + (still + eaten * e#preyJuvenile + crowded + dry);
        let ofSubadult = toll + (still + eaten * e#preySubadult + crowded + dry);
        let ofActive = toll + (x#adultBase + jostling + hunger + (if (isWet) 0.0 else x#adultDry));
        let (inBurrow, brooding) = (Float64.min(1.0, hidden), Float64.min(1.0, hidden + jostling));
        // 死ぬ数と、残る数
        let (dj, ds) = (j * Float64.min(1.0, ofJuvenile), s * Float64.min(1.0, ofSubadult));
        let (dma, dla) = (ma * Float64.min(1.0, ofActive), la * Float64.min(1.0, ofActive));
        let (dmb, dme, dlb, dle) = (mb * inBurrow, me * brooding, lb * inBurrow, le * brooding);
        let byCarp = if (toll <= 0.0) Census.empty()
            else Census.Of(j * toll / Float64.max(1.0, ofJuvenile), s * toll / Float64.max(1.0, ofSubadult),
                           ma * toll / Float64.max(1.0, ofActive), 0.0, 0.0, la * toll / Float64.max(1.0, ofActive), 0.0, 0.0);
        (Census.Of(positive(j - up1 - dj), positive(s + (up1 - up2) - ds), positive(ma + (up2 - up3) - dma), positive(mb - dmb), positive(me - dme),
                   positive(la + up3 - dla), positive(lb - dlb), positive(le - dle)),
         byCarp, dj + ds + dma + dmb + dme + dla + dlb + dle - Census.total(byCarp))

    def positive(x: Float64): Float64 = Float64.max(0.0, x)

    // WhyNot: 産んですぐ孵さない。秋の hatchFrom の日までは、メスは卵を抱えたまま巣穴にいる。
    def hatching(r: EcologyDoc.Breeding, doy: Int32, temperature: Float64): Float64 =
        if (doy >= r#layFrom and doy < r#hatchFrom) 0.0 else Num.clamp(0.0, 0.4, Float64.max(0.0, temperature) / r#hatchHeat)

    /// 池の成体のうち、交尾できたメスの割合。数が少ないほど出会えない（アリー効果）。
    pub def mated(law: EcologyDoc.Doc, pondAdults: Float64): Float64 = if (pondAdults < 1.5) 0.0 else EcologyDoc.rec(law)#breeding#femaleShare * (pondAdults - 1.0) / pondAdults

    /// 産卵と孵化。独り立ちするひと腹の数（期待値）も返す。gathering は、産む場所へ集まることによる濃さ。
    pub def brood(law: EcologyDoc.Doc, h: Habitat, mating: Float64, gathering: Float64, c: Census): (Census, Float64) =
        let r = EcologyDoc.rec(law)#breeding;
        let isSeason = h#doy >= r#layFrom and h#doy <= r#layUntil;
        let laying = if (not isNearBank(h) or h#footing == Footing.Exposed or not isSeason) 0.0 else Float64.min(0.5, mating * gathering / r#layDays);
        let ending = hatching(r, h#doy, h#temperature);
        let Census.Of(j, s, ma, mb, me, la, lb, le) = c;
        let hide = (b, e) -> b * (1.0 - laying) + e * ending;
        let carry = (a, b, e) -> e * (1.0 - ending) + (a + b) * laying;
        (Census.Of(j, s, ma * (1.0 - laying), hide(mb, me), carry(ma, mb, me), la * (1.0 - laying), hide(lb, le), carry(la, lb, le)),
         (me + le) * ending * r#success)

    /// 巣穴を掘って捕れる割合。昼間は、動いている個体も半分は岸の巣穴で休んでいる。
    pub def daytimeRest(shore: Shore): Float64 = if (shore == Shore.Offshore) 0.0 else 0.5
}
