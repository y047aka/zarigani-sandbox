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
    pub def activity(t: Float64): Float64 =
        if (t < 8.0) 0.03
        else if (t < 20.0) 0.03 + 0.97 * (t - 8.0) / 12.0
        else if (t <= 30.0) 1.0
        else Float64.max(0.5, 1.0 - (t - 30.0) * 0.12)

    def isNearBank(h: Habitat): Bool = h#shore != Shore.Offshore

    pub def burrow(h: Habitat, c: Census): Census =
        let cold = if (h#temperature < 10.0) 0.06 else if (h#temperature < 13.0) 0.02 else 0.0;
        let drying = match h#footing {
            case Footing.Exposed => if (isNearBank(h)) 0.35 else 0.15
            case Footing.Submerged(d) => if (h#isFalling and d < 0.3) 0.08 else 0.0
        };
        let goingIn = Float64.min(0.9, cold * (if (isNearBank(h)) 1.0 else 0.5) + drying);
        let out = match h#footing {
            case Footing.Exposed => 0.0
            case Footing.Submerged(_) => if (h#temperature >= 13.0 and not h#isFalling) 0.08 * h#activity else 0.0
        };
        let Census.Of(j, s, ma, mb, me, la, lb, le) = c;
        let flow = (a, b) -> a * goingIn - b * out;
        let (m, l) = (flow(ma, mb), flow(la, lb));
        Census.Of(j, s, ma - m, mb + m, me, la - l, lb + l, le)

    /// 1 日の育ちと死。コイに食べられた分と、ほかの原因で死んだ数も返す。
    pub def demography(h: Habitat, c: Census): (Census, Census, Float64) =
        let act = h#activity;
        let (big, young) = (Census.adults(c), Census.immature(c));
        let isWet = h#footing != Footing.Exposed;
        let warmth = Num.clamp01((h#temperature - 15.0) / 10.0);
        let refuge = 1.0 + 4.0 * h#plant;
        let Census.Of(j, s, ma, _, _, _, _, _) = c;
        let (up1, up2, up3) = (j * warmth / 30.0, s * warmth / 15.0, ma * warmth / 180.0);
        let youngDeath = prey -> 0.003 + 0.008 * act + 0.006 * act * big / refuge * prey + 0.0006 * act * young / refuge + (if (isWet) 0.0 else 0.25);
        let hunger = 0.0012 * act / (1.0 + 3.0 * h#plant + 0.15 * young / (big + 1.0));
        let activeDeath = 0.0011 + 0.0004 * act * big + hunger + (if (isWet) 0.0 else 0.06);
        let burrowDeath = 0.0006 + (if (isWet) 0.0 else if (isNearBank(h)) 0.002 else 0.012);
        let toll = if (isWet) 0.0036 * act * h#carp else 0.0;
        let preyed = cl -> match cl {
            case Class.Adult(_, Phase.InBurrow) => 0.0
            case Class.Adult(_, Phase.Brooding) => 0.0
            case _ => toll
        };
        let death = cl -> preyed(cl) + match cl {
            case Class.Juvenile => youngDeath(0.9)
            case Class.Subadult => youngDeath(0.4)
            case Class.Adult(_, Phase.Active) => activeDeath
            case Class.Adult(_, Phase.InBurrow) => burrowDeath
            case Class.Adult(_, Phase.Brooding) => burrowDeath + 0.0004 * act * big
        };
        let growth = cl -> match cl {
            case Class.Juvenile => 0.0 - up1
            case Class.Subadult => up1 - up2
            case Class.Adult(Build.Medium, Phase.Active) => up2 - up3
            case Class.Adult(Build.Large, Phase.Active) => up3
            case _ => 0.0
        };
        let byCarp = if (toll <= 0.0) Census.empty() else Census.map((cl, v) -> v * preyed(cl) / Float64.max(1.0, death(cl)), c);
        (Census.map((cl, v) -> Float64.max(0.0, v + growth(cl) - v * Float64.min(1.0, death(cl))), c), byCarp,
         Census.total(Census.map((cl, v) -> v * Float64.min(1.0, death(cl)), c)) - Census.total(byCarp))

    pub def matingDoy(): Int32 = 200

    // WhyNot: 産んですぐ孵さない。秋の 253 日までは、メスは卵を抱えたまま巣穴にいる。
    def hatching(doy: Int32, temperature: Float64): Float64 =
        if (doy >= 205 and doy < 253) 0.0 else Num.clamp(0.0, 0.4, Float64.max(0.0, temperature) / 1000.0)

    /// 池の成体のうち、交尾できたメスの割合。数が少ないほど出会えない（アリー効果）。
    pub def mated(pondAdults: Float64): Float64 = if (pondAdults < 1.5) 0.0 else 0.5 * (pondAdults - 1.0) / pondAdults

    /// 産卵と孵化。独り立ちするひと腹の数（期待値）も返す。gathering は、産む場所へ集まることによる濃さ。
    pub def brood(h: Habitat, mating: Float64, gathering: Float64, c: Census): (Census, Float64) =
        let isSeason = h#doy >= 205 and h#doy <= 300;
        let laying = if (not isNearBank(h) or h#footing == Footing.Exposed or not isSeason) 0.0 else Float64.min(0.5, mating * gathering / 96.0);
        let ending = hatching(h#doy, h#temperature);
        let Census.Of(j, s, ma, mb, me, la, lb, le) = c;
        let hide = (b, e) -> b * (1.0 - laying) + e * ending;
        let carry = (a, b, e) -> e * (1.0 - ending) + (a + b) * laying;
        (Census.Of(j, s, ma * (1.0 - laying), hide(mb, me), carry(ma, mb, me), la * (1.0 - laying), hide(lb, le), carry(la, lb, le)),
         (me + le) * ending * 0.4)

    /// 巣穴を掘って捕れる割合。昼間は、動いている個体も半分は岸の巣穴で休んでいる。
    pub def daytimeRest(shore: Shore): Float64 = if (shore == Shore.Offshore) 0.0 else 0.5
}
