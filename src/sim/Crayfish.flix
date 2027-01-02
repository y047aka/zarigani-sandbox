/// 1 マスのザリガニの 1 日：巣穴への出入り、育つ・死ぬ、産卵と孵化。
mod Crayfish {
    use Census.{Census, Class, Build, Phase}
    use Site.{Footing, Shore}
    use fge::Num

    /// oxygen は夜明けの底の酸素（mg/L）、noon は昼の水温（℃）。
    pub type alias Habitat = {
        temperature = Float64, activity = Float64, footing = Footing, shore = Shore,
        plant = Float64, carp = Float64, isFalling = Bool,
        oxygen = Float64, noon = Float64
    }

    /// 水温による動きの活発さ。
    pub def activity(law: EcologyDoc.Doc, t: Float64): Float64 = (activityAt(law))(t)

    /// 水温から動きの活発さを求める関数。マスごとに何度も求める時に使う。
    pub def activityAt(law: EcologyDoc.Doc): Float64 -> Float64 =
        let a = EcologyDoc.rec(law)#activity;
        let (stillBelow, stillLevel, fullFrom) = (a#stillBelow, a#stillLevel, a#fullFrom);
        let (hotAbove, hotLevel, hotSlope) = (a#hotAbove, a#hotLevel, a#hotSlope);
        t -> if (t < stillBelow) stillLevel
            else if (t < fullFrom) stillLevel + (1.0 - stillLevel) * (t - stillBelow) / (fullFrom - stillBelow)
            else if (t <= hotAbove) 1.0
            else Float64.max(hotLevel, 1.0 - (t - hotAbove) * hotSlope)

    def isNearBank(h: Habitat): Bool = h#shore != Shore.Offshore

    /// 巣穴への出入りを 1 日ぶん進める関数。
    pub def burrow(law: EcologyDoc.Doc): (Habitat, Census) -> Census =
        let b = EcologyDoc.rec(law)#burrow;
        let (coldBelow, coldRate, coolBelow, coolRate) = (b#coldBelow, b#coldRate, b#coolBelow, b#coolRate);
        let (dryBank, dryBed, fallingDepth, fallingRate) = (b#dryBank, b#dryBed, b#fallingDepth, b#fallingRate);
        let (offshore, leaving) = (b#offshore, b#leaving);
        (h, c) -> {
            let t = h#temperature;
            let isBank = isNearBank(h);
            let cold = (if (t < coldBelow) coldRate else if (t < coolBelow) coolRate else 0.0) * (if (isBank) 1.0 else offshore);
            let (drying, out) = match h#footing {
                case Footing.Exposed => (if (isBank) dryBank else dryBed, 0.0)
                case Footing.Submerged(d) => if (h#isFalling) (if (d < fallingDepth) fallingRate else 0.0, 0.0) else (0.0, if (t >= coolBelow) leaving * h#activity else 0.0)
            };
            let goingIn = Float64.min(0.9, cold + drying);
            let Census.Of(x, j, s, ma, mb, me, la, lb, le) = c;
            let (m, l) = (ma * goingIn - mb * out, la * goingIn - lb * out);
            Census.Of(x, j, s, ma - m, mb + m, me, la - l, lb + l, le)
        }

    /// 1 マスの 1 日の暮らし。byCarp はコイに食べられた数、died はほかの原因で死んだ数で、そのうち eaten が共食い、adultsDied が成体。
    /// intake は食べた量、demand は腹いっぱいに要る量、bottom は底の餌から食べた分（g）。
    pub type alias Life = {
        alive = Census, byCarp = Census, died = Float64, eaten = Float64, adultsDied = Float64, intake = Float64, demand = Float64, bottom = Float64
    }

    // WhyNot: マスごとに law から引かない。欄が多いので、引く手間が計算そのものより重くなる。
    /// 食べる・食べられる・死ぬ・育つ、を 1 日ぶん進める関数。food はマスの底の餌（g）。
    pub def living(law: EcologyDoc.Doc): (Habitat, Float64, Census) -> Life =
        let eco = EcologyDoc.rec(law);
        let (z, g, x, e, f) = (eco#size, eco#growth, eco#death, eco#predation, eco#feeding);
        let (zh, zj, zs, zm, zl) = (z#hatchlingLength, z#juvenileLength, z#subadultLength, z#mediumLength, z#largeLength);
        let (wh, wj, ws, wm, wl) = (z#hatchlingMass, z#juvenileMass, z#subadultMass, z#mediumMass, z#largeMass);
        let hungry = w -> f#appetite * Float64.pow({ base = w }, f#massPower);
        let (ah, aj, asub, am, al) = (hungry(wh), hungry(wj), hungry(ws), hungry(wm), hungry(wl));
        let (halfFed, plantFood, preyFood) = (f#halfFed, f#plantFood, f#preyFood);
        let frail = w -> x#base * Float64.pow({ base = w / wl }, 0.0 - x#massPower);
        let (bh, bj, bs, bm, bl) = (frail(wh), frail(wj), frail(ws), frail(wm), frail(wl));
        let (stillShare, crowd, hunger, burrowBase) = (x#stillShare, x#crowd, x#hunger, x#burrowBase);
        let (airlessFrom, airlessSpan, youngAirless, olderAirless) = (x#airlessFrom, x#airlessFrom - x#airlessFull, x#youngAirless, x#olderAirless);
        let (heatFrom, heatSpan, heat) = (x#heatFrom, x#heatFull - x#heatFrom, x#heat);
        let (youngDry, adultDry, dryBank, dryBed) = (x#youngDry, x#adultDry, x#burrowDryBank, x#burrowDryBed);
        // 食べる側 1 匹が、食べられる側を襲う強さ
        let threat = (prey, hunter, weight) -> e#cannibalism * Num.sqrt(weight / wl) * Num.clamp01((e#safeRatio - prey / hunter) / (e#safeRatio - e#easyRatio));
        let (hj, hs, hm, hl) = (threat(zh, zj, wj), threat(zh, zs, ws), threat(zh, zm, wm), threat(zh, zl, wl));
        let (js, jm, jl) = (threat(zj, zs, ws), threat(zj, zm, wm), threat(zj, zl, wl));
        let (sm, sl, ml) = (threat(zs, zm, wm), threat(zs, zl, wl), threat(zm, zl, wl));
        let (refuge, carpToll) = (e#refuge, e#carp);
        let (youngCold, youngBest, olderCold, olderBest, bestEnd, hotStop) = (g#youngCold, g#youngBest, g#olderCold, g#olderBest, g#bestEnd, g#hotStop);
        // いちばん良い日に、次の区分へ移る割合
        let step = (len, width) -> g#rate * Float64.max(0.0, g#maxLength - len) / 365.0 / width;
        let (gh, gj, gs, gm) = (step(zh, g#hatchlingWidth), step(zj, g#juvenileWidth), step(zs, g#subadultWidth), step(zm, g#mediumWidth));
        (h, food, c) -> {
            let Census.Of(nh, nj, ns, ma, mb, me, la, lb, le) = c;
            let act = h#activity;
            let isWet = h#footing != Footing.Exposed;
            let shelter = 1.0 + refuge * h#plant;
            // 食べる
            let weeds = plantFood * h#plant;
            let fill = if (isWet) (food + weeds) / (food + weeds + halfFed) else 0.0;
            let demand = act * (ah * nh + aj * nj + asub * ns + am * ma + al * la);
            let hunters = act * (asub * ns + am * ma + al * la);
            // 共食いの強さ
            let bite = act / shelter;
            let eh = bite * (hj * nj + hs * ns + hm * ma + hl * la);
            let ej = bite * (js * ns + jm * ma + jl * la);
            let es = bite * (sm * ma + sl * la);
            let em = bite * (ml * la);
            // ほかの原因の強さ
            let pace = stillShare + (1.0 - stillShare) * act;
            let biomass = wh * nh + wj * nj + ws * ns + wm * ma + wl * la;
            let common = crowd * act * biomass + hunger * (1.0 - fill) + (if (isWet) heat * Num.clamp01((h#noon - heatFrom) / heatSpan) else 0.0);
            let airless = if (isWet) Num.clamp01((airlessFrom - h#oxygen) / airlessSpan) else 0.0;
            let young = common + youngAirless * airless + (if (isWet) 0.0 else youngDry);
            let older = common + olderAirless * airless;
            let toll = if (isWet) carpToll * act * h#carp else 0.0;
            let (ph, pj) = (bh * pace + young + eh + toll, bj * pace + young + ej + toll);
            let ps = bs * pace + older + (if (isWet) 0.0 else youngDry) + es + toll;
            let grown = older + (if (isWet) 0.0 else adultDry) + toll;
            let (pm, pl) = (bm * pace + grown + em, bl * pace + grown);
            let hidden = burrowBase + (if (isWet) 0.0 else if (isNearBank(h)) dryBank else dryBed);
            let brooding = hidden + crowd * act * biomass;
            // 死ぬ数
            let (dh, dj, ds) = (nh * gone(ph), nj * gone(pj), ns * gone(ps));
            let (dma, dla) = (ma * gone(pm), la * gone(pl));
            let (dmb, dme, dlb, dle) = (mb * gone(hidden), me * gone(brooding), lb * gone(hidden), le * gone(brooding));
            let (ch, cj, cs, cm) = (dh * part(eh, ph), dj * part(ej, pj), ds * part(es, ps), dma * part(em, pm));
            let byCarp = if (toll <= 0.0) Census.empty()
                else Census.Of(dh * toll / ph, dj * toll / pj, ds * toll / ps, dma * toll / pm, 0.0, 0.0, dla * toll / pl, 0.0, 0.0);
            // 育つ。食べた仲間も、食べた側の腹を満たす
            let prey = preyFood * (ch * wh + cj * wj + cs * ws + cm * wm);
            let fed = if (hunters > 0.0) Float64.min(1.0, fill + prey / hunters) else fill;
            let t = h#temperature;
            let tooHot = (hotStop - t) / (hotStop - bestEnd);
            let youngPace = fill * Num.clamp01(Float64.min((t - youngCold) / (youngBest - youngCold), tooHot));
            let olderPace = fed * Num.clamp01(Float64.min((t - olderCold) / (olderBest - olderCold), tooHot));
            let (uh, uj) = ((nh - dh) * Float64.min(1.0, gh * youngPace), (nj - dj) * Float64.min(1.0, gj * youngPace));
            let (us, um) = ((ns - ds) * Float64.min(1.0, gs * olderPace), (ma - dma) * Float64.min(1.0, gm * olderPace));
            let grownUps = dma + dmb + dme + dla + dlb + dle;
            let carpAdults = Census.active(byCarp);
            { alive = Census.Of(nh - dh - uh, nj - dj + uh - uj, ns - ds + uj - us, ma - dma + us - um, mb - dmb, me - dme, la - dla + um, lb - dlb, le - dle),
              byCarp = byCarp, died = dh + dj + ds + grownUps - Census.total(byCarp), eaten = ch + cj + cs + cm, adultsDied = grownUps - carpAdults,
              intake = demand * fill + (fed - fill) * hunters, demand = demand, bottom = if (food <= 0.0) 0.0 else demand * fill * food / (food + weeds) }
        }

    /// 強さ h で 1 日に死ぬ割合。
    def gone(h: Float64): Float64 = 1.0 - Float64.exp(0.0 - h)

    def part(x: Float64, whole: Float64): Float64 = if (whole > 0.0) x / whole else 0.0

    /// 食べる量で比べて、動いている M 何匹にあたるかを数える関数。
    pub def appetite(law: EcologyDoc.Doc): Census -> Float64 =
        let eco = EcologyDoc.rec(law);
        let (z, power) = (eco#size, eco#feeding#massPower);
        let per = w -> Float64.pow({ base = w / z#mediumMass }, power);
        let (wh, wj, ws, wl) = (per(z#hatchlingMass), per(z#juvenileMass), per(z#subadultMass), per(z#largeMass));
        c -> {
            let Census.Of(h, j, s, ma, _, _, la, _, _) = c;
            wh * h + wj * j + ws * s + ma + wl * la
        }

    /// ひと腹の数。M と L の分を返す。
    pub def broodSizes(law: EcologyDoc.Doc): (Float64, Float64) =
        let eco = EcologyDoc.rec(law);
        let r = eco#breeding;
        let size = len -> Float64.max(0.0, r#broodPerLength * len - r#broodOffset);
        (size(eco#size#mediumLength), size(eco#size#largeLength))

    // WhyNot: 産んですぐ孵さない。秋の hatchFrom の日までは、メスは卵を抱えたまま巣穴にいる。
    /// 水温から、きょう子を放ち終える割合を求める関数。
    def hatching(r: EcologyDoc.Breeding, doy: Int32): Float64 -> Float64 =
        let (isHolding, heat) = (doy >= r#layFrom and doy < r#hatchFrom, r#hatchHeat);
        temperature -> if (isHolding) 0.0 else Num.clamp(0.0, 0.4, Float64.max(0.0, temperature) / heat)

    /// 池の成体のうち、交尾できたメスの割合。数が少ないほど出会えない（アリー効果）。
    pub def mated(law: EcologyDoc.Doc, pondAdults: Float64): Float64 = if (pondAdults < 1.5) 0.0 else EcologyDoc.rec(law)#breeding#femaleShare * (pondAdults - 1.0) / pondAdults

    /// 産卵と孵化。子を放てる M と L のメスの数（期待値）も返す。gathering は、産む場所へ集まることによる濃さ。
    pub def brood(law: EcologyDoc.Doc, doy: Int32, mating: Float64, gathering: Float64): (Habitat, Census) -> (Census, (Float64, Float64)) =
        let r = EcologyDoc.rec(law)#breeding;
        let isSeason = doy >= r#layFrom and doy <= r#layUntil;
        let most = if (isSeason) Float64.min(0.5, mating * gathering / r#layDays) else 0.0;
        let success = r#success;
        let ready = hatching(r, doy);
        (h, c) -> {
            let laying = if (isNearBank(h) and h#footing != Footing.Exposed) most else 0.0;
            let ending = ready(h#temperature);
            let (away, kept) = (1.0 - laying, 1.0 - ending);
            let Census.Of(x, j, s, ma, mb, me, la, lb, le) = c;
            (Census.Of(x, j, s, ma * away, mb * away + me * ending, me * kept + (ma + mb) * laying, la * away, lb * away + le * ending, le * kept + (la + lb) * laying),
             (me * ending * success, le * ending * success))
        }

    /// 巣穴を掘って捕れる割合。昼間は、動いている個体も半分は岸の巣穴で休んでいる。
    pub def daytimeRest(shore: Shore): Float64 = if (shore == Shore.Offshore) 0.0 else 0.5
}
