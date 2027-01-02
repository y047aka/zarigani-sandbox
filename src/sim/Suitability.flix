/// マスごとのすみやすさ（0 から 1）。水温・底の酸素・隠れ場所・餌から決め、深さは直接使わない。
mod Suitability {
    use Census.Census
    use Site.Shore
    use fge::Num

    /// 大きさと、昼と夜ごとのすみやすさ。older は S と成体。
    pub type alias Rating = { youngDay = Float64, youngNight = Float64, olderDay = Float64, olderNight = Float64 }

    pub def none(): Rating = { youngDay = 0.0, youngNight = 0.0, olderDay = 0.0, olderNight = 0.0 }

    /// 水温・底の酸素（どちらも昼と夜の値）・岸・水草の割合・底の餌（g）から、すみやすさを求める関数。
    // WhyNot: マスごとに law から引かない。欄が多いので、引く手間が計算そのものより重くなる。
    pub def rate(law: EcologyDoc.Doc): ((Float64, Float64), (Float64, Float64), Shore, Float64, Float64) -> Rating =
        let eco = EcologyDoc.rec(law);
        let h = eco#habitat;
        let (halfFed, plantFood) = (eco#feeding#halfFed, eco#feeding#plantFood);
        let (openShelter, placeFloor) = (h#openShelter, h#placeFloor);
        let (coldEdge, coolEnd, warmEnd, hotEdge, temperatureFloor) = (h#coldEdge, h#coolEnd, h#warmEnd, h#hotEdge, h#temperatureFloor);
        let (airless, oxygenFloor, youngOxygen, olderOxygen) = (h#airless, h#oxygenFloor, h#youngOxygen, h#olderOxygen);
        // WhyNot: 下限を 0 にしない。冬は池じゅうが避ける水温になり、行き先が 1 つも無くなる。
        let ofTemperature = t ->
            Num.clamp(temperatureFloor, 1.0, Float64.min((t - coldEdge) / (coolEnd - coldEdge), (hotEdge - t) / (hotEdge - warmEnd)));
        let ofOxygen = (need, oxygen) -> Num.clamp(oxygenFloor, 1.0, (oxygen - airless) / (need - airless));
        let ofPlace = x -> placeFloor + (1.0 - placeFloor) * x;
        (warmth, oxygen, shore, plant, bottom) -> {
            let (airDay, airNight) = oxygen;
            let shelter = match shore {
                case Shore.Offshore => openShelter + (1.0 - openShelter) * plant
                case _ => 1.0
            };
            let stock = bottom + plantFood * plant;
            let food = stock / (stock + halfFed);
            let day = ofTemperature(fst(warmth)) * ofPlace(shelter);
            let night = ofTemperature(snd(warmth)) * ofPlace(food);
            { youngDay = day * ofOxygen(youngOxygen, airDay), youngNight = night * ofOxygen(youngOxygen, airNight),
              olderDay = day * ofOxygen(olderOxygen, airDay), olderNight = night * ofOxygen(olderOxygen, airNight) }
        }

    /// マスの中の個体から、混み合いで落ちたすみやすさの割合を求める関数。巣穴にこもった個体は数えない。
    pub def roominess(law: EcologyDoc.Doc): Census -> Float64 =
        let z = EcologyDoc.rec(law)#size;
        let crowd = EcologyDoc.rec(law)#habitat#crowdMass;
        let (hatchling, young, subadult, medium, large) = (z#hatchlingMass, z#juvenileMass, z#subadultMass, z#mediumMass, z#largeMass);
        c -> {
            let Census.Of(x, j, s, ma, _, _, la, _, _) = c;
            1.0 / (1.0 + (x * hatchling + j * young + s * subadult + ma * medium + la * large) / crowd)
        }
}
