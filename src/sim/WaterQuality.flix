/// 水の中の、場所ごとの水温と酸素。流れや風は入れず、その日の条件だけから求める。
/// WhyNot: マスごとに law から値を引かない。欄を引く手間がかさむので、先に全部引いた関数を 1 つ返し、池じゅうで使い回す。
mod WaterQuality {
    use fge::Num

    /// 1 日の平均の水温と深さから、昼と夜の水温を求める関数。深いほど差が小さい。
    pub def dayAndNight(law: EcologyDoc.Doc): (Float64, Float64) -> (Float64, Float64) =
        let w = EcologyDoc.rec(law)#water;
        let (daySwing, scale) = (w#daySwing, w#swingDepth);
        (mean, depth) -> {
            let swing = daySwing * Float64.exp(0.0 - depth / scale);
            (mean + swing, mean - swing)
        }

    /// 空気とつり合うだけとけた時の酸素（mg/L）。0℃から 30℃で、真水の表の値と 0.2mg/L ほどしか違わない（R128）。
    pub def saturation(temperature: Float64): Float64 = 468.0 / (31.6 + Float64.max(0.0, temperature))

    /// そこの水温（℃）・深さ（m）・水草の割合から、昼と夜明けの、底の酸素（mg/L）を求める関数。
    /// pond は池の平均の水温、settled は泥の締まり（0 から 1）。泥が使う分と、上の水から混ざって届く分のつり合いで決まる。
    pub def bottomOxygen(law: EcologyDoc.Doc, pond: Float64, settled: Float64): (Float64, Float64, Float64) -> (Float64, Float64) =
        let w = EcologyDoc.rec(law)#water;
        let layered = Num.clamp01((pond - w#layersFrom) / (w#layersFull - w#layersFrom));
        let (mixedDepth, scale, heat, plantSwing) = (w#mixedDepth, w#mixingScale, w#demandHeat, w#plantSwing);
        let demandAt20 = w#demand * (1.0 - w#settling * settled);
        (here, depth, plant) -> {
            let mixing = Float64.exp(0.0 - layered * Float64.max(0.0, depth - mixedDepth) / scale);
            let mean = saturation(here) - demandAt20 * Float64.pow({ base = heat }, here - 20.0) / mixing;
            // WhyNot: 水草の分を、深い所でも同じだけ足さない。上の水と混ざらない所へは、昼の酸素が届かない。
            let swing = plantSwing * plant * mixing;
            (Float64.max(0.0, mean + swing), Float64.max(0.0, mean - swing))
        }
}
