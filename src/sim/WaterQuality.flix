/// 水の中の、場所ごとの水温と酸素。流れや風は入れず、その日の条件だけから求める。
mod WaterQuality {
    use fge::Num

    /// 1 日の平均が mean の所の、昼と夜の水温。深いほど差が小さい。
    pub def dayAndNight(law: EcologyDoc.Doc, mean: Float64, depth: Float64): (Float64, Float64) =
        let w = EcologyDoc.rec(law)#water;
        let swing = w#daySwing * Float64.exp(0.0 - depth / w#swingDepth);
        (mean + swing, mean - swing)

    /// 空気とつり合うだけとけた時の酸素（mg/L）。0℃から 30℃で、真水の表の値と 0.2mg/L ほどしか違わない（R128）。
    pub def saturation(temperature: Float64): Float64 = 468.0 / (31.6 + Float64.max(0.0, temperature))

    /// pond は池の平均の水温、here はそこの水温（℃）。settled は泥の締まり（0 から 1）。
    pub type alias Place = { pond = Float64, here = Float64, depth = Float64, plant = Float64, settled = Float64 }

    /// 昼と夜明けの、底の酸素（mg/L）。泥が使う分と、上の水から混ざって届く分のつり合いで決まる。
    pub def bottomOxygen(law: EcologyDoc.Doc, p: Place): (Float64, Float64) =
        let w = EcologyDoc.rec(law)#water;
        let layered = Num.clamp01((p#pond - w#layersFrom) / (w#layersFull - w#layersFrom));
        let mixing = Float64.exp(0.0 - layered * Float64.max(0.0, p#depth - w#mixedDepth) / w#mixingScale);
        let demand = w#demand * (1.0 - w#settling * p#settled) * Float64.pow({ base = w#demandHeat }, p#here - 20.0);
        let mean = saturation(p#here) - demand / mixing;
        // WhyNot: 水草の分を、深い所でも同じだけ足さない。上の水と混ざらない所へは、昼の酸素が届かない。
        let swing = w#plantSwing * p#plant * mixing;
        (Float64.max(0.0, mean + swing), Float64.max(0.0, mean - swing))
}
