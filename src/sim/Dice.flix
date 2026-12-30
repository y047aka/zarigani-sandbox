/// 種を持ち回る乱数。同じ種なら、いつでも同じ年月になる。
mod Dice {
    pub type alias Seed = Int64

    pub def seedOf(n: Int32): Seed = scramble(Int32.toInt64(n) * 6364136223846793005i64 + 1442695040888963407i64)

    // WhyNot: rightShift だけで済ませない。負の数では符号のビットが上から入り、出る目が偏る。
    def shift(n: Int32, mask: Int64, z: Int64): Int64 = Int64.bitwiseAnd(mask, Int64.rightShift(z, n))

    def scramble(z0: Int64): Int64 =
        let z1 = Int64.bitwiseXor(z0, shift(30, 17179869183i64, z0)) * -4658895280553007687i64;
        let z2 = Int64.bitwiseXor(z1, shift(27, 137438953471i64, z1)) * -7723592293110705685i64;
        Int64.bitwiseXor(z2, shift(31, 8589934591i64, z2))

    /// 0 以上 1 未満。
    pub def roll(seed: Seed): (Float64, Seed) =
        let next = seed + -7046029254386353131i64;
        let bits = shift(11, 9007199254740991i64, scramble(next));
        (Int64.toFloat64(bits) / 9007199254740992.0, next)

    pub def between(low: Float64, high: Float64, seed: Seed): (Float64, Seed) =
        let (u, next) = roll(seed);
        (low + (high - low) * u, next)

    /// 期待値 x を、端数を抽選にして整数にする。
    pub def whole(x: Float64, seed: Seed): (Int32, Seed) =
        let sure = Float64.floor(x);
        let (u, next) = roll(seed);
        (Float64.truncateToInt32(sure) + (if (u < x - sure) 1 else 0), next)

    /// 重みに比例して 1 つ選ぶ。重みがすべて 0 なら None。
    pub def weighted(table: List[(Float64, a)], seed: Seed): (Option[a], Seed) =
        let total = List.foldLeft((s, p) -> s + fst(p), 0.0, table);
        let (u, next) = roll(seed);
        if (total <= 0.0) (None, next) else (chooseFrom(u * total, table), next)

    def chooseFrom(left: Float64, table: List[(Float64, a)]): Option[a] = match table {
        case Nil => None
        case (_, a) :: Nil => Some(a)
        case (w, a) :: rest => if (left < w) Some(a) else chooseFrom(left - w, rest)
    }
}
