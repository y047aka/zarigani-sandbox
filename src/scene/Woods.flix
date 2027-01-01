/// 林の区域。
mod Woods {
    use fge::Num

    // WhyNot: 木ごとの抽選で杉と広葉樹を混ぜない。どこを見ても同じ林になり、手入れされた杉林と雑木林の違いが出ない。
    /// 杉を植えた区域か。残りは広葉樹の雑木林になる。画面で見て、対岸と手前の岸で左右が入れ替わる。
    pub def isCedarLand(stage: Int32, x: Float64, z: Float64): Bool =
        let (aside, beyond) = Stage.seenFrom(stage, x, z);
        // 境目をまっすぐにしない
        let wave = 1.8 * Num.sin(0.31 * beyond + 0.8) + 1.1 * Num.sin(0.73 * beyond + 0.2 * aside);
        match stage {
            case 1 => if (beyond > 0.0) aside + wave < -4.0 else aside + wave > 0.0
            case 2 => if (beyond > 0.0) aside + wave > 5.0 else aside + wave < -3.0
            case _ => if (beyond > 0.0) aside + wave < -19.0 or (beyond > 15.0 and aside + wave > -4.0) else aside + wave > 1.0
        }
}
