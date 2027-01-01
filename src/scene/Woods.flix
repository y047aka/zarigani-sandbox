/// 林の区域と、木の下の地面。
mod Woods {
    use fge::{Num, Vec3}

    /// 1 本の木。reach は、枝葉と落ち葉の届く広さ。
    pub type alias Standing = { at = Vec3.Vec3, reach = Float64, isCedar = Bool }

    // ---- 区域 ----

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

    // ---- 木の下の地面 ----

    /// 場面の (x, z) の、林床の濃さ。0 は草地、1 は落ち葉の積もった雑木林、2 は杉の葉の積もった杉林。
    pub def floorOf(x0: Float64, z0: Float64, wide: Float64, deep: Float64, trees: List[Standing]): (Float64, Float64) -> Float64 =
        let (nx, nz) = (Num.floorInt(wide) + 3, Num.floorInt(deep) + 3);
        // マスの角ごとに、木の届く強さを足していく。杉の分は別に足して、後で割合にする
        let (all, cedar) = region rc {
            let sum = Array.repeat(rc, nx * nz, 0.0);
            let needles = Array.repeat(rc, nx * nz, 0.0);
            List.forEach(t -> {
                let (cx, cz) = (t#at#x - x0, t#at#z - z0);
                let (ix, iz) = (Num.floorInt(cx), Num.floorInt(cz));
                List.forEach(k -> {
                    let (i, j) = (ix + Int32.modulo(k, 8) - 3, iz + k / 8 - 3);
                    if (i >= 0 and i < nx and j >= 0 and j < nz) {
                        let (dx, dz) = (Int32.toFloat64(i) - cx, Int32.toFloat64(j) - cz);
                        let f = Num.clamp01(1.5 * (1.0 - Num.sqrt(dx * dx + dz * dz) / t#reach));
                        Array.put(f + Array.get(j * nx + i, sum), j * nx + i, sum);
                        if (t#isCedar) Array.put(f + Array.get(j * nx + i, needles), j * nx + i, needles) else ()
                    } else ()
                }, List.range(0, 64))
            }, trees);
            (Array.toVector(sum), Array.toVector(needles))
        };
        let grid = Vector.init(n -> {
            let s = Vector.get(n, all);
            if (s <= 0.0) 0.0 else Float64.min(1.0, s) * (1.0 + Vector.get(n, cedar) / s)
        }, nx * nz);
        (x, z) -> {
            let (u, v) = (Num.clamp(0.0, Int32.toFloat64(nx) - 1.001, x - x0), Num.clamp(0.0, Int32.toFloat64(nz) - 1.001, z - z0));
            let (i, j) = (Num.floorInt(u), Num.floorInt(v));
            let get = (a, b) -> Vector.get(b * nx + a, grid);
            let (s, t) = (u - Int32.toFloat64(i), v - Int32.toFloat64(j));
            Num.lerp(Num.lerp(get(i, j), get(i + 1, j), s), Num.lerp(get(i, j + 1), get(i + 1, j + 1), s), t)
        }
}
