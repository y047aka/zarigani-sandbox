/// ザリガニの居場所の確かめ（bin/fge task places）。
mod Places {
    use Site.Site
    use fge::Num

    /// 3 年ほうっておいた池で、動いている成体がどこにいるかを、季節ごとに昼と夜で書き出す。
    pub def write(): Unit \ IO =
        foreach (site <- Site.Terrace :: Site.Valley :: Site.Lake :: Nil; doy <- 105 :: 200 :: 285 :: 15 :: Nil) {
            let x = Rehearsal.dayAndNight(site, doy);
            let pct = v -> "${Num.roundInt(100.0 * v)}%";
            let cells = at -> pct(Int32.toFloat64(Vector.count(identity, at)) / Int32.toFloat64(Vector.length(at)));
            let row = at -> "広さ${cells(at)} 昼${pct(Rehearsal.shareAt(at, x#day))} 夜${pct(Rehearsal.shareAt(at, x#night))}";
            println("${Site.name(site)} ${doy}日め 岸 ${row(x#shore)}｜1mより深い ${row(x#deep)}｜酸素2mg/L未満 ${row(x#airless)}")
        }
}
