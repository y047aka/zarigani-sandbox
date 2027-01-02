/// 育つ速さと死ぬ割合の確かめ（bin/fge task vitals）。
mod Vitals {
    use Site.Site
    use fge::Num

    pub def write(): Unit \ IO =
        foreach (food <- 3.0 :: 4.0 :: 5.0 :: 6.0 :: 12.0 :: Nil)
            println("5 月 1 日生まれの頭胸甲長（餌 ${food}g）: ${Num.roundInt(10.0 * Rehearsal.lengthAfter(EcologyDoc.defaults(), food, 290))}/10 mm（翌年 2 月中ごろ）、${Num.roundInt(10.0 * Rehearsal.lengthAfter(EcologyDoc.defaults(), food, 365))}/10 mm（1 年後）");
        foreach (site <- Site.Terrace :: Site.Valley :: Site.Lake :: Nil) {
            let rows = Rehearsal.yearsAlone(site, 8);
            List.forEach(y -> println("${Site.name(site)} ${y#year}年目 成体${Num.roundInt(y#adults)} 子 最少${Num.roundInt(y#fewest)}・最多${Num.roundInt(y#most)} 生まれ${Num.roundInt(y#born)} 成体の自然死亡${Num.roundInt(100.0 * y#mortality)}%/年（瞬間率） 共食い${Num.roundInt(100.0 * y#eatenShare)}% 栄養${Num.roundInt(100.0 * y#condition)}% 餌${Num.roundInt(10.0 * y#food)}/10g"), rows);
            println("${Site.name(site)} 最後の年の月ごと（小/大/S/M/L/抱卵）: " + String.intercalate("  ", Rehearsal.monthsAlone(site, 8)))
        }
}
