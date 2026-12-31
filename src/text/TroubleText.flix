/// 季節のレポートに載せる、池の困りごとの文。起きた事実と理由だけを書き、効く手だては書かない。
mod TroubleText {
    use Trouble.Trouble
    use Words.{Entry, Words}

    pub def headline(w: Words, t: Trouble): String = Words.line("trouble${t}", w)

    pub def explanation(w: Words, t: Trouble): String = Words.line("trouble${t}Why", w)

    pub def entries(): List[Entry] =
        let both = (t, headline, why) -> Words.one("trouble${t}", "見出し", "困りごと ${t}", headline) :: Words.one("trouble${t}Why", "理由", "困りごと ${t}", why) :: Nil;
        List.flatten(
            both(Trouble.MothersHidden, "抱卵メスが巣穴にこもっていた", "抱卵メスは、ほとんど巣穴を出ません。") ::
            both(Trouble.BareAutumn, "水草が戻らないまま、冬を迎えた", "芽生えても、ザリガニに食べられてしまいます。池底の泥には、水草のタネが眠っています。") ::
            both(Trouble.ShootsEaten, "水草の芽が食べられ、増えなかった", "水草が育つ季節ですが、芽生えるそばからザリガニに食べられています。") ::
            both(Trouble.StillMany, "捕り続けても、まだ多く見かける", "捕った分を、育って加わる成体が埋めています。") ::
            both(Trouble.DeepOnesLeft, "浅場より深い所にも、多く残っている", "浅場と、水深40cmから1mの所の混みぐあいが、同じくらいになりました。") ::
            both(Trouble.SmallOnesLeft, "残っている成体は、Mサイズが多い", "餌に寄ってきて捕まるのは、おもにLサイズです。Mサイズも卵を産みます。") ::
            both(Trouble.InsectsFading, "ミズカマキリが減った", "ザリガニに食べられるうえ、つかまる水草も足りません。") ::
            both(Trouble.HardToFind, "数が減り、見つけにくくなった", "少なくなったザリガニは、石や水草の陰に散らばっています。") :: Nil)
}
