/// 季節のレポートに載せる、池の困りごとの文。起きた事実と理由だけを書き、効く手だては書かない。
mod TroubleText {
    use Trouble.Trouble

    pub def headline(t: Trouble): String = match t {
        case Trouble.MothersHidden => "抱卵メスが巣穴にこもっていた"
        case Trouble.BareAutumn => "水草が戻らないまま、冬を迎えた"
        case Trouble.ShootsEaten => "水草の芽が食べられ、増えなかった"
        case Trouble.StillMany => "捕り続けても、まだ多く見かける"
        case Trouble.DeepOnesLeft => "浅場より深い所にも、多く残っている"
        case Trouble.SmallOnesLeft => "残っている成体は、Mサイズが多い"
        case Trouble.InsectsFading => "ミズカマキリが減った"
        case Trouble.HardToFind => "数が減り、見つけにくくなった"
    }

    pub def explanation(t: Trouble): String = match t {
        case Trouble.MothersHidden => "抱卵メスは、ほとんど巣穴を出ません。"
        case Trouble.BareAutumn => "芽生えても、ザリガニに食べられてしまいます。池底の泥には、水草のタネが眠っています。"
        case Trouble.ShootsEaten => "水草が育つ季節ですが、芽生えるそばからザリガニに食べられています。"
        case Trouble.StillMany => "捕った分を、育って加わる成体が埋めています。"
        case Trouble.DeepOnesLeft => "浅場と、水深40cmから1mの所の混みぐあいが、同じくらいになりました。"
        case Trouble.SmallOnesLeft => "餌に寄ってきて捕まるのは、おもにLサイズです。Mサイズも卵を産みます。"
        case Trouble.InsectsFading => "ザリガニに食べられるうえ、つかまる水草も足りません。"
        case Trouble.HardToFind => "少なくなったザリガニは、石や水草の陰に散らばっています。"
    }
}
