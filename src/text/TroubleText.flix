/// 季節のレポートに載せる、池の困りごとの文。
mod TroubleText {
    use Trouble.Trouble
    pub def line(t: Trouble): String = match t {
        case Trouble.MothersHidden => "卵を抱えたメスが巣穴にこもっている。罠には入らない。"
        case Trouble.BareAutumn => "水草がほとんどないまま秋を迎えた。来年の種も少ない。"
        case Trouble.ShootsEaten => "出たばかりの水草の芽が、すぐに食べられている。"
        case Trouble.StillMany => "捕っても捕っても、成体が減っていない。いまの手だけでは追いつかない。"
        case Trouble.DeepOnesLeft => "岸辺は減ったのに、沖の深い所にたくさん残っている。"
        case Trouble.SmallOnesLeft => "大きな個体は減ったが、罠を抜ける小さな個体が残っている。"
        case Trouble.InsectsFading => "隠れる水草がなく、水生昆虫が減りつづけている。"
        case Trouble.HardToFind => "数が減って、探しても見つかりにくくなってきた。"
    }
}
