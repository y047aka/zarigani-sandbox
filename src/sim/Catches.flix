/// 捕った数の帳面。手段ごとに、大きさの内訳と、かけた手間の回数を持つ。
mod Catches {
    use Census.Census

    pub enum Means with Eq, Order, ToString {
        case ByHand case ByNet case ByClub case ByDigging case ByTrap case ByClass case ByDraining case ByCanal case ByCarp case ByEgrets
    }

    pub type alias Entry = { got = Census, effort = Float64 }

    pub type alias Catches = Map[Means, Entry]

    pub def all(): List[Means] =
        Means.ByHand :: Means.ByNet :: Means.ByClub :: Means.ByDigging :: Means.ByTrap :: Means.ByClass ::
        Means.ByDraining :: Means.ByCanal :: Means.ByCarp :: Means.ByEgrets :: Nil

    def put(m: Means, got: Census, effort: Float64, c: Catches): Catches =
        Map.insertWith((a, b) -> { got = Census.add(a#got, b#got), effort = a#effort + b#effort }, m, { got = got, effort = effort }, c)

    pub def record(m: Means, got: Census, c: Catches): Catches = put(m, got, 1.0, c)

    // WhyNot: 罠の回収と捕食を record で書かない。手間は罠を置いた日数で数え、鳥や魚には手間が無い。
    pub def addTo(m: Means, got: Census, c: Catches): Catches = put(m, got, 0.0, c)

    pub def got(m: Means, c: Catches): Census = Map.get(m, c) |> Option.map(e -> e#got) |> Option.getWithDefault(Census.empty())

    pub def total(c: Catches): Float64 = Map.foldLeft((s, e) -> s + Census.total(e#got), 0.0, c)

    /// コイとサギに食べられた数。
    pub def byAnimals(c: Catches): Float64 = Census.total(got(Means.ByCarp, c)) + Census.total(got(Means.ByEgrets, c))

    pub def byPeople(c: Catches): Float64 = total(c) - byAnimals(c)

    pub def effort(c: Catches): Float64 = Map.foldLeft((s, e) -> s + e#effort, 0.0, c)

    pub def since(before: Catches, now: Catches): Catches =
        Map.mapWithKey((m, e) -> match Map.get(m, before) {
            case None => e
            case Some(b) => { got = Census.without(b#got, e#got), effort = Float64.max(0.0, e#effort - b#effort) }
        }, now)

    pub def label(m: Means): String = match m {
        case Means.ByHand => "手掴み"
        case Means.ByNet => "たも網"
        case Means.ByClub => "仲間の網"
        case Means.ByDigging => "巣穴掘り"
        case Means.ByTrap => "罠"
        case Means.ByClass => "親子教室"
        case Means.ByDraining => "水抜き"
        case Means.ByCanal => "水路"
        case Means.ByCarp => "コイによる捕食"
        case Means.ByEgrets => "サギによる捕食"
    }
}
