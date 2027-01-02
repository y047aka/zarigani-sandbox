/// 捕獲の記録を、月ごと・季節ごとに分け直したもの。グラフの元になる。
mod Harvest {
    use Catches.Catches
    use Census.{Build, Census, Class}
    use Pond.Pond

    /// lastDay は、その月か季節の最後の日（途中なら、きょう）。
    pub type alias Period = { lastDay = Int32, caught = Catches }

    /// 大きさの分け方。卵を抱えたメスは M と L に数えず、別に数える。
    pub enum Bulk with Eq, Order, ToString { case Juvenile case Small case Medium case Large case Brooding }

    pub def bulks(): List[Bulk] = Bulk.Juvenile :: Bulk.Small :: Bulk.Medium :: Bulk.Large :: Bulk.Brooding :: Nil

    pub def countOf(b: Bulk, c: Census): Float64 = match b {
        case Bulk.Juvenile => Census.get(Class.Hatchling, c) + Census.get(Class.Juvenile, c)
        case Bulk.Small => Census.get(Class.Subadult, c)
        case Bulk.Medium => Census.get(Class.Adult(Build.Medium, Census.Phase.Active), c) + Census.get(Class.Adult(Build.Medium, Census.Phase.InBurrow), c)
        case Bulk.Large => Census.get(Class.Adult(Build.Large, Census.Phase.Active), c) + Census.get(Class.Adult(Build.Large, Census.Phase.InBurrow), c)
        case Bulk.Brooding => Census.brooding(c)
    }

    /// 全長の目安（cm）。
    def lengthOf(cl: Class): Float64 = match cl {
        case Class.Hatchling => 2.0
        case Class.Juvenile => 3.5
        case Class.Subadult => 5.0
        case Class.Adult(Build.Medium, _) => 7.0
        case Class.Adult(Build.Large, _) => 9.0
    }

    /// 平均の全長（cm）。1 匹に満たなければ分からない。
    pub def meanLength(c: Census): Option[Float64] =
        if (Census.total(c) < 0.5) None
        else Some(List.foldLeft((s, cl) -> s + lengthOf(cl) * Census.get(cl, c), 0.0, Census.classes()) / Census.total(c))

    /// day の日までの、始めからの捕獲。
    pub def totalUntil(ago: Int32, p: Pond): Catches = match closing(ago, p) {
        case None => p#caught
        case Some(r) => r#end#caught
    }

    def closing(ago: Int32, p: Pond): Option[Pond.Report] = if (ago <= 0) None else List.head(List.drop(ago - 1, p#reports))

    // WhyNot: 前の季節のレポートに、そのあとの分を混ぜない。その時に何が見えていたかを読み返すため。
    /// ago 回前の季節の終わりまでの、月ごとの捕獲（古い順）。today は、きょう。
    pub def months(ago: Int32, today: Int32, p: Pond): List[Period] =
        let last = closing(ago, p) |> Option.map(r -> r#end#day);
        let closed = List.reverse(p#months) |> List.filter(m -> Option.forAll(day -> m#day <= day, last));
        let marks = List.map(m -> { lastDay = m#day - 1, caught = m#caught }, closed) :::
            (if (Option.isEmpty(last)) { lastDay = today, caught = p#caught } :: Nil else Nil);
        List.zipWith((before, m) -> { caught = Catches.since(before, m#caught) | m }, Map.empty() :: List.map(m -> m#caught, marks), marks)

    /// 季節ごとの捕獲（古い順）。
    pub def seasons(ago: Int32, today: Int32, p: Pond): List[Period] =
        let closed = List.drop(Int32.max(0, ago - 1), p#reports) |> List.reverse |> List.map(r -> { lastDay = r#end#day - 1, caught = r#caught });
        if (ago <= 0) closed ::: { lastDay = today, caught = Catches.since(p#mark#caught, p#caught) } :: Nil else closed

    /// 手段を問わない、大きさの内訳。
    pub def everyone(c: Catches): Census = List.foldLeft((s, m) -> Census.add(s, Catches.got(m, c)), Census.empty(), Catches.all())

    /// 大きさを測る調査を始めてからの、週ごとの推定（古い順）。
    pub def surveys(ago: Int32, p: Pond): List[Census] =
        let last = closing(ago, p) |> Option.map(r -> r#end#day);
        List.reverse(p#weeks) |> List.filter(w -> w#isSurveyed and Option.forAll(day -> w#day <= day, last)) |> List.map(w -> w#cray)
}
