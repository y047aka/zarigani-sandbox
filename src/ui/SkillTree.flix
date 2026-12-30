/// スキルの表。左に枝分かれの表、右に選んだスキルの説明。
mod SkillTree {
    use Skill.{Branch, Skill}
    use fge::Ui.{Align, Gap, Role, Size, Surface, Variant}
    use Village.{Refusal, Village}
    use World.{Press, Session}
    use fge::{Rect2, Ui, Vec2}

    type alias Node = Ui.Node[Press]

    def cellW(): Float64 = 158.0
    def cellH(): Float64 = 60.0

    /// 上の表（自分の手・罠）と、下の表（地域・調べる・呼びもどす）。
    def isUpper(b: Branch): Bool = b == Branch.Searching or b == Branch.Trapping

    def corner(k: Skill): Vec2.Vec2 =
        let n = Skill.node(k);
        let (col, row) = n#at;
        { x = Int32.toFloat64(col) * cellW(), y = 26.0 + Int32.toFloat64(row) * cellH() + (if (isUpper(n#branch)) 0.0 else 3.0 * cellH() + 34.0) }

    /// スキルの札の、画面の上の場所（メニューの窓の中）。
    pub def cardOf(k: Skill): Rect2.Rect2 = let at = corner(k); { position = { x = at#x + 40.0, y = at#y + 98.0 }, size = { x = cellW() - 6.0, y = 48.0 } }

    def place(x: Float64, y: Float64, n: Node): Node =
        n |> Ui.anchor(Align.Start, Align.Start) |> Ui.transform({ offset = { x = x, y = y }, rotate = 0.0, scale = 1.0, opacity = 1.0 })

    pub def view(s: Session): Node =
        let v = s#village;
        let shown = List.filter(k -> Skill.isTaught(v#site, k), Skill.all());
        let heads = List.filterMap(b -> List.find(k -> (Skill.node(k))#branch == b, shown) |> Option.map(k -> {
            let left = List.filter(o -> (Skill.node(o))#branch == b, shown) |> List.foldLeft((m, o) -> Float64.min(m, (corner(o))#x), 10000.0);
            place(left, (corner(k))#y - 24.0, Ui.text(Role.Caption, Skill.heading(b)))
        }), Branch.Searching :: Branch.Trapping :: Branch.Community :: Branch.Research :: Branch.Restoring :: Nil);
        let table = Ui.stack(List.flatMap(line, shown) ::: heads ::: List.map(node(s), shown)) |> Ui.width(Size.Px(5.0 * cellW())) |> Ui.height(Size.Percent(1.0));
        Ui.row(table :: (detail(s) |> Ui.width(Size.Grow(1.0))) :: Nil) |> Ui.gap(Gap.Large) |> Ui.align(Align.Start)

    /// 親のスキルから伸びる線。
    def line(k: Skill): List[Node] = match (Skill.node(k))#parent {
        case None => Nil
        case Some(p) =>
            let (a, b) = (corner(p), corner(k));
            let bar = (x, y, w, h) -> place(x, y, Ui.panel(Surface.Track, Ui.none()) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(w)) |> Ui.height(Size.Px(h)));
            let mid = cellW() / 2.0 - 5.0;
            let (ax, bx) = (a#x + mid, b#x + mid);
            if (a#y == b#y) bar(ax, a#y + 20.0, bx - ax, 3.0) :: Nil
            else {
                let turn = b#y - 8.0;
                bar(ax, a#y + 38.0, 3.0, turn - a#y - 38.0) :: bar(Float64.min(ax, bx), turn, Float64.abs(bx - ax) + 3.0, 3.0) :: bar(bx, turn, 3.0, 10.0) :: Nil
            }
    }

    def node(s: Session, k: Skill): Node =
        let at = corner(k);
        let v = s#village;
        let look = match Village.refusalOf(k, v) {
            case Some(Refusal.AlreadyLearned) => Variant.Custom("learned")
            case None => Variant.Primary
            case Some(Refusal.NotEnoughPoints(_)) => Variant.Normal
            case _ => Variant.Quiet
        };
        place(at#x, at#y, Ui.button(SkillText.name(k), Press.Choose(k)) |> Ui.variant(look) |> Ui.selected(k == s#chosen)
            |> Ui.width(Size.Px(cellW() - 8.0)) |> Ui.height(Size.Px(38.0)) |> Ui.padding(Gap.Px(4.0)) |> Ui.key(Ui.Key.Name("skill ${k}")))

    def detail(s: Session): Node =
        let k = s#chosen;
        let v = s#village;
        let cages = Skill.cages(v#site, Set.insert(k, v#known)) - Skill.cages(v#site, v#known);
        let more = if (cages > 0 and k != Skill.CageTrapping) "罠が${cages}個ふえる。" else "";
        let act = match Village.refusalOf(k, v) {
            case None => Ui.button("身につける　●${Skill.cost(k)}", Press.Learn(k)) |> Ui.variant(Variant.Primary)
            case Some(Refusal.AlreadyLearned) => Ui.text(Role.Body, "身についている")
            case Some(Refusal.NeedsSkill(p)) => Ui.text(Role.Caption, "先に「${SkillText.name(p)}」が要る")
            case Some(Refusal.NotEnoughPoints(n)) => Ui.text(Role.Caption, "あと●${n}")
            case Some(Refusal.NotTaughtHere(site)) => Ui.text(Role.Caption, "${StoryText.siteName(site)}から")
            case Some(Refusal.WaterBusy) => Ui.text(Role.Caption, "池に水が戻るまで待つ")
        };
        let story = SkillText.evidence(k) |> Option.map(line -> Ui.panel(Surface.Item, Ui.text(Role.Caption, line)) |> Ui.padding(Gap.Medium)) |> Option.toList;
        Ui.column(
            Ui.text(Role.Body, "のこり　●${Village.pointsLeft(v)}") ::
            Ui.text(Role.Heading, SkillText.name(k)) :: Ui.text(Role.Body, SkillText.effect(k) + more) :: story ::: act :: Nil) |> Ui.gap(Gap.Large)
}
