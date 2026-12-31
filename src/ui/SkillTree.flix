/// スキルツリー。上の根から 2 つの株が下へ伸び、選んだスキルの説明が下に出る。まだ開いていない枝も、薄く見せる。
mod SkillTree {
    use Skill.{Branch, Skill}
    use fge::Ui.{Align, Gap, Role, Size, Surface, Variant}
    use Village.{Refusal, Village}
    use World.{Press, Session}
    use fge::{Rect2, Ui, Vec2}

    type alias Node = Ui.Node[Press]

    /// 列の幅と、段の高さ。
    def cellW(): Float64 = 105.0
    def cellH(): Float64 = 67.0
    def cardSize(): Vec2.Vec2 = { x = 97.0, y = 50.0 }
    /// 1 段目の札の上の端。その上に、根と枝の名前が入る。
    def top(): Float64 = 90.0
    /// 根から枝へ分かれる横の線の高さ。
    def fork(): Float64 = 48.0
    def treeHeight(): Float64 = top() + 4.0 * cellH() + cardSize()#y

    def branches(): List[Branch] = Branch.Searching :: Branch.Trapping :: Branch.Community :: Branch.Research :: Branch.Restoring :: Nil

    // WhyNot: 2 つの株を詰めて並べない。間をあけないと、罠の枝と地域の枝がつながって見える。
    def corner(k: Skill): Vec2.Vec2 =
        let n = Skill.node(k);
        let (col, row) = n#at;
        { x = (if (Skill.isCatching(n#branch)) col - 0.5 else col + 5.3) * cellW(), y = top() + Int32.toFloat64(row) * cellH() }

    def middleOf(k: Skill): Float64 = (corner(k))#x + cardSize()#x / 2.0

    /// スキルの札の、画面の上の場所（メニューの窓の中）。
    pub def cardOf(k: Skill): Rect2.Rect2 = let at = corner(k); { position = { x = at#x + 44.0, y = at#y + 110.0 }, size = cardSize() }

    def place(x: Float64, y: Float64, n: Node): Node =
        n |> Ui.anchor(Align.Start, Align.Start) |> Ui.transform({ offset = { x = x, y = y }, rotate = 0.0, scale = 1.0, opacity = 1.0 })

    pub def view(words: Words.Words, s: Session): Node =
        let v = s#village;
        let limbs = List.partition(k -> Skill.isCatching((Skill.node(k))#branch), Skill.all());
        let tree = Ui.stack(limb(v, fst(limbs)) ::: limb(v, snd(limbs)) ::: List.map(branchName(v), branches()) ::: List.flatMap(node(words, s), Skill.all()))
            |> Ui.width(Size.Percent(1.0)) |> Ui.height(Size.Px(treeHeight()));
        let points = Ui.row(Ui.text(Role.Custom("lead"), "のこり ${Village.pointsLeft(v)} ポイント") :: Ui.text(Role.Caption, "次の1ポイントまで、あと${snd(Village.nextPoint(v))}匹") :: Nil)
            |> Ui.gap(Gap.Medium) |> Ui.align(Align.Center);
        Ui.column(Ui.stack(tree :: (points |> Ui.anchor(Align.Start, Align.Start)) :: Nil) :: detail(words, s) :: Nil) |> Ui.gap(Gap.Medium) |> Ui.align(Align.Stretch)

    // ---- 線 ----

    def bar(isLit: Bool, x: Float64, y: Float64, w: Float64, h: Float64): Node =
        place(x, y, Ui.panel(Surface.Track, Ui.none()) |> Ui.variant(if (isLit) Variant.Custom("learned") else Variant.Normal)
            |> Ui.padding(Gap.None) |> Ui.width(Size.Px(w)) |> Ui.height(Size.Px(h)))

    /// 1 つの株の線：根から枝の 1 段目へ、そこから下へ。習得したスキルまでの線は色がつく。
    def limb(v: Village, ks: List[Skill]): List[Node] =
        let isLit = k -> Set.memberOf(k, v#known);
        let tops = List.filter(k -> Option.isEmpty((Skill.node(k))#parent), ks);
        let xs = List.map(middleOf, tops);
        let (low, high) = (List.minimum(xs) |> Option.getWithDefault(0.0), List.maximum(xs) |> Option.getWithDefault(0.0));
        let root = (low + high) / 2.0;
        // 色のついた線を、後から重ねる
        let (lit, plain) = List.partition(isLit, ks);
        bar(false, low - 1.5, fork(), high - low + 3.0, 3.0) :: bar(false, root - 1.5, fork() - 14.0, 3.0, 14.0)
            :: List.map(k -> bar(isLit(k), middleOf(k) - 1.5, fork(), 3.0, top() - fork()), tops)
            ::: List.flatMap(line(false), plain) ::: List.flatMap(line(true), lit)
            ::: (place(root - 9.0, fork() - 22.0, Ui.panel(Surface.Track, Ui.none()) |> Ui.variant(Variant.Custom("learned")) |> Ui.padding(Gap.None) |> Ui.width(Size.Px(18.0)) |> Ui.height(Size.Px(18.0))) :: Nil)

    /// 親のスキルから伸びる線。調査の横に並ぶ対策へは、横へ伸びる。
    def line(isLit: Bool, k: Skill): List[Node] = match (Skill.node(k))#parent {
        case None => Nil
        case Some(p) =>
            let (a, b) = (corner(p), corner(k));
            let (ax, bx) = (middleOf(p) - 1.5, middleOf(k) - 1.5);
            if (a#y == b#y) bar(isLit, ax, a#y + 24.0, bx - ax, 3.0) :: Nil
            else {
                let turn = b#y - 7.0;
                bar(isLit, ax, a#y + 40.0, 3.0, turn - a#y - 40.0) :: bar(isLit, Float64.min(ax, bx), turn, Float64.abs(bx - ax) + 3.0, 3.0) :: bar(isLit, bx, turn, 3.0, 10.0) :: Nil
            }
    }

    // ---- 札 ----

    /// 枝の名前。1 段目のスキルのまんなかに置く。
    def branchName(v: Village, b: Branch): Node =
        let tops = List.filter(k -> (Skill.node(k))#branch == b and Option.isEmpty((Skill.node(k))#parent), Skill.all());
        let x = List.foldLeft((sum, k) -> sum + middleOf(k), 0.0, tops) / Int32.toFloat64(Int32.max(1, List.length(tops)));
        let isOpen = List.exists(k -> Skill.isTaught(v#site, k), tops);
        place(x - 29.0, fork() + 9.0, Ui.panel(Surface.Item, Ui.text(Role.Custom("skill"), Skill.heading(b)) |> Ui.textAlign(Ui.TextAlign.Center))
            |> Ui.variant(if (isOpen) Variant.Custom("tag") else Variant.Custom("later")) |> Ui.padding(Gap.Px(2.0)) |> Ui.width(Size.Px(58.0)) |> Ui.height(Size.Px(24.0)))

    /// 札と、右上の費用（習得したら「済」）。
    def node(words: Words.Words, s: Session, k: Skill): List[Node] =
        let at = corner(k);
        let (look, isLater) = match Village.refusalOf(k, s#village) {
            case Some(Refusal.AlreadyLearned) => (Variant.Custom("learned"), false)
            case None => (Variant.Primary, false)
            case Some(Refusal.NotTaughtHere(_)) => (Variant.Custom("later"), true)
            case Some(Refusal.NeedsSkill(_)) => (Variant.Quiet, false)
            case Some(_) => (Variant.Normal, false)
        };
        let fade = if (isLater) 0.55 else 1.0;
        let isLearned = Set.memberOf(k, s#village#known);
        let names = List.map(Ui.oneLine(Role.Custom("skill")), SkillText.shortName(words, k));
        let card = Ui.panel(Surface.Button, Ui.column(names) |> Ui.gap(Gap.None) |> Ui.align(Align.Stretch) |> Ui.textAlign(Ui.TextAlign.Center)) |> Ui.onPress(Press.Choose(k))
            |> Ui.variant(look) |> Ui.selected(k == s#chosen) |> Ui.width(Size.Px(cardSize()#x)) |> Ui.height(Size.Px(cardSize()#y)) |> Ui.padding(Gap.Px(2.0)) |> Ui.key(Ui.Key.Name("skill ${k}"));
        let cost = Ui.panel(Surface.Item, Ui.text(Role.Custom("cost"), if (isLearned) "済" else "${Skill.cost(k)}") |> Ui.textAlign(Ui.TextAlign.Center))
            |> Ui.variant(Variant.Custom("tag")) |> Ui.padding(Gap.Px(1.0)) |> Ui.width(Size.Px(22.0)) |> Ui.height(Size.Px(18.0));
        let faded = (x, y, n) -> n |> Ui.anchor(Align.Start, Align.Start) |> Ui.transform({ offset = { x = x, y = y }, rotate = 0.0, scale = 1.0, opacity = fade });
        faded(at#x, at#y, card) :: faded(at#x + cardSize()#x - 17.0, at#y - 11.0, cost) :: Nil

    // ---- 説明 ----

    def detail(words: Words.Words, s: Session): Node =
        let k = s#chosen;
        let v = s#village;
        let cages = Skill.cages(v#site, Set.insert(k, v#known)) - Skill.cages(v#site, v#known);
        let more = if (cages > 0 and k != Skill.CageTrapping) "罠が${cages}個増える。" else "";
        let says = line -> Ui.text(Role.Caption, line) |> Ui.textAlign(Ui.TextAlign.Center);
        let act = match Village.refusalOf(k, v) {
            case None => Ui.button("${Skill.cost(k)}ポイントで${SkillText.deed(words, k)}", Press.Learn(k)) |> Ui.variant(Variant.Primary)
            case Some(Refusal.AlreadyLearned) => says(SkillText.done(words, List.sumWith(p -> p#carp, v#ponds), k))
            case Some(Refusal.NeedsSkill(p)) => says("先に「${SkillText.name(p)}」を習得しましょう")
            case Some(Refusal.NotEnoughPoints(n)) => says("スキルポイントがあと${n}足りません")
            case Some(Refusal.NotTaughtHere(site)) => says("${StoryText.siteName(words, site)}から習得できます")
            case Some(Refusal.WaterBusy) => says("池干しの最中はできません。満水に戻ってからにしましょう")
        };
        let story = SkillText.evidence(words, k) |> Option.map(line -> Ui.text(Role.Caption, line)) |> Option.toList;
        let lines = Ui.column(Ui.text(Role.Custom("lead"), SkillText.name(k)) :: Ui.text(Role.Body, SkillText.effect(words, k) + more) :: story) |> Ui.gap(Gap.Px(4.0));
        Ui.panel(Surface.Item, Ui.row((lines |> Ui.width(Size.Grow(1.0))) :: (act |> Ui.width(Size.Px(210.0))) :: Nil) |> Ui.gap(Gap.Large) |> Ui.align(Align.Center))
            |> Ui.padding(Gap.Medium)
}
