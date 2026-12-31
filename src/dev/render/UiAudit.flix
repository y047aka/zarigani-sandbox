/// 描き出しの全部の場面で UI を並べ、はみ出し・省略された字・小さすぎるボタンなどの間違いを集める。
mod UiAudit {
    use fge::UiCheck.UiIssue
    use fge::{Display, HeadlessLoad, ProjectLoader, Ui, UiCheck, UiFonts}

    /// 場面の名前と、そこにあった間違い。
    pub type alias Found = (String, UiIssue)

    pub def found(): List[Found] \ IO =
        let res = run { HeadlessLoad.handle(Controls.loadDocs) } with Fs.FileRead.runWithIO;
        let theme = MenuTheme.build(MenuTheme.inks());
        let fonts = run { UiFonts.loadOrBug(theme :: Nil, fontPaths()) } with Fs.FileRead.runWithIO;
        let screen = { size = World.size(), sizeClass = Display.SizeClass.Large };
        List.flatMap(name -> match Shots.worldOf(name, res) {
            case None => Nil
            case Some(w) => UiCheck.issuesOf(Ui.config(theme, fonts, screen), MenuView.view(res, MenuView.inputOf(w))) |> List.filter(isWrong) |> List.map(issue -> (name, issue))
        }, Shots.names())

    // WhyNot: 余白の狭さ（TightText）を間違いに数えない。罠の数とスキルの札は、池と表を隠さないように、わざと詰めてある。
    def isWrong(issue: UiIssue): Bool = match issue {
        case UiIssue.TightText(_) => false
        case _ => true
    }

    def fontPaths(): List[(String, String)] \ Fs.FileRead = match ProjectLoader.loadProject(".") {
        case Err(e) => bug!("UiAudit: project.json を読めない: ${e}")
        case Ok(p) => List.map(f -> (f#name, f#path), p#config#fontManifest)
    }

    // WhyNot: 見つからない時に表を消さない。表が無いと、bin/fge text-audit は「見ていない」と読む。
    /// bin/fge text-audit が読む表を書く。間違いが無ければ、見出しだけになる。
    pub def write(): Unit \ IO =
        let rows = List.map(x -> "${fst(x)}\t${line(snd(x))}\t", found());
        run {
            discard Fs.FileWrite.mkDirs("debug");
            match Fs.FileWrite.write({ str = List.join("\n", "shot\tkind\texcess\ttext\tother" :: rows) + "\n" }, "debug/ui-overflow.tsv") {
                case Ok(_) => ()
                case Err(e) => bug!("UiAudit: debug/ui-overflow.tsv を書けない: ${e}")
            }
        } with Fs.FileWrite.runWithIO

    /// 種類・はみ出した量・部品の名前か字。
    def line(issue: UiIssue): String = match issue {
        case UiIssue.Overflow(key, axis, n) => "Overflow\t${n}\t${key} ${axis}"
        case UiIssue.Truncated(s) => "Truncated\t0\t${s}"
        case UiIssue.TouchesFrame(s) => "TouchesFrame\t0\t${s}"
        case UiIssue.Shrunk(s, _) => "Shrunk\t0\t${s}"
        case UiIssue.MissingGlyph(_, s) => "MissingGlyph\t0\t${s}"
        case other => "Other\t0\t${other}"
    }
}
