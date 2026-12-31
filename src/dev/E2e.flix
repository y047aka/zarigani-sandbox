mod E2e {
    use fge::{Flow, HeadlessLoad, InputMap, Num, Resources}
    use fge::GameEngine.Key

    pub def play(): Unit \ IO =
        run { Flow.Cli.main(Game.app(HeadlessLoad.handle(Controls.loadDocs))) } with Fs.FileRead.runWithIO with Fs.FileWrite.runWithIO

    pub def vocab(): Unit \ IO =
        run { Flow.Cli.writeVocabOf(Game.app(HeadlessLoad.handle(Controls.loadDocs))) } with Fs.FileRead.runWithIO with Fs.FileWrite.runWithIO

    // WhyNot: player.keys.json の既定と別のキーにしない（表の先頭のキーを押す）。
    def roles(): InputMap.Table[String] =
        (Key.W, "up") :: (Key.S, "down") :: (Key.A, "left") :: (Key.D, "right") :: (Key.M, "menu") :: (Key.K, "skills") ::
        (Key.L, "layer") :: (Key.Enter, "confirm") :: (Key.Escape, "cancel") :: (Key.Tab, "next") :: Nil

    def ask(f: World.Session -> a, none: a, w: World.World): a = World.sessionOf(w) |> Option.map(f) |> Option.getWithDefault(none)

    /// flow の表: 役と問い。
    pub def table(): Flow.Table[Resources.With[Res.Res, World.World]] =
        let num = (name, doc, f) -> { name = name, doc = doc, read = Flow.Probe.Num(Resources.read((_, w) -> f(w))) };
        let text = (name, doc, f) -> { name = name, doc = doc, read = Flow.Probe.Text(Resources.read((_, w) -> f(w))) };
        { roles = _ -> roles(),
          probes =
              text("screen", "今の画面（Title・Travel・Play）", World.screenName) ::
              text("site", "手入れしている池", w -> "${(World.villageOf(w))#site}") ::
              text("panel", "開いている窓があるか", w -> ask(s -> if (List.isEmpty(s#panels)) "no" else "yes", "no", w)) ::
              text("quit", "終了の確認（Playing・Asking・Confirmed）", w -> "${w#quit}") ::
              num("day", "始めてからの日数", w -> ask(s -> Int32.toFloat64(s#village#day), -1.0, w)) ::
              text("layer", "池に重ねている情報", w -> ask(s -> "${s#layer}", "none", w)) ::
              text("choosing", "情報の一覧を開いているか", w -> ask(s -> if (s#isChoosingLayer) "yes" else "no", "no", w)) ::
              text("value", "指しているマスの値", w -> ask(s -> Option.flatMap(x -> Layers.valueAt(s#layer, fst(x), snd(x), s#village), s#aim) |> Option.getWithDefault("none"), "none", w)) ::
              num("ago", "レポートで見ているのが何季節前か", w -> ask(s -> Int32.toFloat64(s#desk#ago), -1.0, w)) ::
              text("peek", "押したグラフの棒", w -> ask(s -> s#desk#peek |> Option.map(x -> "${fst(x)}-${snd(x)}") |> Option.getWithDefault("none"), "none", w)) ::
              num("caught", "捕まえた数", w -> ask(s -> Village.caught(s#village), 0.0, w)) ::
              num("x", "自分の人物の列", w -> ask(s -> Option.map(me -> me#at#x, s#village#walker) |> Option.getWithDefault(-1.0), -1.0, w)) ::
              num("y", "自分の人物の行", w -> ask(s -> Option.map(me -> me#at#y, s#village#walker) |> Option.getWithDefault(-1.0), -1.0, w)) :: Nil
          | Flow.emptyTable() }

    // WhyNot: 時刻など進行に効かない欄を入れない。記録の再生が比べる指紋がぶれる。
    pub def fingerprint(_res: Res.Res, w: World.World): String =
        ask(s -> "${s#village#site} day=${s#village#day} caught=${Num.roundInt(Village.caught(s#village))} points=${Village.pointsLeft(s#village)}", World.screenName(w), w) + "|quit=${w#quit}"
}
