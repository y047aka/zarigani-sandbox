// WhyNot: Res から World を使わない。使う向きは World → Res だけ（lint/rules.flix の module-cycle が止める）。
mod Res {
    use Site.Site
    use fge::PostStack

    // WhyNot: 風景・動く物の形・後がけを毎コマ組み直さない。形は 1 度だけ作り、後がけは look を読み直した時だけ作る。
    /// 描く元の束。
    pub type alias Res = {
        game = GameDoc.Doc, tune = TuneDoc.Doc, ecology = EcologyDoc.Doc, keys = KeysDoc.Doc, look = LookDoc.Doc, water = WaterDoc.Doc, ground = GroundDoc.Doc, words = Words.Words,
        plants = Lazy[Plants.Built], lands = Map[Int32, Lazy[Land.Built]], figures = Figures.Set3d, waters = Waters.Built, post = PostStack.Stack
    }

    pub def defaults(): Res =
        // どの池の風景も、同じ植物を使い回す
        let plants = lazy Plants.build();
        { game = GameDoc.defaults(), tune = TuneDoc.defaults(), ecology = EcologyDoc.defaults(), keys = KeysDoc.defaults(), look = LookDoc.defaults(), water = WaterDoc.defaults(), ground = GroundDoc.defaults(), words = WordsDoc.defaults(),
          plants = plants, lands = Map#{2 => lazy Land.build(2, force plants, None), 3 => lazy Land.build(3, force plants, None)}, figures = Figures.build(), waters = Waters.build(WaterDoc.defaults()),
          post = LookDoc.postOf(LookDoc.defaults()) }

    // WhyNot: docId を別に付けない。project.json の editor.resources[] の id と同じにする。
    /// Doc の表。起動時の読み込み・保存即反映・F1・Studio の「表示中」・schema の照らしは、どれもこの 1 枚から作る。
    pub def docRows(): List[DocRow.DocRow[Res]] = List#{
        DocRow.docFileRow("game", GameDoc.file(), (d, r) -> { game = d | r }),
        DocRow.docFileRow("tune", TuneDoc.file(), (d, r) -> { tune = d | r }),
        DocRow.docFileRow("ecology", EcologyDoc.file(), (d, r) -> { ecology = d | r }),
        DocRow.docFileRow("keys", KeysDoc.file(), (d, r) -> { keys = d | r }),
        DocRow.docFileRow("look", LookDoc.file(), withLook),
        DocRow.docFileRow("water", WaterDoc.file(), withWater),
        DocRow.docFileRow("ground", GroundDoc.file(), withGround),
        DocRow.docFileRow("words", WordsDoc.file(), (d, r) -> { words = d | r })
    }

    // WhyNot: 起動の時に全部の池の風景を作らない。行かない池の分だけ、始まるのが遅れる。
    /// その池の風景。初めて呼んだ時に作る。
    pub def landOf(site: Site, res: Res): Option[Land.Built] = Map.get(Skill.stage(site), res#lands) |> Option.map(l -> force l)

    // WhyNot: defaults() で棚田の風景を作らない。すぐ後に地図を読んで作り直すので、起動で 2 度手間になる。
    /// 棚田の風景も作り直す。
    def withGround(d: GroundDoc.Doc, res: Res): Res = { ground = d, lands = Map.insert(1, lazy Land.build(1, force res#plants, Some(Ground.planOf(GroundDoc.rec(d)))), res#lands) | res }

    /// 水の材質も作り直す。
    def withWater(look: WaterDoc.Doc, res: Res): Res = { water = look, waters = Waters.painted(look, res#waters) | res }

    // WhyNot: look だけ差し替えて済ませない。後がけ（post）は look から作るので作り直す。
    def withLook(look: LookDoc.Doc, res: Res): Res = { look = look, post = LookDoc.postOf(look) | res }
}
