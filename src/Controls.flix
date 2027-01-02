mod Controls {
    use World.{Command, Mouse}
    use fge::{App, GameEngine, Ui, Vec2}

    // WhyNot: Esc を割り当ての Doc に載せない。OS の決まりに合わせた固定のキー。
    // WhyNot: 決定をここで読まない。画面の UI（MenuView）が受けて World.press へ渡す。ここへ届くクリックは、部品の無い所を押した分だけ。
    /// 毎フレームのシステム（入力を World.step へ渡す入口）。
    pub def update(frame: App.Frame, res: Res.Res, w: World.World): World.World =
        World.step(inputOf(frame, res, World.screenName(w) == "Title"), frame#dt, w)
            |> next -> if (World.screenName(w) == "Title" and App.justPressed(GameEngine.Key.Escape, frame)) World.askQuit(next) else next

    def inputOf(frame: App.Frame, res: Res.Res, onTitle: Bool): World.Input =
        let k = KeysDoc.rec(res#keys);
        let held = ks -> List.exists(key -> App.isDown(key, frame), ks);
        let hit = ks -> List.exists(key -> App.justPressed(key, frame), ks);
        let axis = (minus, plus) -> (if (plus) 1.0 else 0.0) - (if (minus) 1.0 else 0.0);
        let when = (cond, c) -> if (cond) c :: Nil else Nil;
        // WhyNot: スティックを mouseClicked で見分けない。部品の上で押したクリックは、ここへ届かない。
        let mouse = if (not frame#mouseDown) Mouse.Up else if (List.memberOf(WalkPad.key(), frame#uiUnderCursor)) Mouse.OnStick
            else if (frame#mouseClicked and List.isEmpty(frame#uiUnderCursor)) Mouse.Clicked else Mouse.Held;
        let keyed = { x = axis(held(k#left), held(k#right)), y = axis(held(k#up), held(k#down)) };
        { way = if (Vec2.isZeroApprox(keyed)) WalkPad.ofStick(frame#leftStick) else keyed,
          cursor = frame#cursor, mouse = mouse, isOnUi = List.exists(isPart, frame#uiUnderCursor), wheel = frame#wheel, tune = TuneDoc.rec(res#tune), ecology = res#ecology,
          commands = when(hit(k#menu) or (App.justPressed(GameEngine.Key.Escape, frame) and not onTitle), Command.ToggleMenu)
              ::: when(hit(k#skills), Command.OpenSkills) ::: when(hit(k#layer), Command.ToggleLayers) }

    // WhyNot: 鍵のある物をすべて部品と見ない。池の上の小さな札（罠の数など）まで入り、札のあるマスの値が読めなくなる。
    /// 窓や名札のように、後ろの池を指した事にしない部品か。
    def isPart(k: Ui.Key): Bool = match k {
        case Ui.Key.Name(_) => true
        case Ui.Key.Item(name, _) => name == "plate"
    }

    pub def loadDocs(): Res.Res \ Fs.FileRead = DocRow.loadAll(Res.docRows(), Res.defaults())
}
