mod Controls {
    use World.{Command, Mouse}
    use fge::{App, GameEngine, Vec2}

    // WhyNot: Esc を割り当ての Doc に載せない。OS の決まりに合わせた固定のキー。
    // WhyNot: 決定をここで読まない。画面の UI（MenuView）が受けて World.press へ渡す。ここへ届くクリックは、部品の無い所を押した分だけ。
    /// 毎フレームのシステム（入力を World.step へ渡す入口）。
    pub def update(frame: App.Frame, res: Res.Res, w: World.World): World.World =
        World.step(inputOf(frame, KeysDoc.rec(res#keys), World.screenName(w) == "Title"), frame#dt, w)
            |> next -> if (World.screenName(w) == "Title" and App.justPressed(GameEngine.Key.Escape, frame)) World.askQuit(next) else next

    def inputOf(frame: App.Frame, k: KeysDoc.Rec, onTitle: Bool): World.Input =
        let held = ks -> List.exists(key -> App.isDown(key, frame), ks);
        let hit = ks -> List.exists(key -> App.justPressed(key, frame), ks);
        let axis = (minus, plus) -> (if (plus) 1.0 else 0.0) - (if (minus) 1.0 else 0.0);
        let when = (cond, c) -> if (cond) c :: Nil else Nil;
        let mouse = if (not frame#mouseDown) Mouse.Up else if (not List.isEmpty(frame#uiUnderCursor)) Mouse.HeldOverUi else if (frame#mouseClicked) Mouse.Clicked else Mouse.Held;
        let keyed = { x = axis(held(k#left), held(k#right)), y = axis(held(k#up), held(k#down)) };
        let padded = if (frame#mouseDown) WalkPad.wayUnder(frame#uiUnderCursor) else Vec2.zero();
        { way = if (keyed#x == 0.0 and keyed#y == 0.0) padded else keyed,
          cursor = frame#cursor, mouse = mouse, wheel = frame#wheel,
          commands = when(hit(k#menu) or (App.justPressed(GameEngine.Key.Escape, frame) and not onTitle), Command.ToggleMenu)
              ::: when(hit(k#skills), Command.OpenSkills) ::: when(hit(k#layer), Command.NextLayer) ::: when(hit(k#speed), Command.ToggleSpeed) }

    pub def loadDocs(): Res.Res \ Fs.FileRead = DocRow.loadAll(Res.docRows(), Res.defaults())
}
