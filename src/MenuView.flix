/// 画面の UI をまとめる。選び・決定・戻るはキー・マウスのどちらでもエンジンが受ける。
mod MenuView {
    use World.Screen
    use fge::{Camera3d, Ui}

    pub type alias In = { screen = Screen, isAskingQuit = Bool, camera = Camera3d.Camera3d }

    pub def inputOf(w: World.World): In = { screen = w#screen, isAskingQuit = World.isAskingQuit(w), camera = World.cameraOf(w) }

    pub def view(res: Res.Res, w: In): Ui.Node[World.Press] =
        let g = GameDoc.rec(res#game);
        let words = res#words;
        // WhyNot: 池の上の札を、余白のある層に入れない。場面の点から決めた位置が、余白のぶんずれる。
        let labels = match w#screen {
            case Screen.Play(s) => Hud.overPond(words, { session = s, camera = w#camera })
            case _ => Nil
        };
        let nodes = match w#screen {
            case Screen.Title(v) => TitleView.title(words, v#site, g)
            case Screen.Travel(t) => TitleView.travel(words, t, g)
            case Screen.Play(s) => Hud.view(words, { session = s, camera = w#camera }) ::: (List.head(s#panels) |> Option.map(p -> Panels.view(words, p, s)) |> Option.toList)
        };
        let quit = if (w#isAskingQuit) Panels.askQuit(g) :: Nil else Nil;
        Ui.stack((Ui.stack(labels) |> Ui.fill) :: (Ui.stack(nodes ::: quit) |> Ui.padding(Ui.Gap.Px(Hud.margin())) |> Ui.fill) :: Nil) |> Ui.fill
}
