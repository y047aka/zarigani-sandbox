mod SceneRender {
    use fge::{Color, HeadlessLoad, Resources, Scene3d, ShotOut}

    pub def one(): Unit \ IO = ShotOut.oneMain(spec())

    // WhyNot: 描いた後に表を書かない。allMain は、描き終えるとプログラムごと終わる。
    pub def all(): Unit \ IO =
        UiAudit.write();
        ShotOut.allMain(spec())

    /// 生成した PNG のパス列を返す（POST /render もこれを呼ぶ）。
    pub def allShots(): List[String] \ IO = ShotOut.writeAll(spec())

    /// ブラウザ版のシェーダーの記録（web/shader-variants.json）が覆うべき 3D の場面: 全部の描き出しの場面の 3D の場面（test/TestShaderVariants が読む）。
    pub def shaderScenes(): List[Scene3d.Scene3dCmd] \ IO =
        let res = run { HeadlessLoad.handle(Controls.loadDocs) } with Fs.FileRead.runWithIO;
        // WhyNot: 普通の画質だけを集めない。スマホの軽い画質は水の映り込みなしで描き、その分のシェーダーが無いと水が白い板になる。
        let light = { waters = { materials = Vector.map(Scene3d.withReflections(Scene3d.Reflections.EnvironmentMap), res#waters#materials) | res#waters } | res };
        List.flatMap(r -> Shots.names() |> List.filterMap(name -> Shots.worldOf(name, r)) |> List.map(w -> SceneView.sceneOf(View.sceneInOf(r, w))), res :: light :: Nil)

    // WhyNot: 地の色を project.json の clearColor（空色）にしない — 3D の場面が全面を覆うので画素は同じだが、PNG の鍵が変わり全場面を描き直す。
    def spec(): ShotOut.Spec[Resources.With[Res.Res, World.World]] =
        { loadApp = () -> Game.app(HeadlessLoad.handle(Controls.loadDocs)), scale = 2, cfg = c -> { background = Color.rgb(0.0, 0.0, 0.0) | c } }
}
