// WhyNot: 字や窓を frame に入れない。frame は後がけ（App.withPostStack）を通るので、画面の UI は MenuView・HudView に分ける。
mod View {
    use World.Grip
    use fge::{App, Render, Vec2}

    pub def sceneInOf(res: Res.Res, w: World.World): SceneView.In =
        let v = World.villageOf(w);
        let session = World.sessionOf(w);
        { t = w#t, village = v, folk = Option.map(s -> s#folk, session) |> Option.getWithDefault(Nil),
          lifted = Option.map(liftedOf, session) |> Option.getWithDefault({ trap = None, plot = None }),
          aim = Option.flatMap(s -> s#aim, session), ripples = Option.map(s -> s#ripples, session) |> Option.getWithDefault(Nil), tint = Option.flatMap(s -> Layers.colorOf(s#layer, v), session),
          eye = World.eyeOf(w), look = LookDoc.rec(res#look), tune = TuneDoc.rec(res#tune), land = Res.landOf(v#site, res), figures = res#figures, waters = res#waters }

    def liftedOf(s: World.Session): SceneView.Lifted = match (s#grip, s#pointer) {
        case (Grip.Trap(i, k), Some((j, at))) if i == j => { trap = Some((i, k, at)), plot = None }
        case (Grip.Fence(i), _) => { trap = None, plot = Option.map(plot -> (i, plot), World.fenceDest(i, s)) }
        case _ => { trap = None, plot = None }
    }

    /// 3D の場面。
    pub def frame(_ctx: App.ViewCtx, res: Res.Res, w: World.World): List[Render.PlacedItem] =
        Render.scene3d(Vec2.zero(), SceneView.sceneOf(sceneInOf(res, w))) :: Nil
}
