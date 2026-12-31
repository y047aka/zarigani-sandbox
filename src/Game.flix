mod Game {
    use fge::{App, Resources}

    pub def app(loaded: Res.Res): App.App[Resources.With[Res.Res, World.World], {}] =
        let inks = MenuTheme.inks();
        let theme = MenuTheme.build(inks);
        App.game({
            init = Resources.of(loaded, World.initial()),
            update = Resources.system(Controls.update),
            view = Resources.view(View.frame),
            reloads = Nil
        })
            |> App.withUi({ view = Resources.read((res, w) -> MenuView.view(res, MenuView.inputOf(w))),
                            update = (press, h) -> Resources.mapWorld((_, w) -> World.press(press, w), h) })
            |> App.withUiTheme(Resources.read((_, w) -> MenuTheme.withCharts(inks, Panels.charts(w), theme)))
            |> App.withPostStack(Resources.read((res, _) -> res#post))
            |> App.withDocTable(DocRow.toDocTable(Res.docRows()))
            |> App.withAudio(ws -> Sound.cueNames({ before = ws#before#world, after = ws#after#world }))
            |> App.withSustained(Resources.read((res, w) -> Sound.sustainOf(TuneDoc.rec(res#tune), w)))
            |> App.withTouchPreset(Resources.read((_, w) -> if (World.isWalkable(w)) "" else "off"))
            |> DevHooks.attach
}
