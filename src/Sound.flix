mod Sound {
    use fge::App
    pub def cueNames(_ws: { before = World.World, after = World.World }): List[String] = Nil
    pub def sustainOf(_w: World.World): List[App.Sustain] = Nil
}
