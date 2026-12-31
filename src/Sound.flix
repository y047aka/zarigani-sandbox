/// 前後の World の差から鳴らす効果音と、いま流れている曲。
mod Sound {
    use Story.Story
    use World.{Grip, Panel, Screen, Session}
    use fge::App

    // WhyNot: 名前を project.json の sounds と別にしない（音を足したら sounds にも書く）。
    pub enum Se with Eq, Order, ToString { case Catch case Haul case Put case Open case Notice case Learn case Season case Revive }

    pub enum Bgm with Eq, ToString { case Satoyama case Pond case Winter }

    def seName(se: Se): String = match se {
        case Se.Catch  => "se_catch"
        case Se.Haul   => "se_haul"
        case Se.Put    => "se_put"
        case Se.Open   => "se_open"
        case Se.Notice => "se_notice"
        case Se.Learn  => "se_learn"
        case Se.Season => "se_season"
        case Se.Revive => "se_revive"
    }

    def bgmName(b: Bgm): String = match b {
        case Bgm.Satoyama => "bgm_satoyama"
        case Bgm.Pond     => "bgm_pond"
        case Bgm.Winter   => "bgm_winter"
    }

    pub def cuesOf(ws: { before = World.World, after = World.World }): List[Se] =
        let asked = if (not World.isAskingQuit(ws#before) and World.isAskingQuit(ws#after)) Se.Open :: Nil else Nil;
        asked ::: (match (ws#before#screen, ws#after#screen) {
            case (Screen.Play(a), Screen.Play(b)) => cuesIn(a, b)
            case (Screen.Title(a), Screen.Title(b)) => if (a#site != b#site) Se.Open :: Nil else Nil
            case (Screen.Title(_), Screen.Travel(_)) => Se.Open :: Nil
            case _ => Nil
        })

    def cuesIn(a: Session, b: Session): List[Se] =
        let on = (cond, se) -> if (cond) se :: Nil else Nil;
        let isOpening = List.length(b#panels) > List.length(a#panels) or (List.head(b#panels) != List.head(a#panels) and not List.isEmpty(b#panels));
        let isEnding = match List.head(b#panels) {
            case Some(Panel.Told(_, story)) => Story.isEnding(story)
            case _ => false
        };
        let hasLearned = Set.size(b#village#known) > Set.size(a#village#known);
        let swing = (s: Session) -> Option.map(w -> w#sinceSwing, s#village#walker) |> Option.getWithDefault(0.0);
        let fresh = (s: Session) -> List.count(p -> p#age == 0.0, s#pops);
        let released = a#grip != Grip.Free and a#grip != Grip.Stick and b#grip == Grip.Free;
        on(hasLearned, Se.Learn)
            ::: (if (isOpening and isEnding) Se.Revive :: Nil
                 else if (isOpening and List.head(b#panels) == Some(Panel.Season)) Se.Season :: Nil
                 else on(isOpening and not hasLearned, Se.Open))
            ::: on(b#count > a#count and not isOpening, Se.Notice)
            ::: (if (released) (if (fresh(b) > fresh(a)) Se.Haul else Se.Put) :: Nil
                 else on(swing(b) < swing(a) and fresh(b) > fresh(a), Se.Catch))

    pub def cueNames(ws: { before = World.World, after = World.World }): List[String] = cuesOf(ws) |> List.map(seName)

    pub def bgmOf(w: World.World): Bgm = match w#screen {
        case Screen.Play(s) => if (Cal.within(315, 65, Cal.doyOf(s#village#day))) Bgm.Winter else Bgm.Pond
        case _ => Bgm.Satoyama
    }

    /// このフレームで鳴り続けていてほしい曲。窓を読んでいる間は、少し下げる。
    pub def sustainOf(tune: TuneDoc.Rec, w: World.World): List[App.Sustain] =
        let isReading = Option.exists(s -> not List.isEmpty(s#panels), World.sessionOf(w));
        { name = bgmName(bgmOf(w)), volume = if (isReading) tune#bgmReading else tune#bgmVolume, pitch = 1.0 } :: Nil
}
