/// 池の盤を、3D の場面のどこに置くか。高さ・カメラ・画面の点から盤への読み替えもここで決める。
mod Stage {
    use Site.Site
    use fge::{Camera3d, Num, Ray3d, Vec2, Vec3}

    /// x は盤の 11.5 列め、z は盤の 7 行めが来る所。lift は満水の水面の高さ。
    pub type alias Plot = { site = Site, x = Float64, z = Float64, lift = Float64 }

    /// 深さ 1 m を、場面のどれだけの高さに見せるか。
    pub def steep(): Float64 = 1.5

    pub def plotOf(site: Site): Plot = match site {
        case Site.Fringe => { site = site, x = -7.5, z = 18.5, lift = 1.3 }
        case _ => { site = site, x = 0.0, z = 0.0, lift = 0.0 }
    }

    pub def toWorld(p: Plot, at: Vec2.Vec2, y: Float64): Vec3.Vec3 =
        Vec3.v3(p#x + at#x - 11.5, p#lift + y, p#z + 7.0 - at#y)

    pub def toBoard(p: Plot, w: Vec3.Vec3): Vec2.Vec2 = { x = w#x - p#x + 11.5, y = p#z + 7.0 - w#z }

    pub def waterHeight(drawdown: Float64): Float64 = -0.02 - drawdown * steep()

    def ease(t: Float64): Float64 = let x = Num.clamp01(t); x * x * (3.0 - 2.0 * x)

    def bumps(x: Float64, y: Float64): Float64 =
        0.5 * Num.sin(0.55 * x + 1.3) * Num.cos(0.48 * y + 0.4) + 0.3 * Num.sin(1.1 * x - 0.7 * y) + 0.2 * Num.cos(0.9 * y + 1.7 * x)

    /// 池の両わきの斜面。岸から gap 離れた所で登り始め、span かけて high まで登る。
    type alias Slope = { gap = Float64, span = Float64, high = Float64 }

    // WhyNot: 棚田の池の山はここで作らない。地図（Ground）が作る。
    /// 画面の奥の岸では、斜面がすぐそばまで迫る。手前の岸では、林道を挟んで、低くなだらかに登る。
    def slopeOf(site: Site, near: Float64): Slope =
        // WhyNot: 奥の山を 25 度より急にしない。草の模様が縦に伸びて見える。
        let (span, far, low) = match site { case Site.Terrace => (10.0, 0.0, 0.0) case Site.Valley => (13.0, 3.9, 3.3) case _ => (11.0, 3.3, 2.4) };
        { gap = Num.lerp(0.5, roadEnd() + 0.5, near), span = Num.lerp(span, 12.0, near), high = Num.lerp(far, low, near) }

    /// 手前の岸の林道は、岸から 1.1〜2.2 マスの所を通る。
    pub def roadStart(): Float64 = 1.1
    pub def roadEnd(): Float64 = 2.2

    // ---- 池へ注ぐ流れ ----

    // WhyNot: 棚田の池の流れはここに書かない。地図（Ground）が持つ。里はずれの下の池は、上の池からの水路だけが注ぐ。
    // WhyNot: 流れを山の方へ曲げない。池の谷の向きのまま延ばさないと、水が山を回り込んで見える。
    /// 流れの真ん中を、池の上流の端から山へたどる点（盤の座標）。
    def streamOf(site: Site): List[Vec2.Vec2] =
        let b = (x, y) -> ({ x = x, y = y }: Vec2.Vec2);
        match site {
            case Site.Valley => b(17.0, -8.4) :: b(18.4, -11.5) :: b(20.8, -14.5) :: b(22.0, -18.0) :: b(24.4, -22.0) :: b(26.0, -27.0) :: Nil
            case Site.Fringe => b(8.4, 1.6) :: b(7.2, -1.5) :: b(5.0, -4.8) :: b(3.9, -8.5) :: b(1.4, -12.5) :: b(-1.0, -18.0) :: b(-4.0, -25.0) :: Nil
            case _ => Nil
        }

    /// 流れの幅の半分（マス）。
    def streamHalf(): Float64 = 0.8

    // WhyNot: 満水の水ぎわで終わらせない。水を抜いた池では、流れが途中で切れて見える。
    /// 流れの真ん中を、上流から下流へ 4 分の 1 マスずつ。角は丸め、池の底まで続ける。流れの無い池では空。
    pub def courseOf(site: Site): List[Vec2.Vec2] =
        match streamOf(site) {
            case mouth :: rest => match List.last(rest) {
                case Some(top) => List.range(0, Num.floorInt(4.0 * (mouth#y + 5.0 - top#y))) |> List.map(i -> { let y = top#y + 0.25 * Int32.toFloat64(i); { x = Num.lerp(streamX(site, y), Site.axisAt(site, y), Num.clamp01((y - mouth#y) / 2.0)), y = y } })
                case None => Nil
            }
            case Nil => Nil
        }

    /// 流れの真ん中が、その行で通る x。前後の行とならして、折れ目を見せない。
    def streamX(site: Site, y: Float64): Float64 =
        let points = streamOf(site);
        let legs = List.zip(points, List.drop(1, points));
        let first = List.head(points) |> Option.map(p -> p#x) |> Option.getWithDefault(0.0);
        let raw = v -> List.foldLeft((x, leg) -> { let (a, b) = leg; if (v > a#y) x else Num.lerp(a#x, b#x, Num.clamp01((a#y - v) / (a#y - b#y))) }, first, legs);
        0.2 * (raw(y - 1.4) + raw(y - 0.7) + raw(y) + raw(y + 0.7) + raw(y + 1.4))

    /// 流れの岸からの距離。流れの中では負。
    def offStream(site: Site, at: Vec2.Vec2): Float64 = match streamOf(site) {
        case Nil => 99.0
        case mouth :: _ =>
            let y = Float64.min(at#y, mouth#y);
            // 斜めに流れる所で太くならないよう、傾きで割る
            let lean = (streamX(site, y - 0.5) - streamX(site, y + 0.5));
            let aside = (at#x - streamX(site, y)) / Num.sqrt(1.0 + lean * lean);
            Num.sqrt(aside * aside + (at#y - y) * (at#y - y)) - streamHalf()
    }

    // WhyNot: 池の岸のように段を付けない。地面の網目より細かい段は、水ぎわがギザギザに見える。
    /// 流れの断面。底から岸へ、なだらかにつなぐ。
    def channelAt(away: Float64): Float64 = Num.lerp(-0.34, 0.34, ease((away + 0.75) / 1.5))

    /// 池の形（0）から流れの形（1）へ移る割合。
    pub def streamShare(site: Site, at: Vec2.Vec2): Float64 = match streamOf(site) {
        case Nil => 0.0
        case mouth :: _ => ease((mouth#y - 0.6 - at#y) / 1.6)
    }

    /// 流れに沿って、山の方へ谷底が登る高さ。
    def climbAt(site: Site, at: Vec2.Vec2): Float64 = match streamOf(site) {
        case Nil => 0.0
        case mouth :: _ => 0.13 * Num.clamp(0.0, 16.0, mouth#y - 1.4 - at#y)
    }

    /// 画面の手前の岸か。谷すじを境に、奥の 0 から手前の 1 へなめらかに変わる。
    pub def nearAt(site: Site, at: Vec2.Vec2): Float64 =
        let side = if (Num.sin(eyeOf(site)#yaw) < 0.0) 1.0 else -1.0;
        let axis = match streamOf(site) {
            case mouth :: _ if at#y < mouth#y => streamX(site, at#y)
            case _ => Site.axisAt(site, at#y)
        };
        ease(0.5 + 0.35 * side * (at#x - axis))

    /// 堤の上面の高さ。
    def damHeight(): Float64 = 0.5

    /// 谷の底の端からの距離（マス）。池と流れの中と田んぼの中では負。堤より下では、谷が下流へ広がる。
    pub def awayAt(site: Site, at: Vec2.Vec2): Float64 =
        let near = {
            let (pond, stream) = (Site.offshore(site, at#x, Float64.min(at#y, 13.4)), offStream(site, at));
            // 流れ込みの付け根は、角を立てずにつなぐ
            let h = Float64.max(0.0, 1.0 - Float64.abs(pond - stream));
            Float64.min(pond, stream) - 0.25 * h * h
        };
        if (at#y <= 13.4) near
        else Num.lerp(near, Float64.abs(at#x - 11.5) - Site.damHalf(site) + 0.7 - 0.5 * (at#y - 13.4), ease((at#y - 13.4) / 1.5))

    /// 盤の上の点の、地面の高さ（満水の水面から）。
    pub def groundAt(site: Site, at: Vec2.Vec2): Float64 =
        let (x, y) = (at#x, at#y);
        let away = awayAt(site, at);
        let l = slopeOf(site, nearAt(site, at));
        let hill = Float64.max(0.0, ease((away - l#gap) / l#span) * l#high * (0.85 + 0.3 * bumps(x * 0.6, y * 0.6)));
        let bank = 0.12 + 0.3 * ease(away / 1.4) + 0.05 * bumps(x * 2.0, y * 2.0);
        // 堤：内側は急な坂、上は平ら、外側は田んぼへ下りる。両わきは谷の斜面に突き当たる
        let floor = if (y < 13.8) {
            let basin = if (away < 0.0) 0.0 - Float64.max(0.05, Site.depthBy(site, away, Float64.min(y, 13.4))) * steep() else bank;
            if (y <= 13.3) Num.lerp(basin, channelAt(away), streamShare(site, at)) else Num.lerp(basin, damHeight(), (y - 13.3) / 0.5)
        } else if (y < 14.8) damHeight()
        else {
            let tier = Num.clamp(0.0, 4.0, (y - 15.9) / 2.4);
            // 田んぼは 1 枚ずつ段にする。わきの山すそには段を延ばさない
            let field = -0.9 - 0.45 * Num.lerp(Float64.floor(tier), Float64.max(0.0, tier - 0.5), Num.clamp01(away));
            // WhyNot: どの段のわきも同じ幅で登らせない。低い段ほど急になり、草の模様が伸びる。
            let side = 4.0 * (damHeight() - field);
            Num.lerp(damHeight(), Num.lerp(field, damHeight(), ease(away / side)), ease(y - 14.8))
        };
        floor + hill + climbAt(site, at)

    pub def isPaddy(site: Site, at: Vec2.Vec2): Bool =
        at#y > 15.9 and site != Site.Fringe and Num.fract((at#y - 15.9) / 2.4) > 0.16 and Num.fract((at#x + 0.4) / 5.2) > 0.06 and awayAt(site, at) < -0.3

    // ---- 目 ----

    pub type alias Eye = { target = Vec3.Vec3, distance = Float64, pitch = Float64, yaw = Float64 }

    pub def eyeOf(site: Site): Eye = eyeAt(Skill.stage(site))

    def eyeAt(stage: Int32): Eye = match stage {
        // WhyNot: 堤の正面から見ない。堤の内側が死角になる。谷を渡して横から見ると、細長い池が画面の横いっぱいに収まる。
        case 1 => { target = Vec3.v3(0.2, 0.2, -0.6), distance = 21.5, pitch = 0.74, yaw = 1.8 }
        // ほかの 2 つと反対の岸から見て、堤を左奥、流れ込みを右手前に置く。
        case 2 => { target = Vec3.v3(1.7, 0.0, 4.2), distance = 39.0, pitch = 0.80, yaw = -2.0 }
        // 上の池を左手前、下の池を右奥に置く。水は左から右へ下る。
        case _ => { target = Vec3.v3(-2.0, 0.0, 7.8), distance = 52.0, pitch = 0.84, yaw = 1.85 }
    }

    // WhyNot: どの池も同じ方位から照らさない。日光へ向かって見る池では、水面いっぱいに照り返しが出る。
    /// 日光の方位を、その池でどれだけ回すか（度）。
    pub def sunTurn(site: Site): Float64 = if (Skill.stage(site) == 2) 130.0 else 0.0

    /// 点 (x, z) が、画面の真ん中からどれだけ右（1 つ目）と奥（2 つ目）にあるか。
    pub def seenFrom(stage: Int32, x: Float64, z: Float64): (Float64, Float64) =
        let e = eyeAt(stage);
        let (dx, dz) = (x - e#target#x, z - e#target#z);
        (dx * Num.cos(e#yaw) - dz * Num.sin(e#yaw), dx * Num.sin(e#yaw) + dz * Num.cos(e#yaw))

    // WhyNot: 遊ぶ時の画面だけで決めない。表紙は低い所から首を振るので、いちばん広く映る。
    /// 真ん中から右へ aside・奥へ beyond の所が、表紙・道中・遊ぶ間のどこかで画面に入るか。木を植える広さを決めるのに使う。
    pub def isInView(stage: Int32, aside: Float64, beyond: Float64): Bool =
        let d = eyeAt(stage)#distance;
        let ahead = beyond + 0.96 * d;
        beyond > -3.0 - 0.51 * d and Float64.abs(aside) < 4.0 + 0.5 * (0.84 * ahead + 0.28 * d) + 0.28 * ahead

    /// 点 (x, z) から、見ている向きへ d だけ進んだ所。
    pub def beyond(stage: Int32, d: Float64, x: Float64, z: Float64): (Float64, Float64) =
        let yaw = eyeAt(stage)#yaw;
        (x + d * Num.sin(yaw), z + d * Num.cos(yaw))

    /// 画面の向き（右が x、下が y）を、その池の盤の向きへ直す。
    pub def wayOn(site: Site, way: Vec2.Vec2): Vec2.Vec2 =
        let yaw = eyeOf(site)#yaw;
        { x = way#x * Num.cos(yaw) - way#y * Num.sin(yaw), y = way#x * Num.sin(yaw) + way#y * Num.cos(yaw) }

    /// 画面の手前へ d だけずらした目。映る物は上へ動く。
    pub def lowered(d: Float64, e: Eye): Eye =
        { target = Vec3.v3(e#target#x - d * Num.sin(e#yaw), e#target#y, e#target#z - d * Num.cos(e#yaw)) | e }

    /// 注目する点 focus へ、zoom（0〜1）だけ寄る。
    pub def closer(focus: Vec3.Vec3, zoom: Float64, e: Eye): Eye =
        { target = Vec3.v3(Num.lerp(e#target#x, focus#x, zoom), Num.lerp(e#target#y, focus#y, zoom), Num.lerp(e#target#z, focus#z, zoom)),
          distance = Num.lerp(e#distance, 11.0, zoom), pitch = Num.lerp(e#pitch, 0.62, zoom) | e }

    def fov(): Float64 = 0.55

    pub def cameraOf(e: Eye): Camera3d.Camera3d =
        let flat = e#distance * Num.cos(e#pitch);
        let eye = Vec3.v3(e#target#x - flat * Num.sin(e#yaw), e#target#y + e#distance * Num.sin(e#pitch), e#target#z - flat * Num.cos(e#yaw));
        Camera3d.camera(eye, e#yaw, e#pitch, fov())

    /// 画面の点が指す、水面（満水の高さ）の上の盤の点。
    pub def pointAt(p: Plot, cam: Camera3d.Camera3d, size: Vec2.Vec2, cursor: Vec2.Vec2): Option[Vec2.Vec2] =
        Ray3d.hitPlane(Camera3d.screenPointToRay(cam, size, cursor), 200.0, Vec3.v3(0.0, p#lift, 0.0), Vec3.v3(0.0, 1.0, 0.0)) |> Option.map(h -> toBoard(p, h#point))
}
