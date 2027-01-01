/// 池の盤を、3D の場面のどこに置くか。高さ・カメラ・画面の点から盤への読み替えもここで決める。
mod Stage {
    use Site.Site
    use fge::{Camera3d, Num, Ray3d, Vec2, Vec3}

    /// x は盤の 11.5 列め、z は盤の 7 行めが来る所。lift は満水の水面の高さ。
    pub type alias Plot = { site = Site, x = Float64, z = Float64, lift = Float64 }

    /// 深さ 1 m を、場面のどれだけの高さに見せるか。
    pub def steep(): Float64 = 1.5

    pub def plotOf(site: Site): Plot = match site {
        case Site.Fringe => { site = site, x = -1.5, z = 17.5, lift = 1.3 }
        case _ => { site = site, x = 0.0, z = 0.0, lift = 0.0 }
    }

    pub def toWorld(p: Plot, at: Vec2.Vec2, y: Float64): Vec3.Vec3 =
        Vec3.v3(p#x + at#x - 11.5, p#lift + y, p#z + 7.0 - at#y)

    pub def toBoard(p: Plot, w: Vec3.Vec3): Vec2.Vec2 = { x = w#x - p#x + 11.5, y = p#z + 7.0 - w#z }

    pub def waterHeight(drawdown: Float64): Float64 = -0.02 - drawdown * steep()

    def ease(t: Float64): Float64 = let x = Num.clamp01(t); x * x * (3.0 - 2.0 * x)

    def bumps(x: Float64, y: Float64): Float64 =
        0.5 * Num.sin(0.55 * x + 1.3) * Num.cos(0.48 * y + 0.4) + 0.3 * Num.sin(1.1 * x - 0.7 * y) + 0.2 * Num.cos(0.9 * y + 1.7 * x)

    /// 山の高さ。棚田の池の山は、地図（Ground）が作る。
    def hillOf(site: Site): Float64 = match site {
        case Site.Terrace => 0.0
        case Site.Valley => 6.5
        case Site.Fringe => 1.6
        case Site.Lake => 1.5
    }

    /// 堤の上面の高さ。
    def damHeight(): Float64 = 0.5

    /// 盤の上の点の、地面の高さ（満水の水面から）。
    pub def groundAt(site: Site, at: Vec2.Vec2): Float64 =
        let (x, y) = (at#x, at#y);
        let r = Site.radiusAt(site, x, Float64.min(y, 13.4));
        let depth = Site.depthAt(site, x, Float64.min(y, 13.4));
        let away = (r - 1.0) * (if (site == Site.Terrace) 4.5 else if (site == Site.Fringe) 6.3 else 11.0);
        let hill = ease((away - 1.0) / 9.0) * hillOf(site) * (0.85 + 0.3 * bumps(x * 0.6, y * 0.6));
        let bank = 0.12 + 0.3 * ease(away / 1.4) + 0.05 * bumps(x * 2.0, y * 2.0) + Float64.max(0.0, hill);
        let basin = if (r < 1.0) 0.0 - Float64.max(0.05, depth) * steep() else bank;
        // 堤：内側は急な坂、上は平ら、外側は田んぼへ下りる
        if (y <= 13.3) basin
        else {
            let crest = damHeight() + Float64.max(0.0, hill) * 0.5;
            if (y < 13.8) Num.lerp(basin, crest, (y - 13.3) / 0.5)
            else if (y < 14.8) crest
            else {
                let field = -0.9 - 0.45 * Float64.floor(Num.clamp(0.0, 4.0, (y - 15.9) / 2.4)) + Float64.max(0.0, hill) * 0.35;
                // 棚田の池の堤は、両わきの山すそで終わる
                let wing = if (site == Site.Terrace) ease((Float64.abs(x - 11.5) - 5.6) / 3.0) else 0.0;
                Num.lerp(crest, Num.lerp(field, crest, wing), ease((y - 14.8) / 1.0))
            }
        }

    pub def isPaddy(site: Site, at: Vec2.Vec2): Bool =
        at#y > 15.9 and Float64.abs(at#x - 11.5) < 13.0 and site != Site.Fringe and Num.fract((at#y - 15.9) / 2.4) > 0.16 and Num.fract((at#x + 0.4) / 5.2) > 0.06

    // ---- 目 ----

    pub type alias Eye = { target = Vec3.Vec3, distance = Float64, pitch = Float64, yaw = Float64 }

    pub def eyeOf(site: Site): Eye = eyeAt(Skill.stage(site))

    def eyeAt(stage: Int32): Eye = match stage {
        // WhyNot: 堤の正面から見ない。堤の内側が死角になる。横の斜面から谷を渡して見ると、右に堤、左に上流が来る。
        case 1 => { target = Vec3.v3(0.0, 0.2, -3.6), distance = 20.0, pitch = 0.74, yaw = 1.9 }
        // 谷の奥から見下ろす。堤が奥に来て、その先の田んぼが左奥へ開ける。
        case 2 => { target = Vec3.v3(-0.3, 0.0, 0.3), distance = 33.5, pitch = 0.72, yaw = -2.75 }
        // 真横から見て、上の池を左、下の池を右に並べる。水は左から右へ下り、田んぼが右へ開ける。
        case _ => { target = Vec3.v3(1.0, 0.0, 6.9), distance = 44.5, pitch = 0.80, yaw = 2.05 }
    }

    // WhyNot: どの池も同じ方位から照らさない。日光へ向かって見る池では、水面いっぱいに照り返しが出る。
    /// 日光の方位を、その池でどれだけ回すか（度）。
    pub def sunTurn(site: Site): Float64 = if (Skill.stage(site) == 2) 130.0 else 0.0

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
