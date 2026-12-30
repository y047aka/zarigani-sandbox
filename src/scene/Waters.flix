/// 池の水面の形と材質。濁りの段ごとの材質を、読み込みの時に作っておく。
mod Waters {
    use Site.Site
    use fge::{Color, Mesh3d, Num, Scene3d, Texture3d, Vec3, Water3d}

    pub type alias Built = { ripple = List[Texture3d.Texture3d], materials = Vector[Scene3d.Material3d], sheets = Map[Site, Mesh3d.Mesh3d] }

    def levels(): Int32 = 12

    pub def build(): Built =
        let ripple = rippleMap();
        let name = List.head(ripple) |> Option.map(Texture3d.name) |> Option.getWithDefault((Water3d.defaults())#normalTexture);
        { ripple = ripple, materials = Vector.init(i -> materialOf(name, Int32.toFloat64(i) / Int32.toFloat64(levels() - 1)), levels()),
          sheets = Map#{Site.Terrace => sheet(Site.Terrace, 6.0, 17.0, 7.6), Site.Valley => sheet(Site.Valley, -1.0, 24.0, -0.8),
                        Site.Fringe => sheet(Site.Fringe, 4.6, 18.4, 6.4), Site.Lake => sheet(Site.Lake, -1.0, 24.0, -0.8)} }

    pub def materialAt(turbidity: Float64, w: Built): Scene3d.Material3d =
        Vector.get(Num.roundInt(Num.clamp01(turbidity) * Int32.toFloat64(levels() - 1)), w#materials)

    /// つなぎ目の出ない、さざ波の法線の絵。
    def rippleMap(): List[Texture3d.Texture3d] =
        let n = 64;
        let wave = (u, v, a, b, phase) -> Num.sin(Num.tau() * (a * u + b * v) + phase);
        let heights = Vector.init(i -> {
            let (u, v) = (Int32.toFloat64(Int32.modulo(i, n)) / Int32.toFloat64(n), Int32.toFloat64(i / n) / Int32.toFloat64(n));
            0.5 * wave(u, v, 2.0, 1.0, 0.0) + 0.4 * wave(u, v, -1.0, 3.0, 1.1) + 0.3 * wave(u, v, 4.0, -2.0, 2.3) + 0.22 * wave(u, v, 3.0, 5.0, 0.6) + 0.15 * wave(u, v, -6.0, 4.0, 3.0)
        }, n * n);
        Result.toOption(Texture3d.normalFromHeights(n, n, heights)) |> Option.toList

    /// 澄んだ青緑から、泥の色まで。
    def materialOf(ripple: String, murk: Float64): Scene3d.Material3d =
        let c = (r0, g0, b0, r1, g1, b1) -> Color.mix(Color.rgb(r0, g0, b0), Color.rgb(r1, g1, b1), murk);
        let d = Water3d.defaults();
        Water3d.material({ normalTexture = ripple,
            flowA = { strength = 0.35, tiling = 5.0 | d#flowA }, flowB = { strength = 0.25, tiling = 8.0 | d#flowB },
            shallowColor = c(0.78, 0.98, 0.94, 0.92, 0.78, 0.44), deepColor = c(0.02, 0.58, 0.66, 0.74, 0.58, 0.24),
            absorption = { r = Num.lerp(1.1, 1.8, murk), g = Num.lerp(0.5, 2.2, murk), b = Num.lerp(0.45, 3.2, murk) },
            refraction = 0.02, roughness = 0.14, foamWidth = 0.015, foamColor = c(0.86, 0.95, 0.94, 0.74, 0.68, 0.50), unitsPerMeter = 1.0 | d })

    /// 盤の上の四角い板。岸より外は地面の下に隠れる。
    def sheet(site: Site, x0: Float64, x1: Float64, y0: Float64): Mesh3d.Mesh3d =
        let p = Stage.plotOf(site);
        let at = (x, y) -> Stage.toWorld({ lift = 0.0 | p }, { x = x, y = y }, 0.0);
        let uv = (q: Vec3.Vec3) -> { x = q#x / 40.0, y = q#z / 40.0 };
        let pts = at(x0, y0) :: at(x1, y0) :: at(x1, 13.75) :: at(x0, 13.75) :: Nil;
        let white = Color.rgb(1.0, 1.0, 1.0);
        match Mesh3d.fromTexturedPolygons({ points = pts, uvs = List.map(uv, pts), color = white } :: Nil) {
            case Ok(m) => m
            case Err(_) => Mesh3d.fromPolygons({ points = pts, color = white } :: Nil)
        }
}
