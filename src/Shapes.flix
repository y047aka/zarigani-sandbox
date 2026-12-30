// WhyNot: 座標の決まりを変えない。左手系・Y = 上。盤の 1 マス（2.5 m）が 1 単位。
/// 形の部品。どれもコードの多角形から作る。
mod Shapes {
    use fge::{Color, Mat4, Mesh3d, Mesh3dShapes, Num, Vec3}

    pub type alias Faces = List[Mesh3d.Polygon]

    pub def v(x: Float64, y: Float64, z: Float64): Vec3.Vec3 = Vec3.v3(x, y, z)

    pub def rgb(r: Int32, g: Int32, b: Int32): Color =
        let k = n -> Int32.toFloat64(n) / 255.0;
        Color.rgb(k(r), k(g), k(b))

    /// 明るさに k を掛けた色。
    pub def shade(k: Float64, c: Color): Color =
        let f = x -> Num.clamp01(x * k);
        Color.rgb(f(c#r), f(c#g), f(c#b))

    /// 1 を超えてもよい掛け目（季節の色）を明るさ k 倍にする。
    pub def shadeAny(k: Float64, c: Color): Color = { r = c#r * k, g = c#g * k, b = c#b * k }

    // WhyNot: 乱数を使わない。番号から決まるので、同じ番号なら同じ値（描き出しが毎回同じ）。
    /// 番号から決まる 0〜1 の値。
    pub def scatter(i: Int32, j: Int32): Float64 =
        Num.fract(Float64.abs(Num.sin(Int32.toFloat64(i) * 12.9898 + Int32.toFloat64(j) * 78.233)) * 43758.5453)

    def cross(a: Vec3.Vec3, b: Vec3.Vec3): Vec3.Vec3 = v(a#y * b#z - a#z * b#y, a#z * b#x - a#x * b#z, a#x * b#y - a#y * b#x)
    def dot(a: Vec3.Vec3, b: Vec3.Vec3): Float64 = a#x * b#x + a#y * b#y + a#z * b#z

    /// 表が out を向くように並べた面。
    pub def facing(out: Vec3.Vec3, pts: List[Vec3.Vec3], c: Color): Mesh3d.Polygon = match pts {
        case a :: b :: p :: _ =>
            let n = cross(v(b#x - a#x, b#y - a#y, b#z - a#z), v(p#x - a#x, p#y - a#y, p#z - a#z));
            if (dot(n, out) < 0.0) { points = List.reverse(pts), color = c } else { points = pts, color = c }
        case _ => { points = pts, color = c }
    }

    /// 半径と高さと色の並びを、縦の軸のまわりに n 角で回した形。
    pub def lathe(n: Int32, profile: List[(Float64, Float64, Color)]): Faces =
        let at = (r, y, i) -> { let a = Num.tau() * Int32.toFloat64(i) / Int32.toFloat64(n); v(r * Num.sin(a), y, r * Num.cos(a)) };
        List.zip(profile, List.drop(1, profile)) |> List.flatMap(pair -> {
            let ((r0, y0, c), (r1, y1, _)) = pair;
            List.range(0, n) |> List.map(i -> {
                let a = Num.tau() * (Int32.toFloat64(i) + 0.5) / Int32.toFloat64(n);
                let out = v((y1 - y0) * Num.sin(a), r0 - r1, (y1 - y0) * Num.cos(a));
                let ring = at(r0, y0, i) :: at(r0, y0, i + 1) :: at(r1, y1, i + 1) :: at(r1, y1, i) :: Nil;
                let pts = if (r0 <= 0.0001) List.drop(1, ring) else if (r1 <= 0.0001) List.take(3, ring) else ring;
                facing(out, pts, shade(0.94 + 0.12 * scatter(i, Num.roundInt(y0 * 50.0)), c))
            })
        })

    /// 丸いかたまり（中心が原点）。
    pub def ball(n: Int32, size: Vec3.Vec3, c: Color): Faces =
        lathe(n, List.map(i -> { let a = Num.pi() * Int32.toFloat64(i) / 5.0; (0.5 * Num.sin(a), -0.5 * Num.cos(a), c) }, List.range(0, 6)))
            |> stretch(size)

    pub def stretch(size: Vec3.Vec3, faces: Faces): Faces = Mesh3dShapes.transformed(Mat4.scale(size), faces)

    pub def move(at: Vec3.Vec3, faces: Faces): Faces = Mesh3dShapes.transformed(Mat4.translate(at), faces)

    /// 回して（ラジアン）から動かす。
    pub def pose(at: Vec3.Vec3, turn: Vec3.Vec3, faces: Faces): Faces = Mesh3dShapes.transformed(Mat4.trs(at, turn, v(1.0, 1.0, 1.0)), faces)

    /// 2 点をつなぐ角棒。
    pub def stick(a: Vec3.Vec3, b: Vec3.Vec3, thick: Float64, c: Color): Faces =
        let (dx, dy, dz) = (b#x - a#x, b#y - a#y, b#z - a#z);
        let flat = Num.sqrt(dx * dx + dz * dz);
        let long = Num.sqrt(flat * flat + dy * dy);
        Mesh3dShapes.box(v(thick, thick, long), c)
            |> pose(v((a#x + b#x) / 2.0, (a#y + b#y) / 2.0, (a#z + b#z) / 2.0), v(0.0 - Num.atan2(dy, flat), Num.atan2(dx, dz), 0.0))
}
