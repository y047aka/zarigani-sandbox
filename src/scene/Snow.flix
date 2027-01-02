/// 降る雪。粒は 1 枚のメッシュに入れておき、置く高さだけを毎コマ変える。
mod Snow {
    use Shapes.scatter
    use fge::ShaderDoc.{Axis3, BinOp, Field, Out, Shade}
    use fge::{Color, Mat4, Mesh3d, Num, Scene3d, Vec3}

    pub type alias Built = { near = Mesh3d.Mesh3d, far = Mesh3d.Mesh3d, material = Scene3d.Material3d }

    /// 雪の粒を散らす箱の、幅と高さ。同じ箱を上下に 2 つ重ねて、途切れずに降らせる。
    def wide(): Float64 = 46.0
    def tall(): Float64 = 22.0

    pub def build(): Built =
        // 目の高さまで来た粒は大きく見えるので、top より上では描かない
        let low = Field.Smoothstep({ lo = 0.0, hi = 0.1, of = Field.Bin({ op = BinOp.Sub, a = Field.Param({ name = "top" }), b = Field.World({ axis = Axis3.Y }) }) });
        let white = Shade.Rgb({ r = Field.Const(0.93), g = Field.Const(0.96), b = Field.Const(1.0) });
        { near = flakes(260, 0.085, 1), far = flakes(620, 0.05, 2),
          material = Scene3d.material({ name = "flake", cycleRate = 0.0, bindings = Nil, out = Out.Fill({ shade = Shade.Rgb({ r = Field.Const(0.0), g = Field.Const(0.0), b = Field.Const(0.0) }), alpha = low }) })
              |> Scene3d.withAlphaCutoff(0.5)
              |> Scene3d.withEmission(white) |> Scene3d.withMetallicRoughness(0.0, 1.0) }

    /// 見下ろす目へ向けて傾けた、小さなひし形の集まり。
    def flakes(n: Int32, size: Float64, seed: Int32): Mesh3d.Mesh3d =
        List.range(0, n) |> List.map(i -> {
            let at = k -> scatter(i * 5 + k, seed);
            let c = Vec3.v3(wide() * (at(1) - 0.5), tall() * at(2), wide() * (at(3) - 0.5));
            let s = size * (0.6 + 0.8 * at(4));
            let point = (x, y) -> Vec3.add(c, Vec3.v3(s * x, s * y * 0.7, 0.0 - s * y * 0.7));
            { points = point(-1.0, 0.0) :: point(0.0, -1.0) :: point(1.0, 0.0) :: point(0.0, 1.0) :: Nil, color = Color.rgb(1.0, 1.0, 1.0) }
        }) |> Mesh3d.fromPolygons

    /// 目の前に降る雪。t は秒。
    pub def falling(t: Float64, eye: Stage.Eye, b: Built): List[Scene3d.Instance3d] =
        let k = eye#distance / 39.0;
        let layer = (mesh, speed, sway) -> List.map(up -> {
            let y = k * (tall() * (up - Num.fract(t * speed / tall())) - 0.3 * tall());
            let drift = Vec3.v3(eye#target#x + sway * Num.sin(0.5 * t), eye#target#y + y, eye#target#z + sway * Num.cos(0.37 * t));
            Scene3d.meshInstance(mesh, Mat4.trs(drift, Vec3.v3(0.0, eye#yaw + Num.pi(), 0.0), Vec3.v3(k, k, k)))
                |> Scene3d.withMaterial(Scene3d.withParamValues(("top", eye#target#y + 12.0 * k) :: Nil, b#material)) |> Scene3d.withInstanceCastShadows(false)
        }, 0.0 :: 1.0 :: Nil);
        layer(b#near, 2.6, 0.5) ::: layer(b#far, 1.7, 0.3)
}
