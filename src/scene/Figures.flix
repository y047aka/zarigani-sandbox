/// 動く物（ザリガニ・人・罠・水草・鳥・魚）の形。読み込みの時に 1 度だけ作る。前は +Z、底は y = 0。
mod Figures {
    use Folk.Role
    use Shapes.{Faces, v}
    use fge::{Color, Mat4, Mesh3d, Mesh3dShapes, MultiMesh3d, Num, Scene3d, ShaderDoc, Vec3}

    pub type alias Set3d = {
        adult = Mesh3d.Mesh3d, young = Mesh3d.Mesh3d, people = Map[Role, Mesh3d.Mesh3d], net = Mesh3d.Mesh3d, spade = Mesh3d.Mesh3d,
        cage = Mesh3d.Mesh3d, float = Mesh3d.Mesh3d, weed = Mesh3d.Mesh3d, pad = Mesh3d.Mesh3d, stake = Mesh3d.Mesh3d, mesh = Mesh3d.Mesh3d,
        bundle = Mesh3d.Mesh3d, tub = Mesh3d.Mesh3d, board = Mesh3d.Mesh3d, egret = Mesh3d.Mesh3d, dragonfly = Mesh3d.Mesh3d,
        fish = Mesh3d.Mesh3d, carp = Mesh3d.Mesh3d, hole = Mesh3d.Mesh3d,
        // 重ねた情報の札。glass は下の水とザリガニが透け、solid（指しているマス）は透けない
        tile = Mesh3d.Mesh3d, glass = Scene3d.Material3d, solid = Scene3d.Material3d
    }

    pub def build(): Set3d =
        let m = Mesh3d.fromPolygons;
        { adult = m(crayfish()), young = m(young()),
          people = Map#{Role.Me => m(person(Shapes.rgb(58, 104, 168), Shapes.rgb(238, 232, 214), Shapes.rgb(226, 190, 116), true)),
                        Role.Netter => m(person(Shapes.rgb(74, 132, 92), Shapes.rgb(232, 214, 130), Shapes.rgb(240, 236, 224), false)),
                        Role.Digger => m(person(Shapes.rgb(150, 92, 60), Shapes.rgb(236, 150, 84), Shapes.rgb(226, 190, 116), true)),
                        Role.Child => m(person(Shapes.rgb(214, 92, 84), Shapes.rgb(248, 224, 150), Shapes.rgb(250, 212, 70), false)),
                        Role.Elder => m(person(Shapes.rgb(96, 88, 120), Shapes.rgb(190, 200, 214), Shapes.rgb(150, 160, 176), false))},
          net = m(net()), spade = m(spade()), cage = m(cage()), float = m(float()), weed = m(weed()), pad = m(pad()),
          stake = m(Shapes.lathe(5, (0.06, -0.5, Shapes.rgb(170, 128, 84)) :: (0.06, 0.95, Shapes.rgb(190, 148, 100)) :: (0.0, 1.05, Shapes.rgb(190, 148, 100)) :: Nil)),
          mesh = m(meshPanel()), bundle = m(bundle()), tub = m(tub()), board = m(board()), egret = m(egret()), dragonfly = m(dragonfly()),
          fish = m(fish(Shapes.rgb(196, 206, 190), 1.0)), carp = m(fish(Shapes.rgb(72, 66, 58), 1.15)), hole = m(hole()), tile = m(tile()),
          glass = veil(0.72), solid = veil(1.0) }

    /// 重ねた情報の札の材質。色は 1 枚ごとに掛ける。
    def veil(alpha: Float64): Scene3d.Material3d =
        let chan = c -> ShaderDoc.Field.VertexColor({ chan = c });
        let shade = ShaderDoc.Shade.Rgb({ r = chan(ShaderDoc.TexChan.R), g = chan(ShaderDoc.TexChan.G), b = chan(ShaderDoc.TexChan.B) });
        Scene3d.material({ name = "veil ${alpha}", cycleRate = 0.0, bindings = Nil, out = ShaderDoc.Out.Fill({ shade = shade, alpha = ShaderDoc.Field.Const(alpha) }) }) |> Scene3d.withAlphaBlend(true)

    // ---- ザリガニ ----

    /// 体の長さがおよそ 1 の、アメリカザリガニの成体。大きなはさみと、扇の形の尾。
    def crayfish(): Faces =
        let red = Shapes.rgb(196, 44, 30);
        let dark = Shapes.rgb(140, 26, 24);
        let bright = Shapes.rgb(226, 78, 48);
        let shell = Shapes.lathe(7, (0.0, -0.17, red) :: (0.13, -0.12, red) :: (0.155, 0.02, red) :: (0.12, 0.15, bright) :: (0.05, 0.26, bright) :: (0.0, 0.3, dark) :: Nil)
            |> Shapes.pose(v(0.0, 0.15, 0.14), v(Num.pi() / 2.0, 0.0, 0.0));
        let tail = List.flatMap(i -> {
            let t = Int32.toFloat64(i);
            Shapes.ball(6, v(0.25 - 0.022 * t, 0.17 - 0.014 * t, 0.14), if (Int32.modulo(i, 2) == 0) red else dark)
                |> Shapes.move(v(0.0, 0.13 - 0.012 * t, -0.06 - 0.085 * t))
        }, List.range(0, 5));
        let fan = List.flatMap(a -> Shapes.ball(4, v(0.09, 0.035, 0.2), bright) |> Shapes.pose(v(0.09 * a, 0.07, -0.52 + 0.03 * Float64.abs(a)), v(0.0, -0.45 * a, 0.0)),
            -1.0 :: 0.0 :: 1.0 :: Nil);
        let claw = s ->
            Shapes.stick(v(0.1 * s, 0.13, 0.28), v(0.23 * s, 0.14, 0.42), 0.055, dark)
                ::: (Shapes.ball(6, v(0.14, 0.11, 0.26), bright) |> Shapes.pose(v(0.26 * s, 0.15, 0.52), v(0.0, -0.25 * s, 0.0)))
                ::: Shapes.stick(v(0.21 * s, 0.15, 0.6), v(0.16 * s, 0.15, 0.76), 0.05, red)
                ::: Shapes.stick(v(0.29 * s, 0.15, 0.6), v(0.25 * s, 0.15, 0.78), 0.06, bright);
        let legs = s -> List.flatMap(i -> { let z = 0.2 - 0.09 * Int32.toFloat64(i); Shapes.stick(v(0.1 * s, 0.13, z), v(0.27 * s, 0.0, z - 0.03 * Int32.toFloat64(i)), 0.028, dark) }, List.range(0, 4));
        let face = s ->
            (Shapes.ball(5, v(0.05, 0.05, 0.05), Shapes.rgb(26, 22, 24)) |> Shapes.move(v(0.06 * s, 0.24, 0.36)))
                ::: Shapes.stick(v(0.03 * s, 0.19, 0.42), v(0.2 * s, 0.3, 0.82), 0.014, bright);
        shell ::: tail ::: fan ::: claw(1.0) ::: claw(-1.0) ::: legs(1.0) ::: legs(-1.0) ::: face(1.0) ::: face(-1.0)

    /// 稚ザリと S。面の少ない、茶色い小さな形。
    def young(): Faces =
        let c = Shapes.rgb(176, 112, 70);
        Shapes.lathe(5, (0.0, -0.45, c) :: (0.08, -0.3, c) :: (0.13, 0.05, c) :: (0.0, 0.32, Shapes.shade(1.15, c)) :: Nil) |> Shapes.pose(v(0.0, 0.12, 0.0), v(Num.pi() / 2.0, 0.0, 0.0))
            ::: Shapes.stick(v(0.08, 0.12, 0.2), v(0.16, 0.12, 0.5), 0.07, c) ::: Shapes.stick(v(-0.08, 0.12, 0.2), v(-0.16, 0.12, 0.5), 0.07, c)

    // ---- 人 ----

    /// 頭の大きな、背の高さ 1.35 ほどの人。
    def person(trousers: Color, shirt: Color, hat: Color, isStraw: Bool): Faces =
        let skin = Shapes.rgb(240, 200, 164);
        let boot = Shapes.rgb(58, 70, 66);
        let legs = s -> Shapes.lathe(6, (0.1, 0.0, boot) :: (0.095, 0.2, trousers) :: (0.09, 0.42, trousers) :: Nil) |> Shapes.move(v(0.1 * s, 0.0, 0.0));
        let body = Shapes.lathe(8, (0.0, 0.33, trousers) :: (0.21, 0.36, trousers) :: (0.215, 0.5, shirt) :: (0.17, 0.72, shirt) :: (0.07, 0.8, shirt) :: Nil);
        let head = Shapes.ball(8, v(0.42, 0.4, 0.4), skin) |> Shapes.move(v(0.0, 0.97, 0.0));
        let eyes = s -> Shapes.ball(4, v(0.045, 0.07, 0.03), Shapes.rgb(48, 38, 34)) |> Shapes.move(v(0.08 * s, 0.97, 0.195));
        let arm = s -> Shapes.stick(v(0.17 * s, 0.7, 0.0), v(0.25 * s, 0.5, 0.14), 0.09, shirt) ::: Shapes.stick(v(0.25 * s, 0.5, 0.14), v(0.16 * s, 0.5, 0.3), 0.07, skin);
        let cap = if (isStraw) Shapes.lathe(10, (0.0, 1.04, Shapes.shade(0.75, hat)) :: (0.4, 1.06, hat) :: (0.4, 1.085, hat) :: (0.22, 1.12, Shapes.shade(0.7, trousers)) :: (0.2, 1.17, hat) :: (0.14, 1.27, hat) :: (0.0, 1.29, hat) :: Nil)
                  else Shapes.lathe(8, (0.225, 1.0, hat) :: (0.22, 1.08, hat) :: (0.13, 1.19, hat) :: (0.0, 1.21, hat) :: Nil)
                      ::: (Mesh3dShapes.box(v(0.26, 0.035, 0.18), hat) |> Shapes.move(v(0.0, 1.04, 0.25)));
        legs(1.0) ::: legs(-1.0) ::: body ::: head ::: eyes(1.0) ::: eyes(-1.0) ::: arm(1.0) ::: arm(-1.0) ::: cap

    /// 手元が原点の、たも網。
    def net(): Faces =
        let pole = Shapes.rgb(206, 164, 104);
        let rim = Shapes.rgb(70, 110, 160);
        let white = Shapes.rgb(236, 240, 240);
        let n = 8;
        let at = i -> { let a = Num.tau() * Int32.toFloat64(i) / Int32.toFloat64(n); v(0.24 * Num.sin(a), 0.0, 1.12 + 0.24 * Num.cos(a)) };
        Shapes.stick(v(0.0, 0.0, -0.3), v(0.0, 0.0, 0.88), 0.045, pole)
            ::: List.flatMap(i -> Shapes.stick(at(i), at(i + 1), 0.045, rim), List.range(0, n))
            ::: (Shapes.lathe(8, (0.0, -0.3, white) :: (0.14, -0.24, white) :: (0.22, 0.0, white) :: Nil) |> Shapes.move(v(0.0, 0.0, 1.12)))

    def spade(): Faces =
        Shapes.stick(v(0.0, 0.0, -0.3), v(0.0, 0.0, 0.75), 0.05, Shapes.rgb(190, 146, 96))
            ::: (Mesh3dShapes.box(v(0.24, 0.03, 0.3), Shapes.rgb(150, 160, 170)) |> Shapes.move(v(0.0, 0.0, 0.88)))

    // ---- 道具 ----

    def cage(): Faces =
        let wire = Shapes.rgb(52, 72, 82);
        let hoop = z -> List.flatMap(i -> {
            let at = k -> { let a = Num.tau() * Int32.toFloat64(k) / 8.0; v(0.27 * Num.sin(a), 0.27 + 0.27 * Num.cos(a), z) };
            Shapes.stick(at(i), at(i + 1), 0.04, wire)
        }, List.range(0, 8));
        let rib = i -> { let a = Num.tau() * Int32.toFloat64(i) / 8.0; Shapes.stick(v(0.27 * Num.sin(a), 0.27 + 0.27 * Num.cos(a), -0.42), v(0.27 * Num.sin(a), 0.27 + 0.27 * Num.cos(a), 0.42), 0.03, wire) };
        hoop(-0.42) ::: hoop(-0.14) ::: hoop(0.14) ::: hoop(0.42) ::: List.flatMap(rib, List.range(0, 8))

    /// 罠の場所を示す、赤と白の浮き。
    def float(): Faces =
        let red = Shapes.rgb(232, 72, 52);
        let white = Shapes.rgb(248, 246, 238);
        Shapes.lathe(8, (0.0, -0.14, white) :: (0.17, -0.06, white) :: (0.2, 0.04, red) :: (0.13, 0.16, red) :: (0.03, 0.2, white) :: (0.03, 0.42, white) :: (0.0, 0.43, white) :: Nil)

    def bundle(): Faces =
        let green = Shapes.rgb(70, 128, 88);
        List.flatMap(i -> {
            let a = Num.tau() * Int32.toFloat64(i) / 7.0;
            Shapes.stick(v(0.0, 0.0, 0.0), v(0.38 * Num.sin(a), 0.5 + 0.12 * Shapes.scatter(i, 2), 0.38 * Num.cos(a)), 0.07, Shapes.shade(0.8 + 0.4 * Shapes.scatter(i, 4), green))
        }, List.range(0, 7)) ::: (Shapes.ball(6, v(0.3, 0.25, 0.3), Shapes.rgb(224, 190, 80)) |> Shapes.move(v(0.0, 0.62, 0.0)))

    def tub(): Faces =
        let blue = Shapes.rgb(96, 142, 176);
        Shapes.lathe(10, (0.42, 0.0, blue) :: (0.52, 0.45, blue) :: (0.46, 0.45, Shapes.shade(0.8, blue)) :: (0.44, 0.36, Shapes.rgb(92, 150, 140)) :: (0.0, 0.36, Shapes.rgb(92, 150, 140)) :: Nil)
            ::: (weed() |> Shapes.stretch(v(0.7, 0.7, 0.7)) |> Shapes.move(v(0.12, 0.3, 0.1)))

    def board(): Faces = Mesh3dShapes.box(v(1.02, 0.85, 0.07), Shapes.rgb(120, 168, 196)) |> Shapes.move(v(0.0, 0.3, 0.0))

    /// 幅 1・高さ 0.75 の網。
    def meshPanel(): Faces =
        let c = Shapes.rgb(236, 240, 232);
        List.flatMap(i -> { let y = 0.08 + 0.16 * Int32.toFloat64(i); Shapes.stick(v(-0.5, y, 0.0), v(0.5, y, 0.0), 0.025, c) }, List.range(0, 5))
            ::: List.flatMap(i -> { let x = -0.4 + 0.2 * Int32.toFloat64(i); Shapes.stick(v(x, 0.0, 0.0), v(x, 0.76, 0.0), 0.02, c) }, List.range(0, 5))

    // ---- 生きもの ----

    /// 水の中で育つ草。根元が原点。
    def weed(): Faces =
        let c = Shapes.rgb(72, 150, 74);
        List.flatMap(i -> {
            let a = Num.tau() * Int32.toFloat64(i) / 6.0;
            let k = 0.6 + 0.6 * Shapes.scatter(i, 8);
            let (dx, dz) = (Num.sin(a), Num.cos(a));
            let (root, mid, tip) = (v(0.06 * dx, 0.0, 0.06 * dz), v(0.2 * dx, 0.38 * k, 0.2 * dz), v(0.3 * dx, 0.8 * k, 0.3 * dz));
            let leaf = (p, q, w, t) -> {
                let pts = v(p#x - dz * w, p#y, p#z + dx * w) :: v(p#x + dz * w, p#y, p#z - dx * w) :: v(q#x, q#y, q#z) :: Nil;
                Shapes.facing(v(dx, 0.5, dz), pts, Shapes.shade(t, c)) :: Shapes.facing(v(0.0 - dx, -0.5, 0.0 - dz), pts, Shapes.shade(t * 0.85, c)) :: Nil
            };
            leaf(root, mid, 0.05, 0.85) ::: leaf(v(mid#x * 0.8, mid#y * 0.8, mid#z * 0.8), tip, 0.1, 1.05) ::: leaf(mid, v(mid#x * 1.9, mid#y * 1.15, mid#z * 1.9), 0.08, 1.2)
        }, List.range(0, 6))

    /// 水面に浮く葉。
    def pad(): Faces =
        let c = Shapes.rgb(104, 172, 84);
        let leaf = (x, z, r, turn, k) -> List.map(i -> {
            let a = j -> turn + 5.6 * Int32.toFloat64(j) / 7.0;
            Shapes.facing(v(0.0, 1.0, 0.0), v(x, 0.0, z) :: v(x + r * Num.sin(a(i)), 0.01, z + r * Num.cos(a(i))) :: v(x + r * Num.sin(a(i + 1)), 0.01, z + r * Num.cos(a(i + 1))) :: Nil, Shapes.shade(k, c))
        }, List.range(0, 7));
        leaf(0.0, 0.0, 0.26, 0.3, 1.0) ::: leaf(0.4, 0.18, 0.19, 2.0, 1.12) ::: leaf(-0.1, 0.42, 0.2, 4.0, 0.92)

    def egret(): Faces =
        let white = Shapes.rgb(250, 250, 246);
        let leg = Shapes.rgb(70, 66, 60);
        Shapes.stick(v(0.06, 0.0, 0.0), v(0.05, 0.55, 0.0), 0.035, leg) ::: Shapes.stick(v(-0.06, 0.0, 0.05), v(-0.05, 0.55, 0.0), 0.035, leg)
            ::: (Shapes.ball(7, v(0.32, 0.34, 0.72), white) |> Shapes.pose(v(0.0, 0.7, -0.05), v(-0.25, 0.0, 0.0)))
            ::: Shapes.stick(v(0.0, 0.8, 0.22), v(0.0, 1.08, 0.2), 0.09, white) ::: Shapes.stick(v(0.0, 1.05, 0.2), v(0.0, 1.3, 0.32), 0.08, white)
            ::: (Shapes.ball(6, v(0.13, 0.13, 0.2), white) |> Shapes.move(v(0.0, 1.33, 0.38)))
            ::: Shapes.stick(v(0.0, 1.32, 0.45), v(0.0, 1.27, 0.72), 0.04, Shapes.rgb(236, 186, 62))

    def dragonfly(): Faces =
        let body = Shapes.rgb(222, 92, 50);
        let wing = Shapes.rgb(226, 238, 246);
        let pair = z -> List.flatMap(s -> {
            let pts = v(0.0, 0.03, z) :: v(0.34 * s, 0.05, z + 0.07) :: v(0.36 * s, 0.05, z - 0.03) :: v(0.05 * s, 0.03, z - 0.05) :: Nil;
            Shapes.facing(v(0.0, 1.0, 0.0), pts, wing) :: Shapes.facing(v(0.0, -1.0, 0.0), pts, wing) :: Nil
        }, 1.0 :: -1.0 :: Nil);
        Shapes.stick(v(0.0, 0.0, 0.14), v(0.0, 0.0, -0.4), 0.045, body) ::: (Shapes.ball(5, v(0.1, 0.09, 0.09), Shapes.rgb(120, 60, 40)) |> Shapes.move(v(0.0, 0.01, 0.17))) ::: pair(0.08) ::: pair(-0.04)

    /// 背から見て分かる、長さ 1 ほどの魚。
    def fish(c: Color, fat: Float64): Faces =
        (Shapes.lathe(6, (0.0, -0.42, c) :: (0.09 * fat, -0.2, c) :: (0.14 * fat, 0.12, c) :: (0.08 * fat, 0.36, Shapes.shade(1.1, c)) :: (0.0, 0.44, c) :: Nil) |> Shapes.pose(v(0.0, 0.0, 0.0), v(Num.pi() / 2.0, 0.0, 0.0)))
            ::: List.flatMap(s -> {
                let pts = v(0.0, 0.0, -0.38) :: v(0.14 * s, 0.02, -0.62) :: v(0.0, 0.0, -0.52) :: Nil;
                Shapes.facing(v(0.0, 1.0, 0.0), pts, Shapes.shade(0.85, c)) :: Nil
            }, 1.0 :: -1.0 :: Nil)

    // WhyNot: 口のまわりに土の輪を付けない。つぶや目玉のように見える。
    /// 岸の巣穴。土に開いた暗い口だけを、奥へ向けて少し暗くする。
    def hole(): Faces =
        Shapes.lathe(12, (0.094, 0.012, Shapes.rgb(84, 64, 48)) :: (0.075, 0.02, Shapes.rgb(58, 44, 34)) :: (0.0, 0.02, Shapes.rgb(44, 33, 26)) :: Nil)

    /// 情報を重ねるときの、1 マスぶんの札。
    def tile(): Faces =
        let k = 0.485;
        Shapes.facing(v(0.0, 1.0, 0.0), v(-k, 0.0, -k) :: v(k, 0.0, -k) :: v(k, 0.0, k) :: v(-k, 0.0, k) :: Nil, Shapes.rgb(255, 255, 255)) :: Nil
}
