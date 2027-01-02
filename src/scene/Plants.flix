/// 植物の形・葉の絵・材質。形は読み込みの時に 1 度だけ作る。原点は根元。
mod Plants {
    use Shapes.{rgb, scatter}
    use fge::ShaderDoc.{Axis3, BinOp, Field, FilterMode, Out, Shade, TexChan}
    use fge::{Color, Mesh3d, Num, Scene3d, ShaderDoc, Texture3d, Vec2, Vec3}

    type alias Vert = { p = Vec3.Vec3, n = Vec3.Vec3, c = Color, uv = Vec2.Vec2 }
    /// 頂点と、その中の番号で組んだ三角形。
    type alias Patch = { verts = List[Vert], faces = List[Int32] }
    type alias Lump = { at = Vec3.Vec3, size = Vec3.Vec3 }

    type alias Looks = { leaf = Scene3d.Material3d, mass = Scene3d.Material3d, blade = Scene3d.Material3d, solid = Scene3d.Material3d, textures = List[Texture3d.Texture3d] }

    /// 季節の色の掛け方。Fixed は変わらない。
    pub enum Tint with Eq { case Broadleaf, case Blossom, case Evergreen, case Turf, case Fixed }

    /// 植物の種類。
    pub enum Kind with Eq { case Tree, case Cherry, case Cedar, case Bush, case Grass, case Reed }

    /// 1 つの植物は、材質の違う部品をいくつか重ねて描く。
    pub type alias Part = { kind = Kind, tint = Tint, mesh = Mesh3d.Mesh3d, material = Scene3d.Material3d }

    pub type alias Built = { parts = List[Part], solid = Scene3d.Material3d, textures = List[Texture3d.Texture3d] }

    pub def build(): Built =
        let l = looks();
        let part = (kind, tint, mesh, material) -> { kind = kind, tint = tint, mesh = mesh, material = material };
        let (crown, trunk) = (crownLeaves(), treeTrunk());
        { textures = l#textures, solid = l#solid, parts = part(Kind.Tree, Tint.Broadleaf, crown, l#leaf) :: part(Kind.Tree, Tint.Fixed, trunk, l#solid)
            :: part(Kind.Cherry, Tint.Blossom, crown, l#leaf) :: part(Kind.Cherry, Tint.Fixed, trunk, l#solid)
            :: part(Kind.Cedar, Tint.Evergreen, cedarLeaves(), l#mass) :: part(Kind.Cedar, Tint.Fixed, cedarTrunk(), l#solid)
            :: part(Kind.Bush, Tint.Broadleaf, bushCore(), l#mass) :: part(Kind.Bush, Tint.Broadleaf, bushLeaves(), l#leaf)
            :: part(Kind.Grass, Tint.Turf, grass(), l#blade) :: part(Kind.Reed, Tint.Turf, reeds(), l#blade) :: Nil }

    // ---- 計算 ----

    def v(x: Float64, y: Float64, z: Float64): Vec3.Vec3 = Vec3.v3(x, y, z)
    def by(k: Float64, a: Vec3.Vec3): Vec3.Vec3 = Vec3.mul(a, k)
    def times(a: Vec3.Vec3, b: Vec3.Vec3): Vec3.Vec3 = v(a#x * b#x, a#y * b#y, a#z * b#z)
    def around(a: Float64): Vec3.Vec3 = v(Num.sin(a), 0.0, Num.cos(a))
    def real(i: Int32): Float64 = Int32.toFloat64(i)
    /// -0.5〜0.5
    def jitter(i: Int32, j: Int32): Float64 = scatter(i, j) - 0.5
    /// 続けて回しても向きが重ならない角度。
    def golden(k: Int32): Float64 = 2.39996 * real(k)

    // ---- 形をつなぐ ----

    def toMesh(ps: List[Patch]): Mesh3d.Mesh3d =
        let verts = List.flatMap(p -> p#verts, ps) |> List.toVector;
        let (_, faces) = List.foldLeft((acc, p) -> { let (at, out) = acc; (at + List.length(p#verts), List.map(i -> i + at, p#faces) :: out) }, (0, Nil), ps);
        let n = Vector.length(verts);
        let flat = (f: Vert -> (Float64, Float64, Float64)) -> Vector.init(i -> { let (a, b, c) = f(Vector.get(i / 3, verts)); match Int32.modulo(i, 3) { case 0 => a case 1 => b case _ => c } }, n * 3);
        let mesh = Mesh3d.fromArrays({ positions = flat(q -> (q#p#x, q#p#y, q#p#z)), normals = flat(q -> (q#n#x, q#n#y, q#n#z)), colors = flat(q -> (q#c#r, q#c#g, q#c#b)),
                                       indices = List.flatten(List.reverse(faces)) |> List.toVector, skin = None });
        Result.flatMap(m -> Mesh3d.withUvs(Vector.init(i -> { let uv = Vector.get(i / 2, verts)#uv; if (Int32.modulo(i, 2) == 0) uv#x else uv#y }, n * 2), m), mesh)
            |> Result.getWithDefault(Mesh3d.fromPolygons(Nil))

    /// 輪を順につないだ面。closed でなければ、輪の端と端はつながない。
    def skin(rings: List[List[Vert]]): Patch =
        let w = List.head(rings) |> Option.map(List.length) |> Option.getWithDefault(0);
        let faces = List.flatMap(j -> List.flatMap(k -> {
            let a = j * w + k;
            a :: a + 1 :: a + w + 1 :: a :: a + w + 1 :: a + w :: Nil
        }, List.range(0, w - 1)), List.range(0, List.length(rings) - 1));
        { verts = List.flatten(rings), faces = faces }

    /// 裏からも見える面。表と裏で同じ法線を使い、どちらから見ても同じ明るさにする。
    def bothSides(p: Patch): Patch =
        def flip(xs: List[Int32]): List[Int32] = match xs { case a :: b :: c :: rest => a :: c :: b :: flip(rest) case _ => Nil };
        { faces = p#faces ::: flip(p#faces) | p }

    // ---- 部品 ----

    /// 点と太さの並びをつないだ、幹や枝。
    def tube(n: Int32, c0: Color, c1: Color, points: List[(Vec3.Vec3, Float64)]): Patch =
        let last = List.length(points) - 1;
        let at = Vector.map(fst, List.toVector(points));
        skin(List.mapWithIndex((i, q) -> {
            let (p, r) = q;
            let along = Vec3.normalized(Vec3.sub(Vector.get(Int32.min(last, i + 1), at), Vector.get(Int32.max(0, i - 1), at)));
            let side = Vec3.normalized(Vec3.cross(if (Float64.abs(along#y) > 0.95) v(1.0, 0.0, 0.0) else v(0.0, 1.0, 0.0), along));
            let other = Vec3.cross(along, side);
            List.map(k -> {
                let a = Num.tau() * real(k) / real(n);
                let out = Vec3.add(by(Num.cos(a), side), by(Num.sin(a), other));
                { p = Vec3.add(p, by(r, out)), n = out, c = Color.mix(c0, c1, real(i) / real(last)), uv = Vec2.zero() }
            }, List.range(0, n + 1))
        }, points))

    /// 球の上にほぼ均等に散らした向きの k 番目。
    def spread(n: Int32, k: Int32): Vec3.Vec3 =
        let y = 1.0 - (real(k) + 0.5) / real(n) * 2.0;
        let r = Num.sqrt(Float64.max(0.0, 1.0 - y * y));
        v(r * Num.cos(golden(k)), y, r * Num.sin(golden(k)))

    /// 上ほど明るく、下と内側ほど暗い緑。
    def leafy(deep: Color, light: Color, low: Float64, high: Float64, p: Vec3.Vec3, up: Float64): Color =
        Color.mix(deep, light, Num.clamp01(0.12 + 0.62 * Num.clamp01((p#y - low) / (high - low)) + 0.3 * Float64.max(0.0, up)))

    /// 葉を描いた板を、かたまりの表面に count 枚ほど散らす。法線は全体の丸みに合わせ、板の向きで明るさがばらつかないようにする。
    def leafShell(seed: Int32, count: Int32, wide: Float64, center: Vec3.Vec3, color: (Vec3.Vec3, Float64) -> Color, lumps: List[Lump]): List[Patch] =
        let total = List.foldLeft((s, l) -> s + l#size#x * l#size#y, 0.0, lumps);
        List.zip(List.range(0, List.length(lumps)), lumps) |> List.flatMap(x -> {
            let (i, l) = x;
            let n = Num.roundInt(real(count) * l#size#x * l#size#y / total);
            List.filterMap(k -> {
                let s = j -> jitter(k * 7 + j, i * 13 + seed);
                let d = Vec3.normalized(Vec3.add(spread(n, k), by(0.35, v(s(0), s(1), s(2)))));
                let p = Vec3.add(l#at, by(0.96 + 0.2 * s(3), times(d, l#size)));
                let isBuried = List.exists(o -> { let q = Vec3.sub(p, o#at); Vec3.length(v(q#x / o#size#x, q#y / o#size#y, q#z / o#size#z)) < 0.72 }, lumps);
                if (isBuried) None
                else {
                    let face = Vec3.normalized(Vec3.add(d, by(0.85, v(s(4), s(5) + 0.25, s(6)))));
                    let x1 = Vec3.normalized(Vec3.cross(v(0.0, 1.0, 0.0), face));
                    let y1 = Vec3.cross(face, x1);
                    let (sn, cs) = (Num.sin(Num.tau() * s(7)), Num.cos(Num.tau() * s(7)));
                    let k1 = wide * (1.02 + 0.45 * s(8));
                    let (right, up) = (by(k1, Vec3.add(by(cs, x1), by(sn, y1))), by(k1, Vec3.sub(by(cs, y1), by(sn, x1))));
                    let corner = (a, b) -> {
                        let q = Vec3.add(p, Vec3.add(by(a, right), by(b, up)));
                        { p = q, n = Vec3.normalized(Vec3.add(by(0.55, Vec3.normalized(Vec3.sub(q, center))), by(0.45, d))), c = Shapes.shade(1.0 + 0.16 * s(9), color(q, d#y)), uv = { x = 0.5 + 0.5 * a, y = 0.5 + 0.5 * b } }
                    };
                    Some(bothSides({ verts = corner(-1.0, -1.0) :: corner(1.0, -1.0) :: corner(1.0, 1.0) :: corner(-1.0, 1.0) :: Nil, faces = 0 :: 1 :: 2 :: 0 :: 2 :: 3 :: Nil }))
                }
            }, List.range(0, n))
        })

    /// ゆるいこぶのある、なめらかなかたまり。
    def blob(seed: Float64, color: (Vec3.Vec3, Float64) -> Color, l: Lump): Patch =
        let (rows, n) = (5, 9);
        skin(List.map(j -> List.map(k -> {
            let (a, b) = (Num.tau() * real(k) / real(n), Num.pi() * real(j) / real(rows));
            let d = v(Num.sin(b) * Num.sin(a), 0.0 - Num.cos(b), Num.sin(b) * Num.cos(a));
            let p = Vec3.add(l#at, by(1.0 + 0.07 * Num.sin(5.0 * d#x + seed) * Num.cos(5.5 * d#z + 2.0 * seed), times(d, l#size)));
            { p = p, n = Vec3.normalized(v(d#x / l#size#x, d#y / l#size#y, d#z / l#size#z)), c = color(p, d#y), uv = { x = 2.0 * real(k) / real(n), y = 0.2 * real(j) } }
        }, List.range(0, n + 1)), List.range(0, rows + 1)))

    /// しなって垂れる葉 1 枚。a は倒れる向き。
    def blade(steps: Int32, root: Vec3.Vec3, a: Float64, tall: Float64, lean: Float64, wide: Float64, c0: Color, c1: Color): Patch =
        let d = around(a);
        let side = v(d#z, 0.0, 0.0 - d#x);
        bothSides(skin(List.map(j -> {
            let t = real(j) / real(steps);
            let p = Vec3.add(root, Vec3.add(by(lean * t * t, d), v(0.0, tall * t - 0.22 * lean * t * t * t, 0.0)));
            let w = wide * (1.0 - t) * (1.0 + 0.9 * t);
            List.map(k -> { p = Vec3.add(p, by(k * w, side)), n = Vec3.normalized(Vec3.add(v(0.0, 1.0, 0.0), by(0.35, d))), c = Color.mix(c0, c1, t), uv = Vec2.zero() }, -1.0 :: 1.0 :: Nil)
        }, List.range(0, steps + 1))))

    // ---- 木 ----

    def bark(): Color = rgb(112, 84, 60)
    def barkTop(): Color = rgb(150, 120, 88)

    def crown(): List[Lump] =
        let l = (x, y, z, a, b, c) -> { at = v(x, y, z), size = v(a, b, c) };
        l(0.0, 1.9, 0.0, 0.86, 0.82, 0.86) :: l(0.62, 1.68, 0.3, 0.54, 0.5, 0.54) :: l(-0.64, 1.74, 0.08, 0.56, 0.52, 0.56) :: l(-0.08, 1.56, 0.66, 0.52, 0.47, 0.5) ::
            l(0.12, 1.66, -0.66, 0.55, 0.5, 0.52) :: l(0.34, 2.32, 0.2, 0.54, 0.48, 0.52) :: l(-0.34, 2.4, -0.08, 0.54, 0.48, 0.52) :: l(0.5, 2.02, -0.42, 0.48, 0.45, 0.46) :: Nil

    /// 広葉樹の葉。
    def crownLeaves(): Mesh3d.Mesh3d =
        toMesh(leafShell(5, 180, 0.41, v(0.0, 1.6, 0.0), (p, up) -> leafy(rgb(78, 120, 60), rgb(168, 204, 102), 1.0, 2.8, p, up), crown()))

    def treeTrunk(): Mesh3d.Mesh3d =
        let limb = (i, x, y, z) -> tube(4, bark(), barkTop(), (v(0.0, 0.72 + 0.06 * real(i), 0.0), 0.066) :: (v(0.5 * x, 1.08, 0.5 * z), 0.048) :: (v(x, y, z), 0.025) :: Nil);
        toMesh(tube(6, bark(), barkTop(), (v(0.0, -0.1, 0.0), 0.2) :: (v(0.03, 0.35, 0.02), 0.125) :: (v(-0.02, 0.85, 0.0), 0.1) :: (v(0.03, 1.5, 0.02), 0.07) :: Nil)
            :: limb(0, 0.5, 1.45, 0.16) :: limb(1, -0.5, 1.5, -0.1) :: limb(2, 0.04, 1.4, 0.5) :: limb(3, 0.0, 1.45, -0.52) :: Nil)

    def cedarTrunk(): Mesh3d.Mesh3d =
        toMesh(tube(6, bark(), barkTop(), (v(0.0, -0.1, 0.0), 0.15) :: (v(0.0, 0.5, 0.0), 0.1) :: (v(0.0, 1.0, 0.0), 0.08) :: Nil) :: Nil)

    // WhyNot: 傘の裏を作らない。見下ろす画面では見えない。
    /// 杉の葉。枝先が波うって垂れる傘を、下から重ねる。
    def cedarLeaves(): Mesh3d.Mesh3d =
        let n = 16;
        let skirt = (seed, y, r, h) -> skin(List.map(row -> {
            let (k, rise, out, up) = row;
            List.map(i -> {
                let a = Num.tau() * real(i) / real(n);
                let isTip = Int32.modulo(i, 2) == 1;
                let reach = r * k * (1.0 + (if (isTip) 0.1 else -0.055)) * (1.0 + 0.05 * Num.sin(3.0 * a + seed));
                let p = Vec3.add(by(reach, around(a)), v(0.0, y + h * rise - (if (isTip and k > 0.5) 0.05 else 0.0), 0.0));
                let normal = Vec3.normalized(Vec3.add(by(out, around(a)), v(0.0, up, 0.0)));
                { p = p, n = normal, c = leafy(rgb(44, 80, 54), rgb(112, 152, 88), 0.4, 3.4, p, normal#y), uv = { x = 2.0 * real(i) / real(n), y = 0.5 * rise } }
            }, List.range(0, n + 1))
        }, (1.0, -0.1, 0.85, 0.4) :: (0.86, 0.1, 0.85, 0.44) :: (0.45, 0.52, 0.85, 0.54) :: (0.0, 1.0, 0.85, 0.65) :: Nil));
        toMesh(skirt(0.0, 0.62, 0.92, 0.72) :: skirt(1.3, 1.02, 0.8, 0.7) :: skirt(2.6, 1.42, 0.67, 0.68) :: skirt(3.9, 1.82, 0.54, 0.66) :: skirt(5.2, 2.2, 0.41, 0.62) :: skirt(6.5, 2.56, 0.28, 0.72) :: Nil)

    // ---- 茂み ----

    def mound(): List[Lump] =
        let l = (x, y, z, a, b, c) -> { at = v(x, y, z), size = v(a, b, c) };
        l(0.0, 0.36, 0.0, 0.56, 0.42, 0.52) :: l(0.44, 0.26, 0.2, 0.36, 0.3, 0.36) :: l(-0.4, 0.28, 0.16, 0.38, 0.32, 0.34) :: l(0.05, 0.26, -0.38, 0.4, 0.3, 0.32) :: l(0.02, 0.22, 0.42, 0.34, 0.25, 0.28) :: Nil

    /// 茂みの暗い芯。
    def bushCore(): Mesh3d.Mesh3d =
        toMesh(List.mapWithIndex((i, l) -> blob(2.1 * real(i), (p, up) -> leafy(rgb(68, 104, 50), rgb(152, 186, 92), 0.0, 0.85, p, up), { size = by(0.9, l#size) | l }), mound()))

    def bushLeaves(): Mesh3d.Mesh3d =
        toMesh(leafShell(12, 84, 0.2, v(0.0, 0.1, 0.0), (p, up) -> leafy(rgb(84, 124, 58), rgb(172, 204, 104), 0.0, 0.85, p, up), mound()))

    // ---- 水ぎわと草地 ----

    /// 穂のあるヨシの株。
    def reeds(): Mesh3d.Mesh3d =
        let (deep, light, ear) = (rgb(84, 110, 56), rgb(156, 174, 90), rgb(186, 152, 118));
        let leaves = List.map(i -> {
            let root = by(0.3 * Num.sqrt(scatter(i, 41)), around(golden(i)));
            blade(3, Vec3.add(root, v(0.0, -0.03, 0.0)), golden(i) + jitter(i, 43), 1.05 + 0.5 * scatter(i, 44), 0.16 + 0.5 * scatter(i, 45), 0.036, deep, light)
        }, List.range(0, 16));
        let stems = List.flatMap(i -> {
            let d = around(2.1 * real(i) + scatter(i, 51));
            let q = 0.2 * scatter(i, 52);
            let top = Vec3.add(by(q + 0.12, d), v(0.0, 1.5 + 0.35 * scatter(i, 53), 0.0));
            tube(3, deep, light, (Vec3.add(by(q, d), v(0.0, -0.03, 0.0)), 0.014) :: (top, 0.008) :: Nil)
                :: List.map(k -> blade(2, Vec3.add(top, v(0.0, -0.1, 0.0)), 2.1 * real(k) + real(i), 0.34, 0.1, 0.05, ear, Shapes.shade(1.12, ear)), List.range(0, 3))
        }, List.range(0, 6));
        toMesh(leaves ::: stems)

    /// 小さな花の混じる草の株。
    def grass(): Mesh3d.Mesh3d =
        let (deep, light, petal) = (rgb(84, 126, 54), rgb(160, 196, 92), rgb(250, 248, 235));
        let leaves = List.map(i -> {
            let root = by(0.2 * Num.sqrt(scatter(i, 61)), around(golden(i)));
            blade(2, Vec3.add(root, v(0.0, -0.02, 0.0)), golden(i) + jitter(i, 63), 0.3 + 0.24 * scatter(i, 64), 0.1 + 0.2 * scatter(i, 65), 0.024, deep, light)
        }, List.range(0, 14));
        let flowers = List.flatMap(i -> {
            let d = around(1.7 * real(i) + scatter(i, 71));
            let q = 0.1 + 0.1 * scatter(i, 72);
            let top = Vec3.add(by(q + 0.05, d), v(0.0, 0.4 + 0.14 * scatter(i, 73), 0.0));
            tube(3, deep, light, (by(q, d), 0.007) :: (top, 0.005) :: Nil) :: List.map(k -> blade(1, top, Num.tau() * real(k) / 5.0, 0.012, 0.065, 0.026, rgb(240, 200, 90), petal), List.range(0, 5))
        }, List.range(0, 3));
        toMesh(leaves ::: flowers)

    // ---- 絵と材質 ----

    /// 葉 1 枚。x・y は付け根、a は向き、tone は明るさ。
    type alias Leaf = { x = Float64, y = Float64, a = Float64, long = Float64, wide = Float64, tone = Float64 }

    def side(): Int32 = 256

    // WhyNot: 画素ごとに全部の葉を調べない。葉ごとに、その葉が入る四角の中だけを塗る。
    /// 葉を後の物ほど手前に重ねて塗る。返すのは (明るさ, 抜き)。isTiled なら端で反対側へ続ける。
    def painted(isTiled: Bool, ground: Float64, leaves: List[Leaf]): (Vector[Float64], Vector[Float64]) = region rc {
        let n = side();
        let tones = Array.repeat(rc, n * n, ground);
        let cover = Array.repeat(rc, n * n, 0.0);
        foreach (l <- leaves) {
            let (cs, sn) = (Num.cos(l#a), Num.sin(l#a));
            let (ex, ey) = (l#x + cs * l#long, l#y + sn * l#long);
            let lo = (a, b) -> Num.floorInt(Float64.min(a, b) - l#wide);
            let hi = (a, b) -> Num.floorInt(Float64.max(a, b) + l#wide) + 1;
            foreach (y <- List.range(lo(l#y, ey), hi(l#y, ey)))
                foreach (x <- List.range(lo(l#x, ex), hi(l#x, ex))) {
                    let (dx, dy) = (real(x) - l#x, real(y) - l#y);
                    let t = (dx * cs + dy * sn) / l#long;
                    let off = Float64.abs(dy * cs - dx * sn);
                    let edge = 2.0 * t * (1.0 - t) * l#wide - off;
                    if (edge > 0.0 and (isTiled or (x >= 0 and y >= 0 and x < n and y < n))) {
                        let at = Int32.modulo(y, n) * n + Int32.modulo(x, n);
                        // 真ん中の筋だけ少し明るい
                        Array.put(l#tone + (if (off < 0.7) 0.06 else 0.0), at, tones);
                        Array.put(1.0, at, cover)
                    } else ()
                }
        };
        (Array.toVector(tones), Array.toVector(cover))
    }

    /// 1 枚の絵に 3 つの模様を入れる。R と A は葉の小枝（A が抜き）、G は葉の重なりのむら、B は葉の落ちた小枝の抜き。
    def leafMap(): Option[Texture3d.Texture3d] =
        let n = real(side());
        let twig = List.flatMap(k -> List.map(b -> {
            let q = (real(7 - k) + 0.6) / 8.0;
            let a = Num.tau() * real(b) / 9.0 + 0.5 * jitter(b, 81);
            let long = n * (0.3 + 0.17 * scatter(b, 82));
            { x = n / 2.0 + Num.cos(a) * long * q, y = n / 2.0 + Num.sin(a) * long * q, a = a + (if (Int32.modulo(k, 2) == 0) 1.0 else -1.0) * (0.75 + 0.5 * scatter(b, 83 + k)),
              long = n * (0.145 - 0.03 * q), wide = n * 0.054, tone = 0.66 + 0.16 * (1.0 - q) + 0.18 * scatter(k, 90 + b) }
        }, List.range(0, 9)), List.range(0, 8));
        let heap = List.map(k -> { x = n * scatter(k, 101), y = n * scatter(k, 102), a = Num.tau() * scatter(k, 103), long = 22.0, wide = 11.0, tone = 0.68 + 0.32 * scatter(k, 104) }, List.range(0, 700));
        let (tone, cover) = painted(false, 0.84, twig);
        let (mass, _) = painted(true, 0.8, heap);
        // 葉の落ちた小枝。真ん中から出る枝に、細い枝を左右へ付ける
        let stick = (x, y, a, long, wide) -> { x = x, y = y, a = a, long = long, wide = wide, tone = 1.0 };
        let (_, bones) = painted(false, 0.0, List.flatMap(b -> {
            let a = Num.tau() * real(b) / 5.0 + 0.6 * jitter(b, 111);
            let long = n * (0.38 + 0.1 * scatter(b, 112));
            stick(n / 2.0, n / 2.0, a, long, 11.0) :: List.map(k -> {
                let q = long * (0.28 + 0.22 * real(k));
                stick(n / 2.0 + q * Num.cos(a), n / 2.0 + q * Num.sin(a), a + (if (Int32.modulo(k, 2) == 0) 1.0 else -1.0) * (0.5 + 0.4 * scatter(b, 113 + k)), n * (0.22 - 0.03 * real(k)), 7.5)
            }, List.range(0, 3))
        }, List.range(0, 5)));
        let byte = x -> Num.clampInt(0, 255, Num.roundInt(255.0 * x));
        Texture3d.fromArgb(side(), side(), Vector.init(i ->
            Int32.bitwiseOr(Int32.leftShift(byte(Vector.get(i, cover)), 24), Int32.bitwiseOr(Int32.leftShift(byte(Vector.get(i, tone)), 16), Int32.bitwiseOr(Int32.leftShift(byte(Vector.get(i, mass)), 8), byte(Vector.get(i, bones))))), side() * side()))
            |> Result.toOption

    def looks(): Looks =
        let map = leafMap();
        let name = Option.map(Texture3d.name, map) |> Option.getWithDefault("");
        let tex = chan -> Field.Sampler({ filter = FilterMode.Linear, of = Field.Tex({ name = name, chan = chan }) });
        let tinted = (title, tone, alpha) -> {
            let mul = (a, b) -> Field.Bin({ op = BinOp.Mul, a = a, b = b });
            let add = (a, b) -> Field.Bin({ op = BinOp.Add, a = a, b = b });
            let blend = (a, b, k) -> Field.Blend({ a = a, b = b, by = k });
            // 雪は上を向いた面に積もる。葉の模様で、ふちを崩す
            let snow = mul(Field.Param({ name = "snow" }), Field.Smoothstep({ lo = 0.22, hi = 0.58, of = add(Field.Normal({ axis = Axis3.Y }), mul(add(tone, Field.Const(-0.85)), Field.Const(1.1))) }));
            // 花は、葉と同じ明るさの付き方のまま色だけを替える
            let petal = pink -> mul(Field.Const(pink), add(Field.Const(0.5), mul(Field.VertexColor({ chan = TexChan.G }), Field.Const(0.75))));
            let of = (chan, twig, pink, white) -> blend(mul(blend(blend(Field.VertexColor({ chan = chan }), petal(pink), Field.Param({ name = "bloom" })), Field.Const(twig), Field.Param({ name = "bare" })), tone), Field.Const(white), snow);
            Scene3d.material({ name = title, cycleRate = 0.0, bindings = Nil, out = Out.Fill({ shade = Shade.Rgb({ r = of(TexChan.R, 0.40, 1.27, 0.88), g = of(TexChan.G, 0.33, 1.04, 0.92), b = of(TexChan.B, 0.29, 1.03, 0.99) }), alpha = alpha }) })
                |> Scene3d.withMetallicRoughness(0.0, 0.95)
        };
        let breeze = (strength, high, m) -> Scene3d.withWind({ strength = strength, frequency = 0.28, wavelength = 7.0, weight = Scene3d.WindWeight.Height(high) | Scene3d.defaultWind() }, m);
        // 葉は、模様の暗い物から順に落ちる
        let fewer = Field.Smoothstep({ lo = 0.0, hi = 0.02, of = Field.Bin({ op = BinOp.Sub, a = tex(TexChan.R), b = Field.Bin({ op = BinOp.Mul, a = Field.Param({ name = "bare" }), b = Field.Const(1.02) }) }) });
        let bones = Field.Bin({ op = BinOp.Mul, a = tex(TexChan.B), b = Field.Smoothstep({ lo = 0.35, hi = 0.75, of = Field.Param({ name = "bare" }) }) });
        { leaf = tinted("leaf", tex(TexChan.R), Field.Bin({ op = BinOp.Max, a = Field.Bin({ op = BinOp.Mul, a = tex(TexChan.A), b = fewer }), b = bones })) |> Scene3d.withAlphaCutoff(0.42) |> breeze(0.05, 2.5), mass = tinted("leaf_mass", tex(TexChan.G), Field.Const(1.0)),
          blade = tinted("blade", Field.Const(1.0), Field.Const(1.0)) |> breeze(0.06, 1.2), solid = tinted("solid", Field.Const(1.0), Field.Const(1.0)), textures = Option.toList(map) }
}
