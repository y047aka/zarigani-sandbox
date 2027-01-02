/// 池の地形。横 24・縦 27 マスの盤（1 マス 2.5 m 四方）に、池・堤・陸を置く。縦は -11（上流）から 15（堤の下）まで。マスは池の中の通し番号で指す。
mod Site {
    use fge::Num

    enum Site with Eq, Order, ToString {
        case Terrace
        case Valley
        case Fringe
        case Lake
    }

    pub enum Terrain with Eq, ToString { case Land case Embankment case Water }

    pub enum Shore with Eq, ToString { case Dam case Natural case Offshore }

    pub enum Footing with Eq, ToString {
        case Submerged(Float64)
        case Exposed
    }

    pub type alias Tile = { x = Int32, y = Int32, depth = Float64, ceiling = Float64, shore = Shore, near = List[Int32] }

    pub type alias Chart = { site = Site, tiles = Vector[Tile], grid = Vector[Int32], terrain = Vector[Terrain], plots = List[List[Int32]], outfall = Int32, room = Float64 }

    pub def cols(): Int32 = 24
    def rows(): Int32 = 27
    /// 盤のいちばん上流の行。
    def top(): Int32 = -11

    pub def name(site: Site): String = match site {
        case Site.Terrace => "棚田の小さな池"
        case Site.Valley => "谷あいのため池"
        case Site.Fringe => "里はずれの池"
        case Site.Lake => "下の大きな池"
    }

    pub def maxDrawdown(site: Site): Float64 = match site {
        case Site.Terrace => 0.6
        case Site.Valley => 2.85
        case Site.Fringe => 1.3
        case Site.Lake => 2.85
    }

    /// 田んぼへ水を送る夏に下がる水位（m）。
    pub def summerDrop(site: Site): Float64 = match site {
        case Site.Terrace => 0.1
        case _ => 0.25
    }

    /// 谷すじの上の点（盤の座標）と、そこでの水面の幅の半分。
    type alias Bend = { x = Float64, y = Float64, half = Float64 }

    /// courses は堤から上流へたどる谷すじ（2 本めは枝の入り江）。head は池の上流の端・reach は底が深くなりきるまでの岸からの距離・slope は深さ（m）。
    type alias Basin = { courses = List[List[Bend]], head = Float64, reach = Float64, slope = Float64, wobble = Float64 }

    // WhyNot: 堤を池のいちばん広い所に置かない。谷のくびれをせき止めるので、短い堤の奥で水面が広がる。
    def basin(site: Site): Basin =
        let b = (x, y, half) -> { x = x, y = y, half = half };
        match site {
            case Site.Terrace => { courses = (b(11.5, 13.8, 1.5) :: b(11.0, 10.0, 2.75) :: b(11.9, 6.8, 2.0) :: b(13.0, 4.6, 1.1) :: Nil) :: Nil, head = 4.6, reach = 2.2, slope = 0.66, wobble = 0.5 }
            case Site.Valley => { courses = (b(11.5, 14.0, 2.6) :: b(11.2, 7.6, 6.5) :: b(11.4, 2.4, 5.2) :: b(14.2, -3.0, 4.2) :: b(16.8, -7.8, 2.4) :: Nil)
                :: (b(7.6, 2.0, 3.8) :: b(3.2, -2.4, 2.3) :: Nil) :: Nil, head = -7.8, reach = 6.2, slope = 1.5, wobble = 1.0 }
            case Site.Fringe => { courses = (b(11.5, 14.0, 1.9) :: b(11.2, 9.4, 3.9) :: b(10.4, 5.6, 3.0) :: b(8.8, 2.4, 1.7) :: Nil) :: Nil, head = 2.4, reach = 3.7, slope = 0.87, wobble = 0.5 }
            case Site.Lake => { courses = (b(11.5, 14.0, 2.7) :: b(11.7, 7.7, 6.6) :: b(13.8, 2.8, 5.4) :: b(17.4, -2.0, 4.0) :: b(20.2, -5.6, 2.2) :: Nil)
                :: (b(8.2, 3.8, 4.2) :: b(5.6, 1.6, 2.3) :: Nil) :: Nil, head = -5.6, reach = 6.2, slope = 1.5, wobble = 1.0 }
        }

    /// 谷すじの真ん中が、その行で通る x。
    pub def axisAt(site: Site, y: Float64): Float64 =
        let main = List.head(basin(site)#courses) |> Option.getWithDefault(Nil);
        List.zip(main, List.drop(1, main)) |> List.foldLeft((x, leg) -> {
            let (a, b) = leg;
            if (y > a#y) x else Num.lerp(a#x, b#x, Num.clamp01((y - a#y) / (b#y - a#y)))
        }, 11.5)

    /// 谷すじの 1 本から見た、岸からの距離。
    def offCourse(course: List[Bend], x: Float64, y: Float64): Float64 =
        List.zip(course, List.drop(1, course)) |> List.foldLeft((d, leg) -> {
            let (a, b) = leg;
            let (dx, dy) = (b#x - a#x, b#y - a#y);
            let t = Num.clamp01(((x - a#x) * dx + (y - a#y) * dy) / (dx * dx + dy * dy));
            let (ex, ey) = (x - a#x - t * dx, y - a#y - t * dy);
            Float64.min(d, Num.sqrt(ex * ex + ey * ey) - Num.lerp(a#half, b#half, t))
        }, 99.0)

    /// 岸からの距離（マス）。水の中では負。盤のマスの間の点でも引ける。
    pub def offshore(site: Site, x: Float64, y: Float64): Float64 =
        let b = basin(site);
        // 入り江の付け根は、角を立てずにつなぐ
        let d = List.foldLeft((near, c) -> {
            let far = offCourse(c, x, y);
            let h = Float64.max(0.0, 2.0 - Float64.abs(near - far)) / 2.0;
            Float64.min(near, far) - 0.5 * h * h
        }, 99.0, b#courses);
        d + b#wobble * (0.22 * Num.sin(1.1 * x + 0.6 * y + 0.4) + 0.16 * Num.sin(1.9 * y - 0.8 * x + 1.3))

    /// 満水のときの深さ（m）。岸の外では負。上流ほど浅い。
    def depthAt(site: Site, x: Float64, y: Float64): Float64 = depthBy(site, offshore(site, x, y), y)

    /// 浅い棚から落ちこむ深み。dig は掘り下げる深さ（m）、shelf と full は岸からの距離（マス）で、shelf までが棚・full より先がいちばん深い。
    /// 上流の端から start マスまでは浅場のままで、until マスまでに深くなりきる。
    type alias Hollow = { dig = Float64, shelf = Float64, full = Float64, start = Float64, until = Float64 }

    // WhyNot: 池ぜんたいを同じ割合で深くしない。歩ける浅場と、水草の育つ所が半分になってしまう。
    def hollow(site: Site): Hollow = match site {
        case Site.Terrace => { dig = 0.0, shelf = 1.0, full = 2.0, start = 0.0, until = 1.0 }
        case Site.Valley => { dig = 1.5, shelf = 1.0, full = 4.5, start = 5.0, until = 17.0 }
        case Site.Fringe => { dig = 0.6, shelf = 0.8, full = 3.2, start = 4.0, until = 9.0 }
        case Site.Lake => { dig = 1.5, shelf = 1.0, full = 4.5, start = 6.0, until = 14.0 }
    }

    /// 岸からの距離 away が分かっている点の、満水のときの深さ。
    pub def depthBy(site: Site, away: Float64, y: Float64): Float64 =
        let b = basin(site);
        let h = hollow(site);
        let sink = smooth((0.0 - away - h#shelf) / (h#full - h#shelf)) * smooth((y - b#head - h#start) / (h#until - h#start));
        h#dig * sink + 0.1 + b#slope * Float64.min(1.0, 0.0 - away / b#reach) * (0.35 + 0.65 * Num.clamp01((y - b#head) / (13.0 - b#head)))

    /// 0 から 1 へ、両端をなだらかにしてつなぐ。
    def smooth(x: Float64): Float64 = let t = Num.clamp01(x); t * t * (3.0 - 2.0 * t)

    /// 堤の長さの半分。堤の真ん中は盤の x = 11.5。
    pub def damHalf(site: Site): Float64 = match site {
        case Site.Terrace => 2.4
        case Site.Valley => 4.0
        case Site.Fringe => 2.9
        case Site.Lake => 4.2
    }

    def isOn(x: Int32, y: Int32): Bool = x >= 0 and y >= top() and x < cols() and y < top() + rows()

    def terrainAt(site: Site, x: Int32, y: Int32): Terrain =
        if (not isOn(x, y)) Terrain.Land
        else if (y == 14 and Float64.abs(Int32.toFloat64(x) - 11.5) < damHalf(site) + 1.0) Terrain.Embankment
        else if (y <= 13 and offshore(site, Int32.toFloat64(x), Int32.toFloat64(y)) < 0.0) Terrain.Water
        else Terrain.Land

    pub def chart(site: Site): Chart =
        let terrain = Vector.init(i -> terrainAt(site, Int32.modulo(i, cols()), i / cols() + top()), cols() * rows());
        let grid = Vector.scanLeft((n, t) -> if (t == Terrain.Water) n + 1 else n, 0, terrain)
            |> Vector.zip(terrain)
            |> Vector.map(p -> if (fst(p) == Terrain.Water) snd(p) else -1);
        let tiles = Vector.range(0, cols() * rows())
            |> Vector.filter(i -> Vector.get(i, terrain) == Terrain.Water)
            |> Vector.map(i -> tileOf(site, grid, Int32.modulo(i, cols()), i / cols() + top()));
        { site = site, tiles = tiles, grid = grid, terrain = terrain, plots = plotsOf(grid, tiles), outfall = outfallOf(tiles), room = Int32.toFloat64(Vector.length(tiles)) / Int32.toFloat64(valleyCells()) }

    def tileOf(site: Site, grid: Vector[Int32], x: Int32, y: Int32): Tile =
        let around = List.flatMap(dy -> List.map(dx -> terrainAt(site, x + dx, y + dy), -1 :: 0 :: 1 :: Nil), -1 :: 0 :: 1 :: Nil);
        let depth = depthAt(site, Int32.toFloat64(x), Int32.toFloat64(y));
        { x = x, y = y, depth = depth,
          ceiling = if (depth < 0.6) 1.0 else if (depth < 1.1) 0.6 else 0.15,
          shore = if (List.memberOf(Terrain.Embankment, around)) Shore.Dam
                  else if (List.memberOf(Terrain.Land, around)) Shore.Natural else Shore.Offshore,
          near = ((0, -1) :: (0, 1) :: (-1, 0) :: (1, 0) :: Nil)
              |> List.filterMap(d -> lookup(grid, x + fst(d), y + snd(d))) }

    def lookup(grid: Vector[Int32], x: Int32, y: Int32): Option[Int32] =
        if (not isOn(x, y)) None
        else match Vector.get((y - top()) * cols() + x, grid) {
            case -1 => None
            case k => Some(k)
        }

    /// 盤の (x, y) にある池のマス。
    pub def cellAt(x: Int32, y: Int32, c: Chart): Option[Int32] = lookup(c#grid, x, y)

    pub def tile(k: Int32, c: Chart): Tile = Vector.get(k, c#tiles)

    pub def size(c: Chart): Int32 = Vector.length(c#tiles)

    pub def cells(c: Chart): List[Int32] = List.range(0, size(c))

    pub def terrainOf(x: Int32, y: Int32, c: Chart): Terrain =
        if (not isOn(x, y)) Terrain.Land else Vector.get((y - top()) * cols() + x, c#terrain)

    /// 谷あいのため池を 1 とした広さ。在来種の目標と放流の効き目がこれに比例する。
    pub def roominess(c: Chart): Float64 = c#room

    def valleyCells(): Int32 =
        List.range(0, cols() * rows()) |> List.count(i -> terrainAt(Site.Valley, Int32.modulo(i, cols()), i / cols() + top()) == Terrain.Water)

    pub def plotWidth(): Int32 = 4
    pub def plotHeight(): Int32 = 3

    /// 水草の囲いを置ける、深さ 60 cm 未満の 4×3 マスの並び。
    def plotsOf(grid: Vector[Int32], tiles: Vector[Tile]): List[List[Int32]] =
        let plotAt = (x, y) -> {
            let inside = List.flatMap(dy -> List.filterMap(dx -> lookup(grid, x + dx, y + dy), List.range(0, plotWidth())), List.range(0, plotHeight()));
            if (List.length(inside) == plotWidth() * plotHeight() and List.forAll(k -> Vector.get(k, tiles)#depth < 0.6, inside)) Some(inside) else None
        };
        List.flatMap(y -> List.filterMap(x -> plotAt(x, y), List.range(0, cols() - plotWidth() + 1)), List.range(top(), top() + rows() - plotHeight() + 1))

    /// 水路の口。堤のそばで、盤の x = 15 にいちばん近いマス。
    def outfallOf(tiles: Vector[Tile]): Int32 =
        let score = t -> 100 * (16 - t#y) + Int32.abs(t#x - 15);
        Vector.mapWithIndex((i, t) -> (score(t), i), tiles) |> Vector.minimum |> Option.map(snd) |> Option.getWithDefault(0)

    pub def footing(drawdown: Float64, t: Tile): Footing =
        let d = t#depth - drawdown;
        if (d <= 0.03) Footing.Exposed else Footing.Submerged(d)

    pub def isExposed(f: Footing): Bool = f == Footing.Exposed
}
