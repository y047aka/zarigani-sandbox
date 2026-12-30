/// 池の地形。24×16 マスの盤（1 マス 2.5 m 四方）に、池・堤・陸を置く。マスは池の中の通し番号で指す。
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

    pub type alias Chart = { site = Site, tiles = Vector[Tile], grid = Vector[Int32], terrain = Vector[Terrain], plots = List[List[Int32]], outfall = Int32 }

    pub def cols(): Int32 = 24
    pub def rows(): Int32 = 16

    pub def name(site: Site): String = match site {
        case Site.Terrace => "棚田の小さな池"
        case Site.Valley => "谷あいのため池"
        case Site.Fringe => "里はずれの池"
        case Site.Lake => "下の大きな池"
    }

    pub def maxDrawdown(site: Site): Float64 = match site {
        case Site.Terrace => 0.6
        case Site.Valley => 1.4
        case Site.Fringe => 0.8
        case Site.Lake => 1.4
    }

    /// 田んぼへ水を送る夏に下がる水位（m）。
    pub def summerDrop(site: Site): Float64 = match site {
        case Site.Terrace => 0.1
        case _ => 0.25
    }

    def basin(site: Site): { halfWidth = Float64, length = Float64, slope = Float64 } = match site {
        case Site.Terrace => { halfWidth = 4.4, length = 5.0, slope = 0.62 }
        case Site.Valley => { halfWidth = 11.8, length = 13.6, slope = 1.45 }
        case Site.Fringe => { halfWidth = 6.2, length = 6.4, slope = 0.85 }
        case Site.Lake => { halfWidth = 11.8, length = 13.6, slope = 1.45 }
    }

    // WhyNot: 下の大きな池を谷あいの池と同じ向きにしない。左右を返して、別の池に見せる。
    /// 池の中心からの近さ（1 で岸）。盤のマスの間の点でも引ける。
    pub def radiusAt(site: Site, x: Float64, y: Float64): Float64 =
        let b = basin(site);
        let fx = (x + 0.5 - 12.0) / b#halfWidth;
        let fy = (y + 0.5 - 14.0) / b#length;
        let theta = if (site == Site.Lake) Num.atan2(fy, 0.0 - fx) else Num.atan2(fy, fx);
        let wobble = 1.0 + 0.07 * Num.sin(3.0 * theta + 0.4) + 0.05 * Num.sin(7.0 * theta + 1.3);
        Num.sqrt(fx * fx + fy * fy) * wobble

    /// 満水のときの深さ（m）。岸の外では負。
    pub def depthAt(site: Site, x: Float64, y: Float64): Float64 =
        0.1 + basin(site)#slope * (1.0 - radiusAt(site, x, y)) * (0.5 + 0.5 * y / 13.0)

    def terrainAt(site: Site, x: Int32, y: Int32): Terrain =
        if (x < 0 or y < 0 or x >= cols() or y >= rows()) Terrain.Land
        else if (y == 14 and x >= 1 and x <= 22) Terrain.Embankment
        else if (y <= 13 and radiusAt(site, Int32.toFloat64(x), Int32.toFloat64(y)) < 1.0) Terrain.Water
        else Terrain.Land

    pub def chart(site: Site): Chart =
        let terrain = Vector.init(i -> terrainAt(site, Int32.modulo(i, cols()), i / cols()), cols() * rows());
        let grid = Vector.scanLeft((n, t) -> if (t == Terrain.Water) n + 1 else n, 0, terrain)
            |> Vector.zip(terrain)
            |> Vector.map(p -> if (fst(p) == Terrain.Water) snd(p) else -1);
        let tiles = Vector.range(0, cols() * rows())
            |> Vector.filter(i -> Vector.get(i, terrain) == Terrain.Water)
            |> Vector.map(i -> tileOf(site, grid, Int32.modulo(i, cols()), i / cols()));
        { site = site, tiles = tiles, grid = grid, terrain = terrain, plots = plotsOf(grid, tiles), outfall = outfallOf(tiles) }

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
        if (x < 0 or y < 0 or x >= cols() or y >= rows()) None
        else match Vector.get(y * cols() + x, grid) {
            case -1 => None
            case k => Some(k)
        }

    /// 盤の (x, y) にある池のマス。
    pub def cellAt(x: Int32, y: Int32, c: Chart): Option[Int32] = lookup(c#grid, x, y)

    pub def tile(k: Int32, c: Chart): Tile = Vector.get(k, c#tiles)

    pub def size(c: Chart): Int32 = Vector.length(c#tiles)

    pub def cells(c: Chart): List[Int32] = List.range(0, size(c))

    pub def terrainOf(x: Int32, y: Int32, c: Chart): Terrain =
        if (x < 0 or y < 0 or x >= cols() or y >= rows()) Terrain.Land else Vector.get(y * cols() + x, c#terrain)

    // WhyNot: 谷あいの池を毎回数えない。広さの基準は地形の決まりで動かない。
    /// 谷あいのため池を 1 とした広さ。在来種の目標と放流の効き目がこれに比例する。
    pub def roominess(c: Chart): Float64 = Int32.toFloat64(size(c)) / Int32.toFloat64(valleyCells())

    pub def valleyCells(): Int32 =
        List.range(0, cols() * rows()) |> List.count(i -> terrainAt(Site.Valley, Int32.modulo(i, cols()), i / cols()) == Terrain.Water)

    pub def squareMeters(c: Chart): Float64 = Int32.toFloat64(size(c)) * 6.25

    pub def plotWidth(): Int32 = 4
    pub def plotHeight(): Int32 = 3

    /// 水草の囲いを置ける、深さ 60 cm 未満の 4×3 マスの並び。
    def plotsOf(grid: Vector[Int32], tiles: Vector[Tile]): List[List[Int32]] =
        let plotAt = (x, y) -> {
            let inside = List.flatMap(dy -> List.filterMap(dx -> lookup(grid, x + dx, y + dy), List.range(0, plotWidth())), List.range(0, plotHeight()));
            if (List.length(inside) == plotWidth() * plotHeight() and List.forAll(k -> Vector.get(k, tiles)#depth < 0.6, inside)) Some(inside) else None
        };
        List.flatMap(y -> List.filterMap(x -> plotAt(x, y), List.range(0, cols() - plotWidth() + 1)), List.range(0, rows() - plotHeight() + 1))

    /// 水路の口。堤のそばで、盤の x = 15 にいちばん近いマス。
    def outfallOf(tiles: Vector[Tile]): Int32 =
        let score = t -> 100 * (rows() - t#y) + Int32.abs(t#x - 15);
        Vector.mapWithIndex((i, t) -> (score(t), i), tiles) |> Vector.minimum |> Option.map(snd) |> Option.getWithDefault(0)

    pub def footing(drawdown: Float64, t: Tile): Footing =
        let d = t#depth - drawdown;
        if (d <= 0.03) Footing.Exposed else Footing.Submerged(d)

    pub def isExposed(f: Footing): Bool = f == Footing.Exposed
}
