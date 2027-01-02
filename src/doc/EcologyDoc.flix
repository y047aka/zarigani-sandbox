/// 生態の値（動き・成長・死亡・繁殖・移動・食べる量）の Doc。見出しの【】は値の根拠で、番号は docs/research/bibliography.md のもの。
mod EcologyDoc {
    use fge::{DocField, DocSpec}

    // WhyNot: 全部の欄を 1 枚の record に並べない。欄が多いほど引くのが遅く、マスごとの計算が重くなる。
    pub type alias Water = { daySwing = Float64, swingDepth = Float64, demand = Float64, demandHeat = Float64, settling = Float64, layersFrom = Float64, layersFull = Float64, mixedDepth = Float64, mixingScale = Float64, plantSwing = Float64 }
    pub type alias Activity = { stillBelow = Float64, fullFrom = Float64, hotAbove = Float64, stillLevel = Float64, hotSlope = Float64, hotLevel = Float64 }
    pub type alias Burrow = { coolBelow = Float64, coldBelow = Float64, coolRate = Float64, coldRate = Float64, offshore = Float64, dryBank = Float64, dryBed = Float64, fallingDepth = Float64, fallingRate = Float64, leaving = Float64 }
    pub type alias Growth = { startsAt = Float64, fullAt = Float64, juvenileDays = Float64, subadultDays = Float64, mediumDays = Float64 }
    pub type alias Death = { youngBase = Float64, youngActive = Float64, youngCrowd = Float64, youngDry = Float64, adultBase = Float64, adultCrowd = Float64, adultDry = Float64, burrowBase = Float64, burrowDryBank = Float64, burrowDryBed = Float64, hunger = Float64, hungerPlant = Float64, hungerPrey = Float64 }
    pub type alias Predation = { cannibalism = Float64, preyJuvenile = Float64, preySubadult = Float64, refuge = Float64, carp = Float64 }
    pub type alias Breeding = { matingDay = Int32, layFrom = Int32, layUntil = Int32, layDays = Float64, hatchFrom = Int32, hatchHeat = Float64, femaleShare = Float64, success = Float64, broodLeast = Float64, broodMost = Float64 }
    pub type alias Movement = { youngStep = Float64, adultStep = Float64, dryStep = Float64, shallowWeight = Float64, middleWeight = Float64, deepWeight = Float64, plantWeight = Float64, damWeight = Float64, bankWeight = Float64, flee = Float64, comeBack = Float64 }
    pub type alias Grazing = { rate = Float64, youngShare = Float64, halfCover = Float64 }

    // WhyNot: record のまま外へ出さない。型検査が record を展開しないため enum で包む。
    pub type alias Rec = { water = Water, activity = Activity, burrow = Burrow, growth = Growth, death = Death, predation = Predation, breeding = Breeding, movement = Movement, grazing = Grazing }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/zarigani.ecology.json", schema = "assets/ecology.schema.json" })

    // WhyNot: assets/zarigani.ecology.json と別の値にしない（同じ値から出発する）。
    pub def defaults(): Doc = Doc.Doc(defaultRec())

    def defaultRec(): Rec = {
        water = { daySwing = 2.5, swingDepth = 0.5, demand = 1.5, demandHeat = 1.07, settling = 0.6, layersFrom = 15.0, layersFull = 25.0, mixedDepth = 1.0, mixingScale = 0.5, plantSwing = 1.5 },
        activity = { stillBelow = 8.0, fullFrom = 20.0, hotAbove = 30.0, stillLevel = 0.03, hotSlope = 0.12, hotLevel = 0.5 },
        burrow = { coolBelow = 13.0, coldBelow = 10.0, coolRate = 0.02, coldRate = 0.06, offshore = 0.5, dryBank = 0.35, dryBed = 0.15, fallingDepth = 0.3, fallingRate = 0.08, leaving = 0.08 },
        growth = { startsAt = 15.0, fullAt = 25.0, juvenileDays = 30.0, subadultDays = 15.0, mediumDays = 180.0 },
        death = { youngBase = 0.003, youngActive = 0.008, youngCrowd = 0.0006, youngDry = 0.25, adultBase = 0.0011, adultCrowd = 0.0004, adultDry = 0.06, burrowBase = 0.0006, burrowDryBank = 0.002, burrowDryBed = 0.012, hunger = 0.0012, hungerPlant = 3.0, hungerPrey = 0.15 },
        predation = { cannibalism = 0.006, preyJuvenile = 0.9, preySubadult = 0.4, refuge = 4.0, carp = 0.0036 },
        breeding = { matingDay = 200, layFrom = 205, layUntil = 300, layDays = 96.0, hatchFrom = 253, hatchHeat = 1000.0, femaleShare = 0.5, success = 0.4, broodLeast = 200.0, broodMost = 400.0 },
        movement = { youngStep = 0.2, adultStep = 0.6, dryStep = 0.9, shallowWeight = 1.6, middleWeight = 1.0, deepWeight = 0.45, plantWeight = 1.5, damWeight = 1.5, bankWeight = 1.3, flee = 0.3, comeBack = 0.7 },
        grazing = { rate = 0.006, youngShare = 0.25, halfCover = 0.05 }
    }

    def spec(): DocSpec.Spec[Rec] = DocSpec.make("ecology", List#{
        DocField.record("water", r -> r#water, (v, r) -> { water = v | r }, waterFields()) |> DocField.label("水温と酸素"),
        DocField.record("activity", r -> r#activity, (v, r) -> { activity = v | r }, activityFields()) |> DocField.label("動きの活発さ"),
        DocField.record("burrow", r -> r#burrow, (v, r) -> { burrow = v | r }, burrowFields()) |> DocField.label("巣穴への出入り"),
        DocField.record("growth", r -> r#growth, (v, r) -> { growth = v | r }, growthFields()) |> DocField.label("育つ速さ"),
        DocField.record("death", r -> r#death, (v, r) -> { death = v | r }, deathFields()) |> DocField.label("死ぬ割合"),
        DocField.record("predation", r -> r#predation, (v, r) -> { predation = v | r }, predationFields()) |> DocField.label("食べられる割合"),
        DocField.record("breeding", r -> r#breeding, (v, r) -> { breeding = v | r }, breedingFields()) |> DocField.label("繁殖"),
        DocField.record("movement", r -> r#movement, (v, r) -> { movement = v | r }, movementFields()) |> DocField.label("歩いて広がる"),
        DocField.record("grazing", r -> r#grazing, (v, r) -> { grazing = v | r }, grazingFields()) |> DocField.label("水草を食べる")
    })

    def waterFields(): List[DocField.DocField[Water]] = List#{
        DocField.float("daySwing", r -> r#daySwing, (v, r) -> { daySwing = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("水面近くの、昼と夜の水温の、平均との差（℃）【仮定】"),
        DocField.float("swingDepth", r -> r#swingDepth, (v, r) -> { swingDepth = v | r }) |> DocField.range(0.05, 5.0) |> DocField.label("昼と夜の差が、およそ 3 分の 1 に減る深さ（m）【仮定】"),
        DocField.float("demand", r -> r#demand, (v, r) -> { demand = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("底の泥が使う酸素（20℃・mg/L）【仮定】"),
        DocField.float("demandHeat", r -> r#demandHeat, (v, r) -> { demandHeat = v | r }) |> DocField.range(1.0, 1.3) |> DocField.label("水温が 1℃上がるごとに、泥が使う酸素が増える倍率【仮定】"),
        DocField.float("settling", r -> r#settling, (v, r) -> { settling = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("池干しで締まった泥で、使う酸素が減る割合【仮定】"),
        DocField.float("layersFrom", r -> r#layersFrom, (v, r) -> { layersFrom = v | r }) |> DocField.range(0.0, 30.0) |> DocField.label("深い所の水が混ざりにくくなり始める水温（℃）【仮定】"),
        DocField.float("layersFull", r -> r#layersFull, (v, r) -> { layersFull = v | r }) |> DocField.range(5.0, 40.0) |> DocField.label("深い所の水がいちばん混ざりにくくなる水温（℃）【仮定】"),
        DocField.float("mixedDepth", r -> r#mixedDepth, (v, r) -> { mixedDepth = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("夏も上の水とよく混ざる深さ（m）【推定 R118】"),
        DocField.float("mixingScale", r -> r#mixingScale, (v, r) -> { mixingScale = v | r }) |> DocField.range(0.05, 5.0) |> DocField.label("それより深い所で、混ざり方がおよそ 3 分の 1 に減る深さ（m）【仮定】"),
        DocField.float("plantSwing", r -> r#plantSwing, (v, r) -> { plantSwing = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("水草でおおわれた所の、昼に増え夜に減る酸素（mg/L）【仮定】")
    }

    def activityFields(): List[DocField.DocField[Activity]] = List#{
        DocField.float("stillBelow", r -> r#stillBelow, (v, r) -> { stillBelow = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("これより冷たいと、ほとんど動かない水温（℃）【推定 R97】"),
        DocField.float("fullFrom", r -> r#fullFrom, (v, r) -> { fullFrom = v | r }) |> DocField.range(10.0, 30.0) |> DocField.label("いちばんよく動き始める水温（℃）【推定 R97】"),
        DocField.float("hotAbove", r -> r#hotAbove, (v, r) -> { hotAbove = v | r }) |> DocField.range(20.0, 38.0) |> DocField.label("暑さで動きが鈍り始める水温（℃）【推定 R97】"),
        DocField.float("stillLevel", r -> r#stillLevel, (v, r) -> { stillLevel = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("冷たい時の活発さ（1 がいちばん）【仮定】"),
        DocField.float("hotSlope", r -> r#hotSlope, (v, r) -> { hotSlope = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("暑い時に、1℃ごとに落ちる活発さ【仮定】"),
        DocField.float("hotLevel", r -> r#hotLevel, (v, r) -> { hotLevel = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("暑い時の活発さの下限【仮定】")
    }

    def burrowFields(): List[DocField.DocField[Burrow]] = List#{
        DocField.float("coolBelow", r -> r#coolBelow, (v, r) -> { coolBelow = v | r }) |> DocField.range(0.0, 25.0) |> DocField.label("巣穴に入り始め、これ以上なら出てくる水温（℃）【仮定】"),
        DocField.float("coldBelow", r -> r#coldBelow, (v, r) -> { coldBelow = v | r }) |> DocField.range(0.0, 25.0) |> DocField.label("巣穴に入る数が増える水温（℃）【仮定】"),
        DocField.float("coolRate", r -> r#coolRate, (v, r) -> { coolRate = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("涼しい時に、1 日に岸で巣穴に入る割合【仮定】"),
        DocField.float("coldRate", r -> r#coldRate, (v, r) -> { coldRate = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("冷たい時に、1 日に岸で巣穴に入る割合【仮定】"),
        DocField.float("offshore", r -> r#offshore, (v, r) -> { offshore = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("沖で巣穴に入る割合（岸を 1 として）【仮定】"),
        DocField.float("dryBank", r -> r#dryBank, (v, r) -> { dryBank = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた岸で、1 日に巣穴に入る割合【仮定】"),
        DocField.float("dryBed", r -> r#dryBed, (v, r) -> { dryBed = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた沖で、1 日に巣穴に入る割合【仮定】"),
        DocField.float("fallingDepth", r -> r#fallingDepth, (v, r) -> { fallingDepth = v | r }) |> DocField.range(0.0, 2.0) |> DocField.label("水が引いている時に、巣穴に入り始める深さ（m）【仮定】"),
        DocField.float("fallingRate", r -> r#fallingRate, (v, r) -> { fallingRate = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いている浅い所で、1 日に巣穴に入る割合【仮定】"),
        DocField.float("leaving", r -> r#leaving, (v, r) -> { leaving = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("1 日に巣穴から出る割合（いちばんよく動く時）【仮定】")
    }

    def growthFields(): List[DocField.DocField[Growth]] = List#{
        DocField.float("startsAt", r -> r#startsAt, (v, r) -> { startsAt = v | r }) |> DocField.range(0.0, 30.0) |> DocField.label("育ち始める水温（℃）【推定 R97】"),
        DocField.float("fullAt", r -> r#fullAt, (v, r) -> { fullAt = v | r }) |> DocField.range(10.0, 35.0) |> DocField.label("いちばん速く育つ水温（℃）【推定 R97】"),
        DocField.float("juvenileDays", r -> r#juvenileDays, (v, r) -> { juvenileDays = v | r }) |> DocField.range(1.0, 730.0) |> DocField.label("稚ザリから S になる日数（いちばん速く育つ時）【仮定】"),
        DocField.float("subadultDays", r -> r#subadultDays, (v, r) -> { subadultDays = v | r }) |> DocField.range(1.0, 730.0) |> DocField.label("S から M になる日数（いちばん速く育つ時）【仮定】"),
        DocField.float("mediumDays", r -> r#mediumDays, (v, r) -> { mediumDays = v | r }) |> DocField.range(1.0, 3650.0) |> DocField.label("M から L になる日数（いちばん速く育つ時）【仮定】")
    }

    def deathFields(): List[DocField.DocField[Death]] = List#{
        DocField.float("youngBase", r -> r#youngBase, (v, r) -> { youngBase = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("稚ザリと S が 1 日に死ぬ割合（動かない時）【仮定】"),
        DocField.float("youngActive", r -> r#youngActive, (v, r) -> { youngActive = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("稚ザリと S が死ぬ割合の、よく動く時の上乗せ【仮定】"),
        DocField.float("youngCrowd", r -> r#youngCrowd, (v, r) -> { youngCrowd = v | r }) |> DocField.range(0.0, 0.05) |> DocField.label("稚ザリと S の混み合いで死ぬ割合（マスの 1 匹ごと）【仮定】"),
        DocField.float("youngDry", r -> r#youngDry, (v, r) -> { youngDry = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた所で、稚ザリと S が 1 日に死ぬ割合【仮定】"),
        DocField.float("adultBase", r -> r#adultBase, (v, r) -> { adultBase = v | r }) |> DocField.range(0.0, 0.1) |> DocField.label("成体が 1 日に死ぬ割合【仮定】"),
        DocField.float("adultCrowd", r -> r#adultCrowd, (v, r) -> { adultCrowd = v | r }) |> DocField.range(0.0, 0.05) |> DocField.label("成体の混み合いで死ぬ割合（マスの 1 匹ごと）【仮定】"),
        DocField.float("adultDry", r -> r#adultDry, (v, r) -> { adultDry = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた所で、成体が 1 日に死ぬ割合【仮定】"),
        DocField.float("burrowBase", r -> r#burrowBase, (v, r) -> { burrowBase = v | r }) |> DocField.range(0.0, 0.1) |> DocField.label("巣穴の中で 1 日に死ぬ割合【仮定】"),
        DocField.float("burrowDryBank", r -> r#burrowDryBank, (v, r) -> { burrowDryBank = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた岸の巣穴で、1 日に死ぬ割合の上乗せ【仮定】"),
        DocField.float("burrowDryBed", r -> r#burrowDryBed, (v, r) -> { burrowDryBed = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた沖の巣穴で、1 日に死ぬ割合の上乗せ【仮定】"),
        DocField.float("hunger", r -> r#hunger, (v, r) -> { hunger = v | r }) |> DocField.range(0.0, 0.1) |> DocField.label("食べ物がない時に、成体が死ぬ割合の上乗せ【仮定】"),
        DocField.float("hungerPlant", r -> r#hungerPlant, (v, r) -> { hungerPlant = v | r }) |> DocField.range(0.0, 50.0) |> DocField.label("水草が空腹をやわらげる強さ【仮定】"),
        DocField.float("hungerPrey", r -> r#hungerPrey, (v, r) -> { hungerPrey = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("稚ザリと S を食べて空腹がやわらぐ強さ【仮定】")
    }

    def predationFields(): List[DocField.DocField[Predation]] = List#{
        DocField.float("cannibalism", r -> r#cannibalism, (v, r) -> { cannibalism = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("共食いで 1 日に死ぬ割合（マスの成体 1 匹ごと）【仮定】"),
        DocField.float("preyJuvenile", r -> r#preyJuvenile, (v, r) -> { preyJuvenile = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("稚ザリの狙われやすさ【仮定】"),
        DocField.float("preySubadult", r -> r#preySubadult, (v, r) -> { preySubadult = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("S の狙われやすさ【仮定】"),
        DocField.float("refuge", r -> r#refuge, (v, r) -> { refuge = v | r }) |> DocField.range(0.0, 50.0) |> DocField.label("水草に隠れて、食べられにくくなる強さ【仮定】"),
        DocField.float("carp", r -> r#carp, (v, r) -> { carp = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("コイに 1 日に食べられる割合（混みぐあい 1 の時）【仮定】")
    }

    def breedingFields(): List[DocField.DocField[Breeding]] = List#{
        DocField.int("matingDay", r -> r#matingDay, (v, r) -> { matingDay = v | r }) |> DocField.range(1.0, 365.0) |> DocField.label("交尾できたメスの割合を決める日（1 月 1 日から数えて）【仮定】"),
        DocField.int("layFrom", r -> r#layFrom, (v, r) -> { layFrom = v | r }) |> DocField.range(1.0, 365.0) |> DocField.label("産卵が始まる日【文献 R48】"),
        DocField.int("layUntil", r -> r#layUntil, (v, r) -> { layUntil = v | r }) |> DocField.range(1.0, 365.0) |> DocField.label("産卵が終わる日【文献 R48】"),
        DocField.float("layDays", r -> r#layDays, (v, r) -> { layDays = v | r }) |> DocField.range(1.0, 365.0) |> DocField.label("産卵が続く日数【推定 R48】"),
        DocField.int("hatchFrom", r -> r#hatchFrom, (v, r) -> { hatchFrom = v | r }) |> DocField.range(1.0, 365.0) |> DocField.label("その年の卵から、子が独り立ちし始める日【推定 R48】"),
        DocField.float("hatchHeat", r -> r#hatchHeat, (v, r) -> { hatchHeat = v | r }) |> DocField.range(100.0, 5000.0) |> DocField.label("独り立ちまでの水温の積み重ね（℃・日）【推定 R48】"),
        DocField.float("femaleShare", r -> r#femaleShare, (v, r) -> { femaleShare = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("成体のうちメスの割合【仮定】"),
        DocField.float("success", r -> r#success, (v, r) -> { success = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("卵を抱えたメスのうち、子を放てる割合【仮定】"),
        DocField.float("broodLeast", r -> r#broodLeast, (v, r) -> { broodLeast = v | r }) |> DocField.range(1.0, 2000.0) |> DocField.label("1 匹が放つ稚ザリの、いちばん少ない数【推定 R48】"),
        DocField.float("broodMost", r -> r#broodMost, (v, r) -> { broodMost = v | r }) |> DocField.range(1.0, 2000.0) |> DocField.label("1 匹が放つ稚ザリの、いちばん多い数【推定 R48】")
    }

    def movementFields(): List[DocField.DocField[Movement]] = List#{
        DocField.float("youngStep", r -> r#youngStep, (v, r) -> { youngStep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("稚ザリと S が 1 日に隣のマスへ動く割合【仮定】"),
        DocField.float("adultStep", r -> r#adultStep, (v, r) -> { adultStep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("成体が 1 日に隣のマスへ動く割合【仮定】"),
        DocField.float("dryStep", r -> r#dryStep, (v, r) -> { dryStep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた所から、水のある方へ動く割合【仮定】"),
        DocField.float("shallowWeight", r -> r#shallowWeight, (v, r) -> { shallowWeight = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("深さ 0.5m 未満のすみやすさ【推定 R105】"),
        DocField.float("middleWeight", r -> r#middleWeight, (v, r) -> { middleWeight = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("深さ 0.5m から 1m のすみやすさ【仮定】"),
        DocField.float("deepWeight", r -> r#deepWeight, (v, r) -> { deepWeight = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("深さ 1m より深い所のすみやすさ【推定 R55】"),
        DocField.float("plantWeight", r -> r#plantWeight, (v, r) -> { plantWeight = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("水草ですみやすくなる強さ【推定 R105】"),
        DocField.float("damWeight", r -> r#damWeight, (v, r) -> { damWeight = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("堤のそばのすみやすさ（沖を 1 として）【仮定】"),
        DocField.float("bankWeight", r -> r#bankWeight, (v, r) -> { bankWeight = v | r }) |> DocField.range(0.0, 10.0) |> DocField.label("岸のそばのすみやすさ（沖を 1 として）【仮定】"),
        DocField.float("flee", r -> r#flee, (v, r) -> { flee = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた所から、成体が 1 日に陸へ逃げる割合【仮定】"),
        DocField.float("comeBack", r -> r#comeBack, (v, r) -> { comeBack = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("陸へ逃げたもののうち、水が戻ると帰る割合【仮定】")
    }

    def grazingFields(): List[DocField.DocField[Grazing]] = List#{
        DocField.float("rate", r -> r#rate, (v, r) -> { rate = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("動いている成体 1 匹が、1 日に減らす水草【仮定】"),
        DocField.float("youngShare", r -> r#youngShare, (v, r) -> { youngShare = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("稚ザリと S 1 匹の食べる量（成体を 1 として）【仮定】"),
        DocField.float("halfCover", r -> r#halfCover, (v, r) -> { halfCover = v | r }) |> DocField.range(0.001, 1.0) |> DocField.label("食べる速さが半分に落ちる、水草の割合【仮定】")
    }
}
