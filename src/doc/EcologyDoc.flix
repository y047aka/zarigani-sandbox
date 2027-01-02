/// 生態の値（動き・成長・死亡・繁殖・移動・食べる量）の Doc。見出しの【】は値の根拠で、番号は docs/research/bibliography.md のもの。
mod EcologyDoc {
    use fge::{DocField, DocSpec, JsonCodec}

    // WhyNot: 全部の欄を 1 枚の record に並べない。欄が多いほど引くのが遅く、マスごとの計算が重くなる。
    pub type alias Water = { daySwing = Float64, swingDepth = Float64, demand = Float64, demandHeat = Float64, settling = Float64, layersFrom = Float64, layersFull = Float64, mixedDepth = Float64, mixingScale = Float64, plantSwing = Float64 }
    pub type alias Activity = { stillBelow = Float64, fullFrom = Float64, hotAbove = Float64, stillLevel = Float64, hotSlope = Float64, hotLevel = Float64 }
    pub type alias Burrow = { coolBelow = Float64, coldBelow = Float64, coolRate = Float64, coldRate = Float64, offshore = Float64, dryBank = Float64, dryBed = Float64, fallingDepth = Float64, fallingRate = Float64, leaving = Float64 }
    pub type alias Size = { hatchlingLength = Float64, juvenileLength = Float64, subadultLength = Float64, mediumLength = Float64, largeLength = Float64, hatchlingMass = Float64, juvenileMass = Float64, subadultMass = Float64, mediumMass = Float64, largeMass = Float64 }
    pub type alias Growth = { rate = Float64, maxLength = Float64, youngCold = Float64, youngBest = Float64, olderCold = Float64, olderBest = Float64, bestEnd = Float64, hotStop = Float64, hatchlingWidth = Float64, juvenileWidth = Float64, subadultWidth = Float64, mediumWidth = Float64 }
    pub type alias Death = { base = Float64, massPower = Float64, stillShare = Float64, crowd = Float64, hunger = Float64, airlessFrom = Float64, airlessFull = Float64, youngAirless = Float64, olderAirless = Float64, heatFrom = Float64, heatFull = Float64, heat = Float64, youngDry = Float64, adultDry = Float64, burrowBase = Float64, burrowDryBank = Float64, burrowDryBed = Float64 }
    pub type alias Predation = { cannibalism = Float64, safeRatio = Float64, easyRatio = Float64, refuge = Float64, carp = Float64 }
    pub type alias Breeding = { matingDay = Int32, layFrom = Int32, layUntil = Int32, layDays = Float64, hatchFrom = Int32, hatchHeat = Float64, femaleShare = Float64, success = Float64, broodPerLength = Float64, broodOffset = Float64, conditionDays = Float64 }
    pub type alias Habitat = { coldEdge = Float64, coolEnd = Float64, warmEnd = Float64, hotEdge = Float64, temperatureFloor = Float64, airless = Float64, youngOxygen = Float64, olderOxygen = Float64, oxygenFloor = Float64, placeFloor = Float64, openShelter = Float64, crowdMass = Float64 }
    pub type alias Movement = { steps = Int32, youngStep = Float64, adultStep = Float64, dryStep = Float64, flee = Float64, comeBack = Float64 }
    pub type alias Impact = { mudHalf = Float64, nativeToll = Float64 }
    pub type alias Feeding = { appetite = Float64, massPower = Float64, bottomMost = Float64, bottomInput = Float64, halfFed = Float64, plantFood = Float64, preyFood = Float64, plantRate = Float64, halfCover = Float64 }
    pub type alias Trap = { smellReach = Float64, hatchling = Float64, juvenile = Float64, subadult = Float64, medium = Float64, large = Float64, brooding = Float64, fineYoung = Float64, fineMedium = Float64, shallow = Float64, middle = Float64, deep = Float64, scare = Float64 }
    pub type alias Cage = { adultRate = Float64, youngRate = Float64, adultCap = Float64, youngCap = Float64, capacity = Float64, pull = Float64, reach = Int32 }
    pub type alias Twin = { adultRate = Float64, youngRate = Float64, adultCap = Float64, youngCap = Float64, capacity = Float64, pull = Float64, reach = Int32 }

    // WhyNot: record のまま外へ出さない。型検査が record を展開しないため enum で包む。
    pub type alias Rec = { water = Water, activity = Activity, burrow = Burrow, size = Size, growth = Growth, death = Death, predation = Predation, breeding = Breeding, habitat = Habitat, movement = Movement, impact = Impact, feeding = Feeding, trap = Trap, cage = Cage, twin = Twin }
    pub enum Doc(Rec)
    pub def rec(d: Doc): Rec = match d { case Doc.Doc(r) => r }

    pub def file(): DocRow.DocFile[Doc] =
        DocRow.docFile(spec(), defaultRec(), Doc.Doc, { doc = "assets/zarigani.ecology.json", schema = "assets/ecology.schema.json" })

    // WhyNot: assets/zarigani.ecology.json と別の値にしない（同じ値から出発する）。
    pub def defaults(): Doc = Doc.Doc(defaultRec())

    /// group の key だけを value に替えた値。無い名前なら、もとのまま。整数の欄には整数の値を渡す。
    pub def withValue(group: String, key: String, value: Float64, d: Doc): Doc =
        let object = (k, v) -> JsonCodec.encodeObject((k, v) :: Nil);
        Doc.Doc(fst(DocSpec.read(spec(), rec(d), object(group, object(key, JsonCodec.encodeFloat(value))))))

    def defaultRec(): Rec = {
        water = { daySwing = 2.5, swingDepth = 0.5, demand = 1.5, demandHeat = 1.07, settling = 0.6, layersFrom = 15.0, layersFull = 25.0, mixedDepth = 1.0, mixingScale = 0.5, plantSwing = 1.5 },
        activity = { stillBelow = 6.0, fullFrom = 18.0, hotAbove = 30.0, stillLevel = 0.03, hotSlope = 0.12, hotLevel = 0.5 },
        burrow = { coolBelow = 13.0, coldBelow = 10.0, coolRate = 0.02, coldRate = 0.06, offshore = 0.5, dryBank = 0.35, dryBed = 0.15, fallingDepth = 0.3, fallingRate = 0.08, leaving = 0.08 },
        size = { hatchlingLength = 8.5, juvenileLength = 16.0, subadultLength = 24.0, mediumLength = 34.0, largeLength = 46.0, hatchlingMass = 0.3, juvenileMass = 1.5, subadultMass = 5.0, mediumMass = 13.0, largeMass = 30.0 },
        growth = { rate = 1.05, maxLength = 65.0, youngCold = 12.0, youngBest = 24.0, olderCold = 10.0, olderBest = 20.0, bestEnd = 28.0, hotStop = 34.0, hatchlingWidth = 7.0, juvenileWidth = 8.0, subadultWidth = 8.0, mediumWidth = 12.0 },
        death = { base = 0.0025, massPower = 0.3, stillShare = 0.3, crowd = 1e-05, hunger = 0.004, airlessFrom = 1.0, airlessFull = 0.5, youngAirless = 0.05, olderAirless = 0.01, heatFrom = 31.0, heatFull = 35.0, heat = 0.02, youngDry = 0.25, adultDry = 0.06, burrowBase = 0.0006, burrowDryBank = 0.002, burrowDryBed = 0.012 },
        predation = { cannibalism = 0.002, safeRatio = 0.75, easyRatio = 0.5, refuge = 4.0, carp = 0.0036 },
        breeding = { matingDay = 200, layFrom = 205, layUntil = 300, layDays = 96.0, hatchFrom = 253, hatchHeat = 1000.0, femaleShare = 0.5, success = 0.4, broodPerLength = 17.1, broodOffset = 308.8, conditionDays = 60.0 },
        habitat = { coldEdge = 12.0, coolEnd = 22.0, warmEnd = 27.0, hotEdge = 31.0, temperatureFloor = 0.05, airless = 0.5, youngOxygen = 2.0, olderOxygen = 1.5, oxygenFloor = 0.02, placeFloor = 0.3, openShelter = 0.35, crowdMass = 300.0 },
        movement = { steps = 3, youngStep = 0.25, adultStep = 0.6, dryStep = 0.9, flee = 0.3, comeBack = 0.7 },
        impact = { mudHalf = 4.0, nativeToll = 1.0 },
        feeding = { appetite = 0.03, massPower = 0.75, bottomMost = 12.0, bottomInput = 2.5, halfFed = 3.6, plantFood = 4.0, preyFood = 0.25, plantRate = 0.006, halfCover = 0.05 },
        trap = { smellReach = 4.0, hatchling = 0.05, juvenile = 0.25, subadult = 2.5, medium = 0.5, large = 1.0, brooding = 0.3, fineYoung = 1.9, fineMedium = 1.5, shallow = 0.5, middle = 0.3, deep = 0.15, scare = 3.0 },
        cage = { adultRate = 1.0, youngRate = 0.06, adultCap = 20.0, youngCap = 10.0, capacity = 15.0, pull = 5.0, reach = 0 },
        twin = { adultRate = 0.6, youngRate = 0.015, adultCap = 60.0, youngCap = 40.0, capacity = 200.0, pull = 8.0, reach = 1 }
    }

    def spec(): DocSpec.Spec[Rec] = DocSpec.make("ecology", List#{
        DocField.record("water", r -> r#water, (v, r) -> { water = v | r }, waterFields()) |> DocField.label("水温と酸素"),
        DocField.record("activity", r -> r#activity, (v, r) -> { activity = v | r }, activityFields()) |> DocField.label("動きの活発さ"),
        DocField.record("burrow", r -> r#burrow, (v, r) -> { burrow = v | r }, burrowFields()) |> DocField.label("巣穴への出入り"),
        DocField.record("size", r -> r#size, (v, r) -> { size = v | r }, sizeFields()) |> DocField.label("大きさ"),
        DocField.record("growth", r -> r#growth, (v, r) -> { growth = v | r }, growthFields()) |> DocField.label("育つ速さ"),
        DocField.record("death", r -> r#death, (v, r) -> { death = v | r }, deathFields()) |> DocField.label("死ぬ強さ（1 日あたり）"),
        DocField.record("predation", r -> r#predation, (v, r) -> { predation = v | r }, predationFields()) |> DocField.label("食べられる強さ（1 日あたり）"),
        DocField.record("breeding", r -> r#breeding, (v, r) -> { breeding = v | r }, breedingFields()) |> DocField.label("繁殖"),
        DocField.record("habitat", r -> r#habitat, (v, r) -> { habitat = v | r }, habitatFields()) |> DocField.label("すみやすさ"),
        DocField.record("movement", r -> r#movement, (v, r) -> { movement = v | r }, movementFields()) |> DocField.label("歩いて広がる"),
        DocField.record("impact", r -> r#impact, (v, r) -> { impact = v | r }, impactFields()) |> DocField.label("まわりへの影響"),
        DocField.record("feeding", r -> r#feeding, (v, r) -> { feeding = v | r }, feedingFields()) |> DocField.label("食べる"),
        DocField.record("trap", r -> r#trap, (v, r) -> { trap = v | r }, trapFields()) |> DocField.label("罠への入りやすさ"),
        DocField.record("cage", r -> r#cage, (v, r) -> { cage = v | r }, cageFields()) |> DocField.label("かご罠"),
        DocField.record("twin", r -> r#twin, (v, r) -> { twin = v | r }, twinFields()) |> DocField.label("連続捕獲装置")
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
        DocField.float("fullFrom", r -> r#fullFrom, (v, r) -> { fullFrom = v | r }) |> DocField.range(10.0, 30.0) |> DocField.label("いちばんよく動き始める水温（℃）【推定 R115】"),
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

    def sizeFields(): List[DocField.DocField[Size]] = List#{
        DocField.float("hatchlingLength", r -> r#hatchlingLength, (v, r) -> { hatchlingLength = v | r }) |> DocField.range(1.0, 100.0) |> DocField.label("小さい稚ザリの頭胸甲長（mm）【仮定】"),
        DocField.float("juvenileLength", r -> r#juvenileLength, (v, r) -> { juvenileLength = v | r }) |> DocField.range(1.0, 100.0) |> DocField.label("大きい稚ザリの頭胸甲長（mm）【仮定】"),
        DocField.float("subadultLength", r -> r#subadultLength, (v, r) -> { subadultLength = v | r }) |> DocField.range(1.0, 100.0) |> DocField.label("S の頭胸甲長（mm）【仮定】"),
        DocField.float("mediumLength", r -> r#mediumLength, (v, r) -> { mediumLength = v | r }) |> DocField.range(1.0, 100.0) |> DocField.label("M の頭胸甲長（mm）【仮定】"),
        DocField.float("largeLength", r -> r#largeLength, (v, r) -> { largeLength = v | r }) |> DocField.range(1.0, 100.0) |> DocField.label("L の頭胸甲長（mm）【仮定】"),
        DocField.float("hatchlingMass", r -> r#hatchlingMass, (v, r) -> { hatchlingMass = v | r }) |> DocField.range(0.01, 100.0) |> DocField.label("小さい稚ザリの体重（g）【仮定】"),
        DocField.float("juvenileMass", r -> r#juvenileMass, (v, r) -> { juvenileMass = v | r }) |> DocField.range(0.01, 100.0) |> DocField.label("大きい稚ザリの体重（g）【仮定】"),
        DocField.float("subadultMass", r -> r#subadultMass, (v, r) -> { subadultMass = v | r }) |> DocField.range(0.1, 100.0) |> DocField.label("S の体重（g）【仮定】"),
        DocField.float("mediumMass", r -> r#mediumMass, (v, r) -> { mediumMass = v | r }) |> DocField.range(0.1, 200.0) |> DocField.label("M の体重（g）【仮定】"),
        DocField.float("largeMass", r -> r#largeMass, (v, r) -> { largeMass = v | r }) |> DocField.range(0.1, 200.0) |> DocField.label("L の体重（g）【仮定】")
    }

    def growthFields(): List[DocField.DocField[Growth]] = List#{
        DocField.float("rate", r -> r#rate, (v, r) -> { rate = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("育つ速さの係数 K（1 年あたり。水温と餌がいちばん良い時）【推定 R02】"),
        DocField.float("maxLength", r -> r#maxLength, (v, r) -> { maxLength = v | r }) |> DocField.range(40.0, 120.0) |> DocField.label("育ちきった時の頭胸甲長（mm）【文献 R02】"),
        DocField.float("youngCold", r -> r#youngCold, (v, r) -> { youngCold = v | r }) |> DocField.range(0.0, 30.0) |> DocField.label("稚ザリが育ち始める水温（℃）【推定 R97】"),
        DocField.float("youngBest", r -> r#youngBest, (v, r) -> { youngBest = v | r }) |> DocField.range(10.0, 35.0) |> DocField.label("稚ザリがいちばん速く育ち始める水温（℃）【文献 R97】"),
        DocField.float("olderCold", r -> r#olderCold, (v, r) -> { olderCold = v | r }) |> DocField.range(0.0, 30.0) |> DocField.label("S と成体が育ち始める水温（℃）【推定 R97】"),
        DocField.float("olderBest", r -> r#olderBest, (v, r) -> { olderBest = v | r }) |> DocField.range(10.0, 35.0) |> DocField.label("S と成体がいちばん速く育ち始める水温（℃）【文献 R97】"),
        DocField.float("bestEnd", r -> r#bestEnd, (v, r) -> { bestEnd = v | r }) |> DocField.range(15.0, 38.0) |> DocField.label("暑さで育ちが遅れ始める水温（℃）【文献 R97】"),
        DocField.float("hotStop", r -> r#hotStop, (v, r) -> { hotStop = v | r }) |> DocField.range(20.0, 45.0) |> DocField.label("育たなくなる水温（℃）【文献 R97】"),
        DocField.float("hatchlingWidth", r -> r#hatchlingWidth, (v, r) -> { hatchlingWidth = v | r }) |> DocField.range(1.0, 60.0) |> DocField.label("小さい稚ザリから次へ移るまでに伸びる長さ（mm）【仮定】"),
        DocField.float("juvenileWidth", r -> r#juvenileWidth, (v, r) -> { juvenileWidth = v | r }) |> DocField.range(1.0, 60.0) |> DocField.label("大きい稚ザリから S へ移るまでに伸びる長さ（mm）【仮定】"),
        DocField.float("subadultWidth", r -> r#subadultWidth, (v, r) -> { subadultWidth = v | r }) |> DocField.range(1.0, 60.0) |> DocField.label("S から M へ移るまでに伸びる長さ（mm）【仮定】"),
        DocField.float("mediumWidth", r -> r#mediumWidth, (v, r) -> { mediumWidth = v | r }) |> DocField.range(1.0, 60.0) |> DocField.label("M から L へ移るまでに伸びる長さ（mm）【仮定】")
    }

    def deathFields(): List[DocField.DocField[Death]] = List#{
        DocField.float("base", r -> r#base, (v, r) -> { base = v | r }) |> DocField.range(0.0, 0.1) |> DocField.label("L のふだんの死亡（よく動く時）【推定 R02】"),
        DocField.float("massPower", r -> r#massPower, (v, r) -> { massPower = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("小さいほどふだんの死亡が増える度合い（体重の何乗か）【推定 R116】"),
        DocField.float("stillShare", r -> r#stillShare, (v, r) -> { stillShare = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("動かない時の、ふだんの死亡の割合【仮定】"),
        DocField.float("crowd", r -> r#crowd, (v, r) -> { crowd = v | r }) |> DocField.range(0.0, 0.01) |> DocField.label("混み合いの死亡（マスの総体重 1g ごと）【仮定】"),
        DocField.float("hunger", r -> r#hunger, (v, r) -> { hunger = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("何も食べられない時の死亡【仮定】"),
        DocField.float("airlessFrom", r -> r#airlessFrom, (v, r) -> { airlessFrom = v | r }) |> DocField.range(0.1, 10.0) |> DocField.label("低酸素で死に始める、底の酸素（mg/L）【推定 R99】"),
        DocField.float("airlessFull", r -> r#airlessFull, (v, r) -> { airlessFull = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("低酸素の死亡がいちばん強くなる、底の酸素（mg/L）【推定 R100】"),
        DocField.float("youngAirless", r -> r#youngAirless, (v, r) -> { youngAirless = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("低酸素での稚ザリの死亡【仮定】"),
        DocField.float("olderAirless", r -> r#olderAirless, (v, r) -> { olderAirless = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("低酸素での S と成体の死亡【仮定】"),
        DocField.float("heatFrom", r -> r#heatFrom, (v, r) -> { heatFrom = v | r }) |> DocField.range(20.0, 40.0) |> DocField.label("暑さで死に始める水温（℃）【推定 R94】"),
        DocField.float("heatFull", r -> r#heatFull, (v, r) -> { heatFull = v | r }) |> DocField.range(21.0, 45.0) |> DocField.label("暑さの死亡がいちばん強くなる水温（℃）【推定 R97】"),
        DocField.float("heat", r -> r#heat, (v, r) -> { heat = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("いちばん暑い時の死亡【仮定】"),
        DocField.float("youngDry", r -> r#youngDry, (v, r) -> { youngDry = v | r }) |> DocField.range(0.0, 2.0) |> DocField.label("水が引いた所での、稚ザリと S の死亡【仮定】"),
        DocField.float("adultDry", r -> r#adultDry, (v, r) -> { adultDry = v | r }) |> DocField.range(0.0, 2.0) |> DocField.label("水が引いた所での、成体の死亡【仮定】"),
        DocField.float("burrowBase", r -> r#burrowBase, (v, r) -> { burrowBase = v | r }) |> DocField.range(0.0, 0.1) |> DocField.label("巣穴の中での死亡【仮定】"),
        DocField.float("burrowDryBank", r -> r#burrowDryBank, (v, r) -> { burrowDryBank = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた岸の巣穴での、死亡の上乗せ【仮定】"),
        DocField.float("burrowDryBed", r -> r#burrowDryBed, (v, r) -> { burrowDryBed = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた沖の巣穴での、死亡の上乗せ【仮定】")
    }

    def predationFields(): List[DocField.DocField[Predation]] = List#{
        DocField.float("cannibalism", r -> r#cannibalism, (v, r) -> { cannibalism = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("共食いの死亡（マスの L 1 匹ごと）【仮定】"),
        DocField.float("safeRatio", r -> r#safeRatio, (v, r) -> { safeRatio = v | r }) |> DocField.range(0.3, 1.0) |> DocField.label("相手のこの割合より長ければ、共食いされない【仮定】"),
        DocField.float("easyRatio", r -> r#easyRatio, (v, r) -> { easyRatio = v | r }) |> DocField.range(0.01, 0.9) |> DocField.label("相手のこの割合より短いと、いちばん狙われる【仮定】"),
        DocField.float("refuge", r -> r#refuge, (v, r) -> { refuge = v | r }) |> DocField.range(0.0, 50.0) |> DocField.label("水草に隠れて、食べられにくくなる強さ【仮定】"),
        DocField.float("carp", r -> r#carp, (v, r) -> { carp = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("コイに食べられる強さ（混みぐあい 1 の時）【仮定】")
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
        DocField.float("broodPerLength", r -> r#broodPerLength, (v, r) -> { broodPerLength = v | r }) |> DocField.range(0.0, 100.0) |> DocField.label("頭胸甲長 1mm ごとに増える、ひと腹の数【文献 R48】"),
        DocField.float("broodOffset", r -> r#broodOffset, (v, r) -> { broodOffset = v | r }) |> DocField.range(-1000.0, 2000.0) |> DocField.label("ひと腹の数から引く数【文献 R48】"),
        DocField.float("conditionDays", r -> r#conditionDays, (v, r) -> { conditionDays = v | r }) |> DocField.range(1.0, 730.0) |> DocField.label("栄養の状態が、食べた量に追いつくまでの日数（よく動く時）【仮定】")
    }

    def habitatFields(): List[DocField.DocField[Habitat]] = List#{
        DocField.float("coldEdge", r -> r#coldEdge, (v, r) -> { coldEdge = v | r }) |> DocField.range(0.0, 25.0) |> DocField.label("これより冷たい所を避ける水温（℃）【文献 R94】"),
        DocField.float("coolEnd", r -> r#coolEnd, (v, r) -> { coolEnd = v | r }) |> DocField.range(5.0, 35.0) |> DocField.label("好む水温の下の端（℃）【文献 R94】"),
        DocField.float("warmEnd", r -> r#warmEnd, (v, r) -> { warmEnd = v | r }) |> DocField.range(10.0, 38.0) |> DocField.label("好む水温の上の端（℃）【文献 R96】"),
        DocField.float("hotEdge", r -> r#hotEdge, (v, r) -> { hotEdge = v | r }) |> DocField.range(15.0, 45.0) |> DocField.label("これより熱い所を避ける水温（℃）【文献 R94】"),
        DocField.float("temperatureFloor", r -> r#temperatureFloor, (v, r) -> { temperatureFloor = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水温が合わない所の、すみやすさの下限【仮定】"),
        DocField.float("airless", r -> r#airless, (v, r) -> { airless = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("すめなくなる底の酸素（mg/L）【推定 R100】"),
        DocField.float("youngOxygen", r -> r#youngOxygen, (v, r) -> { youngOxygen = v | r }) |> DocField.range(0.6, 10.0) |> DocField.label("稚ザリが困らない底の酸素（mg/L）【推定 R98】"),
        DocField.float("olderOxygen", r -> r#olderOxygen, (v, r) -> { olderOxygen = v | r }) |> DocField.range(0.6, 10.0) |> DocField.label("S と成体が困らない底の酸素（mg/L）【推定 R98】"),
        DocField.float("oxygenFloor", r -> r#oxygenFloor, (v, r) -> { oxygenFloor = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("酸素が足りない所の、すみやすさの下限【仮定】"),
        DocField.float("placeFloor", r -> r#placeFloor, (v, r) -> { placeFloor = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("隠れ場所も餌もない所の、すみやすさ【仮定】"),
        DocField.float("openShelter", r -> r#openShelter, (v, r) -> { openShelter = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("沖の、水草のない所の隠れやすさ（岸を 1 として）【仮定】"),
        DocField.float("crowdMass", r -> r#crowdMass, (v, r) -> { crowdMass = v | r }) |> DocField.range(1.0, 10000.0) |> DocField.label("すみやすさが半分に落ちる、1 マスの総体重（g）【仮定】")
    }

    def movementFields(): List[DocField.DocField[Movement]] = List#{
        DocField.int("steps", r -> r#steps, (v, r) -> { steps = v | r }) |> DocField.range(1.0, 24.0) |> DocField.label("昼と夜の、それぞれに歩く歩数（1 歩は隣のマスまで）【推定 R09】"),
        DocField.float("youngStep", r -> r#youngStep, (v, r) -> { youngStep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("稚ザリと S が、1 歩で行き先を選び直す割合（いちばんよく動く時）【仮定】"),
        DocField.float("adultStep", r -> r#adultStep, (v, r) -> { adultStep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("成体が、1 歩で行き先を選び直す割合（いちばんよく動く時）【推定 R09】"),
        DocField.float("dryStep", r -> r#dryStep, (v, r) -> { dryStep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた所から、1 歩で水のある方へ動く割合【仮定】"),
        DocField.float("flee", r -> r#flee, (v, r) -> { flee = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("水が引いた所から、成体が 1 日に陸へ逃げる割合【仮定】"),
        DocField.float("comeBack", r -> r#comeBack, (v, r) -> { comeBack = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("陸へ逃げたもののうち、水が戻ると帰る割合【仮定】")
    }

    def impactFields(): List[DocField.DocField[Impact]] = List#{
        DocField.float("mudHalf", r -> r#mudHalf, (v, r) -> { mudHalf = v | r }) |> DocField.range(0.05, 50.0) |> DocField.label("濁りが半分まで進む混みぐあい（1 マスに M 何匹分か）【仮定】"),
        DocField.float("nativeToll", r -> r#nativeToll, (v, r) -> { nativeToll = v | r }) |> DocField.range(0.0, 50.0) |> DocField.label("在来種を食べる強さの倍率【仮定】")
    }

    def feedingFields(): List[DocField.DocField[Feeding]] = List#{
        DocField.float("appetite", r -> r#appetite, (v, r) -> { appetite = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("1 日に食べる量の係数（体重 1g の個体。g）【仮定】"),
        DocField.float("massPower", r -> r#massPower, (v, r) -> { massPower = v | r }) |> DocField.range(0.3, 1.2) |> DocField.label("食べる量が体重で増える度合い（体重の何乗か）【仮定】"),
        DocField.float("bottomMost", r -> r#bottomMost, (v, r) -> { bottomMost = v | r }) |> DocField.range(0.1, 1000.0) |> DocField.label("1 マスの底にたまる餌の上限（g）【仮定】"),
        DocField.float("bottomInput", r -> r#bottomInput, (v, r) -> { bottomInput = v | r }) |> DocField.range(0.0, 50.0) |> DocField.label("1 マスの底に 1 日に入ってくる餌（暖かい時。乾いた重さ g）【推定 R129】"),
        DocField.float("halfFed", r -> r#halfFed, (v, r) -> { halfFed = v | r }) |> DocField.range(0.01, 1000.0) |> DocField.label("半分だけ満ち足りる餌の量（1 マス。g）【仮定】"),
        DocField.float("plantFood", r -> r#plantFood, (v, r) -> { plantFood = v | r }) |> DocField.range(0.0, 1000.0) |> DocField.label("水草でおおわれたマスが、底の餌の何 g にあたるか【仮定】"),
        DocField.float("preyFood", r -> r#preyFood, (v, r) -> { preyFood = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("食べた仲間の体重 1g が、底の餌の何 g にあたるか【仮定】"),
        DocField.float("plantRate", r -> r#plantRate, (v, r) -> { plantRate = v | r }) |> DocField.range(0.0, 0.2) |> DocField.label("動いている M 1 匹が、1 日に減らす水草【仮定】"),
        DocField.float("halfCover", r -> r#halfCover, (v, r) -> { halfCover = v | r }) |> DocField.range(0.001, 1.0) |> DocField.label("水草を食べる速さが半分に落ちる、水草の割合【仮定】")
    }

    def trapFields(): List[DocField.DocField[Trap]] = List#{
        DocField.float("smellReach", r -> r#smellReach, (v, r) -> { smellReach = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("餌のにおいが届く距離（マス。1 マス 2.5m）【推定 R45】"),
        DocField.float("hatchling", r -> r#hatchling, (v, r) -> { hatchling = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("稚ザリ（小）の入りやすさ【仮定】"),
        DocField.float("juvenile", r -> r#juvenile, (v, r) -> { juvenile = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("稚ザリ（大）の入りやすさ【仮定】"),
        DocField.float("subadult", r -> r#subadult, (v, r) -> { subadult = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("S の入りやすさ【仮定】"),
        DocField.float("medium", r -> r#medium, (v, r) -> { medium = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("小さな成体の入りやすさ【推定 R62】"),
        DocField.float("large", r -> r#large, (v, r) -> { large = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("大きな成体の入りやすさ【仮定】"),
        DocField.float("brooding", r -> r#brooding, (v, r) -> { brooding = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("子を抱えたメスの入りやすさ（ほかの成体を 1 として）【仮定】"),
        DocField.float("fineYoung", r -> r#fineYoung, (v, r) -> { fineYoung = v | r }) |> DocField.range(1.0, 10.0) |> DocField.label("網目を細かくしたときの倍率（稚ザリと S）【仮定】"),
        DocField.float("fineMedium", r -> r#fineMedium, (v, r) -> { fineMedium = v | r }) |> DocField.range(1.0, 10.0) |> DocField.label("網目を細かくしたときの倍率（小さな成体）【仮定】"),
        DocField.float("shallow", r -> r#shallow, (v, r) -> { shallow = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("沖の、深さ 0.5m までの置き場所の良さ（岸ぎわを 1 として）【仮定】"),
        DocField.float("middle", r -> r#middle, (v, r) -> { middle = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("沖の、深さ 1m までの置き場所の良さ【仮定】"),
        DocField.float("deep", r -> r#deep, (v, r) -> { deep = v | r }) |> DocField.range(0.0, 1.0) |> DocField.label("沖の、1m より深い置き場所の良さ【推定 R45】"),
        DocField.float("scare", r -> r#scare, (v, r) -> { scare = v | r }) |> DocField.range(0.1, 100.0) |> DocField.label("かご罠で、中の成体が何匹いると小さな個体が約 1/3 しか入らないか【仮定】")
    }

    def cageFields(): List[DocField.DocField[Cage]] = List#{
        DocField.float("adultRate", r -> r#adultRate, (v, r) -> { adultRate = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("成体が 1 日に入る強さ【仮定】"),
        DocField.float("youngRate", r -> r#youngRate, (v, r) -> { youngRate = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("稚ザリと S が 1 日に入る強さ【仮定】"),
        DocField.float("adultCap", r -> r#adultCap, (v, r) -> { adultCap = v | r }) |> DocField.range(0.0, 1000.0) |> DocField.label("1 日に入る成体の上限（匹）【仮定】"),
        DocField.float("youngCap", r -> r#youngCap, (v, r) -> { youngCap = v | r }) |> DocField.range(0.0, 1000.0) |> DocField.label("1 日に入る稚ザリと S の上限（匹）【仮定】"),
        DocField.float("capacity", r -> r#capacity, (v, r) -> { capacity = v | r }) |> DocField.range(1.0, 1000.0) |> DocField.label("いっぱいになる数（匹）【仮定】"),
        DocField.float("pull", r -> r#pull, (v, r) -> { pull = v | r }) |> DocField.range(0.0, 100.0) |> DocField.label("餌のにおいで寄せる強さ【仮定】"),
        DocField.int("reach", r -> r#reach, (v, r) -> { reach = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("直に入るマスの広がり（罠から何マスまで）【仮定】")
    }

    def twinFields(): List[DocField.DocField[Twin]] = List#{
        DocField.float("adultRate", r -> r#adultRate, (v, r) -> { adultRate = v | r }) |> DocField.range(0.0, 20.0) |> DocField.label("成体が 1 日に入る強さ【推定 R43】"),
        DocField.float("youngRate", r -> r#youngRate, (v, r) -> { youngRate = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("稚ザリと S が 1 日に入る強さ【推定 R43】"),
        DocField.float("adultCap", r -> r#adultCap, (v, r) -> { adultCap = v | r }) |> DocField.range(0.0, 1000.0) |> DocField.label("1 日に入る成体の上限（匹）【仮定】"),
        DocField.float("youngCap", r -> r#youngCap, (v, r) -> { youngCap = v | r }) |> DocField.range(0.0, 1000.0) |> DocField.label("1 日に入る稚ザリと S の上限（匹）【仮定】"),
        DocField.float("capacity", r -> r#capacity, (v, r) -> { capacity = v | r }) |> DocField.range(1.0, 1000.0) |> DocField.label("いっぱいになる数（匹）【仮定】"),
        DocField.float("pull", r -> r#pull, (v, r) -> { pull = v | r }) |> DocField.range(0.0, 100.0) |> DocField.label("餌のにおいで寄せる強さ【推定 R43】"),
        DocField.int("reach", r -> r#reach, (v, r) -> { reach = v | r }) |> DocField.range(0.0, 5.0) |> DocField.label("直に入るマスの広がり（罠から何マスまで）【仮定】")
    }
}
