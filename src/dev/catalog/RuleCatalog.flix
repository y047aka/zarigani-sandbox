/// ルールの名前と説明。動く説明の中身は CatalogClips に書く。
mod RuleCatalog {
    use fge::GameCatalog

    pub enum Kind with Eq, ToString { case Walk case Haul case Move case Crew case Days case Overlay case Light case Waters case Places case Habit case Feeding case Survival case Breeding }

    instance GameCatalog.Entry[Kind] {
        pub def section(_: Kind): String = "ルール"
        pub def all(): List[Kind] = List#{Kind.Walk, Kind.Haul, Kind.Move, Kind.Crew, Kind.Days, Kind.Overlay, Kind.Light, Kind.Waters, Kind.Places, Kind.Habit, Kind.Feeding, Kind.Survival, Kind.Breeding}
        pub def label(k: Kind): GameCatalog.Label = match k {
            case Kind.Walk => { name = "歩いて捕る", group = "捕獲" }
            case Kind.Haul => { name = "罠を引き上げる", group = "捕獲" }
            case Kind.Move => { name = "罠を運ぶ", group = "捕獲" }
            case Kind.Crew => { name = "仲間のはたらき", group = "捕獲" }
            case Kind.Days => { name = "日と季節", group = "時の流れ" }
            case Kind.Overlay => { name = "情報を重ねる", group = "見る" }
            case Kind.Light => { name = "光と空", group = "見る" }
            case Kind.Waters => { name = "水温と底の酸素", group = "ザリガニの生態" }
            case Kind.Places => { name = "すみやすさ", group = "ザリガニの生態" }
            case Kind.Habit => { name = "動きと居場所", group = "ザリガニの生態" }
            case Kind.Feeding => { name = "食べる・共食い", group = "ザリガニの生態" }
            case Kind.Survival => { name = "育ちと死", group = "ザリガニの生態" }
            case Kind.Breeding => { name = "繁殖", group = "ザリガニの生態" }
        }
    }

    def keys(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/player.keys.json"), names)

    def tune(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/zarigani.tune.json"), names)

    def look(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/zarigani.look.json"), names)

    def ecology(names: List[String]): List[GameCatalog.Fact] = List.map(GameCatalog.docFact("assets/zarigani.ecology.json"), names)

    pub def detail(k: Kind): GameCatalog.Detail =
        let said = text -> GameCatalog.detail(GameCatalog.clip(GameCatalog.idOf(k)), text);
        match k {
            case Kind.Walk => said("池の中を歩くと、行く先のマスを探り、いるザリガニを捕まえる。にごりや深さで見つけやすさが変わる。") |> GameCatalog.withFacts(tune("walkSpeed" :: "searchPause" :: Nil) ::: keys("up" :: "down" :: "left" :: "right" :: Nil))
            case Kind.Haul => said("罠を押すと、中のザリガニがすべて捕獲に移る。15匹でいっぱいになると、引き上げるまで入らない。")
            case Kind.Move => said("罠をつまんで、別のマスへ運ぶ。運んでいる間は日が止まる。")
            case Kind.Crew => GameCatalog.detail(GameCatalog.shot("valley"), "仲間は、1か所でしばらくはたらいてから、次の持ち場へ一定の速さで歩く。") |> GameCatalog.withFacts(tune("crewPace" :: "crewStay" :: "haulStay" :: Nil))
            case Kind.Days => said("1秒で1日が進む。季節で水温が変わり、ザリガニの動きも、田んぼと木の色も変わる。冬は曲も替わる。窓を読んでいる間は、曲が小さくなる。") |> GameCatalog.withFacts(tune("bgmVolume" :: "bgmReading" :: Nil) ::: keys("menu" :: "skills" :: Nil))
            case Kind.Overlay => said("水温や深さ、罠の入りやすさを、マスごとの色で池に重ねる。マスを指すと、その値が出る。ホイールで寄って見られる。") |> GameCatalog.withFacts(tune("wheelZoom" :: Nil) ::: keys("layer" :: Nil))
            case Kind.Light => GameCatalog.detail(GameCatalog.shot("fringe_clear"), "太陽の向きと影、空と霞、画面全体の色。季節の色はこの上に掛かる。") |> GameCatalog.withFacts(look("sunColor" :: "ambient" :: "skyTop" :: "skyHorizon" :: "skyGround" :: "fog" :: "gain" :: "sunElevation" :: "sunAzimuth" :: "sunIntensity" :: "shadowStrength" :: "shadowDistance" :: "shadowMapSize" :: "hemisphere" :: "fogNear" :: "fogFar" :: "view" :: "exposure" :: "saturation" :: "bloom" :: "vignette" :: "fxaa" :: Nil))
            case Kind.Waters => GameCatalog.detail(GameCatalog.shot("layer_oxygen"), "夏は、深い所の水が上と混ざらず、底の酸素が減る。浅い所は昼に温まり、夜に冷える。") |> GameCatalog.withFacts(ecology("water.daySwing" :: "water.demand" :: "water.demandHeat" :: "water.layersFrom" :: "water.layersFull" :: "water.mixedDepth" :: "water.mixingScale" :: "water.plantSwing" :: "water.settling" :: "water.swingDepth" :: Nil))
            case Kind.Places => GameCatalog.detail(GameCatalog.shot("layer_suitability"), "水温と底の酸素の合う所へ、昼は隠れ場所、夜は餌を重く見て歩く。混み合った所は避ける。夏は、深い底にも、昼の暑い浅瀬にも少ない。") |> GameCatalog.withFacts(ecology("habitat.airless" :: "habitat.coldEdge" :: "habitat.coolEnd" :: "habitat.crowdMass" :: "habitat.hotEdge" :: "habitat.olderOxygen" :: "habitat.openShelter" :: "habitat.oxygenFloor" :: "habitat.placeFloor" :: "habitat.temperatureFloor" :: "habitat.warmEnd" :: "habitat.youngOxygen" :: "movement.adultStep" :: "movement.dryStep" :: "movement.steps" :: "movement.youngStep" :: Nil))
            case Kind.Habit => GameCatalog.detail(GameCatalog.shot("layer"), "水温で動きの活発さが変わる。寒くなると岸の巣穴にこもり、水が引くと陸へ逃げるものもいる。") |> GameCatalog.withFacts(ecology("activity.fullFrom" :: "activity.hotAbove" :: "activity.hotLevel" :: "activity.hotSlope" :: "activity.stillBelow" :: "activity.stillLevel" :: "movement.comeBack" :: "movement.flee" :: "burrow.coldBelow" :: "burrow.coldRate" :: "burrow.coolBelow" :: "burrow.coolRate" :: "burrow.dryBank" :: "burrow.dryBed" :: "burrow.fallingDepth" :: "burrow.fallingRate" :: "burrow.leaving" :: "burrow.offshore" :: Nil))
            case Kind.Survival => GameCatalog.detail(GameCatalog.shot("report_sizes"), "稚ザリから S・M・L へ、水温と餌が合うほど速く育つ。共食い・空腹・低酸素・暑さ・干上がりで死ぬ。小さいほど死にやすい。") |> GameCatalog.withFacts(ecology("death.adultDry" :: "death.airlessFrom" :: "death.airlessFull" :: "death.base" :: "death.burrowBase" :: "death.burrowDryBank" :: "death.burrowDryBed" :: "death.crowd" :: "death.heat" :: "death.heatFrom" :: "death.heatFull" :: "death.hunger" :: "death.massPower" :: "death.olderAirless" :: "death.stillShare" :: "death.youngAirless" :: "death.youngDry" :: "growth.bestEnd" :: "growth.hatchlingWidth" :: "growth.hotStop" :: "growth.juvenileWidth" :: "growth.maxLength" :: "growth.mediumWidth" :: "growth.olderBest" :: "growth.olderCold" :: "growth.rate" :: "growth.subadultWidth" :: "growth.youngBest" :: "growth.youngCold" :: "size.hatchlingLength" :: "size.hatchlingMass" :: "size.juvenileLength" :: "size.juvenileMass" :: "size.largeLength" :: "size.largeMass" :: "size.mediumLength" :: "size.mediumMass" :: "size.subadultLength" :: "size.subadultMass" :: Nil))
            case Kind.Feeding => GameCatalog.detail(GameCatalog.shot("layer_food"), "底にたまる落ち葉や小さな動物を食べ、足りなければ育ちが遅れる。大きいものは小さいものも食べる。水草は隠れ場所になる。") |> GameCatalog.withFacts(ecology("feeding.appetite" :: "feeding.bottomInput" :: "feeding.bottomMost" :: "feeding.halfFed" :: "feeding.massPower" :: "feeding.plantFood" :: "feeding.preyFood" :: "impact.mudHalf" :: "impact.nativeToll" :: "predation.cannibalism" :: "predation.carp" :: "predation.easyRatio" :: "predation.refuge" :: "predation.safeRatio" :: Nil))
            case Kind.Breeding => GameCatalog.detail(GameCatalog.shot("autumn"), "夏の終わりから秋に、岸の巣穴で卵を抱える。独り立ちした稚ザリは、巣穴のまわりから広がる。") |> GameCatalog.withFacts(ecology("breeding.broodOffset" :: "breeding.broodPerLength" :: "breeding.conditionDays" :: "breeding.femaleShare" :: "breeding.hatchFrom" :: "breeding.hatchHeat" :: "breeding.layDays" :: "breeding.layFrom" :: "breeding.layUntil" :: "breeding.matingDay" :: "breeding.success" :: Nil))
        }
}
