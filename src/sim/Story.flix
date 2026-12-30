/// 池で起きた、知らせる値打ちのある出来事。文は text/StoryText が持つ。
mod Story {
    use Natives.Native
    use Site.Site

    // WhyNot: 文字列にしない。同じ出来事を 2 度知らせないための鍵にも使う。
    enum Story with Eq, Order, ToString {
        case Welcome(Site)
        case FirstPoint
        case WinterDormancy
        case SpringAwakening
        case BroodingInBurrows
        case JuvenileRelease
        case BroodReleased
        case Compensation
        case LowDensityReached
        case DrainingStarted
        case LoweringStarted
        case EgretsCome
        case SummerFalling
        case WinterTalkComing
        case Harvest(Int32, Int32, Int32, Int32, Bool)
        case SeedBankSprouts
        case CatchRules
        case CarpReleased
        case PlantsReturning
        case MurkyWater
        case WaterClearing
        case DragonflyBoom
        case NativeReturned(Native)
        case NativeLost(Native)
        case ClassOpened
        case ClimbersCome
        case StragglersFound
        case EradicationAchieved
        case EradicationConfirmed
        case PondRecovered(Site)
        case EcosystemRecovered(Site)
    }

    /// 起きるたびに知らせるもの。ほかは 1 度だけ。
    pub def isRepeating(s: Story): Bool = match s {
        case Story.NativeReturned(_) => true
        case Story.NativeLost(_) => true
        case Story.ClassOpened => true
        case Story.LoweringStarted => true
        case Story.SummerFalling => true
        case Story.Harvest(_, _, _, _, _) => true
        case Story.BroodReleased => true
        case Story.SeedBankSprouts => true
        case Story.StragglersFound => true
        case Story.ClimbersCome => true
        case _ => false
    }

    /// 目標に届いた、いちばん大事な知らせ。画面の真ん中に出す。
    pub def isEnding(s: Story): Bool = match s {
        case Story.EradicationAchieved => true
        case Story.EradicationConfirmed => true
        case Story.EcosystemRecovered(_) => true
        case _ => false
    }
}
