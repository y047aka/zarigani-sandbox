# ため池よみがえり大作戦の音。曲 3 つと効果音。どれもこのゲームのために書いた。
# 主題の動機は「レ・ミ・ラ・ファ#」（4 度とんで 3 度下りる）。3 曲とも、この 4 音から始まる。
# 直したら: bin/fge snd build art/sound.snd.star

def sfx(name, voices, lufs = -20):
    snd.write_spec("//art/sfx/%s.sndsrc.json" % name, {
        "version": 1, "target": "//atelier/sfx/%s.wav" % name, "kind": "sfx",
        "style": "neo", "channels": "mono", "voices": voices,
        "post": [op.finish(in_ms = 2, out_ms = 20), op.normalize(lufs = lufs)],
    })

def bell(hz, ms, at = 0, amp = 0.4):
    return {"at": at, "ops": [op.osc(wave = "fm", hz = hz, ms = ms, ratio = 3.5, index = 1.6), op.gain(by = amp), op.env(attack_ms = 2, decay_ms = ms * 0.45)]}

def drop(hz, to_hz, ms, at = 0, amp = 0.4):
    return {"at": at, "ops": [op.pulse(hz = hz, ms = ms, amp = amp, duty = 0.5, to_hz = to_hz, accumulate = True), op.lowpass(hz = 1400, stages = 3), op.env(attack_ms = 3, decay_ms = ms * 0.5)]}

def splash(ms, at = 0, amp = 0.3, hz = 1800, to_hz = 500):
    return {"at": at, "ops": [op.noise(ms = ms, amp = amp), op.svf(hz = hz, to_hz = to_hz, q = 0.7, gain = 0.9), op.env(attack_ms = 4, decay_ms = ms * 0.4)]}

def effects():
    sfx("se_catch", [splash(140, hz = 2200), drop(420, 900, 70, at = 30, amp = 0.35)])            # ザリガニを捕まえた
    sfx("se_haul", [splash(320, amp = 0.4), drop(300, 620, 110, at = 60), drop(360, 760, 110, at = 170)])  # 罠を引き上げた
    sfx("se_put", [splash(260, hz = 900, to_hz = 260, amp = 0.5), drop(260, 130, 120)])            # 罠・囲いを置いた
    sfx("se_open", [bell(587, 120, amp = 0.3)])                                                     # 窓を開く・えらぶ
    sfx("se_notice", [bell(880, 260), bell(1175, 320, at = 110)])                                   # 知らせが届いた
    sfx("se_learn", [bell(587, 200), bell(659, 200, at = 90), bell(880, 200, at = 180), bell(740, 520, at = 270)])  # スキルを身につけた
    sfx("se_season", [bell(440, 500, amp = 0.35), bell(659, 700, at = 220, amp = 0.35)], lufs = -22)  # 季節のレポート
    sfx("se_revive", [bell(587, 300), bell(659, 300, at = 160), bell(880, 420, at = 320), bell(740, 300, at = 620),
                      bell(880, 300, at = 780), bell(988, 300, at = 940), bell(1175, 1100, at = 1100), bell(587, 1100, at = 1100, amp = 0.3)], lufs = -18)  # 目標に届いた

INST = {
    "pluck": {"vol": "13 12 10 8 7 6 5 4 3 3 2 2 1 1 0"},
    "soft": {"vol": "5 8 10 11 | 11 / 8 6 4 2 1 0"},
    "bass": {"vol": "14 13 12 11 10 9 8 7 6 5 4 3 2 1 0"},
    "bell": {"vol": "14 12 11 10 9 8 7 7 6 6 5 5 4 4 3 3 2 2 1 1 0"},
    "shake": {"vol": "6 3 1 0", "duty": "short"},
    "wood": {"vol": "9 5 2 0", "duty": "long"},
}

def song(name, chip, lufs):
    snd.write_spec("//art/bgm/%s.sndsrc.json" % name, {
        "version": 1, "target": "//atelier/bgm/%s.wav" % name, "kind": "bgm",
        "style": "neo", "channels": "stereo",
        "voices": [{"at": 0, "ops": [op.song(chip = snd.write_chip("//art/bgm/%s.chip.json" % name, chip))]}],
        "post": [op.normalize(lufs = lufs)],
    })

KALIMBA = {"ratio": 4, "index": 1.4, "decay_ms": 160, "floor": 0.05}
GLASS = {"ratio": 3.5, "index": 1.8, "decay_ms": 420, "floor": 0.1}
ROOM = {"reverb": {"room": 0.7, "damp": 0.5, "wet": 0.22, "predelay_ms": 18}}

# 表紙と、池へ向かう道。朝の里山。間を多く取った、かたりかけるような速さ。
def satoyama():
    a = mus.chords("Dadd9 | A/C# | Bm7 | Gadd9 | D | F#m7 | Gadd9 | A7sus4 A7")
    b = mus.chords("Bm7 | F#m7 | Gadd9 | D | Em7 | A7 | Dadd9 | Gadd9 A7")
    lead = mus.mml("@bell v11 o5 l8 d4 e4 a2 | f+2^8 e d4 | d4 f+4 a4. b | a2.r4 | f+4 a4 >d2 | c+4< a4 f+2 | g4 b4 a4 f+4 | e2.r4", inst = "bell")
    turn = mus.mml("o5 l8 >d4. c+< b4 a4 | a4. f+ e2 | d4 g4 b4 a4 | f+2.r4 | e4 g4 b4. a | g4 e4 c+4 e4 | d4 e4 a4 f+4 | d2 a4 f+ e16 v14 c+16", inst = "bell", vol = 11)
    pat = "x-x-x-x-x-x-x-x-"
    song("bgm_satoyama", {
        "bpm": 80, "gain": 0.8, "instruments": INST, "fx": ROOM,
        "channels": [
            {"name": "lead", "part": "sine", "vol": 0.42, "pan": 0.1, "fm": GLASS, "send": {"reverb": 0.6}},
            {"name": "arp", "part": "sine", "vol": 0.2, "pan": -0.35, "fm": KALIMBA, "send": {"reverb": 0.4}},
            {"name": "pad", "part": "sine", "vol": 0.13, "pan": 0.3, "send": {"reverb": 0.6}},
            {"name": "bass", "part": "sine", "vol": 0.4},
        ],
        "body": {
            "lead": lead + turn,
            "arp": mus.arp(a + b, [0, 2, 1, 3, 2, 4, 3, 2], rhythm = pat, inst = "pluck", octave = 4),
            "pad": mus.bass(a + b, "x-------x-------", shape = ["5", "3"], inst = "soft", octave = 4),
            "bass": mus.bass(a + b, ["x-------x-----x-"] * 15 + ["x-------x-----xx"], shape = ["1", "5", "~"], inst = "bass", octave = 2),
        },
    }, -18)

# 池の仕事。春から夏の昼。はずむカリンバと、木を打つ軽い拍子。考えごとの邪魔をしない音の数。
def pond():
    a = mus.chords("D | D/F# | G | A | Bm | G | Em7 | A")
    b = mus.chords("G | A | F#m | Bm | G | Em7 | A | A7")
    c = mus.chords("D | A/C# | Bm | F#m | G | D/F# | Em7 | A7")
    one = mus.mml("o5 l8 d e a4 f+ e d4 | r8 f+ a4 b a f+4 | g4 b8 a g f+ d4 | e2. r4 | d e a4 f+ a >d4< | b a g4 f+ g b4 | g f+ e4 d e g4 | a2. r4", inst = "pluck", vol = 13)
    two = mus.mml("o5 l8 b4. a g4 b4 | >c+4.< b a4 e4 | f+ a >c+4< a f+ c+4 | d2. r4 | b4 >d4< b a g4 | e g b4 g e d4 | c+ e a4 >c+4< a4 | e2. r4", inst = "pluck", vol = 13)
    three = mus.mml("o5 l8 >d4< a f+ d4 e8 f+ | e4 a4 >c+4< a4 | b a f+4 d e f+4 | a2. r4 | b4 g d g4 b4 | a4 f+ d f+4 a4 | g f+ e d e4 b4 | a4 e4 c+4 e16 a16 e16 v15 c+16", inst = "pluck", vol = 13)
    kit = {"s": "C-4 shake", "w": "C-3 wood"}
    beat = mus.drums({"w": "x.....x...x.....", "s": "..x.x.x...x.x.xx"}, kit)
    fill = mus.drums({"w": "x.....x...x.x.x.", "s": "..x.x.x...x.x.x."}, kit)
    song("bgm_pond", {
        "bpm": 104, "gain": 0.8, "groove": [7, 5], "instruments": INST, "fx": ROOM,
        "channels": [
            {"name": "lead", "part": "sine", "vol": 0.4, "pan": 0.12, "fm": KALIMBA, "send": {"reverb": 0.35}},
            {"name": "arp", "part": "sine", "vol": 0.17, "pan": -0.4, "fm": KALIMBA, "send": {"reverb": 0.3}},
            {"name": "bass", "part": "triangle", "vol": 0.3},
            {"name": "drum", "part": "noise", "vol": 0.12, "pan": 0.3},
        ],
        "body": {
            "lead": one + two + three,
            "arp": mus.arp(a + b + c, [0, 1, 2, 1, 3, 2], rhythm = "x.x.x.x-..x.x.x-", inst = "pluck", octave = 4),
            "bass": mus.bass(a + b + c, ["x-----x---x-----"] * 23 + ["x-----x---x---xx"], shape = ["1", "5", "1"], inst = "bass", octave = 2),
            "drum": (beat * 7 + fill) * 3,
        },
    }, -18)

# 秋の終わりから冬。水の引いた池と、白い息。同じ動機を短調で、ぽつりぽつりと鳴らす。
def winter():
    a = mus.chords("Bm9 | Gmaj7 | Em9 | F#m7 | Bm9 | Gmaj7 | Em7 | F#7")
    b = mus.chords("Gmaj7 | A | F#m7 | Bm7 | Em9 | Gmaj7 | F#7sus4 | F#7")
    lead = mus.mml("o5 l4 b >c+ f+2< | r4 d2 r4 | r4 g f+ e | c+2. r4 | b >c+ f+2< | r4 b a g | e2 g2 | f+2. r4", inst = "bell", vol = 11)
    turn = mus.mml("o5 l4 b2 >d2< | c+2 e2 | a2 f+4 c+4 | d2. r4 | g f+ e2 | b2 d2 | b2 >c+2< | a+2 f+4 f+8. v14 a+16", inst = "bell", vol = 11)
    song("bgm_winter", {
        "bpm": 66, "gain": 0.8, "instruments": INST, "fx": {"reverb": {"room": 0.85, "damp": 0.4, "wet": 0.32, "predelay_ms": 30}},
        "channels": [
            {"name": "lead", "part": "sine", "vol": 0.4, "pan": 0.15, "fm": GLASS, "send": {"reverb": 0.8}},
            {"name": "arp", "part": "sine", "vol": 0.14, "pan": -0.4, "fm": GLASS, "send": {"reverb": 0.6}},
            {"name": "pad", "part": "sine", "vol": 0.14, "pan": 0.35, "send": {"reverb": 0.7}},
            {"name": "bass", "part": "sine", "vol": 0.36},
        ],
        "body": {
            "lead": lead + turn,
            "arp": mus.arp(a + b, [2, 3, 4, 3], rhythm = "....x---..x---..", inst = "pluck", octave = 5),
            "pad": mus.bass(a + b, "x---------------", shape = ["5"], inst = "soft", octave = 3),
            "bass": mus.bass(a + b, ["x---------------"] * 15 + ["x-------x------x"], shape = ["1"], inst = "bass", octave = 2),
        },
    }, -18)

def main():
    effects()
    satoyama()
    pond()
    winter()
main()
