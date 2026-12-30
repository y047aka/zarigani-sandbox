#!/usr/bin/env python3
"""ため池よみがえり大作戦の音。曲 3 つと効果音 8 つ。どれもこのゲームのために書いた。

主題の動機は「レ・ミ・ラ・ファ#」（4 度とんで 3 度下りる）。3 曲とも、この 4 音から始まる。
楽器は録音を使わず、弦・ハンマー・木の板の響きを倍音の足し算で作る。
直したら: python3 art/sound.py [名前…]（numpy が要る。名前を省くと全部）
"""
import re, sys, wave
from multiprocessing import Pool
from pathlib import Path
import numpy as np

SR = 32000
OUT = Path(__file__).resolve().parent.parent / "atelier"
TAU = 2 * np.pi

# ---- 音の部品 ----

def hz(midi): return 440.0 * 2 ** ((midi - 69) / 12)
def clock(sec): return np.arange(int(sec * SR)) / SR

def shaped(x, response):
    """周波数ごとの倍率 response(f) を掛ける。"""
    n = x.shape[-1]
    return np.fft.irfft(np.fft.rfft(x) * response(np.fft.rfftfreq(n, 1 / SR)), n)

def band(lo, hi, order=2):
    return lambda f: 1 / np.sqrt((1 + (lo / np.maximum(f, 1e-3)) ** (2 * order)) * (1 + (f / hi) ** (2 * order)))

def bumps(*peaks):
    """胴の鳴り。(高さ, 幅, 強さ) の山を 1 に足す。"""
    return lambda f: 1 + sum(g * np.exp(-0.5 * ((f - c) / w) ** 2) for c, w, g in peaks)

def edges(x, rise, fall):
    a, b = max(1, int(rise * SR)), max(1, int(fall * SR))
    x = x.copy()
    x[..., :a] *= 0.5 - 0.5 * np.cos(np.pi * np.arange(a) / a)
    x[..., -b:] *= 0.5 + 0.5 * np.cos(np.pi * np.arange(b) / b)
    return x

def noise(sec, lo, hi, rng): return shaped(rng.standard_normal(int(sec * SR)), band(lo, hi))

# ---- 楽器（midi の高さ・長さ・強さ 0〜1 → モノラルか左右 2 本） ----

def guitar(m, sec, vel, rng):
    """ナイロン弦を指でつまはじく。高い倍音ほど早く消える。"""
    f0, t = hz(m), clock(min(sec + 0.25, 4.5))
    y = np.zeros_like(t)
    spot = 0.17 + 0.02 * rng.random()
    for n in range(1, 60):
        f = n * f0 * np.sqrt(1 + 6e-5 * n * n)
        if f > 9000: break
        amp = abs(np.sin(np.pi * n * spot)) / n ** 1.25 * np.exp(-f / (3200 + 4200 * vel))
        rate = 0.75 + f0 / 420 + (f / 2300) ** 1.2
        y += amp * np.exp(-rate * t) * np.sin(TAU * f * t + rng.random() * 0.6)
    touch = noise(0.05, 300, 2600, rng) * np.exp(-clock(0.05) * 110)
    y[:touch.size] += 0.10 * vel * touch
    return edges(y, 0.002, 0.22) * vel

def piano(m, sec, vel, rng):
    """フェルトをはさんだアップライト。2 本の弦のわずかなずれが、ゆっくり揺れる。"""
    f0, t = hz(m), clock(min(sec + 0.5, 6.0))
    y = np.zeros((2, t.size))
    for n in range(1, 40):
        f = n * f0 * np.sqrt(1 + 3.2e-4 * n * n)
        if f > 7000: break
        amp = np.exp(-f / (1000 + 2600 * vel)) / n ** 0.7
        slow = 0.45 + f0 / 900 + f / 3800
        body = 0.72 * np.exp(-3.2 * slow * t) + 0.28 * np.exp(-0.8 * slow * t)
        for side, cents in ((0, -0.7), (1, 0.8)):
            y[side] += amp * body * (np.sin(TAU * f * t) + 0.7 * np.sin(TAU * f * 2 ** (cents / 1200) * t + 0.4))
    felt = noise(0.09, 70, 620, rng) * np.exp(-clock(0.09) * 55)
    y[:, :felt.size] += 0.10 * felt
    return edges(y, 0.005, 0.42) * vel

def marimba(m, sec, vel, rng):
    """木の板をやわらかいマレットで打つ。"""
    f0, t = hz(m), clock(1.6)
    y = np.zeros_like(t)
    for ratio, amp, rate in ((1, 1, 3.2 + f0 / 190), (3.93, 0.34 * vel, 13 + f0 / 60), (9.4, 0.12 * vel, 40)):
        if ratio * f0 < 12000: y += amp * np.exp(-rate * t) * np.sin(TAU * ratio * f0 * t)
    knock = noise(0.03, 500, 2400, rng) * np.exp(-clock(0.03) * 190)
    y[:knock.size] += 0.12 * knock
    return edges(y, 0.002, 0.2) * vel

def bass(m, sec, vel, rng):
    """コントラバスを指で弾く。"""
    f0, t = hz(m), clock(min(sec + 0.12, 3.0))
    y = np.zeros_like(t)
    for n in range(1, 16):
        f = n * f0
        y += np.exp(-f / 330) / n ** 0.4 * np.exp(-(0.9 + f / 260) * t) * np.sin(TAU * f * t * (1 + 0.0007 * np.exp(-9 * t)))
    touch = noise(0.05, 120, 900, rng) * np.exp(-clock(0.05) * 90)
    y[:touch.size] += 0.05 * touch
    return edges(y, 0.006, 0.1) * vel

def strings(m, sec, vel, rng, bright=2400):
    """弱く弾く弦の合奏。少しずつずれた 5 人が、左右に広がる。"""
    f0, t = hz(m), clock(sec + 1.3)
    y = np.zeros((2, t.size))
    for player in range(5):
        side = player / 4
        wave_ = TAU * f0 * 2 ** (rng.uniform(-6, 6) / 1200) * t
        phase = wave_ + f0 * 0.0024 / 5.2 * np.minimum(1, t / 1.2) * np.sin(TAU * (4.7 + rng.random()) * t + TAU * rng.random())
        one = np.zeros_like(t)
        for n in range(1, 24):
            f = n * f0
            if f > 5000: break
            one += np.exp(-f / bright) / n ** 0.7 * np.sin(n * phase + TAU * rng.random())
        y[0] += one * np.cos(side * np.pi / 2); y[1] += one * np.sin(side * np.pi / 2)
    return edges(y, min(0.9, sec * 0.45), 1.25) * vel

def kick(m, sec, vel, rng):
    t = clock(0.32)
    return edges(np.sin(TAU * (47 * t + 46 / 34 * (1 - np.exp(-34 * t)))) * np.exp(-13 * t), 0.003, 0.08) * vel

def shaker(m, sec, vel, rng):
    t = clock(0.13)
    return edges(noise(0.13, 4200, 11000, rng) * (t / 0.022) * np.exp(1 - t / 0.022), 0.004, 0.03) * vel

def rim(m, sec, vel, rng):
    """木の胴を軽くたたく。"""
    t = clock(0.16)
    return edges(np.sin(TAU * 410 * t) * np.exp(-46 * t) + 0.5 * np.sin(TAU * 1130 * t) * np.exp(-70 * t) + 0.15 * noise(0.16, 900, 5000, rng) * np.exp(-60 * t), 0.001, 0.04) * vel

BODY = {  # 楽器の胴と、いらない帯の切り落とし
    guitar: lambda f: band(75, 9000)(f) * bumps((108, 22, 0.7), (215, 45, 0.6), (430, 110, 0.35), (2600, 700, 0.25))(f),
    piano: lambda f: band(60, 9000)(f) * bumps((1900, 900, 0.45))(f),
    marimba: band(110, 10000), bass: band(36, 1500), strings: band(190, 6000),
    kick: band(35, 1800), shaker: band(3000, 12000), rim: band(200, 7000),
}

# ---- 譜面 ----

STEP = {"c": 0, "d": 2, "e": 4, "f": 5, "g": 7, "a": 9, "b": 11}

def melody(text, start=0.0):
    """MML 風の旋律 → [(拍, midi, 長さ)]。+ は半音上、^ はつなぎ、| は小節の印。"""
    octave, length, beat, out = 4, 1.0, start, []
    def beats(num, dots, default):
        v = 4 / int(num) if num else default
        return v * (2 - 0.5 ** len(dots))
    for name, sharp, num, dots, tie, shift in re.findall(r"([a-gorl])(\+?)(\d*)(\.*)((?:\^\d+\.*)*)|([<>])", text):
        if shift: octave += 1 if shift == ">" else -1
        elif name == "o": octave = int(num)
        elif name == "l": length = beats(num, dots, 1)
        else:
            d = beats(num, dots, length) + sum(beats(n, p, 1) for n, p in re.findall(r"\^(\d+)(\.*)", tie))
            if name != "r": out.append((beat, 12 * (octave + 1) + STEP[name] + len(sharp), d))
            beat += d
    return out

def chords(text):
    """小節ごとの「低音:和音の音」。例 "D2:A3 D4 E4 F+4"。"/" で 1 小節を 2 つに割る。"""
    pitch = lambda s: 12 * (int(s[-1]) + 1) + STEP[s[0].lower()] + s.count("+")
    out = []
    for i, bar in enumerate(text.strip().split("|")):
        parts = bar.split("/")
        for j, part in enumerate(parts):
            low, tones = part.strip().split(":")
            out.append((4 * i + 4 * j / len(parts), 4 / len(parts), pitch(low), [pitch(x) for x in tones.split()]))
    return out

# ---- 混ぜる ----

def room(sec, seed, damp):
    """部屋の響き。高い音ほど早く消える、左右で違う残響。"""
    rng, t = np.random.default_rng(seed), clock(sec)
    out = np.zeros((2, t.size))
    for lo, hi, scale in ((90, 500, 1.0), (500, 2000, 0.85), (2000, 6000, 0.85 * damp), (6000, 13000, 0.5 * damp)):
        for side in range(2): out[side] += noise(sec, lo, hi, rng) * np.exp(-6.9 * t / (sec * scale))
    out *= 1 - np.exp(-t / 0.012)
    late = np.zeros((2, t.size + int(0.018 * SR)))
    late[:, -t.size:] = out
    for side in range(2):
        for ms, g in ((11, 9), (17, 7), (23, 6), (31, 4)): late[side, int((ms + 2.3 * side) * SR / 1000)] += g
    return late / np.sqrt((late ** 2).sum(axis=1, keepdims=True))

def loudness(x):
    """放送の決まり（ITU-R BS.1770）に近い聞こえの大きさ（LUFS）。"""
    k = lambda f: (f / np.sqrt(f * f + 38.0 ** 2)) ** 2 * (1 + 0.585 / (1 + (1500 / np.maximum(f, 1)) ** 4))
    y = shaped(np.atleast_2d(x), k)
    w = int(0.4 * SR)
    if y.shape[1] < w: y = np.pad(y, ((0, 0), (0, w - y.shape[1])))
    total = np.concatenate([[0.0], np.cumsum((y ** 2).sum(axis=0))])
    at = np.arange(0, y.shape[1] - w + 1, w // 4)
    p = (total[at + w] - total[at]) / w
    p = p[p > 10 ** ((-70 + 0.691) / 10)]
    p = p[p > p.mean() * 0.1]
    return -0.691 + 10 * np.log10(p.mean())

def finish(x, lufs):
    """300 Hz あたりのこもりを引き、輪郭の帯を持ち上げてから、目標の大きさにそろえる。とがった山だけを丸める。
    WhyNot: 持ち上げを抜かない。タブレットの小さなスピーカーでは低い帯が鳴らず、旋律が遠くなる。"""
    x = shaped(x, lambda f: (1 - 0.22 * np.exp(-0.5 * ((f - 320) / 130) ** 2)) * (1 + 1.3 / (1 + (1500 / np.maximum(f, 1)) ** 2)))
    for _ in range(3): x = np.tanh(x * 10 ** ((lufs - loudness(x)) / 20) / 0.8) * 0.8
    return x

def write(path, x):
    path.parent.mkdir(parents=True, exist_ok=True)
    pcm = np.round(np.clip(x, -1, 1) * 32767).astype("<i2")
    with wave.open(str(path), "wb") as w:
        w.setnchannels(pcm.shape[0]); w.setsampwidth(2); w.setframerate(SR); w.writeframes(pcm.T.tobytes())

def song(name, bpm, bars, tracks, tail, damp=0.8, lufs=-18.0, swing=0.0):
    """tracks = (楽器, 音の列 [(拍, midi, 長さ, 強さ)], 大きさ LUFS, 左右 -1〜1, 残響)。
    WhyNot: 曲の終わりで音を切らない。余韻を頭へ回して重ねるので、くり返しの継ぎ目が聞こえない。"""
    n = int(round(bars * 4 * 60 / bpm * SR))
    dry, wet = np.zeros((2, n)), np.zeros((2, n))
    for number, (inst, notes, level, pan, send) in enumerate(tracks):
        rng = np.random.default_rng(1000 * number + bpm)
        bus = np.zeros((2, n))
        for beat, m, length, vel in notes:
            late = swing if abs(beat % 1 - 0.5) < 0.01 else 0.0
            at = (beat + late) * 60 / bpm + rng.normal(0, 0.005)
            y = inst(m, length * 60 / bpm, vel * rng.uniform(0.88, 1.06), rng)
            i = (int(at * SR) + np.arange(y.shape[-1])) % n
            np.add.at(bus[0], i, y if y.ndim == 1 else y[0]); np.add.at(bus[1], i, y if y.ndim == 1 else y[1])
        bus = shaped(bus, BODY[inst])
        bus *= 10 ** ((level - loudness(bus)) / 20)
        bus *= np.array([[np.cos((pan + 1) * np.pi / 4)], [np.sin((pan + 1) * np.pi / 4)]]) * np.sqrt(2)
        dry += bus; wet += send * bus
    ir = np.zeros((2, n)); r = room(tail, 7, damp); ir[:, :r.shape[1]] = r
    mix = dry + np.fft.irfft(np.fft.rfft(wet) * np.fft.rfft(ir), n)
    write(OUT / "bgm" / (name + ".wav"), finish(shaped(mix, band(30, 14000)), lufs))

def line(notes, vel, up=0): return [(b, m + up, d, vel) for b, m, d in notes]

def picked(harmony, order, steps, vel, up=0):
    """和音を 1 音ずつ、指で弾く。order = 弦の番号、steps = 小節の中の拍。鳴らした音は和音の終わりまで残す。"""
    out = []
    for beat, length, _, tones in harmony:
        for i, s in enumerate(x for x in steps if x < length):
            k = order[i % len(order)]
            out.append((beat + s, tones[k % len(tones)] + 12 * (k // len(tones)) + up, length - s, vel * (1.0 if s % 2 == 0 else 0.8)))
    return out

def lows(harmony, pattern, vel):
    return [(b + s, low + up, d, vel) for b, length, low, _ in harmony for s, d, up in pattern if s < length]

def held(harmony, vel, up=0, keep=None): return [(b, m + up, d, vel) for b, d, _, tones in harmony for m in tones[:keep]]

def beats(bars, spots, vel, skip=()): return [(4 * b + s, 60, 0.1, vel * v) for b in range(bars) if b not in skip for s, v in spots]

# ---- 曲 ----

def satoyama():
    """表紙と、池へ向かう道。朝の里山。フェルトのピアノが語り、ギターが寄りそう。72 BPM"""
    a = chords("""D2:A3 D4 E4 F+4 | C+2:A3 D4 F+4 A4 | B1:F+3 A3 D4 F+4 | G1:G3 B3 D4 A4
        | F+2:A3 D4 F+4 A4 | F+1:A3 C+4 E4 F+4 | G1:G3 B3 D4 F+4 | A1:G3 A3 D4 E4""")
    b = chords("""B1:F+3 A3 D4 F+4 | F+1:A3 C+4 E4 F+4 | G1:G3 B3 D4 F+4 | F+2:A3 D4 F+4 A4
        | E2:G3 B3 D4 F+4 | A1:G3 A3 C+4 E4 | D2:A3 D4 E4 F+4 | G1:G3 B3 D4 A4 / A1:G3 A3 D4 E4""")
    b = [(x + 32, d, low, tones) for x, d, low, tones in b]
    one = melody("o4 d4 e4 a2 | f+2^8 e8 d4 | d4 f+4 a4. b8 | a2. r4 | f+4 a4 >d2 | c+4< a4 f+2 | g4 b4 a4 f+4 | e2. r4")
    two = melody("o5 d4. c+8< b4 a4 | a4. f+8 e2 | d4 g4 b4 a4 | f+2. r4 | e4 g4 b4. a8 | g4 e4 c+4 e4 | d4 e4 a4 f+4 | d2. r4", 32)
    song("bgm_satoyama", 72, 16, [
        (piano, line(one + two, 0.62) + line([n for n in two if n[2] >= 1.5], 0.3, 12), -20, 0.06, 0.5),
        (guitar, picked(a + b, [0, 2, 1, 3, 2, 1, 3], [0, 0.5, 1, 1.5, 2, 2.5, 3], 0.55), -24, -0.38, 0.35),
        (bass, lows(b, [(0, 2.4, 0), (2.5, 1.4, 0)], 0.7) + lows(a, [(0, 3.4, 0)], 0.55), -25, 0.0, 0.08),
        (strings, held(a, 0.28, keep=3) + held(b, 0.5, keep=4), -28, 0.15, 0.7),
    ], tail=2.6)

def pond():
    """春から秋の池。昼の仕事。指で弾くギターとコントラバスに、マリンバとピアノが代わる代わる歌う。100 BPM"""
    text = ["""D2:A3 D4 F+4 A4 | F+2:A3 D4 F+4 A4 | G1:G3 B3 D4 A4 | A1:A3 C+4 E4 A4
        | B1:F+3 B3 D4 A4 | G1:G3 B3 D4 F+4 | E2:G3 B3 D4 G4 | A1:G3 A3 D4 E4""",
        """G1:G3 B3 D4 F+4 | A1:A3 C+4 E4 A4 | F+1:A3 C+4 E4 F+4 | B1:F+3 A3 D4 F+4
        | G1:G3 B3 D4 A4 | E2:G3 B3 D4 F+4 | A1:G3 A3 D4 E4 | A1:G3 A3 C+4 E4""",
        """D2:A3 D4 F+4 A4 | C+2:A3 C+4 E4 A4 | B1:F+3 B3 D4 A4 | F+1:A3 C+4 E4 A4
        | G1:G3 B3 D4 G4 | F+2:A3 D4 F+4 A4 | E2:G3 B3 D4 F+4 | A1:G3 A3 C+4 E4"""]
    harmony = [(x + 32 * i, d, low, tones) for i, part in enumerate(text) for x, d, low, tones in chords(part)]
    one = melody("o4 l8 d e a4 f+ e d4 | r8 f+ a4 b a f+4 | g4 b8 a g f+ d4 | e2. r4 | d e a4 f+ a >d4< | b a g4 f+ g b4 | g f+ e4 d e g4 | a2. r4")
    two = melody("o4 l8 b4. a g4 b4 | >c+4.< b a4 e4 | f+ a >c+4< a f+ c+4 | d2. r4 | b4 >d4< b a g4 | e g b4 g e d4 | d e a4 >d4< a4 | e2. r4", 32)
    three = melody("o5 l8 d4< a f+ d4 e8 f+ | e4 a4 >c+4< a4 | b a f+4 d e f+4 | a2. r4 | b4 g d g4 b4 | a4 f+ d f+4 a4 | g f+ e d e4 b4 | a4 e4 c+4 r4", 64)
    song("bgm_pond", 100, 24, [
        (marimba, line(one + three, 0.75, 12), -21.5, 0.22, 0.32),
        (piano, line(two, 0.6) + line(two, 0.25, 12) + line(three, 0.38), -21.5, 0.0, 0.35),
        (guitar, picked(harmony, [0, 2, 1, 3, 1, 2, 3], [0, 0.5, 1.5, 2, 2.5, 3, 3.5], 0.62), -23, -0.35, 0.22),
        (bass, lows(harmony, [(0, 1.4, 0), (1.5, 0.45, 12), (2.5, 1.2, 0)], 0.75), -23.5, 0.0, 0.05),
        (strings, held([h for h in harmony if h[0] >= 32], 0.4, keep=3), -30, 0.1, 0.6),
        (kick, beats(24, [(0, 1), (2.5, 0.7)], 0.8, skip=(0, 1, 2, 3, 23)), -29, 0.0, 0.05),
        (rim, beats(24, [(1, 0.8), (3, 1)], 0.6, skip=(0, 1, 2, 3, 7, 15, 23)), -33, 0.28, 0.3),
        (shaker, beats(24, [(i / 2, 1.0 if i % 2 else 0.5) for i in range(8)], 0.6, skip=(0, 1)), -33, 0.4, 0.15),
    ], tail=1.7, swing=0.05)

def winter():
    """晩秋から冬の池。同じ動機を短調で。ピアノがぽつりぽつりと鳴り、弦が遠くで息をする。60 BPM"""
    a = chords("""B1:F+3 A3 D4 | G1:G3 B3 D4 F+4 | E2:G3 B3 D4 F+4 | F+1:A3 C+4 E4
        | B1:F+3 A3 D4 | G1:G3 B3 D4 A4 | E2:G3 B3 D4 | F+1:F+3 B3 C+4 E4""")
    b = chords("""G1:G3 B3 D4 F+4 | A1:A3 C+4 E4 | F+1:A3 C+4 E4 | B1:F+3 A3 D4
        | E2:G3 B3 D4 F+4 | G1:G3 B3 D4 | F+1:F+3 B3 C+4 E4 | F+1:F+3 A+3 C+4 E4""")
    b = [(x + 32, d, low, tones) for x, d, low, tones in b]
    one = melody("o4 l4 d e a f+ | r4 d2. | r4 g f+ e | c+2. r4 | b >c+ f+2< | r4 b a g | e2 g2 | f+2. r4")
    two = melody("o4 l4 b2 >d2< | c+2 e2 | a2 f+4 c+4 | d2. r4 | g f+ e2 | b2 d2 | b2 >c+2< | a+2. r4", 32)
    song("bgm_winter", 60, 16, [
        (piano, line(one + two, 0.55) + line([n for n in one + two if n[2] >= 2], 0.24, 12), -20, 0.08, 0.8),
        (piano, picked(a + b, [2, 1, 3], [1.5, 2.5, 3.5], 0.3), -27, -0.3, 0.8),
        (piano, lows(a + b, [(0, 3.8, 0)], 0.42), -25, 0.0, 0.4),
        (strings, held(a, 0.35, keep=3) + held(b, 0.55), -26, 0.05, 0.9),
    ], tail=3.6, damp=0.65)

# ---- 効果音 ----

def bubble(low, high, sec, vel):
    """水の中で泡がはじける音。高さがすっと上がりながら消える。"""
    t = clock(sec)
    f = low + (high - low) * (t / sec) ** 1.6
    return edges(np.sin(TAU * np.cumsum(f) / SR) * np.exp(-4.5 * t / sec), 0.003, sec * 0.3) * vel

def splash(sec, lo, hi, vel, seed):
    """水しぶき。細かい泡をたくさん混ぜて、ただの雑音に聞こえないようにする。"""
    rng, t = np.random.default_rng(seed), clock(sec)
    y = noise(sec, lo, hi, rng) * np.exp(-6 * t / sec) * 0.35
    for _ in range(int(60 * sec)):
        f, d = rng.uniform(500, 2300), rng.uniform(0.012, 0.045)
        b = bubble(f, f * rng.uniform(1.2, 1.7), d, rng.uniform(0.1, 0.35))
        at = int(rng.random() ** 1.7 * max(1, y.size - b.size))
        y[at:at + b.size] += b[:y.size - at]
    return edges(y, 0.004, sec * 0.3) * vel

def struck(inst, m, sec, vel, seed=1): return shaped(np.atleast_2d(np.pad(np.atleast_2d(inst(m, sec, vel, np.random.default_rng(seed))), ((0, 0), (0, 2000)))), BODY[inst])

def effect(name, parts, sec, lufs, send=0.2, tail=0.7):
    """parts = [(始まる秒, 波形)]。"""
    n = int(sec * SR)
    mix = np.zeros((2, n))
    for at, y in parts:
        y, i = np.broadcast_to(np.atleast_2d(y), (2, np.atleast_2d(y).shape[1])), int(at * SR)
        k = min(y.shape[1], n - i)
        mix[:, i:i + k] += y[:, :k]
    r = room(tail, 3, 0.7)
    size = n + r.shape[1]
    wet = np.fft.irfft(np.fft.rfft(mix, size) * np.fft.rfft(r, size), size)[:, :n]
    write(OUT / "sfx" / (name + ".wav"), edges(finish(mix + send * wet, lufs), 0.001, min(0.25, sec * 0.3)))

def notes(inst, seq, vel, long=1.0): return [(at, struck(inst, m, long, vel)) for at, m in seq]

D5, E5, FS5, A5, B5, D6 = 74, 76, 78, 81, 83, 86

SONGS = {"bgm_satoyama": satoyama, "bgm_pond": pond, "bgm_winter": winter}
EFFECTS = {
    # ザリガニを捕まえた
    "se_catch": lambda: effect("se_catch", [(0, splash(0.16, 700, 5000, 0.8, 1)), (0.025, bubble(430, 980, 0.09, 0.7))], 0.3, -21, 0.12, 0.35),
    # 罠を引き上げた
    "se_haul": lambda: effect("se_haul", [(0, splash(0.5, 500, 5500, 1.0, 2)), (0.05, bubble(280, 620, 0.13, 0.6)), (0.17, bubble(360, 820, 0.11, 0.5)), (0.27, bubble(520, 1100, 0.08, 0.35))], 0.75, -20, 0.15, 0.5),
    # 罠・囲いを置いた
    "se_put": lambda: effect("se_put", [(0, splash(0.32, 250, 2600, 0.8, 3)), (0.01, bubble(150, 260, 0.2, 1.0)), (0.13, bubble(300, 560, 0.09, 0.4))], 0.6, -20, 0.15, 0.5),
    # 窓を開く・えらぶ
    "se_open": lambda: effect("se_open", notes(marimba, [(0, A5)], 0.6), 0.35, -24, 0.12, 0.35),
    # 知らせが届いた
    "se_notice": lambda: effect("se_notice", notes(marimba, [(0, A5), (0.12, D6)], 0.7) + notes(piano, [(0.12, D6)], 0.4), 1.0, -22, 0.3, 0.9),
    # スキルを身につけた
    "se_learn": lambda: effect("se_learn", notes(guitar, [(0, D5), (0.09, E5), (0.18, A5), (0.27, FS5 + 12)], 0.8, 1.4) + notes(marimba, [(0.27, FS5 + 12)], 0.5) + notes(piano, [(0.27, D5 - 12), (0.27, A5 - 12)], 0.45, 1.4), 1.9, -20, 0.35, 1.3),
    # 季節のレポート
    "se_season": lambda: effect("se_season", notes(piano, [(0, A5 - 24), (0, E5 - 12), (0.24, A5 - 12), (0.24, E5)], 0.6, 1.8), 2.4, -21, 0.45, 1.6),
    # 目標に届いた
    "se_revive": lambda: effect("se_revive", notes(piano, [(0, D5), (0.18, E5), (0.36, A5), (0.72, FS5), (0.9, A5), (1.08, B5), (1.26, D6), (1.26, D5 - 24), (1.26, A5 - 24), (1.26, FS5 - 12)], 0.8, 2.6)
        + notes(guitar, [(1.26, D5 - 12), (1.32, A5 - 12), (1.38, D5), (1.44, FS5), (1.5, A5), (1.56, D6)], 0.55, 2.2)
        + [(0.0, 0.05 * struck(strings, m, 2.6, 0.6, m)) for m in (D5 - 24, A5 - 24, D5 - 12, FS5 - 12, A5 - 12)], 4.4, -19, 0.5, 2.2),
}

def render(name):
    (SONGS.get(name) or EFFECTS[name])()
    return name

if __name__ == "__main__":
    wanted = sys.argv[1:] or [*SONGS, *EFFECTS]
    unknown = [n for n in wanted if n not in SONGS and n not in EFFECTS]
    if unknown: sys.exit("知らない音: " + " ".join(unknown))
    with Pool(3) as pool:
        for done in pool.imap_unordered(render, wanted): print("書いた:", done)
