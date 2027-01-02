# このゲーム固有の設計原則

## 変更時の確認

World・Doc・入力の型を変更したら関連テストも更新し、`bin/fge check` を実行する。

## 状態の置き場

- 場面の値は場面の enum（`World.Screen` の case の payload）の中に・Doc と描く元は `Res` に。World の一番上の欄に足していかない。

## Doc の欄（値は直書きせず Doc へ。1 つの Doc = src/doc/XxxDoc.flix）

- 形は `GameDoc.flix` と同じ: `Rec = { 欄 = 型 }` を `enum Doc(Rec)` で包み、`spec()` で欄を宣言する（`file`・`defaults` も同じファイル）。
- 欄 1 つ: `DocField.float("heroSpeed", r -> r#heroSpeed, (v, r) -> { heroSpeed = v | r }) |> DocField.range(0.0, 600.0) |> DocField.label("主人公の速さ") |> DocField.group("tuning")`。
  種類は `float`・`int`・`text`・`textList`・`bool`・`hex`（Color）・`choice`。並べるのは `DocSpec.make("名前", List#{ 欄… })`。色は `DocSpec.colorOf(spec, rec, key): Option[Color]`。
- Doc を足す手順: `bin/fge doc new <名前> 'key:型[=既定][[min,max]][@ラベル]'…`（src/doc/<Name>Doc.flix と src/Res.flix の 3 行を書く）→ `bin/fge task doc-schema`（JSON と schema）。choice・record は書かれた Doc に手で足す。

## このゲームの画風

- **四季のある里山の、昼の箱庭。** 池を斜め上から見下ろす。低ポリの見た目はねらわない。葉・草・土・水の質感と光で豊かに見せ、描く負荷は低く保つ。
- 質感は、形を細かくするより材質と絵で出す。葉は絵を貼った板、地面は 1 枚のなだらかな面に草・土・林床の模様を混ぜる。人・道具・小屋は、コードで作った簡単な形でよい。
- ベタ 1 色の広い面を作らない。草地も 1 色に塗らない（試して、遊ぶと物足りなかった）。
- 地面に 25 度を超える急な斜面を作らない（池の堤は別）。草の模様が縦に伸びて見える。
- 林は、杉林と広葉樹の林を区域で分け、葉がつながる密さで植える。池の手前では、水ぎわを隠さない。
- **主役は水の色。** 泥の茶色（ザリガニだらけ）から、澄んで、濡れた茶色の底・生きもの・水草・底にゆれる光が見える水（回復）へ。青緑には塗らない（底の色が分からなくなる）。白い照り返しも控える。画面を見ただけで、池の良し悪しが分かること。
- ザリガニの赤は、画面でここだけの色。UI の強い赤や、赤い花・屋根を足さない。例外は秋の紅葉だけ（岸と林の中・赤い木は広葉樹の 2 割まで）。
- 季節は、田んぼ・木・光の色で見せる。春は新緑と桜、夏は深い緑、秋は黄が主で赤が混ざる紅葉、冬は雪。移り変わりの日付は `SceneView` の `during`。
- 堤の上と外側の坂には木を植えない（桜も）。
- 太陽・空・霞・後処理は `assets/zarigani.look.json`。冬だけ、コードで光を弱く青白くし、霞を近づける。
- UI は白い面に濃い緑がかった字で、目立たせる色は緑 1 色（`MenuTheme.green`）。窓と池の上に浮く物は、後ろの池をぼかして透かすすりガラス（`Glass.pane`。濃さは `MenuTheme.glassOf`、ぼかした絵は後がけの `Glass.passes`）。窓は字が多いので、池の上の物より白を濃くする。窓の中の面は、白を薄く重ねるだけ。太いふち・厚み・影・こげ茶は使わない。書体は IBM Plex Sans JP（本文 `default` は中太 Medium、題・見出し・ボタン・数字 `strong` は太字）。大きさと行間は `src/MenuTheme.flix` だけで決める。**「～」（全角チルダ）と「―」はこの書体に無い**ので、文言に使わない。

## 池の計算（src/sim）

- 長い文（池の説明・できごと・スキルの効き目・困りごと・資料）は `WordsDoc`（`assets/zarigani.words.json`）。`src/text` の各 mod には、引き方と既定の文を置く。`{n}` などは遊ぶ時に値へ替わる。文を足したら `entries()` に 1 行足す。ボタンや見出しの短い字と、スキル・生きものの名前（カタログの見出しを兼ねる）はコードに置く。
- 歩く速さ・仲間のはたらき方・音量は `TuneDoc`（`assets/zarigani.tune.json`）。ザリガニの生態の値（動き・成長・死亡・繁殖・移動・食べる量）は `EcologyDoc`（`assets/zarigani.ecology.json`）。罠の強さも同じ Doc の `trap`・`cage`・`twin`。在来種・水草の育ち・にごり・コイの放流の数は、まだ `src/sim` にある。
- `EcologyDoc` の欄の見出しには、値の根拠を【文献 R48】【推定 R97】【仮定】の形で書く。値を足すときは `assets/zarigani.ecology.json` と既定値を同じにする。池は作った時の値を最後まで使うので、遊んでいる途中で Doc を直しても、次の池からしか効かない。
- 匹数が増減する所を足したら、`Pond` の `tally` か `caught` にも足す（`TestPond` の収支のテストが落ちる）。マスごとに毎日通る計算では、関数（クロージャ）を作らない。3 年の早送りが目に見えて遅くなる
- 池の深さは `Site.basin`（岸から池ぜんたい）と `Site.hollow`（堤に近い深み）で決める。深さを変えたら `Site.maxDrawdown` も合わせ（足りないと池干しで水が残る）、`TestWaterQuality` を通す。
- 場所ごとの昼夜の水温と底の酸素は `WaterQuality`。覚えておかず、その日の条件から毎日求める。
- 食べる・共食い・死亡・成長は `Crayfish.living`。原因ごとの強さを足し、1 日に死ぬ割合を 1 − e^(−合計) にする。匹数の上限は書かない（餌の入る量で決まる）。育つ速さ・死ぬ割合は `bin/fge task vitals` で見て、`TestVitals` の目安（文献 R02）から外さない。
- 生態の値を変えたら `bin/fge task trials`（罠の実測・密度・生まれる月との比較）を見る。どの値がどれだけ数を動かすかは `bin/fge task sensitivity`（3〜4 分）で、結果の表は `docs/research/11-population-processes.md`。くじだけでも数 % 動くので、それより小さい差は読まない。
- ザリガニの区分は 9 つ（稚ザリは小と大）。画面では、小と大を合わせて「稚ザリ」1 つで見せる（`Harvest`）。
- ザリガニの居場所は `Suitability`（水温・底の酸素・隠れ場所・餌）で決まる。「浅い所が好き」のように、深さや場所の好みを直接書かない。1 日は夜の移動 → 罠・食べる・死ぬ → 昼の移動の順で、画面と人の手が見るのは昼の居場所。分布は `bin/fge task places` で見る。
- 生態の値の根拠は `docs/research/`（入口は README）。値を足す・変えるときは、ここに出典か「仮定」を書く。「要約のみ」の文献の値は、本文を確かめるまで決め手にしない。
- 1 秒 = 1 日。`Village.step` が 1 日を進め、絵や UI を知らない。同じ手順なら同じ結果になる（乱数は `Dice`）。
- 数値を変えたら `bin/fge task balance` で、「何もしない・罠だけ・組み合わせ」の 3 通りの行く末を見る。ねらいは、
  棚田 = 組み合わせて 3 年ほどで根絶、谷 = 罠だけでは回復しない（星 2 つまで）、里 = 仲間の分け方で差が出ること。罠だけで勝てる値にしない。難しさは罠の数（`Skill.cages`）・目標・始めの数で変え、罠の強さは実測（`bin/fge task trials`・`trap-sweep`）から外さない。
- 絵は `src/scene`（池・人・水・地形）、文は `src/text`、画面の部品は `src/ui`。`src/sim` からは呼ばない。

## 画面の移り変わり

- `World.Screen` は 表紙（`Title`）→ 早送りの 3 年（`Travel`）→ 池の仕事（`Play`）。窓は `Session.panels` に重ねる。窓が 1 つでも開いていれば、日は進まない。
- 押せる物は `World.Press` に、キーは `Controls` と `assets/player.keys.json` に足す。
- 冬の話し合い（`Panel.Winter`）は、答えるまで閉じない。

## 絵を確かめる

- `bin/fge render <場面名>` の PNG を見る。場面は `src/dev/Shots.flix`。画面の無い所では `xvfb-run -a` を付け、`LC_ALL=C.UTF-8` にする（日本語の名前のファイルを作るため）。
- カタログ（`src/dev/catalog/`）は `bin/fge catalog build`。部品は `ScreenPart`、ルールは `RuleCatalog`、生きものと道具は `ThingCatalog`、スキルは `Skill` 自身が名前を持つ。

## このゲームの BGM

3 曲と効果音は `art/sound.py` に書いてある（`python3 art/sound.py [名前…]` で `atelier/` を書き直す。numpy が要る）。主題の動機は「レ・ミ・ラ・ファ#」で、全部の曲がこの 4 音から始まる。
音色はアコースティック（弦・ハンマー・木の板・残響を計算で作る）。**FM 音源・矩形波・22 kHz には戻さない**（レトロに聞こえるため、やめた）。

| 曲 | 場面 | 気分・速さ・楽器 |
|---|---|---|
| `bgm_satoyama` | 表紙・池へ向かう道 | 朝の里山。72 BPM。フェルトのピアノと、寄りそうギター。後半で弦が入る |
| `bgm_pond` | 春から秋の池 | 昼の仕事。100 BPM。指弾きのギターとコントラバスに、マリンバとピアノが代わる代わる歌う |
| `bgm_winter` | 11 月の中ごろから 1 月の中ごろ | 水の引いた池。60 BPM。同じ動機を短調で、ピアノと遠い弦、長い残響 |

## スキルと、池の人の動き

- スキルの名前・枝・並びは、元のプロトタイプ（https://github.com/y047aka/elm-biosphere/blob/main/docs/design/skill-tree.md）に揃える。勝手に言いかえない。画面は 2 つの株を横に並べ、説明を下に出す。まだ開いていない枝も薄く見せる。
- 仲間は 1 か所で数秒はたらき、次の持ち場へ一定の速さ（`assets/zarigani.tune.json` の `crewPace`）で歩く。日が変わっても急がせない。
- 生きものの動きの式で、経過時間 `t` に日ごとに変わる値（水温など）を掛けない。日が変わるたびに居場所が飛ぶ。

## ブラウザ版

- `_JAVA_OPTIONS=-Xmx11g bin/fge export-web .`（出力は `build/web`）。Flix のコンパイラが、既定のメモリ（機械の 1/4）では 16GB の機械で足りなくなる。
- 歩くスティックは `src/ui/WalkPad.flix` が描く。指の当たりは `project.json` の `web.virtualPad.stick` で、同じ所・同じ大きさに重ねる（片方だけ動かさない）。指の確かめは、頁を `?fge=touch` で開く。

## 動画を撮る

- 撮りたい状況を flow の `start <名前> key=value`（登録は `App.withStarts`）か `start shot:<場面>` で組み、撮る区間を `mark in_<名前>` ～ `mark out_<名前>` で囲んで `bin/fge video e2e/<名前>.flow`（→ `debug/video/`）。表紙から `wait` で歩いて行かない。見本は `e2e/tape.flow`。
- 始まりから先でどうしても待つ所だけ `until <問い> max <秒>`（問いが無ければ `src/dev/E2e.flix` に足す）。`in_<名前>@4` は時間の流れそのものを縮めて見せたい区間だけ。
- 撮る前に `bin/fge flow check e2e/<名前>.flow`（JVM なし）、通る確認は `bin/fge flow run`。

## レポートとグラフ

- 数は `Harvest`（月別・季節別・大きさ別。さかのぼりの起点もここ）で作り、並べ方は `Reports` と `Shore`、棒と線の絵・目盛りは `Chart` に置く。`App.withUi` の上では `Ui.canvas` が描けないので、絵は `MenuTheme.withCharts` が面の絵として描く。グラフを足したら `shown` にも足す（足さないと無地の板になる）。
- 大きさの色は濃さの順、手段の色は `Catches.all` の順で固定。色や順番を変えるときは、隣り合う色の見分けを確かめ直す。

## 情報レイヤー

- 値・色の幅・色・説明は `Layers` だけが持つ。凡例の帯（`Layers.inks`）と池の札は同じ色の表から引く。値が無いマスは塗らない。
- 一覧を開いている間も、重ねて見ている間も、日は進む。マスの値は `Session` の `aim` を指していて、部品の上では消える（後ろの池の値を出さない）。
