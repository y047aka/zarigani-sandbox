# ため池よみがえり大作戦

アメリカザリガニに占められたため池で、捕って、調べて、仲間をふやし、水草と生きものを呼びもどすゲームです。
[Flix_GE](https://github.com/ababup1192/flix_game_engine) で作っています。

仕様は、プロトタイプ [elm-biosphere](https://github.com/y047aka/elm-biosphere) から受け継ぎました。計算・絵・音・画面は、すべて新しく作っています。

## 遊ぶ

1. Flix_GE の道具 `fge` を入れます（[公式の手順](https://github.com/ababup1192/flix_game_engine#readme)。macOS・Linux は次の 1 行）。

   ```sh
   curl -fsSL https://github.com/ababup1192/flix_game_engine/releases/latest/download/install.sh | sh
   ```

2. このゲームが使う版のエンジンと JDK を取り、起動します。

   ```sh
   fge engines install 0.154.1
   make sync-agents   # bin/fge の中身を手元に置く（最初の 1 回だけ）
   bin/fge run
   ```

   Windows で `make` がなければ、`~/.flix_ge/engines/0.154.1/bin/` の `fge-go.exe` を、このリポジトリの `bin/` へ写します。

| 操作 | キー・マウス |
|---|---|
| 歩いて捕る | WASD・矢印、画面左下のスティック（指でもマウスでも）、またはゲームパッドの左スティック |
| 罠を引き上げる・運ぶ | 罠を押す・つまんで運ぶ |
| メニュー・スキル | M・K |
| 情報の一覧を開く・閉じる | L |
| 寄る・引く | ホイール |
| 終わる | Esc |

1 秒で 1 日が進みます。窓を読んでいる間は止まります。

| 池 | 期限 | 目標 |
|---|---|---|
| 棚田の小さな池 | 3 年 | 根絶 |
| 谷あいのため池 | 5 年 | 回復か根絶 |
| 里はずれの池と、下の大きな池 | 5 年 | 2 つとも回復 |

## 作る

| 場所 | 中身 |
|---|---|
| `src/sim` | 池の計算。ザリガニ・水・水草・生きもの・罠・スキル |
| `src/scene` | 3D の池と里山 |
| `src/ui`・`src/text` | 画面の部品と文言 |
| `src/dev` | 描き出し・動作の確かめ・カタログ |
| `art/sound.py` | 曲と効果音。`python3 art/sound.py` で作り直す（numpy が要る） |

```sh
bin/fge check          # 型検査
bin/fge test           # テスト
bin/fge flow run       # 操作の流れのテスト
bin/fge render valley  # 場面を 1 枚描く（debug/ に出る）
bin/fge task balance   # 自動で遊ばせて、釣り合いを見る
bin/fge catalog build  # 部品・生きもの・スキルの一覧のページ
```
