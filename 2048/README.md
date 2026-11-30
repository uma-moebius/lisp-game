# 2048

端末で遊ぶ 2048（Common Lisp / SBCL）。macOS（Apple Silicon）で動く。Nix と clang を使う。

```sh
just play              # 遊ぶ（タイルが滑って合体する）
just play --seed 42    # 同じ並びで遊ぶ
just play --mute       # 音を切る
just test              # テスト
just sounds            # 効果音を作り直す
```

| キー | 動作 |
| --- | --- |
| `h j k l` / 矢印キー | タイルを動かす |
| `u` | 一手戻す |
| `r` | リスタート |
| `q` / `Esc` / `Ctrl-C` | 終了 |

同じ数字がぶつかると 1 回だけ合体する。2048 を作るとクリア（その後も続けられる）。
動かせなくなったら終了（`Space` でもリスタート）。

盤はペインの大きさに合わせて広がる（タイル幅 = 高さ × 2 で正方形、横の隙間 2 桁 =
縦の隙間 1 行）。最小は 21×15。

## REPL で触る

```lisp
$ just repl
* (move (rows->board '((2 2 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0))) :left)
#<BOARD
  4 0 0 0
  0 0 0 0
  0 0 0 0
  0 0 0 0>
4
T
```

## 音

`sounds/` の 14 個の WAV は `make-sounds.lisp` で合成している（`just sounds`）。

| 音 | いつ鳴るか |
| --- | --- |
| `tick` | 何も合体しなかった手（小さく） |
| `merge-0` 〜 `merge-10` | 合体。合体後の値が大きいほど高い音（C4 ペンタトニック〜C6） |
| `over` | 動かせなくなったとき |
| `win` | 2048 に初めて届いたとき |

再生は `lib/audio-shim.c`（AudioToolbox の AudioQueue）。
