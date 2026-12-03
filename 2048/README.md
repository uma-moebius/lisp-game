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

盤は中央に置く。タイルはセルの縦横比に合わせて正方形。色は端末のテーマから取る。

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

`sounds/` の WAV は `make-sounds.lisp` で合成する（`just sounds`）。合体音は値が
大きいほど高く、`tick` は無合体、`over` は終了、`win` は 2048 到達で鳴る。
