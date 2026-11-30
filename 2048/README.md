# 2048

端末で遊ぶ 2048（Common Lisp / SBCL）。macOS（Apple Silicon）で動く。Nix を使う。

```sh
just play              # 遊ぶ
just play --seed 42    # 同じ並びで遊ぶ
just test              # テスト
```

| キー | 動作 |
| --- | --- |
| `h j k l` / 矢印キー | タイルを動かす |
| `u` | 一手戻す |
| `r` | リスタート |
| `q` / `Esc` / `Ctrl-C` | 終了 |

同じ数字がぶつかると 1 回だけ合体する。2048 を作るとクリア（その後も続けられる）。
動かせなくなったら終了（`Space` でもリスタート）。
