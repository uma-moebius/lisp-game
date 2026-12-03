# snake

端末で遊ぶスネーク（Common Lisp / SBCL）。macOS（Apple Silicon）で動く。Nix と clang を使う。

```sh
just play               # 遊ぶ（ペインの大きさに合わせて盤を作る）
just play -W 30 -H 18   # 盤を固定する
just test               # テスト
```

| キー | 動作 |
| --- | --- |
| `h j k l` / 矢印キー | 向きを変える |
| `p` / `Space` | 一時停止・再開（終了後はリスタート） |
| `r` | リスタート |
| `m` | 音のオン・オフ |
| `q` / `Esc` / `Ctrl-C` | 終了 |

盤は細い枠で囲み、中央に置く。1 マスはセルの縦横比に合わせた幅（通常 2 桁）× 1 行で
正方形。盤は縦横同数のマスで、最大 20×20（表示は 42×26）。胴体はマスを埋める
ブロック、頭は目を描いたブロック。色は端末の前景色と ANSI 3/1/8 色を使う。
壁か自分の胴体に当たると終了。餌を食べると 1 点、胴体が伸びる。移動間隔は最初
135ms で、スコアが上がると 85ms まで徐々に短くなる。

## REPL で触る

```lisp
$ just repl
* (let ((game (new-game (make-board :width 10 :height 10) (list (make-point 1 1)))))
    (game-heading (turn game +up+)))
(0 . -1)
```

開発中の注意点は [NOTES.md](NOTES.md)。
