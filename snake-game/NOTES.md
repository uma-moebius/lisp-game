# つまずいたところ

同じ穴を踏まないための記録。

- **SBCL は FPCR のトラップビットを立てている**（実測 `fpcr=0x700` = IOE/DZE/OFE 有効）。
  CoreAudio の内部演算がそこで SIGFPE になり、`AudioQueueStart` が必ず落ちる。トラップを
  立てない処理系では同じコードが動く。C シムで AudioQueue 呼び出しの前後だけ FPCR を 0 に
  して戻している。
- **`sb-alien` のコールバックを CoreAudio に渡すのは避けた**。上記の FPCR 問題と、
  リアルタイムスレッドから Lisp に戻る危険を避けるため、コールバックは C 側に閉じる。
- **`run-program` で `stty raw` を呼ぶと固まる**（子が端末を生モードに変えた瞬間に `wait` が
  返らない）。`tcgetattr`/`tcsetattr` を `unix-ioctl` で直叩きしている。
- **`with-alien` の構造体ローカルは、外部が書き込んだ後に `slot` で読むと古い値が返る**ことが
  ある。ioctl のバッファは固定長の byte vector に取り、`sap-ref-*` で読み書きする。
- **`(merge-pathnames "sounds/" *load-truename*)` はファイル名を残す**（`sounds/snake-sound.lisp`
  になる）。ディレクトリが欲しいときは `:name nil :type nil` を挟む。
- `sb-alien` の型名（`int` など）は**パッケージ修飾が要る**（`sb-alien:int`）。CL のシンボルだけが素で通る。
