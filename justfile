# レシピ一覧
default:
    @just --list

# 全ゲームのテスト
test: test-lib
    @just -d snake test
    @just -d 2048 test

# 共有ライブラリのテスト
test-lib:
    nix shell nixpkgs#sbcl --command sbcl --script lib/test-color.lisp
    nix shell nixpkgs#sbcl --command sbcl --script lib/test-term.lisp
    nix shell nixpkgs#sbcl --command sbcl --script lib/test-synth.lisp

# 全ゲームの型チェック
check:
    @just -d snake check
    @just -d 2048 check

# 遊ぶ（ゲーム名: snake / 2048）
play game *args:
    @just -d {{game}} play {{args}}

# コアを読み込んだ REPL（ゲーム名: snake / 2048）
repl game:
    @just -d {{game}} repl
