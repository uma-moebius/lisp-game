# レシピ一覧
default:
    @just --list

# 全ゲームのテスト
test:
    @just -d snake test
    @just -d 2048 test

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
