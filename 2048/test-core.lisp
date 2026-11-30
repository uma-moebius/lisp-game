(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:2048-core/test
  (:use #:cl #:2048-core #:test-kit))

(in-package #:2048-core/test)

(defun board-of (&rest rows)
  (rows->board rows))

(defun fixed (&optional (value 2))
  (lambda (empty)
    (values (first empty) value)))

(defun tile-sum (board)
  (reduce #'+ (board-cells board)))

(defun empty-3 ()
  (board-of '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))

(deftest a-pair-slides-and-merges
  (multiple-value-bind (line gain moved) (slide-line '(2 2 0 0))
    (ok= '(4 0 0 0) line "merged")
    (ok= 4 gain "gain")
    (ok moved "moved")))

(deftest each-pair-merges-once
  (multiple-value-bind (line gain moved) (slide-line '(2 2 2 2))
    (ok= '(4 4 0 0) line "two pairs")
    (ok= 8 gain "gain")
    (ok moved "moved"))
  (multiple-value-bind (line gain) (slide-line '(2 2 4 0))
    (ok= '(4 4 0 0) line "a merged tile never merges again")
    (ok= 4 gain "gain")))

(deftest merges-scan-from-the-moving-edge
  (multiple-value-bind (line gain) (slide-line '(4 2 2 0))
    (ok= '(4 4 0 0) line "left to right")
    (ok= 4 gain "gain"))
  (multiple-value-bind (line gain) (slide-line '(2 2 4 8))
    (ok= '(4 4 8 0) line "no cascade")
    (ok= 4 gain "gain")))

(deftest sliding-a-slid-line-does-nothing
  (let ((once (slide-line '(0 2 0 2))))
    (multiple-value-bind (twice gain moved) (slide-line once)
      (ok= once twice "same line")
      (ok= 0 gain "no gain")
      (ok (not moved) "not moved"))))

(deftest sliding-conserves-tiles
  (dolist (line '((2 0 0 0) (2 2 0 0) (4 4 8 8) (2 4 2 4) (2 2 4 4) (8 0 8 8)))
    (multiple-value-bind (new gain) (slide-line line)
      (declare (ignore gain))
      (ok= (reduce #'+ line) (reduce #'+ new)
           (format nil "~s" line)))))

(deftest horizontal-moves-push-toward-the-edge
  (let ((board (board-of '(2 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
    (multiple-value-bind (right gain moved) (move board :right)
      (ok= '((0 0 0 2) (0 0 0 0) (0 0 0 0) (0 0 0 0)) (board-rows right) "right")
      (ok= 0 gain "gain")
      (ok moved "moved"))))

(deftest vertical-moves-push-toward-the-edge
  (let ((board (board-of '(0 0 0 0) '(2 0 0 0) '(0 0 0 0) '(2 0 0 0))))
    (multiple-value-bind (up gain moved) (move board :up)
      (ok= '((4 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0)) (board-rows up) "up")
      (ok= 4 gain "gain")
      (ok moved "moved"))
    (multiple-value-bind (down gain moved) (move board :down)
      (ok= '((0 0 0 0) (0 0 0 0) (0 0 0 0) (4 0 0 0)) (board-rows down) "down")
      (ok= 4 gain "gain")
      (ok moved "moved"))))

(deftest a-move-that-cannot-move-changes-nothing
  (let ((board (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(4 2 4 2))))
    (dolist (direction '(:left :right :up :down))
      (multiple-value-bind (next gain moved) (move board direction)
        (ok (not moved) "not moved")
        (ok= 0 gain "gain")
        (ok= (board-cells board) (board-cells next) "same board")))))

(deftest moving-never-writes-through-the-old-board
  (let* ((board (board-of '(2 2 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))
         (before (copy-seq (board-cells board))))
    (move board :left)
    (ok= before (board-cells board) "input board untouched")))

(deftest spawning-fills-an-empty-cell
  (let ((board (empty-3)))
    (multiple-value-bind (next spawned) (spawn board (fixed 2))
      (ok spawned "spawned")
      (ok= 1 (count-if #'plusp (board-cells next)) "one tile")
      (ok= 2 (reduce #'+ (board-cells next)) "value"))))

(deftest spawning-a-full-board-does-nothing
  (let ((board (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(4 2 4 2))))
    (multiple-value-bind (next spawned) (spawn board (fixed 2))
      (ok (not spawned) "not spawned")
      (ok= (board-cells board) (board-cells next) "same board"))))

(deftest a-new-game-starts-with-two-tiles
  (let ((game (new-game (fixed 2))))
    (ok= 2 (count-if #'plusp (board-cells (game-board game))) "two tiles")
    (ok= 0 (game-score game) "score")
    (ok (not (game-dead game)) "alive")))

(deftest a-new-game-only-spawns-powers-of-two
  (let ((game (new-game (spawner (make-random-state t)))))
    (loop for cell across (board-cells (game-board game))
      do (ok (member cell '(0 2 4)) "2 or 4"))))

(deftest can-move-follows-empty-cells-and-neighbours
  (ok (can-move-p (empty-3)) "empty board")
  (ok (not (can-move-p (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(4 2 4 2))))
      "full, no equal neighbours")
  (ok (can-move-p (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(4 2 4 4)))
      "full, equal neighbours"))

(deftest a-move-adds-one-tile-and-scores-the-merge
  (let ((game (make-game :board (board-of '(2 2 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))
    (multiple-value-bind (next moved) (move-game game :left (fixed 4))
      (ok moved "moved")
      (ok= 4 (game-score next) "score is the merge")
      (ok= 2 (count-if #'plusp (board-cells (game-board next))) "merged tile plus one spawn")
      (ok= 4 (aref (board-cells (game-board next)) 0) "merged tile kept"))))

(deftest a-move-that-changes-nothing-does-not-spawn
  (let* ((game (make-game :board (board-of '(0 0 2 4) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
         (cells (copy-seq (board-cells (game-board game)))))
    (multiple-value-bind (next moved) (move-game game :right (fixed 2))
      (ok (not moved) "not moved")
      (ok= cells (board-cells (game-board next)) "board untouched"))))

(deftest a-locked-board-is-dead
  (let ((full (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(4 2 4 2))))
    (multiple-value-bind (next moved) (move-game (make-game :board full) :left (fixed 2))
      (ok (not moved) "a locked board cannot move")
      (ok= 0 (game-score next) "score untouched")))
  (let ((almost (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(0 4 2 4))))
    (multiple-value-bind (next moved) (move-game (make-game :board almost) :left (fixed 2))
      (ok moved "the empty cell allowed a move")
      (ok (game-dead next) "the spawned tile fills the last hole, so no moves remain"))))

(deftest reaching-2048-is-a-win
  (ok (game-won-p (make-game :board (board-of '(2048 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
      "won")
  (ok (not (game-won-p (new-game (fixed 2)))) "not yet"))

(deftest undo-restores-the-board-and-the-score
  (let* ((game (make-game :board (board-of '(2 2 0 0) '(0 4 0 0) '(0 0 0 0) '(0 0 0 0))))
         (before (copy-seq (board-cells (game-board game)))))
    (multiple-value-bind (moved-game moved) (move-game game :left (fixed 4))
      (ok moved "moved")
      (ok (plusp (game-score moved-game)) "scored")
      (multiple-value-bind (back undone) (undo moved-game)
        (ok undone "undone")
        (ok= before (board-cells (game-board back)) "board restored")
        (ok= 0 (game-score back) "score restored")
        (ok= nil (game-previous back) "history consumed")))
    (multiple-value-bind (same any) (undo game)
      (ok (not any) "nothing to undo")
      (ok= (board-cells (game-board game)) (board-cells (game-board same)) "board kept"))))

(deftest undo-revives-a-dead-game
  (let ((almost (board-of '(2 4 2 4) '(4 2 4 2) '(2 4 2 4) '(0 4 2 4))))
    (multiple-value-bind (dead dead-p) (move-game (make-game :board almost) :left (fixed 2))
      (ok dead-p "moved")
      (ok (game-dead dead) "dead")
      (multiple-value-bind (back undone) (undo dead)
        (ok undone "undone")
        (ok (not (game-dead back)) "alive again")
        (ok= (board-cells almost) (board-cells (game-board back)) "board restored")))))

(deftest undo-does-not-undo-the-last-move-twice
  (let* ((game (make-game :board (board-of '(2 2 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
         (moved (move-game game :left (fixed 2))))
    (multiple-value-bind (once undone) (undo moved)
      (ok undone "first undo")
      (multiple-value-bind (twice more) (undo once)
        (ok (not more) "second undo refused")
        (ok= (board-cells (game-board once)) (board-cells (game-board twice)) "board kept")))))

(deftest a-move-records-where-each-tile-went
  (let ((board (board-of '(0 2 0 4) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
    (multiple-value-bind (next gain moved trace) (move-traced board :left)
      (declare (ignore next gain moved))
      (ok= 2 (length trace) "one entry per tile")
      (let ((two (find 2 trace :key (lambda (move) (getf move :value)) :test #'=))
            (four (find 4 trace :key (lambda (move) (getf move :value)) :test #'=)))
        (ok= '(:from (1 . 0) :to (0 . 0) :value 2 :merged nil) two "2 moves left")
        (ok= '(:from (3 . 0) :to (1 . 0) :value 4 :merged nil) four "4 moves left")))))

(deftest a-merge-records-the-arriving-tile
  (let ((board (board-of '(2 0 0 2) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
    (multiple-value-bind (next gain moved trace) (move-traced board :left)
      (declare (ignore next moved))
      (ok= 4 gain "merge value")
      (ok= 1 (length trace) "only the tile that travels is traced")
      (ok= '(:from (3 . 0) :to (0 . 0) :value 2 :merged t) (first trace)
           "the arriving tile lands on the merge cell"))))

(deftest traces-follow-the-direction
  (let ((board (board-of '(2 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
    (multiple-value-bind (next gain moved trace) (move-traced board :right)
      (declare (ignore next gain moved))
      (ok= '(:from (0 . 0) :to (3 . 0) :value 2 :merged nil) (first trace) "right"))
    (multiple-value-bind (next gain moved trace) (move-traced board :down)
      (declare (ignore next gain moved))
      (ok= '(:from (0 . 0) :to (0 . 3) :value 2 :merged nil) (first trace) "down"))))

(deftest a-still-board-has-no-trace
  (let ((board (board-of '(2 4 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0))))
    (multiple-value-bind (next gain moved trace) (move-traced board :left)
      (declare (ignore next gain))
      (ok (not moved) "not moved")
      (ok= '() trace "no trace"))))

(deftest random-play-keeps-invariants
  (let ((game (new-game (spawner (make-random-state t))))
        (rng (make-random-state t))
        (played 0))
    (dotimes (index 600)
      (declare (ignore index))
      (let ((direction (nth (random 4 rng) '(:left :right :up :down))))
        (multiple-value-bind (next moved) (move-game game direction (spawner rng))
          (when moved
            (incf played)
            (let ((cells (board-cells (game-board next))))
              (ok (<= (count-if #'plusp cells) 16) "tiles fit the board")
              (loop for cell across cells
                do (ok (or (zerop cell) (zerop (logand cell (1- cell)))) "power of two")))
            (setf game next)))))
    (ok (plusp played) "the walk moved at least once")
    (ok (>= (game-score game) 0) "score is a number")))
