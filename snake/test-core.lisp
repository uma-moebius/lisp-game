(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:snake-core/test
  (:use #:cl #:snake-core #:test-kit))

(in-package #:snake-core/test)

(defun board-10 () (make-board :width 10 :height 10))

(defun game-10 () (new-game (board-10) (list (make-point 1 1))))

(defun first-free (free) (first free))

(defun none-free (free) (declare (ignore free)) nil)

(defun a-game (board snake foods heading &key dead)
  (make-game :board board :snake snake :foods foods :heading heading :dead dead))

(defun snapshot (game)
  (make-game :board (game-board game)
             :snake (copy-list (game-snake game))
             :foods (copy-list (game-foods game))
             :heading (game-heading game)
             :score (game-score game)
             :dead (game-dead game)))

(deftest starts-heading-right-with-length-four
  (let ((game (game-10)))
    (ok= '((5 . 5) (4 . 5) (3 . 5) (2 . 5)) (game-snake game) "body")
    (ok= (make-point 1 0) (game-heading game) "heading")
    (ok (and (= 0 (game-score game)) (not (game-dead game))) "score and life")))

(deftest start-snake-sits-at-the-centre
  (ok= '((4 . 4) (3 . 4) (2 . 4) (1 . 4))
       (start-snake (make-board :width 9 :height 9))
       "centre"))

(deftest turn-rejects-reversal
  (let ((game (game-10)))
    (ok (eq (turn game +left+) game) "reversal is identity")
    (ok= +up+ (game-heading (turn game +up+)) "turns")))

(deftest turn-is-idempotent
  (let ((game (game-10)))
    (dolist (direction (list +up+ +down+ +left+ +right+))
      (let ((once (turn game direction)))
        (ok (equalp (turn once direction) once) "turn")))))

(deftest advance-moves-head-and-drops-tail
  (ok= '((6 . 5) (5 . 5) (4 . 5) (3 . 5))
       (game-snake (advance (game-10) #'first-free))
       "body"))

(deftest eating-grows-and-refills-one-pellet
  (let* ((game (new-game (board-10) (list (make-point 6 5) (make-point 0 0))))
         (fed (advance game #'first-free)))
    (ok= 5 (length (game-snake fed)) "length")
    (ok= 1 (game-score fed) "score")
    (ok (not (member (make-point 6 5) (game-foods fed) :test #'equal)) "eaten")
    (ok= 2 (length (game-foods fed)) "refilled")
    (ok (null (intersection (game-snake fed) (game-foods fed) :test #'equal)) "disjoint")))

(deftest wall-kills
  (let ((game (a-game (board-10) (list (make-point 9 5) (make-point 8 5)) '() +right+)))
    (ok (game-dead (advance game #'first-free)) "wall")))

(deftest biting-own-body-kills
  (let ((snake (list (make-point 5 5) (make-point 4 5) (make-point 4 4)
                     (make-point 5 4) (make-point 6 4) (make-point 6 5)
                     (make-point 6 6))))
    (ok (game-dead (advance (a-game (board-10) snake '() +right+) #'first-free)) "bite")))

(deftest following-tail-is-safe
  (let* ((snake (list (make-point 5 5) (make-point 4 5)
                      (make-point 4 6) (make-point 5 6)))
         (moved (advance (a-game (board-10) snake '() +up+) #'first-free)))
    (ok (not (game-dead moved)) "alive")
    (ok= (make-point 5 4) (game-head moved) "head")))

(deftest dead-game-is-absorbing
  (let ((dead (a-game (board-10) (list (make-point 0 0)) '() +right+ :dead t)))
    (ok (eq (advance dead #'first-free) dead) "absorbing")))

(deftest full-board-is-win
  (let* ((board (make-board :width 2 :height 1))
         (game (a-game board (list (make-point 0 0)) (list (make-point 1 0)) +right+))
         (cleared (advance game #'none-free)))
    (ok (game-won-p cleared) "won")
    (ok (not (game-dead cleared)) "alive")
    (ok (eq (advance cleared #'first-free) cleared) "absorbing")))

(deftest advance-does-not-mutate-its-argument
  (let* ((game (new-game (board-10) (list (make-point 6 5) (make-point 0 0))))
         (before (snapshot game)))
    (advance game #'first-free)
    (advance game #'none-free)
    (ok (equalp before (snapshot game)) "pure")))

(deftest free-cells-excludes-everything-taken
  (let ((free (free-cells (make-board :width 3 :height 2)
                          (list (make-point 0 0) (make-point 2 1)))))
    (ok= 4 (length free) "count")
    (ok (not (member (make-point 0 0) free :test #'equal)) "excludes (0,0)")
    (ok (not (member (make-point 2 1) free :test #'equal)) "excludes (2,1)")))

(deftest fitted-board-is-logically-square
  (ok (= 1 (cell-columns 1.0d0)) "square cells")
  (ok (= 2 (cell-columns 2.0d0)) "2:1 cells")
  (ok (= 3 (cell-columns 3.0d0)) "3:1 cells")
  (dolist (aspect '(1.0d0 1.8d0 2.0d0 2.2d0 3.0d0))
    (let ((board (fitted-board 40 80 aspect)))
      (ok (= (board-width board) (board-height board))
          (format nil "~a logical square" aspect))
      (ok (<= (* (cell-columns aspect) (board-width board)) (- 80 6))
          (format nil "~a fits width" aspect))
      (ok (<= (board-height board) (- 40 7))
          (format nil "~a fits height" aspect))))
  (let ((narrow (fitted-board 40 30 2.0d0)))
    (ok (= 12 (board-width narrow)) "narrow width")
    (ok (= 12 (board-height narrow)) "narrow height")))

(deftest tick-delay-starts-gently
  (let ((start (tick-delay (make-game :board (board-10) :score 0)))
        (late (tick-delay (make-game :board (board-10) :score 20)))
        (fastest (tick-delay (make-game :board (board-10) :score 100))))
    (ok (<= start 0.135) "start")
    (ok (>= fastest 0.085) "floor")
    (ok (< late start) "accelerates")))

(deftest larger-board-holds-more-pellets
  (ok (> (pellet-count (make-board :width 48 :height 24))
         (pellet-count (make-board :width 12 :height 8)))
      "more pellets")
  (ok (>= (pellet-count (make-board :width 12 :height 8)) 6) "floor"))

(deftest eating-plays-eat
  (let ((game (new-game (board-10) (list (make-point 6 5)))))
    (ok= '(:eat) (cues game (advance game #'none-free)) "eat")))

(deftest running-into-a-wall-plays-die
  (let ((game (a-game (board-10) (list (make-point 9 5) (make-point 8 5)) '() +right+)))
    (ok= '(:die) (cues game (advance game #'first-free)) "die")))

(deftest filling-the-board-plays-clear
  (let* ((board (make-board :width 2 :height 1))
         (game (a-game board (list (make-point 0 0)) (list (make-point 1 0)) +right+)))
    (ok= '(:clear) (cues game (advance game #'none-free)) "clear")))

(deftest a-plain-move-is-silent
  (let ((game (new-game (board-10) (list (make-point 0 0)))))
    (ok= nil (cues game (advance game #'first-free)) "silent")))

(deftest spawner-returns-none-when-nothing-is-free
  (ok (null (funcall (spawner (make-random-state t)) '())) "empty"))

(deftest spawner-picks-from-the-free-cells
  (let* ((free (list (make-point 0 0) (make-point 1 0) (make-point 2 0)))
         (spot (funcall (spawner (make-random-state t)) free)))
    (ok (member spot free :test #'equal) "picks")))

(deftest random-play-keeps-invariants
  (let* ((rng (sb-ext:seed-random-state 7))
         (directions (list +up+ +down+ +left+ +right+))
         (spawn (spawner rng))
         (board (make-board :width 24 :height 14))
         (game (fresh-game board spawn)))
    (dotimes (index 4000)
      (declare (ignorable index))
      (when (game-dead game)
        (setf game (fresh-game board spawn)))
      (setf game (advance (turn game (nth (random 4 rng) directions)) spawn))
      (let ((cells (game-snake game)))
        (ok (= (length (remove-duplicates cells :test #'equal)) (length cells)) "overlap")
        (ok (every (lambda (point) (board-contains-p board point)) cells) "outside")
        (ok (every (lambda (point) (board-contains-p board point)) (game-foods game)) "food outside")
        (ok (= (length (remove-duplicates (game-foods game) :test #'equal))
               (length (game-foods game)))
            "food overlap")
        (ok (null (intersection cells (game-foods game) :test #'equal)) "food on body")
        (ok (= (game-score game) (- (length cells) 4)) "conservation")
        (unless (game-won-p game)
          (ok (= (length (game-foods game)) (pellet-count board)) "food count"))))))