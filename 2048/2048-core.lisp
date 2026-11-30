(defpackage #:2048-core
  (:use #:cl)
  (:export
   #:+size+ #:+target+
   #:board #:board-p #:make-board #:empty-board #:board-cells #:tile
   #:board-rows #:rows->board #:board-empty-indices #:board-full-p
   #:board-has-p #:can-move-p #:slide-line #:move #:move-traced
   #:generator #:game #:game-p #:make-game #:game-board #:game-score #:game-dead
   #:game-previous #:game-won-p #:new-game #:move-game #:undo #:spawn #:spawner))

(in-package #:2048-core)

(defconstant +size+ 4)
(defconstant +cells+ (* +size+ +size+))
(defconstant +target+ 2048)

(deftype direction () '(member :left :right :up :down))
(deftype generator () '(function (list) (values t t)))

(declaim
 (ftype (function () simple-vector) empty-board)
 (ftype (function (board fixnum fixnum) fixnum) tile)
 (ftype (function (list) board) rows->board)
 (ftype (function (board) list) board-rows)
 (ftype (function (board) list) board-empty-indices)
 (ftype (function (board) boolean) board-full-p)
 (ftype (function (board fixnum) boolean) board-has-p)
 (ftype (function (board) boolean) can-move-p)
 (ftype (function (list) (values list fixnum boolean list)) slide-line)
 (ftype (function (board direction) (values board fixnum boolean list)) move-traced)
 (ftype (function (board direction) (values board fixnum boolean)) move)
 (ftype (function (board generator) (values board boolean)) spawn)
 (ftype (function (game direction generator) (values game boolean fixnum list)) move-game)
 (ftype (function (random-state) generator) spawner))

(defun empty-board ()
  (make-array +cells+ :initial-element 0))

(defstruct (board (:constructor make-board (&optional (cells (empty-board)))))
  (cells (empty-board) :type simple-vector :read-only t))

(defun tile (board row col)
  (aref (board-cells board) (+ (* row +size+) col)))

(defun rows->board (rows)
  (let ((cells (empty-board)))
    (loop for row in rows
          for y from 0
          do (loop for value in row
                   for x from 0
                   do (setf (aref cells (+ (* y +size+) x)) value)))
    (make-board cells)))

(defun board-rows (board)
  (loop for y below +size+
        collect (loop for x below +size+ collect (tile board y x))))

(defmethod print-object ((board board) stream)
  (format stream "#<BOARD~%~{  ~{~d~^ ~}~^~%~}>" (board-rows board)))

(defun board-empty-indices (board)
  (loop for index below +cells+
        unless (plusp (aref (board-cells board) index)) collect index))

(defun board-full-p (board)
  (null (board-empty-indices board)))

(defun board-has-p (board value)
  (some (lambda (cell) (>= cell value)) (board-cells board)))

(defun can-move-p (board)
  (or (not (board-full-p board))
      (loop for y below +size+
            thereis (loop for x below +size+
                          thereis (or (and (< (1+ x) +size+)
                                           (= (tile board y x) (tile board y (1+ x))))
                                      (and (< (1+ y) +size+)
                                           (= (tile board y x) (tile board (1+ y) x))))))))

;;; 1 行を左へ畳む。同じ値は 1 回だけ合体する（[2 2 2 2] -> [4 4 0 0]）。

(defun slide-line (line)
  (let ((slots '())
        (gain 0)
        (moves '()))
    (loop for value in line
          for from from 0
          when (plusp value)
            do (let ((last (first slots)))
                 (cond ((and last (= value (first last)) (not (second last)))
                        (setf (first last) (* 2 value)
                              (second last) t)
                        (incf gain (* 2 value))
                        (push (list from (1- (length slots)) value t) moves))
                       (t
                        (push (list value nil) slots)
                        (push (list from (1- (length slots)) value nil) moves)))))
    (let ((new (make-list +size+ :initial-element 0)))
      (loop for slot in (nreverse slots)
            for target from 0
            do (setf (nth target new) (first slot)))
      (values new gain (not (equal line new)) (nreverse moves)))))

(defun transpose (rows)
  (loop for x below +size+
        collect (loop for row in rows collect (nth x row))))

(defun orient (rows direction)
  (ecase direction
    (:left rows)
    (:right (mapcar #'reverse rows))
    (:up (transpose rows))
    (:down (mapcar #'reverse (transpose rows)))))

(defun unorient (rows direction)
  (ecase direction
    (:left rows)
    (:right (mapcar #'reverse rows))
    (:up (transpose rows))
    (:down (transpose (mapcar #'reverse rows)))))

(defun place (direction line index)
  "畳む向きの座標 (line, index) を盤の座標 (x . y) に戻す。"
  (ecase direction
    (:left (cons index line))
    (:right (cons (- (1- +size+) index) line))
    (:up (cons line index))
    (:down (cons line (- (1- +size+) index)))))

(defun move-traced (board direction)
  (let ((gain 0)
        (lines '())
        (trace '()))
    (loop for line in (orient (board-rows board) direction)
          for line-index from 0
          do (multiple-value-bind (new line-gain moved moves) (slide-line line)
               (declare (ignore moved))
               (push new lines)
               (incf gain line-gain)
               (dolist (move moves)
                 (destructuring-bind (from to value merged) move
                   (when (or merged (/= from to))
                     (push (list :from (place direction line-index from)
                                 :to (place direction line-index to)
                                 :value value
                                 :merged merged)
                           trace))))))
    (let ((next (rows->board (unorient (nreverse lines) direction))))
      (values next gain
              (not (equalp (board-cells board) (board-cells next)))
              (nreverse trace)))))

(defun move (board direction)
  (multiple-value-bind (next gain moved trace) (move-traced board direction)
    (declare (ignore trace))
    (values next gain moved)))

(defstruct (game (:constructor make-game (&key (board (make-board)) (score 0) (dead nil)
                                             (previous nil))))
  (board (make-board))
  (score 0 :type fixnum)
  (dead nil :type boolean)
  (previous nil :type list))

(defun game-won-p (game)
  (board-has-p (game-board game) +target+))

(defun spawn (board spawner)
  (let ((empty (board-empty-indices board)))
    (if (null empty)
        (values board nil)
        (multiple-value-bind (index value) (funcall spawner empty)
          (if (and index (plusp value))
              (let ((cells (copy-seq (board-cells board))))
                (setf (aref cells index) value)
                (values (make-board cells) t))
              (values board nil))))))

(defun spawner (rng)
  (lambda (empty)
    (values (nth (random (length empty) rng) empty)
            (if (zerop (random 10 rng)) 4 2))))

(defun new-game (&optional (generate (spawner (make-random-state t))))
  (labels ((fill-once (board)
             (multiple-value-bind (next spawned) (spawn board generate)
               (declare (ignore spawned))
               next)))
    (make-game :board (fill-once (fill-once (make-board))))))

(defun move-game (game direction generate)
  (if (game-dead game)
      (values game nil 0 nil)
      (multiple-value-bind (board gain moved trace) (move-traced (game-board game) direction)
        (if (not moved)
            (values game nil 0 nil)
            (multiple-value-bind (spawned spawned-p) (spawn board generate)
              (declare (ignore spawned-p))
              (let* ((score (+ gain (game-score game)))
                     (previous (cons (game-board game) (game-score game)))
                     (next (make-game :board spawned :score score :previous previous)))
                (values (if (can-move-p spawned)
                            next
                            (make-game :board spawned :score score :dead t
                                       :previous previous))
                        t gain trace)))))))

(defun undo (game)
  (let ((previous (game-previous game)))
    (if (null previous)
        (values game nil)
        (values (make-game :board (car previous)
                           :score (cdr previous))
                t))))

(provide "2048-core")
