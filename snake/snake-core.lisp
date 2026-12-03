(defpackage #:snake-core
  (:use #:cl)
  (:export
   #:+up+ #:+down+ #:+left+ #:+right+
   #:point #:direction #:spawn #:make-point #:point-x #:point-y
   #:board #:board-p #:make-board #:board-width #:board-height
   #:board-contains-p #:board-cells #:free-cells #:fitted-board #:cell-columns
   #:pellet-count
   #:game #:game-p #:make-game #:game-board #:game-snake #:game-foods
   #:game-heading #:game-score #:game-dead #:game-head #:game-won-p
   #:new-game #:start-snake #:turn #:advance #:cues #:fresh-game #:refit
   #:spawner #:tick-delay #:toggle-pause))

(in-package #:snake-core)

(deftype point () '(cons fixnum fixnum))
(deftype direction () '(cons fixnum fixnum))
(deftype spawn () '(function (list) t))

(defparameter +up+ (cons 0 -1))
(defparameter +down+ (cons 0 1))
(defparameter +left+ (cons -1 0))
(defparameter +right+ (cons 1 0))

(declaim
 (inline point-x point-y)
 (ftype (function (fixnum fixnum) point) make-point)
 (ftype (function (point) fixnum) point-x point-y)
 (ftype (function (point point) boolean) opposite-p)
 (ftype (function (board point) boolean) board-contains-p)
 (ftype (function (board) list) board-cells)
 (ftype (function (board list) list) free-cells)
 (ftype (function (double-float) fixnum) cell-columns)
 (ftype (function (fixnum fixnum &optional double-float) board) fitted-board)
 (ftype (function (board) fixnum) pellet-count)
 (ftype (function (board) list) start-snake)
 (ftype (function (board list) game) new-game)
 (ftype (function (game) point) game-head)
 (ftype (function (game) boolean) game-won-p)
 (ftype (function (game &key (:board t) (:snake t) (:foods t)
                            (:heading t) (:score t) (:dead t)) game) game->)
 (ftype (function (game direction) game) turn)
 (ftype (function (game spawn) game) advance)
 (ftype (function (game game) list) cues)
 (ftype (function (game) float) tick-delay)
 (ftype (function (board game boolean spawn) (values game boolean)) toggle-pause)
 (ftype (function (random-state) spawn) spawner)
 (ftype (function (board spawn) game) fresh-game)
 (ftype (function (board game fixnum fixnum spawn &optional double-float)
                  (values board game))
        refit))

(defun make-point (x y) (cons x y))
(defun point-x (point) (car point))
(defun point-y (point) (cdr point))

(defun opposite-p (a b)
  (and (= (point-x a) (- (point-x b)))
       (= (point-y a) (- (point-y b)))))

(defstruct (board (:constructor make-board (&key (width 0) (height 0))))
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t))

(defstruct (game (:constructor make-game (&key (board nil) (snake nil) (foods nil)
                                               (heading nil) (score 0) (dead nil))))
  board
  (snake nil :type list)
  (foods nil :type list)
  heading
  (score 0 :type fixnum)
  (dead nil :type boolean))

(defun board-contains-p (board point)
  (let ((x (point-x point))
        (y (point-y point)))
    (and (<= 0 x) (< x (board-width board))
         (<= 0 y) (< y (board-height board)))))

(defun board-cells (board)
  (loop for y below (board-height board)
        append (loop for x below (board-width board)
                     collect (make-point x y))))

(defun free-cells (board taken)
  (remove-if (lambda (cell) (member cell taken :test #'equal)) (board-cells board)))

(defun cell-columns (aspect)
  (max 1 (round aspect)))

(defun fitted-board (rows cols &optional (aspect 2.0d0))
  (let* ((columns (cell-columns aspect))
         (height-by-rows (max 8 (min (- rows 7) 20)))
         (height-by-cols (floor (- cols 6) columns))
         (height (max 8 (min height-by-rows height-by-cols))))
    (make-board :width height :height height)))

(defun pellet-count (board)
  (max 8 (min 18 (floor (* (board-width board) (board-height board)) 70))))

(defun game-head (game)
  (first (game-snake game)))

(defun game-won-p (game)
  (and (not (game-dead game))
       (= (length (game-snake game))
          (* (board-width (game-board game)) (board-height (game-board game))))))

(defun game-> (game &key (board nil board-p) (snake nil snake-p) (foods nil foods-p)
                        (heading nil heading-p) (score nil score-p) (dead nil dead-p))
  (make-game :board (if board-p board (game-board game))
             :snake (if snake-p snake (game-snake game))
             :foods (if foods-p foods (game-foods game))
             :heading (if heading-p heading (game-heading game))
             :score (if score-p score (game-score game))
             :dead (if dead-p dead (game-dead game))))

(defun start-snake (board)
  (let ((cx (floor (board-width board) 2))
        (cy (floor (board-height board) 2)))
    (loop for i below 4 collect (make-point (- cx i) cy))))

(defun new-game (board foods)
  (make-game :board board
             :snake (start-snake board)
             :foods (copy-list foods)
             :heading +right+
             :score 0
             :dead nil))

(defun turn (game direction)
  (if (opposite-p direction (game-heading game))
      game
      (game-> game :heading direction)))

(defun advance (game spawn)
  (if (or (game-dead game) (game-won-p game))
      game
      (let* ((board (game-board game))
             (heading (game-heading game))
             (head (game-head game))
             (next (make-point (+ (point-x head) (point-x heading))
                               (+ (point-y head) (point-y heading)))))
        (cond
          ((not (board-contains-p board next))
           (game-> game :dead t))
          ((member next (game-foods game) :test #'equal)
           (let* ((snake (cons next (game-snake game)))
                  (foods (remove next (game-foods game) :test #'equal))
                  (refill (funcall spawn (free-cells board (append snake foods)))))
             (game-> game
                     :snake snake
                     :foods (if refill (append foods (list refill)) foods)
                     :score (1+ (game-score game)))))
          (t
           (let ((body (butlast (game-snake game))))
             (if (member next body :test #'equal)
                 (game-> game :dead t)
                 (game-> game :snake (cons next body)))))))))

(defun cues (before after)
  (cond ((and (game-dead after) (not (game-dead before))) '(:die))
        ((and (game-won-p after) (not (game-won-p before))) '(:clear))
        ((> (game-score after) (game-score before)) '(:eat))
        (t nil)))

(defun tick-delay (game)
  (max 0.085 (- 0.135 (* 0.0015 (game-score game)))))

(defun spawner (rng)
  (lambda (free)
    (when free
      (nth (random (length free) rng) free))))

(defun fresh-game (board spawn)
  (let ((snake (start-snake board))
        (foods '()))
    (dotimes (index (pellet-count board) (new-game board (nreverse foods)))
      (declare (ignorable index))
      (let ((spot (funcall spawn (free-cells board (append snake foods)))))
        (unless spot (return (new-game board (nreverse foods))))
        (push spot foods)))))

(defun refit (board game rows cols spawn &optional (aspect 2.0d0))
  (let* ((columns (cell-columns aspect))
         (fitted (fitted-board rows cols aspect)))
    (if (or (equalp fitted board)
            (and (>= cols (+ (* (board-width board) columns) 2))
                 (>= rows (+ (board-height board) 6))))
        (values board game)
        (values fitted (fresh-game fitted spawn)))))

(defun toggle-pause (board game paused spawn)
  (if (or (game-dead game) (game-won-p game))
      (values (fresh-game board spawn) nil)
      (values game (not paused))))

(provide "snake-core")
