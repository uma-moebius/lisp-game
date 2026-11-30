(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))

(defpackage #:2048-view
  (:use #:cl #:2048-core)
  (:export #:render #:render-slide #:render-flash))

(in-package #:2048-view)

(defparameter +esc+ (string #\Escape))
(defparameter +reset+ (concatenate 'string +esc+ "[0m"))
(defparameter +title+ (concatenate 'string +esc+ "[1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[36m"))
(defparameter +muted+ (concatenate 'string +esc+ "[1;30m"))
(defparameter +flash+ (concatenate 'string +esc+ "[1;48;5;229;38;5;232m"))

(defparameter +cell-cols+ 5)
(defparameter +cell-rows+ 2)
(defparameter +board-cols+ (+ (* +size+ +cell-cols+) (1+ +size+)))
(defparameter +board-rows+ (+ (* +size+ +cell-rows+) (1+ +size+)))

(defparameter +palette+
  '((0 236 244)
    (2 253 235)
    (4 252 232)
    (8 216 255)
    (16 209 255)
    (32 203 255)
    (64 196 255)
    (128 227 235)
    (256 226 232)
    (512 220 232)
    (1024 214 232)
    (2048 208 232)))

(declaim
 (ftype (function (fixnum fixnum) string) move-to)
 (ftype (function (string fixnum) string) clip)
 (ftype (function (fixnum) string) tile-style tile-text)
 (ftype (function (t fixnum fixnum character string) t) grid-put)
 (ftype (function (t fixnum fixnum string string) t) grid-text))

(defun move-to (row col)
  (format nil "~a[~d;~dH" +esc+ (1+ row) (1+ col)))

(defun skip-escape (text start)
  (let ((index (1+ start)))
    (loop while (and (< index (length text))
                     (not (alpha-char-p (char text index))))
          do (incf index))
    (min (length text) (1+ index))))

(defun clip (text limit)
  (if (<= limit 0)
      ""
      (loop with index = 0
            with visible = 0
            while (< index (length text))
            do (if (char= (char text index) #\Escape)
                   (setf index (skip-escape text index))
                   (if (= visible limit)
                       (return (concatenate 'string (subseq text 0 index) +reset+))
                       (progn (incf visible) (incf index))))
            finally (return text))))

(defun tile-style (value)
  (let ((colors (or (rest (assoc value +palette+)) '(199 255))))
    (format nil "~a[48;5;~dm~a[38;5;~dm" +esc+ (first colors) +esc+ (second colors))))

(defun tile-text (value)
  (let* ((text (cond ((zerop value) "")
                     ((>= value 100000) (format nil "~dk" (floor value 1000)))
                     (t (princ-to-string value))))
         (pad (- +cell-cols+ (length text))))
    (if (< pad 0)
        (subseq text 0 +cell-cols+)
        (let ((left (floor pad 2)))
          (concatenate 'string
                       (make-string left :initial-element #\Space)
                       text
                       (make-string (- pad left) :initial-element #\Space))))))

(defparameter +empty-style+ (tile-style 0))

(defun make-grid ()
  (let ((grid (make-array (list +board-rows+ +board-cols+))))
    (dotimes (row +board-rows+)
      (dotimes (col +board-cols+)
        (setf (aref grid row col) (cons #\Space +empty-style+))))
    grid))

(defun grid-put (grid row col character style)
  (when (and (<= 0 row) (< row +board-rows+)
             (<= 0 col) (< col +board-cols+))
    (setf (aref grid row col) (cons character style))))

(defun grid-text (grid row col text style)
  (loop for index below (length text)
        do (grid-put grid row (+ col index) (char text index) style)))

(defun cell-row (y) (+ (* (+ +cell-rows+ 1) y) 1))
(defun cell-col (x) (+ 1 (* (1+ +cell-cols+) x)))

(defun draw-tile (grid x y value &key (dx 0) (dy 0) style)
  (let ((row (cell-row y))
        (col (cell-col x))
        (style (or style (tile-style value))))
    (grid-text grid (+ row dy) (+ col dx) (tile-text value) style)
    (grid-text grid (+ row dy 1) (+ col dx) (tile-text 0) style)))

(defun draw-border-row (grid row left middle right)
  (grid-put grid row 0 left +frame+)
  (grid-put grid row (1- +board-cols+) right +frame+)
  (dotimes (index +size+)
    (let ((col (+ 1 (* index (1+ +cell-cols+)))))
      (dotimes (offset +cell-cols+)
        (grid-put grid row (+ col offset) #\─ +frame+))
      (when (< index (1- +size+))
        (grid-put grid row (+ col +cell-cols+) middle +frame+)))))

(defun draw-borders (grid)
  (draw-border-row grid 0 #\╭ #\┬ #\╮)
  (loop for y below +size+
        do (let ((row (cell-row y)))
             (loop for x from 0 to +size+
                   do (grid-put grid row (* x (1+ +cell-cols+)) #\│ +frame+)
                      (grid-put grid (1+ row) (* x (1+ +cell-cols+)) #\│ +frame+)))
           (when (< y (1- +size+))
             (draw-border-row grid (+ (cell-row y) +cell-rows+) #\├ #\┼ #\┤)))
  (draw-border-row grid (1- +board-rows+) #\╰ #\┴ #\╯)
  grid)

(defun tile-grid (game &key (blank '()) (highlight '()))
  (let ((grid (make-grid)))
    (loop for y below +size+
          do (loop for x below +size+
                   for key = (cons x y)
                   for value = (if (member key blank :test #'equal)
                                   0
                                   (tile (game-board game) y x))
                   do (draw-tile grid x y value
                                 :style (cdr (assoc key highlight :test #'equal)))))
    grid))

(defun board-grid (game &key (blank '()) (highlight '()))
  (draw-borders (tile-grid game :blank blank :highlight highlight)))

(defun grid-string (grid top left)
  (with-output-to-string (out)
    (dotimes (row +board-rows+)
      (when (plusp row)
        (write-string (move-to (+ top row) left) out))
      (dotimes (col +board-cols+)
        (let* ((cell (aref grid row col))
               (style (cdr cell))
               (previous (if (zerop col) nil (cdr (aref grid row (1- col))))))
          (unless (equal style previous)
            (write-string style out))
          (write-char (car cell) out)))
      (write-string +reset+ out))))

(defun footer (game)
  (let* ((score (game-score game))
         (undo (if (game-previous game) " · U undo" ""))
         (quit " · Q quit"))
    (cond ((game-dead game)
           (format nil "Game over · score ~d · R restart~a~a" score undo quit))
          ((game-won-p game)
           (format nil "2048! · keep going~a~a" undo quit))
          (t
           (format nil "hjkl / arrows move~a · R restart~a" undo quit)))))

(defun needs-room ()
  (format nil "~aneed ~dx~d — R restarts, Q quits"
          +esc+ +board-cols+ (+ +board-rows+ 2)))

(defun too-small-p (rows cols)
  (or (< cols +board-cols+) (< rows (+ +board-rows+ 2))))

(defun layout (rows cols)
  (values (max 1 (floor (- rows +board-rows+) 2))
          (max 0 (floor (- cols +board-cols+) 2))))

(defun render-grid (grid game rows cols top left best)
  (let ((items '()))
    (flet ((put (row col text style)
             (push (list row col text style) items)))
      (let ((score (format nil "Score: ~d" (game-score game))))
        (put (1- top) left (make-string (- cols left) :initial-element #\Space) +frame+)
        (put (1- top) left "2 0 4 8" +title+)
        (put (1- top) (- cols (length score)) score +frame+)
        (when (plusp best)
          (let* ((best-text (format nil "Best: ~d" best))
                 (col (- cols (length score) 3 (length best-text))))
            (when (>= col (+ left 10))
              (put (1- top) col best-text +muted+)))))
      (put top left (grid-string grid top left) "")
      (put (+ top +board-rows+) 0 (make-string cols :initial-element #\Space) +muted+)
      (put (+ top +board-rows+) 0 (footer game) +muted+))
    (with-output-to-string (out)
      (dolist (item (nreverse items))
        (destructuring-bind (row col text style) item
          (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols)
                     (plusp (length text)))
            (write-string (move-to row col) out)
            (write-string style out)
            (write-string (if (string= style "")
                              text
                              (clip text (- cols col)))
                          out)
            (write-string +reset+ out)))))))

(defun render (game rows cols &key (best 0))
  (if (too-small-p rows cols)
      (needs-room)
      (multiple-value-bind (top left) (layout rows cols)
        (render-grid (board-grid game) game rows cols top left best))))

(defun render-slide (game trace progress rows cols &key (best 0))
  (if (too-small-p rows cols)
      (needs-room)
      (multiple-value-bind (top left) (layout rows cols)
        (let* ((blank (remove-duplicates
                       (append (mapcar (lambda (move) (getf move :from)) trace)
                               (mapcar (lambda (move) (getf move :to)) trace))
                       :test #'equal))
               (grid (draw-borders (tile-grid game :blank blank))))
          (dolist (move trace)
            (let* ((from (getf move :from))
                   (to (getf move :to))
                   (dx (round (* (1+ +cell-cols+) (- (car to) (car from)) progress)))
                   (dy (round (* (1+ +cell-rows+) (- (cdr to) (cdr from)) progress))))
              (draw-tile grid (car from) (cdr from) (getf move :value)
                         :dx dx :dy dy)))
          (render-grid grid game rows cols top left best)))))

(defun render-flash (game cells rows cols &key (best 0))
  (if (too-small-p rows cols)
      (needs-room)
      (multiple-value-bind (top left) (layout rows cols)
        (let ((highlight (mapcar (lambda (cell) (cons cell +flash+)) cells)))
          (render-grid (board-grid game :highlight highlight) game rows cols top left best)))))

(provide "2048-view")
