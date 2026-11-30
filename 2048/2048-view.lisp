(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))

(defpackage #:2048-view
  (:use #:cl #:2048-core)
  (:export #:render #:render-slide #:render-flash #:needs-room))

(in-package #:2048-view)

(defparameter +esc+ (string #\Escape))
(defparameter +reset+ (concatenate 'string +esc+ "[0m"))
(defparameter +erase+ (concatenate 'string +esc+ "[K"))
(defparameter +title+ (concatenate 'string +esc+ "[0;1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[0;36m"))
(defparameter +muted+ (concatenate 'string +esc+ "[0;1;30m"))
(defparameter +flash+ (concatenate 'string +esc+ "[0;1;48;5;229;38;5;232m"))

;; 文字セルはおよそ 1:2（横:縦）なので、4 桁 × 2 行で正方形に見える。
(defparameter +cell-cols+ 4)
(defparameter +cell-rows+ 2)
(defparameter +gap+ 1)
(defparameter +pitch-x+ (+ +cell-cols+ +gap+))
(defparameter +pitch-y+ (+ +cell-rows+ +gap+))
(defparameter +board-cols+ (+ (* +size+ +cell-cols+) (* (1- +size+) +gap+) 2))
(defparameter +board-rows+ (+ (* +size+ +cell-rows+) (* (1- +size+) +gap+) 2))

(defparameter +compact-cols+ 44)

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
                     ((>= value 1000000) (format nil "~dm" (floor value 1000000)))
                     ((>= value 10000) (format nil "~dk" (floor value 1000)))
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

(defun cell-row (y) (+ +gap+ (* y +pitch-y+)))
(defun cell-col (x) (+ +gap+ (* x +pitch-x+)))

(defun draw-tile (grid x y value &key (dx 0) (dy 0) style)
  (let ((row (cell-row y))
        (col (cell-col x))
        (style (or style (tile-style value))))
    (grid-text grid (+ row dy) (+ col dx) (tile-text value) style)
    (grid-text grid (+ row dy 1) (+ col dx) (tile-text 0) style)))

(defun draw-borders (grid)
  (let ((right (1- +board-cols+))
        (bottom (1- +board-rows+)))
    (dotimes (col +board-cols+)
      (grid-put grid 0 col #\─ +frame+)
      (grid-put grid bottom col #\─ +frame+))
    (grid-put grid 0 0 #\╭ +frame+)
    (grid-put grid 0 right #\╮ +frame+)
    (grid-put grid bottom 0 #\╰ +frame+)
    (grid-put grid bottom right #\╯ +frame+)
    (loop for row from 1 below bottom
          do (grid-put grid row 0 #\│ +frame+)
             (grid-put grid row right #\│ +frame+)))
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
      (write-string (move-to (+ top row) left) out)
      (write-string +erase+ out)
      (dotimes (col +board-cols+)
        (let* ((cell (aref grid row col))
               (style (cdr cell))
               (previous (if (zerop col) nil (cdr (aref grid row (1- col))))))
          (unless (equal style previous)
            (write-string style out))
          (write-char (car cell) out)))
      (write-string +reset+ out))))

(defun footer (game cols)
  (let* ((compact (< cols +compact-cols+))
         (undo (if (game-previous game) (if compact " · U" " · U undo") "")))
    (cond ((game-dead game)
           (if compact
               (format nil "Game over~a" undo)
               (format nil "Game over · score ~d~a · R restart · Q quit"
                       (game-score game) undo)))
          ((game-won-p game)
           (if compact
               (format nil "2048!~a" undo)
               (format nil "2048! · keep going~a · Q quit" undo)))
          (compact (format nil "hjkl~a · R · Q" undo))
          (t (format nil "hjkl / arrows move~a · R restart · Q quit" undo)))))

(defun needs-room ()
  (format nil "need ~dx~d" +board-cols+ (+ +board-rows+ 2)))

(defun too-small-p (rows cols)
  (or (< cols +board-cols+) (< rows (+ +board-rows+ 2))))

(defun layout (rows cols)
  (values (max 1 (floor (- rows +board-rows+) 2))
          (max 0 (floor (- cols +board-cols+) 2))))

(defun render-grid (grid game rows cols top left best)
  (let ((items '())
        (title "2 0 4 8")
        (score (format nil "Score: ~d" (game-score game))))
    (flet ((put (row col text style &optional clear)
             (push (list row col text style clear) items)))
      (put (1- top) 0 "" "" t)
      (put (1- top) left title +title+)
      (put (1- top) (- (+ left +board-cols+) (length score)) score +frame+)
      (put top left (grid-string grid top left) "")
      (let ((hints (footer game cols)))
        (put (+ top +board-rows+) 0 hints +muted+ t)
        (when (plusp best)
          (let* ((best-text (format nil "Best: ~d" best))
                 (col (- cols (length best-text))))
            (when (>= col (+ (length hints) 2))
              (put (+ top +board-rows+) col best-text +muted+))))))
    (with-output-to-string (out)
      (dolist (item (nreverse items))
        (destructuring-bind (row col text style clear) item
          (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols))
            (write-string (move-to row col) out)
            (when clear (write-string +erase+ out))
            (write-string style out)
            (when (plusp (length text))
              (write-string (if (string= style "")
                                text
                                (clip text (if (= row (1- rows))
                                               (- cols col 1)
                                               (- cols col))))
                            out))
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
                   (dx (round (* +pitch-x+ (- (car to) (car from)) progress)))
                   (dy (round (* +pitch-y+ (- (cdr to) (cdr from)) progress))))
              (draw-tile grid (car from) (cdr from) (getf move :value)
                         :dx dx :dy dy)))
          (render-grid grid game rows cols top left best)))))

(defun render-flash (game cells rows cols &key (best 0))
  (if (too-small-p rows cols)
      (needs-room)
      (multiple-value-bind (top left) (layout rows cols)
        (let ((highlight (mapcar (lambda (cell) (cons cell +flash+)) cells)))
          (render-grid (board-grid game :highlight highlight)
                       game rows cols top left best)))))

(provide "2048-view")
