(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))

(defpackage #:2048-view
  (:use #:cl #:2048-core)
  (:export #:render))

(in-package #:2048-view)

(declaim
 (ftype (function (fixnum fixnum) string) move-to)
 (ftype (function (string fixnum) string) clip)
 (ftype (function (fixnum) string) tile-style tile-text)
 (ftype (function (list fixnum) string) content-line)
 (ftype (function (string string string) string) edge)
 (ftype (function (game) list) board-lines)
 (ftype (function (game) string) footer)
 (ftype (function (game fixnum fixnum &key (:best fixnum)) string) render))

(defparameter +esc+ (string #\Escape))
(defparameter +reset+ (concatenate 'string +esc+ "[0m"))
(defparameter +title+ (concatenate 'string +esc+ "[1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[36m"))
(defparameter +muted+ (concatenate 'string +esc+ "[1;30m"))

(defparameter +cell-cols+ 5)
(defparameter +cell-rows+ 2)
(defparameter +bar+ (make-string +cell-cols+ :initial-element #\─))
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
  (let ((text (cond ((zerop value) "")
                    ((>= value 100000) (format nil "~dk" (floor value 1000)))
                    (t (princ-to-string value))))
        (pad nil))
    (setf pad (- +cell-cols+ (length text)))
    (if (< pad 0)
        (subseq text 0 +cell-cols+)
        (let ((left (floor pad 2)))
          (concatenate 'string
                       (make-string left :initial-element #\Space)
                       text
                       (make-string (- pad left) :initial-element #\Space))))))

(defun content-line (values row-index)
  (with-output-to-string (out)
    (write-string +frame+ out)
    (write-char #\│ out)
    (dolist (value values)
      (write-string (tile-style value) out)
      (write-string (if (zerop row-index) (tile-text value) (tile-text 0)) out)
      (write-string +reset+ out)
      (write-string +frame+ out)
      (write-char #\│ out))
    (write-string +reset+ out)))

(defun edge (left middle right)
  (with-output-to-string (out)
    (write-string +frame+ out)
    (write-string left out)
    (dotimes (index +size+)
      (write-string +bar+ out)
      (when (< index (1- +size+)) (write-string middle out)))
    (write-string right out)
    (write-string +reset+ out)))

(defun board-lines (game)
  (let ((rows (board-rows (game-board game))))
    (loop for values in rows
          for index from 0
          append (list (content-line values 0)
                       (content-line values 1)
                       (if (= index (1- +size+))
                           (edge "╰" "┴" "╯")
                           (edge "├" "┼" "┤")))
          into lines
          finally (return (cons (edge "╭" "┬" "╮") lines)))))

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

(defun render (game rows cols &key (best 0))
  (let ((items '()))
    (flet ((put (row col text style)
             (push (list row col text style) items)))
      (if (or (< cols +board-cols+) (< rows (+ +board-rows+ 2)))
          (put 0 0 (format nil "need ~dx~d — R restarts, Q quits"
                           +board-cols+ (+ +board-rows+ 2))
               +muted+)
          (let* ((left (max 0 (floor (- cols +board-cols+) 2)))
                 (top (max 1 (floor (- rows +board-rows+) 2)))
                 (title "2 0 4 8")
                 (score (format nil "Score: ~d" (game-score game)))
                 (best-text (when (plusp best) (format nil "Best: ~d" best))))
            (put (1- top) left (make-string (- cols left) :initial-element #\Space) +frame+)
            (put (1- top) left title +title+)
            (put (1- top) (- cols (length score)) score +frame+)
            (when best-text
              (let ((best-col (- cols (length score) 3 (length best-text))))
                (when (>= best-col (+ left (length title) 2))
                  (put (1- top) best-col best-text +muted+))))
            (loop for line in (board-lines game)
                  for index from 0
                  do (put (+ top index) left line ""))
            (put (+ top +board-rows+) 0
                 (make-string cols :initial-element #\Space) +muted+)
            (put (+ top +board-rows+) 0 (footer game) +muted+))))
    (with-output-to-string (out)
      (dolist (item (nreverse items))
        (destructuring-bind (row col text style) item
          (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols) (plusp (length text)))
            (write-string (move-to row col) out)
            (write-string style out)
            (write-string (clip text (- cols col)) out)
            (write-string +reset+ out)))))))

(provide "2048-view")
