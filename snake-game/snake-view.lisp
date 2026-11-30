(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))

(defpackage #:snake-view
  (:use #:cl #:snake-core)
  (:export #:render))

(in-package #:snake-view)

(declaim
 (ftype (function (fixnum fixnum) string) move-to)
 (ftype (function (string fixnum) string) clip)
 (ftype (function (boolean) string) hint)
 (ftype (function (game boolean boolean) string) footer)
 (ftype (function (list stream fixnum fixnum) t) paint)
 (ftype (function (game fixnum fixnum boolean boolean) string) render))

(defparameter +esc+ (string #\Escape))
(defparameter +reset+ (concatenate 'string +esc+ "[0m"))
(defparameter +title+ (concatenate 'string +esc+ "[1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[36m"))
(defparameter +snake+ (concatenate 'string +esc+ "[32m"))
(defparameter +head+ (concatenate 'string +esc+ "[1;32m"))
(defparameter +food+ (concatenate 'string +esc+ "[31m"))
(defparameter +muted+ (concatenate 'string +esc+ "[1;30m"))

(defparameter +heading+ "S N A K E")
(defparameter +dash-h+ #\╍)
(defparameter +dash-v+ "╏")
(defparameter +block+ "■")
(defparameter +pellet+ "●")

(defun move-to (row col)
  (format nil "~a[~d;~dH" +esc+ (1+ row) (1+ col)))

(defun clip (text limit)
  (if (> (length text) limit) (subseq text 0 (max 0 limit)) text))

(defun hint (muted)
  (if muted "M sound off" "M mute"))

(defun footer (game paused muted)
  (let ((toggle (hint muted)))
    (cond ((game-dead game)
           (format nil "Game over · score ~d · Space restart · ~a · Q quit"
                   (game-score game) toggle))
          ((game-won-p game)
           (format nil "Perfect board · Space restart · ~a · Q quit" toggle))
          (paused
           (format nil "Paused · Space resume · R restart · ~a · Q quit" toggle))
          (t
           (format nil "hjkl / arrows move · P pause · R restart · ~a · Q quit" toggle)))))

(defun paint (items out rows cols)
  (dolist (item (nreverse items))
    (destructuring-bind (row col text style) item
      (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols) (plusp (length text)))
        (write-string (move-to row col) out)
        (write-string style out)
        (write-string (clip text (- cols col)) out)
        (write-string +reset+ out)))))

(defun render (game rows cols paused muted)
  (let ((board (game-board game))
        (items '()))
    (flet ((put (row col text style)
             (push (list row col text style) items)))
      (let* ((width (board-width board))
             (height (board-height board))
             (fw (+ (* width +cell-cols+) 2))
             (fh (+ height 2)))
        (if (or (< cols fw) (< rows (+ fh 3)))
            (put 0 0 "pane too small — R restarts, Q quits" +muted+)
            (let* ((left (max 0 (floor (- cols fw) 2)))
                   (top (max 1 (floor (- rows fh) 2)))
                   (score (format nil "Score: ~d" (game-score game)))
                   (bar (make-string (* width +cell-cols+) :initial-element +dash-h+)))
              (put (1- top) left (make-string (- cols left) :initial-element #\Space) +frame+)
              (put (1- top) left +heading+ +title+)
              (put (1- top) (- (+ left fw) (length score)) score +frame+)
              (put top left (concatenate 'string "╭" bar "╮") +frame+)
              (put (+ top fh -1) left (concatenate 'string "╰" bar "╯") +frame+)
              (loop for y from 1 below (1- fh)
                    do (put (+ top y) left
                            (concatenate 'string +dash-v+
                                         (make-string (* width +cell-cols+)
                                                      :initial-element #\Space)
                                         +dash-v+)
                            +frame+))
              (dolist (food (game-foods game))
                (put (+ top 1 (point-y food))
                     (+ left 1 (* (point-x food) +cell-cols+))
                     +pellet+ +food+))
              (loop for point in (game-snake game) for index from 0
                    do (put (+ top 1 (point-y point))
                            (+ left 1 (* (point-x point) +cell-cols+))
                            +block+
                            (cond ((game-dead game) +muted+)
                                  ((zerop index) +head+)
                                  (t +snake+))))
              (put (+ top fh) left (make-string (- cols left) :initial-element #\Space) +muted+)
              (put (+ top fh) left (footer game paused muted) +muted+)))))
    (with-output-to-string (out)
      (paint items out rows cols))))

(provide "snake-view")
