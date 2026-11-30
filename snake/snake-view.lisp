(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "screen" (merge-pathnames "../lib/screen.lisp" *load-truename*))

(defpackage #:snake-view
  (:use #:cl #:snake-core)
  (:import-from #:screen #:+esc+ #:layout #:compose #:frame-top #:frame-bottom)
  (:export #:render))

(in-package #:snake-view)

(declaim
 (ftype (function (boolean) string) hint)
 (ftype (function (game boolean boolean) string) footer)
 (ftype (function (game fixnum fixnum boolean boolean) string) render))

(defparameter +title+ (concatenate 'string +esc+ "[1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[0;90m"))
(defparameter +snake+ (concatenate 'string +esc+ "[32m"))
(defparameter +head+ (concatenate 'string +esc+ "[1;32m"))
(defparameter +food+ (concatenate 'string +esc+ "[31m"))
(defparameter +muted+ (concatenate 'string +esc+ "[1;30m"))

(defparameter +heading+ "S N A K E")
(defparameter +edge+ "│")
(defparameter +block+ "■")
(defparameter +pellet+ "●")

(defun hint (muted)
  (if muted "M sound off" "M mute"))

(defun footer (game paused muted available)
  (let* ((toggle (hint muted))
         (full (cond ((game-dead game)
                      (format nil "Game over · score ~d · R restart · Q quit"
                              (game-score game)))
                     ((game-won-p game)
                      (format nil "Perfect board · R restart · ~a · Q quit" toggle))
                     (paused
                      (format nil "Paused · Space resume · R restart · Q quit"))
                     (t
                      (format nil "hjkl · P pause · R restart · ~a · Q quit" toggle))))
         (compact (cond ((game-dead game) "Game over · R · Q")
                        ((game-won-p game) "Perfect · R · Q")
                        (paused "Paused · R · Q")
                        (t "hjkl · P · R · M · Q"))))
    (if (<= (length full) available) full compact)))

(defun render (game rows cols paused muted)
  (let ((items '()))
    (flet ((put (row col text style &optional clear)
             (push (list :row row :col col :text text :style style :clear clear)
                   items)))
      (let* ((board (game-board game))
             (width (board-width board))
             (height (board-height board))
             (fw (+ (* width +cell-cols+) 2))
             (fh (+ height 2)))
        (if (or (< cols fw) (< rows (+ fh 2)))
            (put 0 0 "pane too small — R restarts, Q quits" +muted+)
            (multiple-value-bind (top left) (layout rows cols (1+ fh) fw)
              (let ((score (format nil "Score: ~d" (game-score game))))
                (multiple-value-bind (top-line title-col)
                    (frame-top fw +heading+ score)
                  (if title-col
                      (progn
                        (put top left (subseq top-line 0 title-col) +frame+)
                        (put top (+ left title-col) +heading+ +title+)
                        (put top (+ left title-col (length +heading+))
                             (subseq top-line (+ title-col (length +heading+)))
                             +frame+))
                      (put top left top-line +frame+)))
                (put (+ top fh -1) left (frame-bottom fw nil) +frame+)
                (loop for y from 1 below (1- fh)
                      do (put (+ top y) left
                              (concatenate 'string +edge+
                                           (make-string (* width +cell-cols+)
                                                        :initial-element #\Space)
                                           +edge+)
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
                (put (+ top fh) left (footer game paused muted fw) +muted+ t))))))
    (compose rows cols (nreverse items))))

(provide "snake-view")
