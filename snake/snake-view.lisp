(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "screen" (merge-pathnames "../lib/screen.lisp" *load-truename*))
(require "color" (merge-pathnames "../lib/color.lisp" *load-truename*))
(require "theme" (merge-pathnames "../lib/theme.lisp" *load-truename*))

(defpackage #:snake-view
  (:use #:cl #:snake-core)
  (:import-from #:screen
                #:+reset+ #:move-to #:style
                #:make-grid #:grid-put #:grid-text #:grid-string
                #:layout)
  (:export #:render))

(in-package #:snake-view)

(defparameter +heading+ "SNAKE")
(defparameter +board-row+ 3)

(declaim
 (ftype (function (boolean) string) hint)
 (ftype (function (game boolean boolean fixnum) string) footer)
 (ftype (function (game fixnum fixnum boolean boolean
                          &key (:time real) (:aspect double-float))
                   string)
        render))

(defun title-style ()
  (style :fg (theme:theme-accent theme:*theme*) :bold t))

(defun strong-style ()
  (style :bold t))

(defun muted-style ()
  (style :dim t))

(defun dead-style ()
  (style :dim t))

(defun dead-head-style ()
  (let ((danger (theme:theme-danger theme:*theme*)))
    (style :bg danger :fg (color:contrast danger) :bold t)))

(defun border-style (dead)
  (style :fg (if dead
                 (theme:theme-danger theme:*theme*)
                 (theme:border-color theme:*theme*))))

(defun head-style ()
  (let ((accent (theme:theme-accent theme:*theme*)))
    (style :bg accent :fg (color:contrast accent) :bold t)))

(defun body-style (index length)
  (let* ((position (if (> length 1) (/ index (1- length)) 0.0))
         (blend (* 0.45d0 position))
         (color (color:mix (theme:body-color theme:*theme*)
                           (theme:theme-background theme:*theme*)
                           blend)))
    (style :fg color)))

(defun food-style (time)
  (let* ((phase (* 0.5d0 (+ 1.0d0 (sin (* time 2.0d0 pi)))))
         (blend (* 0.25d0 (- 1.0d0 phase)))
         (color (color:mix (theme:food-color theme:*theme*)
                           (theme:theme-background theme:*theme*)
                           blend)))
    (style :fg color :bold t)))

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
                        (t "hjkl · P · R · M · Q")))
         (tiny (cond ((or (game-dead game) (game-won-p game)) "R·Q")
                     (paused "P·R·Q")
                     (t "P·R·M·Q"))))
    (cond ((<= (length full) available) full)
          ((<= (length compact) available) compact)
          (t tiny))))

(defun spaces (count)
  (make-string count :initial-element #\Space))

(defun centered-cell (character columns)
  (let ((left (floor columns 2)))
    (concatenate 'string
                 (spaces left)
                 (string character)
                 (spaces (- columns left 1)))))

(defun paired-cell (character columns)
  (if (= columns 1)
      (string character)
      (concatenate 'string
                   (string character)
                   (spaces (- columns 2))
                   (string character))))

(defun head-text (columns dead)
  (if dead
      (paired-cell #\× columns)
      (paired-cell #\• columns)))

(defun draw-header (grid width game)
  (let ((score (format nil "~d" (game-score game))))
    (grid-text grid 0 0 +heading+ (title-style))
    (grid-text grid 0 (- width (length score)) score (strong-style))))

(defun draw-border (grid total-width height dead)
  (let ((top (1- +board-row+))
        (bottom (+ +board-row+ height))
        (right (1- total-width))
        (border (border-style dead)))
    (grid-put grid top 0 #\┌ border)
    (grid-put grid top right #\┐ border)
    (grid-put grid bottom 0 #\└ border)
    (grid-put grid bottom right #\┘ border)
    (loop for x from 1 below right
          do (grid-put grid top x #\─ border)
             (grid-put grid bottom x #\─ border))
    (dotimes (y height)
      (grid-put grid (+ top 1 y) 0 #\│ border)
      (grid-put grid (+ top 1 y) right #\│ border))))

(defun draw-food (grid game time columns)
  (dolist (food (game-foods game))
    (grid-text grid
               (+ +board-row+ (point-y food))
               (+ 1 (* (point-x food) columns))
               (centered-cell #\● columns)
               (food-style time))))

(defun draw-snake (grid game columns)
  (let* ((snake (game-snake game))
         (length (length snake))
         (dead (game-dead game)))
    (loop for point in snake
          for index from 0
          for row = (+ +board-row+ (point-y point))
          for column = (+ 1 (* (point-x point) columns))
          do (if (zerop index)
                 (grid-text grid row column
                            (head-text columns dead)
                            (if dead (dead-head-style) (head-style)))
                 (grid-text grid row column
                            (make-string columns :initial-element #\█)
                            (if dead (dead-style) (body-style index length)))))))

(defun footer-style (game)
  (cond ((game-dead game)
         (style :fg (theme:theme-danger theme:*theme*)))
        ((game-won-p game)
         (style :fg (theme:theme-accent theme:*theme*) :bold t))
        (t (muted-style))))

(defun draw-footer (grid width height game paused muted)
  (grid-text grid (+ +board-row+ height 2) 0
             (footer game paused muted width)
             (footer-style game)))

(defun no-room (width height columns)
  (concatenate 'string
               (move-to 0 0)
               (style :dim t)
               (format nil "need ~dx~d" (+ (* width columns) 2) (+ height 6))
               +reset+))

(defun render (game rows cols paused muted &key (time 0.0) (aspect 2.0d0))
  (let* ((board (game-board game))
         (width (board-width board))
         (height (board-height board))
         (columns (cell-columns aspect))
         (total-width (+ (* width columns) 2))
         (total-height (+ height 6)))
    (if (or (< cols total-width) (< rows total-height))
        (no-room width height columns)
        (multiple-value-bind (top left)
            (layout rows cols total-height total-width)
          (let ((grid (make-grid total-height total-width "")))
            (draw-header grid total-width game)
            (draw-border grid total-width height (game-dead game))
            (draw-food grid game time columns)
            (draw-snake grid game columns)
            (draw-footer grid total-width height game paused muted)
            (grid-string grid top left))))))

(provide "snake-view")
