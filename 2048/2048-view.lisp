(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "screen" (merge-pathnames "../lib/screen.lisp" *load-truename*))
(require "color" (merge-pathnames "../lib/color.lisp" *load-truename*))
(require "theme" (merge-pathnames "../lib/theme.lisp" *load-truename*))

(defpackage #:2048-view
  (:use #:cl #:2048-core)
  (:import-from #:screen
                #:+reset+ #:move-to #:style
                #:make-grid #:grid-text #:grid-string
                #:layout)
  (:export #:render #:render-slide #:render-flash #:board-size #:needs-room))

(in-package #:2048-view)

(defparameter +min-height+ 2)
(defparameter +max-height+ 4)
(defparameter +gap-y+ 1)
(defparameter +header-rows+ 2)
(defparameter +footer-rows+ 2)

(defstruct (metrics (:constructor %make-metrics (height width cols rows pitch-x pitch-y)))
  (height 2 :type fixnum)
  (width 4 :type fixnum)
  (cols 22 :type fixnum)
  (rows 11 :type fixnum)
  (pitch-x 6 :type fixnum)
  (pitch-y 3 :type fixnum))

(defun metrics-for (height &optional (aspect 2.0d0))
  (let* ((width (max 1 (round (* height aspect))))
         (gap-x (max 1 (round aspect))))
    (%make-metrics height width
                   (+ (* +size+ width) (* (1- +size+) gap-x))
                   (+ (* +size+ height) (* (1- +size+) +gap-y+))
                   (+ width gap-x)
                   (+ height +gap-y+))))

(defun metrics-fit-p (metrics rows cols)
  (and (>= cols (metrics-cols metrics))
       (>= rows (+ (metrics-rows metrics) +header-rows+ +footer-rows+))))

(defun choose-metrics (rows cols &optional (aspect 2.0d0))
  (loop for height downfrom +max-height+ to +min-height+
        for metrics = (metrics-for height aspect)
        when (metrics-fit-p metrics rows cols)
          return metrics))

(defun needs-room (&optional (aspect 2.0d0))
  (let ((metrics (metrics-for +min-height+ aspect)))
    (concatenate 'string
                 (move-to 0 0)
                 (style :dim t)
                 (format nil "need ~dx~d"
                         (metrics-cols metrics)
                         (+ (metrics-rows metrics) +header-rows+ +footer-rows+))
                 +reset+)))

(defun board-size (rows cols &optional (aspect 2.0d0))
  (let ((metrics (choose-metrics rows cols aspect)))
    (when metrics
      (values (metrics-cols metrics) (metrics-rows metrics)))))

(defun tile-text (value width)
  (let* ((plain (princ-to-string value))
         (text (cond ((zerop value) "")
                     ((<= (length plain) width) plain)
                     ((>= value 1000000) (format nil "~dm" (floor value 1000000)))
                     (t (format nil "~dk" (floor value 1000)))))
         (pad (- width (length text))))
    (if (< pad 0)
        (subseq text 0 width)
        (let ((left (floor pad 2)))
          (concatenate 'string
                       (make-string left :initial-element #\Space)
                       text
                       (make-string (- pad left) :initial-element #\Space))))))

(defun title-style (theme)
  (style :fg (theme:theme-accent theme) :bold t))

(defun strong-style ()
  (style :bold t))

(defun muted-style ()
  (style :dim t))

(defun tile-line-style (value line height)
  (multiple-value-bind (background foreground)
      (theme:tile-colors theme:*theme* value)
    (declare (ignore foreground))
    (if (zerop value)
        (style :bg background)
        (let* ((position (if (> height 1) (/ line (1- height)) 0.5))
               (amount (* 0.06 (- 0.5 position)))
               (shaded (if (plusp amount)
                           (color:mix background (color:rgb 255 255 255) amount)
                           (color:mix background (color:rgb 0 0 0) (- amount)))))
          (style :bg shaded :fg (color:contrast shaded))))))

(defun flash-style ()
  (multiple-value-bind (background foreground)
      (theme:flash-color theme:*theme*)
    (style :bg background :fg foreground :bold t)))

(defun line-offset (metrics)
  (floor (1- (metrics-height metrics)) 2))

(defun draw-tile (metrics grid x y value &key (dx 0) (dy 0) style)
  (let* ((row (+ +header-rows+ (* y (metrics-pitch-y metrics)) dy))
         (col (+ (* x (metrics-pitch-x metrics)) dx))
         (width (metrics-width metrics))
         (height (metrics-height metrics))
         (offset (line-offset metrics)))
    (dotimes (line height)
      (grid-text grid (+ row line) col
                 (if (= line offset)
                     (tile-text value width)
                     (make-string width :initial-element #\Space))
                 (or style (tile-line-style value line height))))))

(defun draw-header (metrics grid game best)
  (let* ((theme theme:*theme*)
         (width (metrics-cols metrics))
         (score (format nil "~d" (game-score game)))
         (score-col (- width (length score)))
         (best-text (and (plusp best) (format nil "best ~d" best)))
         (best-col (and best-text (- score-col 2 (length best-text)))))
    (grid-text grid 0 0 "2048" (title-style theme))
    (when (and best-col (>= best-col 5))
      (grid-text grid 0 best-col best-text (muted-style)))
    (grid-text grid 0 score-col score (strong-style))))

(defun footer-prefix (game &optional (compact nil))
  (cond ((game-dead game)
         (if compact "Game over" (format nil "Game over · score ~d" (game-score game))))
        ((game-won-p game)
         (if compact "2048!" "2048! · keep going"))
        (t "hjkl")))

(defun footer (game available)
  (let* ((undo (if (game-previous game) " · U undo" ""))
         (short-undo (if (game-previous game) " · U" ""))
         (full (concatenate 'string (footer-prefix game)
                            undo " · R restart · Q quit"))
         (compact (concatenate 'string (footer-prefix game t)
                               short-undo " · R · Q")))
    (if (<= (length full) available) full compact)))

(defun footer-style (game)
  (cond ((game-dead game)
         (style :fg (theme:theme-danger theme:*theme*)))
        ((game-won-p game)
         (style :fg (theme:theme-accent theme:*theme*) :bold t))
        (t (muted-style))))

(defun draw-footer (metrics grid game)
  (let ((row (+ (metrics-rows metrics) +header-rows+ 1)))
    (grid-text grid row 0 (footer game (metrics-cols metrics)) (footer-style game))))

(defun board-grid (metrics game best &key (blank '()) (highlight '()))
  (let ((grid (make-grid (+ (metrics-rows metrics) +header-rows+ +footer-rows+)
                         (metrics-cols metrics)
                         "")))
    (draw-header metrics grid game best)
    (loop for y below +size+
          do (loop for x below +size+
                   for key = (cons x y)
                   for value = (if (member key blank :test #'equal)
                                   0
                                   (tile (game-board game) y x))
                   for style = (cdr (assoc key highlight :test #'equal))
                   do (draw-tile metrics grid x y value :style style)))
    (draw-footer metrics grid game)
    grid))

(defun render-grid (metrics grid rows cols)
  (multiple-value-bind (top left)
      (layout rows cols
              (+ (metrics-rows metrics) +header-rows+ +footer-rows+)
              (metrics-cols metrics))
    (grid-string grid top left)))

(defun render (game rows cols &key (best 0) (aspect 2.0d0))
  (let ((metrics (choose-metrics rows cols aspect)))
    (if (null metrics)
        (needs-room aspect)
        (render-grid metrics (board-grid metrics game best) rows cols))))

(defun render-slide (game trace progress rows cols &key (best 0) (aspect 2.0d0))
  (let ((metrics (choose-metrics rows cols aspect)))
    (if (null metrics)
        (needs-room aspect)
        (let* ((blank (remove-duplicates
                       (append (mapcar (lambda (move) (getf move :from)) trace)
                               (mapcar (lambda (move) (getf move :to)) trace))
                       :test #'equal))
               (grid (board-grid metrics game best :blank blank)))
          (dolist (move trace)
            (let* ((from (getf move :from))
                   (to (getf move :to))
                   (dx (round (* (metrics-pitch-x metrics)
                                 (- (car to) (car from)) progress)))
                   (dy (round (* (metrics-pitch-y metrics)
                                 (- (cdr to) (cdr from)) progress))))
              (draw-tile metrics grid (car from) (cdr from) (getf move :value)
                         :dx dx :dy dy)))
          (render-grid metrics grid rows cols)))))

(defun render-flash (game cells rows cols &key (best 0) (aspect 2.0d0))
  (let ((metrics (choose-metrics rows cols aspect)))
    (if (null metrics)
        (needs-room aspect)
        (let ((highlight (mapcar (lambda (cell) (cons cell (flash-style))) cells)))
          (render-grid metrics (board-grid metrics game best :highlight highlight)
                       rows cols)))))

(provide "2048-view")
