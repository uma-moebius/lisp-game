(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "screen" (merge-pathnames "../lib/screen.lisp" *load-truename*))

(defpackage #:2048-view
  (:use #:cl #:2048-core)
  (:import-from #:screen
                #:+esc+ #:+reset+ #:style
                #:make-grid #:grid-put #:grid-text #:grid-string
                #:layout #:compose)
  (:export #:render #:render-slide #:render-flash #:board-size #:needs-room))

(in-package #:2048-view)

(defparameter +title+ (concatenate 'string +esc+ "[0;1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[0;36m"))
(defparameter +muted+ (concatenate 'string +esc+ "[0;1;30m"))
(defparameter +flash+ (concatenate 'string +esc+ "[0;1;48;5;229;38;5;232m"))

(defparameter +min-height+ 2)
(defparameter +max-height+ 6)
(defparameter +gap-y+ 1)

(defstruct (metrics (:constructor %make-metrics
                                 (height width gap-x gap-y cols rows pitch-x pitch-y)))
  (height 2 :type fixnum)
  (width 4 :type fixnum)
  (gap-x 2 :type fixnum)
  (gap-y 1 :type fixnum)
  (cols 24 :type fixnum)
  (rows 13 :type fixnum)
  (pitch-x 6 :type fixnum)
  (pitch-y 3 :type fixnum))

(defun metrics-for (height gap-x)
  (let* ((width (* 2 height))
         (cols (+ (* +size+ width) (* (1- +size+) gap-x) 2))
         (rows (+ (* +size+ height) (* (1- +size+) +gap-y+) 2)))
    (%make-metrics height width gap-x +gap-y+ cols rows
                   (+ width gap-x) (+ height +gap-y+))))

(defun metrics-fit-p (metrics rows cols)
  (and (>= cols (metrics-cols metrics))
       (>= rows (+ (metrics-rows metrics) 2))))

(defun choose-metrics (rows cols)
  (or (loop for height downfrom +max-height+ to +min-height+
            for metrics = (metrics-for height 2)
            when (metrics-fit-p metrics rows cols)
              return metrics)
      (let ((metrics (metrics-for +min-height+ 1)))
        (when (metrics-fit-p metrics rows cols) metrics))))

(defun needs-room ()
  (let ((metrics (metrics-for +min-height+ 1)))
    (format nil "need ~dx~d" (metrics-cols metrics) (+ (metrics-rows metrics) 2))))

(defun board-size (rows cols)
  (let ((metrics (choose-metrics rows cols)))
    (when metrics
      (values (metrics-cols metrics) (metrics-rows metrics)))))

(defparameter +palette+
  '((0 236 244)
    (2 253 235)
    (4 252 232)
    (8 216 232)
    (16 209 232)
    (32 203 232)
    (64 196 255)
    (128 227 235)
    (256 226 232)
    (512 220 232)
    (1024 214 232)
    (2048 208 232)))

(defun tile-style (value)
  (let ((colors (or (rest (assoc value +palette+)) '(199 255))))
    (style :bg (first colors) :fg (second colors))))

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

(defparameter +empty-style+ (tile-style 0))

(defun line-offset (metrics)
  (floor (1- (metrics-height metrics)) 2))

(defun draw-tile (metrics grid x y value &key (dx 0) (dy 0) style)
  (let* ((row (+ 1 (* y (metrics-pitch-y metrics)) dy))
         (col (+ 1 (* x (metrics-pitch-x metrics)) dx))
         (width (metrics-width metrics))
         (offset (line-offset metrics))
         (style (or style (tile-style value))))
    (dotimes (line (metrics-height metrics))
      (grid-text grid (+ row line) col
                 (if (= line offset)
                     (tile-text value width)
                     (make-string width :initial-element #\Space))
                 style))))

(defun draw-borders (metrics grid)
  (let ((right (1- (metrics-cols metrics)))
        (bottom (1- (metrics-rows metrics))))
    (dotimes (col (metrics-cols metrics))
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

(defun tile-grid (metrics game &key (blank '()) (highlight '())
                &aux (grid (make-grid (metrics-rows metrics)
                                      (metrics-cols metrics)
                                      +empty-style+)))
  (loop for y below +size+
        do (loop for x below +size+
                 for key = (cons x y)
                 for value = (if (member key blank :test #'equal)
                                 0
                                 (tile (game-board game) y x))
                 do (draw-tile metrics grid x y value
                               :style (cdr (assoc key highlight :test #'equal)))))
  grid)

(defun board-grid (metrics game &key (blank '()) (highlight '()))
  (draw-borders metrics
                (tile-grid metrics game :blank blank :highlight highlight)))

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

(defun render-grid (metrics grid game rows cols top left best)
  (let* ((width (metrics-cols metrics))
         (title "2 0 4 8")
         (score (format nil "Score: ~d" (game-score game)))
         (hints (footer game width))
         (score-col (- (+ left width) (length score)))
         (best-text (when (plusp best) (format nil "Best: ~d" best)))
         (best-col (and best-text (- score-col 3 (length best-text))))
         (items '()))
    (flet ((put (row col text style &optional clear)
             (push (list :row row :col col :text text :style style :clear clear)
                   items)))
      (put (1- top) 0 "" "" t)
      (put (1- top) left title +title+)
      (put (1- top) score-col score +frame+)
      (when (and best-col (>= best-col (+ left (length title) 2)))
        (put (1- top) best-col best-text +muted+))
      (push (list :raw t :text (grid-string grid top left)) items)
      (put (+ top (metrics-rows metrics)) left hints +muted+ t))
    (compose rows cols (nreverse items))))

(defun render (game rows cols &key (best 0))
  (let ((metrics (choose-metrics rows cols)))
    (if (null metrics)
        (needs-room)
        (multiple-value-bind (top left)
            (layout rows cols (metrics-rows metrics) (metrics-cols metrics))
          (render-grid metrics (board-grid metrics game)
                       game rows cols top left best)))))

(defun render-slide (game trace progress rows cols &key (best 0))
  (let ((metrics (choose-metrics rows cols)))
    (if (null metrics)
        (needs-room)
        (multiple-value-bind (top left)
            (layout rows cols (metrics-rows metrics) (metrics-cols metrics))
          (let* ((blank (remove-duplicates
                         (append (mapcar (lambda (move) (getf move :from)) trace)
                                 (mapcar (lambda (move) (getf move :to)) trace))
                         :test #'equal))
                 (grid (draw-borders metrics
                                     (tile-grid metrics game :blank blank))))
            (dolist (move trace)
              (let* ((from (getf move :from))
                     (to (getf move :to))
                     (dx (round (* (metrics-pitch-x metrics)
                                   (- (car to) (car from)) progress)))
                     (dy (round (* (metrics-pitch-y metrics)
                                   (- (cdr to) (cdr from)) progress))))
                (draw-tile metrics grid (car from) (cdr from) (getf move :value)
                           :dx dx :dy dy)))
            (render-grid metrics grid game rows cols top left best))))))

(defun render-flash (game cells rows cols &key (best 0))
  (let ((metrics (choose-metrics rows cols)))
    (if (null metrics)
        (needs-room)
        (multiple-value-bind (top left)
            (layout rows cols (metrics-rows metrics) (metrics-cols metrics))
          (let ((highlight (mapcar (lambda (cell) (cons cell +flash+)) cells)))
            (render-grid metrics (board-grid metrics game :highlight highlight)
                         game rows cols top left best))))))

(provide "2048-view")
