(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))

(defpackage #:2048-view
  (:use #:cl #:2048-core)
  (:export #:render #:render-slide #:render-flash #:board-size #:needs-room))

(in-package #:2048-view)

(defparameter +esc+ (string #\Escape))
(defparameter +reset+ (concatenate 'string +esc+ "[0m"))
(defparameter +erase+ (concatenate 'string +esc+ "[K"))
(defparameter +title+ (concatenate 'string +esc+ "[0;1;36m"))
(defparameter +frame+ (concatenate 'string +esc+ "[0;36m"))
(defparameter +muted+ (concatenate 'string +esc+ "[0;1;30m"))
(defparameter +flash+ (concatenate 'string +esc+ "[0;1;48;5;229;38;5;232m"))

;;; 幾何
;;;
;;; 文字セルはおよそ 横 1 : 縦 2。タイル幅を 2 × 高さにすると正方形になり、
;;; 横の隙間 2 桁（32px）と縦の隙間 1 行（30px）も揃う。そのとき盤全体も正方形。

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

;;; 文字と色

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

(defun visible-length (text)
  (loop with index = 0
        with visible = 0
        while (< index (length text))
        do (if (char= (char text index) #\Escape)
               (setf index (skip-escape text index))
               (progn (incf visible) (incf index)))
        finally (return visible)))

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

(defparameter *empty-style* (tile-style 0))

;;; 格子

(defun make-grid (metrics)
  (let ((grid (make-array (list (metrics-rows metrics) (metrics-cols metrics)))))
    (dotimes (row (metrics-rows metrics))
      (dotimes (col (metrics-cols metrics))
        (setf (aref grid row col) (cons #\Space *empty-style*))))
    grid))

(defun grid-put (metrics grid row col character style)
  (when (and (<= 0 row) (< row (metrics-rows metrics))
             (<= 0 col) (< col (metrics-cols metrics)))
    (setf (aref grid row col) (cons character style))))

(defun grid-text (metrics grid row col text style)
  (loop for index below (length text)
        do (grid-put metrics grid row (+ col index) (char text index) style)))

(defun line-offset (metrics)
  (floor (1- (metrics-height metrics)) 2))

(defun draw-tile (metrics grid x y value &key (dx 0) (dy 0) style)
  (let* ((row (+ 1 (* y (metrics-pitch-y metrics)) dy))
         (col (+ 1 (* x (metrics-pitch-x metrics)) dx))
         (width (metrics-width metrics))
         (offset (line-offset metrics))
         (style (or style (tile-style value))))
    (dotimes (line (metrics-height metrics))
      (grid-text metrics grid (+ row line) col
                 (if (= line offset)
                     (tile-text value width)
                     (make-string width :initial-element #\Space))
                 style))))

(defun draw-borders (metrics grid)
  (let ((right (1- (metrics-cols metrics)))
        (bottom (1- (metrics-rows metrics))))
    (dotimes (col (metrics-cols metrics))
      (grid-put metrics grid 0 col #\─ +frame+)
      (grid-put metrics grid bottom col #\─ +frame+))
    (grid-put metrics grid 0 0 #\╭ +frame+)
    (grid-put metrics grid 0 right #\╮ +frame+)
    (grid-put metrics grid bottom 0 #\╰ +frame+)
    (grid-put metrics grid bottom right #\╯ +frame+)
    (loop for row from 1 below bottom
          do (grid-put metrics grid row 0 #\│ +frame+)
             (grid-put metrics grid row right #\│ +frame+)))
  grid)

(defun tile-grid (metrics game &key (blank '()) (highlight '())
                &aux (grid (make-grid metrics)))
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

(defun grid-string (metrics grid top left)
  (with-output-to-string (out)
    (dotimes (row (metrics-rows metrics))
      (write-string (move-to (+ top row) left) out)
      (write-string +erase+ out)
      (dotimes (col (metrics-cols metrics))
        (let* ((cell (aref grid row col))
               (style (cdr cell))
               (previous (if (zerop col) nil (cdr (aref grid row (1- col))))))
          (unless (equal style previous)
            (write-string style out))
          (write-char (car cell) out)))
      (write-string +reset+ out))))

;;; 見出しとフッター

(defun footer-prefix (game &optional (compact nil))
  (cond ((game-dead game)
         (if compact "Game over" (format nil "Game over · score ~d" (game-score game))))
        ((game-won-p game)
         (if compact "2048!" "2048! · keep going"))
        (compact "hjkl")
        (t "hjkl/arrows")))

(defun footer (game cols)
  (let* ((undo (if (game-previous game) " · U undo" ""))
         (short-undo (if (game-previous game) " · U" ""))
         (full (concatenate 'string (footer-prefix game)
                            undo " · R restart · Q quit"))
         (compact (concatenate 'string (footer-prefix game t)
                               short-undo " · R · Q")))
    (if (<= (length full) cols) full compact)))

(defun layout (metrics rows cols)
  (values (max 1 (floor (- rows (metrics-rows metrics)) 2))
          (max 0 (floor (- cols (metrics-cols metrics)) 2))))

(defun render-grid (metrics grid game rows cols top left best)
  (let ((items '())
        (title "2 0 4 8")
        (score (format nil "Score: ~d" (game-score game))))
    (flet ((put (row col text style &optional clear)
             (push (list row col text style clear) items)))
      (put (1- top) 0 "" "" t)
      (put (1- top) left title +title+)
      (put (1- top) (- (+ left (metrics-cols metrics)) (length score)) score +frame+)
      (put top left (grid-string metrics grid top left) "")
      (let ((hints (footer game cols)))
        (put (+ top (metrics-rows metrics)) 0 hints +muted+ t)
        (when (plusp best)
          (let* ((best-text (format nil "Best: ~d" best))
                 (col (- cols (length best-text) 1)))
            (when (>= col (+ (length hints) 2))
              (put (+ top (metrics-rows metrics)) col best-text +muted+))))))
    (with-output-to-string (out)
      (dolist (item (nreverse items))
        (destructuring-bind (row col text style clear) item
          (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols))
            (write-string (move-to row col) out)
            (when clear (write-string +erase+ out))
            (write-string style out)
            (when (plusp (length text))
              (let ((limit (if (and (= row (1- rows))
                                    (>= (+ col (visible-length text)) cols))
                               (- cols col 1)
                               (- cols col))))
                (write-string (if (string= style "") text (clip text limit)) out)))
            (write-string +reset+ out)))))))

(defun render (game rows cols &key (best 0))
  (let ((metrics (choose-metrics rows cols)))
    (if (null metrics)
        (needs-room)
        (multiple-value-bind (top left) (layout metrics rows cols)
          (render-grid metrics (board-grid metrics game) game rows cols top left best)))))

(defun render-slide (game trace progress rows cols &key (best 0))
  (let ((metrics (choose-metrics rows cols)))
    (if (null metrics)
        (needs-room)
        (multiple-value-bind (top left) (layout metrics rows cols)
          (let* ((blank (remove-duplicates
                         (append (mapcar (lambda (move) (getf move :from)) trace)
                                 (mapcar (lambda (move) (getf move :to)) trace))
                         :test #'equal))
                 (grid (draw-borders metrics (tile-grid metrics game :blank blank))))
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
        (multiple-value-bind (top left) (layout metrics rows cols)
          (let ((highlight (mapcar (lambda (cell) (cons cell +flash+)) cells)))
            (render-grid metrics (board-grid metrics game :highlight highlight)
                         game rows cols top left best))))))

(provide "2048-view")
