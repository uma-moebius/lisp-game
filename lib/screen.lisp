(defpackage #:screen
  (:use #:cl)
  (:export
   #:+esc+ #:+reset+ #:+erase+
   #:move-to #:visible-length #:clip #:style
   #:make-grid #:grid-put #:grid-text #:grid-string
   #:frame-top #:frame-bottom
   #:layout #:compose))

(in-package #:screen)

(defparameter +esc+ (string #\Escape))
(defparameter +reset+ (concatenate 'string +esc+ "[0m"))
(defparameter +erase+ (concatenate 'string +esc+ "[K"))

(declaim
 (ftype (function (fixnum fixnum) string) move-to)
 (ftype (function (string) fixnum) visible-length)
 (ftype (function (string fixnum) string) clip)
 (ftype (function (&key (:fg t) (:bg t) (:bold t)) string) style)
 (ftype (function (fixnum fixnum string) (simple-array t (* *))) make-grid)
 (ftype (function (fixnum fixnum fixnum fixnum) (values fixnum fixnum)) layout))

(defun move-to (row col)
  (format nil "~a[~d;~dH" +esc+ (1+ row) (1+ col)))

(defun style (&key fg bg bold)
  (with-output-to-string (out)
    (format out "~a[0" +esc+)
    (when bold (write-string ";1" out))
    (when fg (format out ";38;5;~d" fg))
    (when bg (format out ";48;5;~d" bg))
    (write-string "m" out)))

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

(defun make-grid (rows cols style)
  (let ((grid (make-array (list rows cols))))
    (dotimes (row rows)
      (dotimes (col cols)
        (setf (aref grid row col) (cons #\Space style))))
    grid))

(defun grid-dimensions (grid)
  (values (array-dimension grid 0) (array-dimension grid 1)))

(defun grid-put (grid row col character style)
  (multiple-value-bind (rows cols) (grid-dimensions grid)
    (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols))
      (setf (aref grid row col) (cons character style)))))

(defun grid-text (grid row col text style)
  (loop for index below (length text)
        do (grid-put grid row (+ col index) (char text index) style)))

(defun grid-string (grid top left)
  (multiple-value-bind (rows cols) (grid-dimensions grid)
    (with-output-to-string (out)
      (dotimes (row rows)
        (write-string (move-to (+ top row) left) out)
        (write-string +erase+ out)
        (dotimes (col cols)
          (let* ((cell (aref grid row col))
                 (style (cdr cell))
                 (previous (if (zerop col) nil (cdr (aref grid row (1- col))))))
            (unless (equal style previous)
              (write-string style out))
            (write-char (car cell) out)))
        (write-string +reset+ out)))))

(defun dashes (count)
  (make-string (max 0 count) :initial-element #\─))

(defun frame-top (width title label)
  (let* ((inner (- width 2))
         (left (if title (concatenate 'string "─ " title " ") ""))
         (right (if label (concatenate 'string " " label " ─") "─"))
         (fill (- inner (length left) (length right))))
    (cond ((>= fill 1)
           (values (concatenate 'string "╭" left (dashes fill) right "╮")
                   (if title 3 nil)))
          ((and label (>= (- inner (length right)) 1))
           (values (concatenate 'string "╭"
                                (dashes (- inner (length right)))
                                right "╮")
                   nil))
          (t
           (values (concatenate 'string "╭" (dashes inner) "╮") nil)))))

(defun frame-bottom (width label)
  (let* ((inner (- width 2))
         (right (if label (concatenate 'string " " label " ─") "─"))
         (fill (- inner (length right))))
    (if (and label (>= fill 1))
        (concatenate 'string "╰" (dashes fill) right "╯")
        (concatenate 'string "╰" (dashes inner) "╯"))))

(defun layout (rows cols height width)
  (values (max 0 (floor (- rows height) 2))
          (max 0 (floor (- cols width) 2))))

(defun item-limit (rows cols row col text)
  (if (and (= row (1- rows))
           (>= (+ col (visible-length text)) cols))
      (- cols col 1)
      (- cols col)))

(defun compose (rows cols items)
  (with-output-to-string (out)
    (dolist (item items)
      (let ((row (getf item :row))
            (col (getf item :col))
            (text (getf item :text))
            (style (or (getf item :style) ""))
            (clear (getf item :clear))
            (raw (getf item :raw)))
        (if raw
            (write-string text out)
            (when (and (<= 0 row) (< row rows) (<= 0 col) (< col cols))
              (write-string (move-to row col) out)
              (when clear (write-string +erase+ out))
              (write-string style out)
              (when (plusp (length text))
                (write-string (clip text (item-limit rows cols row col text)) out))
              (write-string +reset+ out)))))))

(provide "screen")
