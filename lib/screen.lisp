(require "color" (merge-pathnames "color.lisp" *load-truename*))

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
 (ftype (function (&key (:fg t) (:bg t) (:bold t) (:dim t) (:italic t) (:underline t))
                  string)
        style)
 (ftype (function (fixnum fixnum string) (simple-array t (* *))) make-grid)
 (ftype (function (fixnum fixnum fixnum fixnum) (values fixnum fixnum)) layout))

(defun move-to (row col)
  (format nil "~a[~d;~dH" +esc+ (1+ row) (1+ col)))

(defun ansi-16-code (index background-p)
  (if background-p
      (if (< index 8) (+ 40 index) (+ 100 (- index 8)))
      (if (< index 8) (+ 30 index) (+ 90 (- index 8)))))

(defun color-parameter (value background-p)
  (cond
    ((null value) nil)
    ((integerp value)
     (unless (<= 0 value 255)
       (error "color index out of range: ~d" value))
     (if (eq color:*depth* :16)
         (ansi-16-code (if (< value 16)
                           value
                           (color:nearest-16 (color:xterm-rgb value)))
                       background-p)
         (list (if background-p 48 38) 5 value)))
    ((color:rgb-p value)
     (ecase color:*depth*
       (:truecolor (list (if background-p 48 38) 2
                         (color:rgb-r value)
                         (color:rgb-g value)
                         (color:rgb-b value)))
       (:256 (list (if background-p 48 38) 5 (color:nearest-256 value)))
       (:16 (ansi-16-code (color:nearest-16 value) background-p))))
    (t (error "unknown color: ~s" value))))

(defun style (&key fg bg bold dim italic underline)
  (with-output-to-string (out)
    (format out "~a[0" +esc+)
    (when bold (write-string ";1" out))
    (when dim (write-string ";2" out))
    (when italic (write-string ";3" out))
    (when underline (write-string ";4" out))
    (dolist (parameter (list (color-parameter fg nil)
                             (color-parameter bg t)))
      (when parameter
        (if (listp parameter)
            (format out ";~{~d~^;~}" parameter)
            (format out ";~d" parameter))))
    (write-string "m" out)))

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
              (write-string (if (or (null style) (string= style ""))
                                +reset+
                                style)
                            out))
            (write-char (car cell) out)))
        (write-string +reset+ out)))))

(defun layout (rows cols height width)
  (values (max 0 (floor (- rows height) 2))
          (max 0 (floor (- cols width) 2))))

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
