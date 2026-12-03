(require "color" (merge-pathnames "color.lisp" *load-truename*))

(defpackage #:screen
  (:use #:cl)
  (:export
   #:+esc+ #:+reset+ #:+erase+
   #:move-to #:style
   #:make-grid #:grid-put #:grid-text #:grid-string
   #:layout))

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

(provide "screen")
