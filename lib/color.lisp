(defpackage #:color
  (:use #:cl)
  (:export
   #:rgb #:rgb-p #:rgb-r #:rgb-g #:rgb-b
   #:mix #:luminance #:contrast
   #:depth #:*depth* #:with-depth
   #:xterm-rgb #:nearest-256 #:nearest-16))

(in-package #:color)

(deftype depth () '(member :truecolor :256 :16))

(defvar *depth* :truecolor)

(defstruct (rgb (:constructor rgb (r g b)))
  (r 0 :type (unsigned-byte 8))
  (g 0 :type (unsigned-byte 8))
  (b 0 :type (unsigned-byte 8)))

(defmacro with-depth (depth &body body)
  `(let ((*depth* ,depth))
     ,@body))

(defparameter +ansi-16+
  (vector
   (rgb 0 0 0)
   (rgb 128 0 0)
   (rgb 0 128 0)
   (rgb 128 128 0)
   (rgb 0 0 128)
   (rgb 128 0 128)
   (rgb 0 128 128)
   (rgb 192 192 192)
   (rgb 128 128 128)
   (rgb 255 0 0)
   (rgb 0 255 0)
   (rgb 255 255 0)
   (rgb 0 0 255)
   (rgb 255 0 255)
   (rgb 0 255 255)
   (rgb 255 255 255)))

(defparameter +cube-levels+ #(0 95 135 175 215 255))

(defun clamp (value low high)
  (max low (min high value)))

(defun mix (a b weight)
  (let ((weight (coerce weight 'double-float)))
    (flet ((channel (x y)
             (round (+ (* x (- 1.0d0 weight))
                       (* y weight)))))
      (rgb (clamp (channel (rgb-r a) (rgb-r b)) 0 255)
           (clamp (channel (rgb-g a) (rgb-g b)) 0 255)
           (clamp (channel (rgb-b a) (rgb-b b)) 0 255)))))

(defun linear-channel (value)
  (let ((value (/ value 255.0d0)))
    (if (<= value 0.04045d0)
        (/ value 12.92d0)
        (expt (/ (+ value 0.055d0) 1.055d0) 2.4d0))))

(defun luminance (color)
  (+ (* 0.2126d0 (linear-channel (rgb-r color)))
     (* 0.7152d0 (linear-channel (rgb-g color)))
     (* 0.0722d0 (linear-channel (rgb-b color)))))

(defun contrast (background)
  (if (> (luminance background) 0.45d0)
      (rgb 0 0 0)
      (rgb 255 255 255)))

(defun xterm-rgb (index)
  (cond
    ((< index 16)
     (aref +ansi-16+ index))
    ((< index 232)
     (let* ((offset (- index 16))
            (red (aref +cube-levels+ (floor offset 36)))
            (green (aref +cube-levels+ (floor (mod offset 36) 6)))
            (blue (aref +cube-levels+ (mod offset 6))))
       (rgb red green blue)))
    (t
     (let ((value (+ 8 (* 10 (- index 232)))))
       (rgb value value value)))))

(defun distance (a b)
  (let ((dr (- (rgb-r a) (rgb-r b)))
        (dg (- (rgb-g a) (rgb-g b)))
        (db (- (rgb-b a) (rgb-b b))))
    (+ (* dr dr) (* dg dg) (* db db))))

(defvar *nearest-256-table* (make-hash-table :test #'equal))
(defvar *nearest-16-table* (make-hash-table :test #'equal))

(defun color-key (color)
  (list (rgb-r color) (rgb-g color) (rgb-b color)))

(defun nearest-256 (color)
  (let ((key (color-key color)))
    (or (gethash key *nearest-256-table*)
        (setf (gethash key *nearest-256-table*)
              (loop for index below 256
                    for candidate = (xterm-rgb index)
                    for distance = (distance color candidate)
                    with best = 0
                    with best-distance = most-positive-fixnum
                    do (when (< distance best-distance)
                         (setf best index
                               best-distance distance))
                    finally (return best))))))

(defun nearest-16 (color)
  (let ((key (color-key color)))
    (or (gethash key *nearest-16-table*)
        (setf (gethash key *nearest-16-table*)
              (loop for index below 16
                    for distance = (distance color (aref +ansi-16+ index))
                    with best = 0
                    with best-distance = most-positive-fixnum
                    do (when (< distance best-distance)
                         (setf best index
                               best-distance distance))
                    finally (return best))))))

(provide "color")
