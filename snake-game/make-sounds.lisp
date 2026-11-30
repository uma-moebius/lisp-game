(defpackage #:snake-sounds
  (:use #:cl)
  (:export #:write-cues))

(in-package #:snake-sounds)

(defparameter *rate* 22050)
(defparameter *volume* 0.45d0)

(defparameter *cues*
  '(("eat" (880 45) (1320 50))
    ("die" (392 90) (311 90) (233 90) (155 120) (98 160))
    ("clear" (523 70) (659 70) (784 70) (1047 140))))

(declaim
 (ftype (function (fixnum fixnum) (simple-array (signed-byte 16) (*))) tone)
 (ftype (function (t unsigned-byte unsigned-byte) t) write-le)
 (ftype (function (t (simple-array (signed-byte 16) (*))) t) write-wav)
 (ftype (function (t) t) write-cues))

(defun fixnum-time (milliseconds)
  (floor (* *rate* milliseconds) 1000))

(defun tone (frequency milliseconds)
  (let* ((frames (max 1 (fixnum-time milliseconds)))
         (attack (max 1 (fixnum-time 2)))
         (samples (make-array frames :element-type '(signed-byte 16)))
         (phase 0.0d0))
    (dotimes (index frames)
      (setf phase (mod (+ phase (coerce (/ frequency *rate*) 'double-float)) 1.0d0))
      (let ((envelope (* (min 1.0d0 (coerce (/ index attack) 'double-float))
                         (- 1.0d0 (coerce (/ index frames) 'double-float))))
            (square (if (< phase 0.5d0) 1.0d0 -1.0d0)))
        (setf (aref samples index)
              (truncate (* *volume* envelope square 32767)))))
    samples))

(defun write-le (stream value bytes)
  (dotimes (index bytes)
    (write-byte (ldb (byte 8 (* 8 index)) value) stream)))

(defun write-ascii (stream text)
  (map nil (lambda (character) (write-byte (char-code character) stream)) text))

(defun write-wav (path samples)
  (let ((data-size (* 2 (length samples))))
    (with-open-file (stream path :direction :output
                                 :element-type '(unsigned-byte 8)
                                 :if-exists :supersede)
      (write-ascii stream "RIFF")
      (write-le stream (+ 36 data-size) 4)
      (write-ascii stream "WAVEfmt ")
      (write-le stream 16 4)
      (write-le stream 1 2)
      (write-le stream 1 2)
      (write-le stream *rate* 4)
      (write-le stream (* *rate* 2) 4)
      (write-le stream 2 2)
      (write-le stream 16 2)
      (write-ascii stream "data")
      (write-le stream data-size 4)
      (loop for sample across samples
            do (write-le stream (logand sample #xffff) 2)))
    data-size))

(defun write-cues (directory)
  (ensure-directories-exist (merge-pathnames "cues" directory))
  (dolist (cue *cues*)
    (let* ((name (first cue))
           (notes (rest cue))
           (samples (apply #'concatenate '(simple-array (signed-byte 16) (*))
                           (mapcar (lambda (note) (tone (first note) (second note))) notes)))
           (path (merge-pathnames (concatenate 'string name ".wav") directory)))
      (format t "~a  ~d bytes~%" path (write-wav path samples)))))

(write-cues (merge-pathnames "sounds/"
                             (make-pathname :name nil :type nil
                                            :defaults *load-truename*)))
