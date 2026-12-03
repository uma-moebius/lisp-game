(defpackage #:synth
  (:use #:cl)
  (:export #:*rate* #:frames #:tone #:notes #:mix #:normalize
           #:write-wav #:write-cues))

(in-package #:synth)

(defparameter *rate* 22050)

(defun frames (milliseconds)
  (max 1 (floor (* *rate* milliseconds) 1000)))

(defun tone (frequency milliseconds &key (volume 0.16d0)
                                       (attack 4.0d0)
                                       (decay 12.0d0)
                                       (release 10.0d0)
                                       (harmonics '((1 1.0) (2 0.18))))
  (let* ((count (frames milliseconds))
         (attack-frames (max 1 (frames attack)))
         (release-frames (max 1 (frames release)))
         (samples (make-array count :element-type '(signed-byte 16)))
         (omega (* 2.0d0 pi (coerce frequency 'double-float))))
    (dotimes (index count)
      (let* ((time (/ (coerce index 'double-float) *rate*))
             (remaining (- count index))
             (attack-envelope
               (min 1.0d0 (/ (coerce index 'double-float) attack-frames)))
             (release-envelope
               (min 1.0d0 (/ (coerce remaining 'double-float) release-frames)))
             (decay-envelope
               (exp (- (* (coerce decay 'double-float) time))))
             (envelope (* attack-envelope release-envelope decay-envelope))
             (wave (loop for (multiple amplitude) in harmonics
                         sum (* (coerce amplitude 'double-float)
                                (sin (* (coerce multiple 'double-float)
                                        omega time))))))
        (setf (aref samples index)
              (max -32767
                   (min 32767
                        (round (* 32767.0d0 volume envelope wave)))))))
    samples))

(defun notes (&rest tracks)
  (apply #'concatenate '(simple-array (signed-byte 16) (*)) tracks))

(defun normalize (samples &key (peak 0.92d0))
  (let ((maximum (loop for sample across samples maximize (abs sample))))
    (if (zerop maximum)
        samples
        (let* ((scale (/ (* peak 32767.0d0) maximum))
               (out (make-array (length samples)
                                :element-type '(signed-byte 16))))
          (loop for index below (length samples)
                do (setf (aref out index)
                         (max -32767
                              (min 32767
                                   (round (* (aref samples index) scale))))))
          out))))

(defun mix (&rest tracks)
  (let* ((length (reduce #'max tracks :key #'length))
         (samples (make-array length :initial-element 0)))
    (dolist (track tracks)
      (loop for index below (length track)
            do (incf (aref samples index) (aref track index))))
    (normalize samples)))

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

(defun write-cues (directory cues)
  (ensure-directories-exist (merge-pathnames "sounds/" directory))
  (let ((total 0))
    (dolist (cue cues)
      (let ((path (merge-pathnames (concatenate 'string "sounds/" (car cue) ".wav")
                                   directory)))
        (incf total (write-wav path (cdr cue)))))
    (format t "~d bytes in ~a~%" total (merge-pathnames "sounds/" directory))))

(provide "synth")
