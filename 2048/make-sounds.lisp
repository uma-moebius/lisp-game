(defpackage #:2048-sounds
  (:use #:cl)
  (:export #:write-sounds))

(in-package #:2048-sounds)

(defparameter *rate* 22050)

(defparameter *merge-notes*
  '(261.63 293.66 329.63 392.00 440.00 523.25 587.33 659.25 783.99 880.00 1046.50))

(defun frames (milliseconds)
  (max 1 (floor (* *rate* milliseconds) 1000)))

(defun tone (frequency milliseconds &key (volume 0.32d0) (decay 20.0d0)
                                       (attack 3.0d0)
                                       (harmonics '((1 1.0) (2 0.30) (3 0.10))))
  (let* ((count (frames milliseconds))
         (attack-frames (max 1 (frames attack)))
         (samples (make-array count :element-type '(signed-byte 16)))
         (omega (* 2.0d0 pi (coerce frequency 'double-float))))
    (dotimes (index count)
      (let* ((time (/ (coerce index 'double-float) *rate*))
             (envelope (* (min 1.0d0 (/ (coerce index 'double-float) attack-frames))
                          (exp (- (* decay time)))))
             (wave (loop for (multiple amplitude) in harmonics
                         sum (* amplitude (sin (* multiple omega time))))))
        (setf (aref samples index)
              (max -32767 (min 32767 (truncate (* 32767.0d0 volume envelope wave)))))))
    samples))

(defun notes (&rest pairs)
  (apply #'concatenate '(simple-array (signed-byte 16) (*))
         (mapcar (lambda (pair) (apply #'tone pair)) pairs)))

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

(defun cues ()
  (append
   (list (cons "tick" (tone 1900 22 :volume 0.11d0 :decay 130.0d0
                                   :harmonics '((1 1.0) (2 0.4)))))
   (loop for frequency in *merge-notes*
         for index from 0
         collect (cons (format nil "merge-~d" index)
                       (tone frequency 110 :volume 0.30d0 :decay 22.0d0)))
   (list (cons "over" (notes '(392.00 130 :decay 9.0d0 :volume 0.30d0)
                             '(311.13 130 :decay 9.0d0 :volume 0.30d0)
                             '(261.63 160 :decay 8.0d0 :volume 0.30d0)
                             '(196.00 300 :decay 6.0d0 :volume 0.30d0)))
         (cons "win" (notes '(523.25 90 :decay 14.0d0 :volume 0.28d0)
                            '(659.25 90 :decay 14.0d0 :volume 0.28d0)
                            '(783.99 90 :decay 14.0d0 :volume 0.28d0)
                            '(1046.50 420 :decay 5.0d0 :volume 0.28d0))))))

(defun write-sounds (directory)
  (ensure-directories-exist (merge-pathnames "sounds/" directory))
  (let ((total 0))
    (dolist (cue (cues))
      (let ((path (merge-pathnames (concatenate 'string "sounds/" (car cue) ".wav")
                                   directory)))
        (incf total (write-wav path (cdr cue)))))
    (format t "~d bytes in ~a~%" total (merge-pathnames "sounds/" directory))))

(write-sounds (make-pathname :name nil :type nil :defaults *load-truename*))
