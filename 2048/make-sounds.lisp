(require "synth" (merge-pathnames "../lib/synth.lisp" *load-truename*))

(defpackage #:2048-sounds
  (:use #:cl #:synth)
  (:export #:write-sounds))

(in-package #:2048-sounds)

(defparameter *merge-notes*
  '(261.63 293.66 329.63 392.00 440.00 523.25 587.33 659.25 783.99 880.00 1046.50))

(defun bell (frequency milliseconds &key (volume 0.16d0) (decay 12.0d0))
  (tone frequency milliseconds
        :volume volume
        :attack 4.0d0
        :decay decay
        :release 14.0d0
        :harmonics '((1 1.0) (2 0.20) (3 0.05))))

(defun cues ()
  (append
   (list (cons "tick"
               (tone 1300 18
                     :volume 0.035d0
                     :attack 2.0d0
                     :decay 90.0d0
                     :release 5.0d0
                     :harmonics '((1 1.0) (2 0.10)))))
   (loop for frequency in *merge-notes*
         for index from 0
         collect (cons (format nil "merge-~d" index)
                       (bell frequency 120 :volume 0.16d0 :decay 14.0d0)))
   (list (cons "over"
               (notes (bell 392.00 120 :volume 0.14d0 :decay 8.0d0)
                      (bell 311.13 140 :volume 0.14d0 :decay 8.0d0)
                      (bell 261.63 180 :volume 0.14d0 :decay 7.0d0)
                      (bell 196.00 260 :volume 0.14d0 :decay 5.0d0)))
         (cons "win"
               (notes (bell 523.25 100 :volume 0.15d0 :decay 12.0d0)
                      (bell 659.25 100 :volume 0.15d0 :decay 12.0d0)
                      (bell 783.99 100 :volume 0.15d0 :decay 12.0d0)
                      (bell 1046.50 360 :volume 0.15d0 :decay 6.0d0))))))

(defun write-sounds (directory)
  (write-cues directory (cues)))

(write-sounds (make-pathname :name nil :type nil :defaults *load-truename*))
