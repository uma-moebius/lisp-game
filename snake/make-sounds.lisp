(require "synth" (merge-pathnames "../lib/synth.lisp" *load-truename*))

(defpackage #:snake-sounds
  (:use #:cl #:synth)
  (:export #:write-cues))

(in-package #:snake-sounds)

(defun pluck (frequency milliseconds &key (volume 0.16d0) (decay 16.0d0))
  (tone frequency milliseconds
        :volume volume
        :attack 3.0d0
        :decay decay
        :release 8.0d0
        :harmonics '((1 1.0) (2 0.20) (3 0.04))))

(defun cues ()
  (list (cons "eat"
              (notes (pluck 659.25 40 :volume 0.16d0 :decay 18.0d0)
                     (pluck 880.00 55 :volume 0.16d0 :decay 16.0d0)))
        (cons "die"
              (notes (pluck 220.00 150 :volume 0.15d0 :decay 6.0d0)
                     (pluck 174.61 170 :volume 0.15d0 :decay 6.0d0)
                     (pluck 146.83 240 :volume 0.15d0 :decay 5.0d0)))
        (cons "clear"
              (notes (pluck 523.25 80 :volume 0.15d0 :decay 14.0d0)
                     (pluck 659.25 80 :volume 0.15d0 :decay 14.0d0)
                     (pluck 783.99 80 :volume 0.15d0 :decay 14.0d0)
                     (pluck 1046.50 220 :volume 0.15d0 :decay 8.0d0)))))

(write-cues (make-pathname :name nil :type nil :defaults *load-truename*) (cues))
