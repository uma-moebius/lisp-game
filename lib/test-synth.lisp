(require "synth" (merge-pathnames "synth.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "test-kit.lisp" *load-truename*))

(defpackage #:synth/test
  (:use #:cl #:test-kit))

(in-package #:synth/test)

(defun peak (samples)
  (loop for sample across samples maximize (abs sample)))

(deftest tone-is-soft
  (let ((samples (synth:tone 440 100 :volume 0.16d0)))
    (ok (= (synth:frames 100) (length samples)) "length")
    (ok (plusp (peak samples)) "audible")
    (ok (< (peak samples) (round (* 32767 0.25d0))) "soft")))

(deftest notes-concatenate
  (let ((samples (synth:notes (synth:tone 440 10)
                              (synth:tone 660 20))))
    (ok (= (+ (synth:frames 10) (synth:frames 20)) (length samples))
        "length")))

(deftest mix-keeps-headroom
  (let* ((samples (synth:mix (synth:tone 440 50 :volume 0.9d0)
                             (synth:tone 660 50 :volume 0.9d0)))
         (maximum (peak samples)))
    (ok (<= maximum (round (* 32767 0.92d0))) "headroom")))

(test-kit:run-tests)
