(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "snake-sound" (merge-pathnames "snake-sound.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:snake-sound/test
  (:use #:cl #:snake-core #:snake-sound #:test-kit))

(in-package #:snake-sound/test)

(defparameter *durations*
  '((:eat . 0.095) (:die . 0.55) (:clear . 0.40)))

(defun seconds ()
  (coerce (/ (get-internal-real-time) internal-time-units-per-second) 'double-float))

(defun released ()
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "snake_audio_released" (function sb-alien:int))))

(deftest a-missing-shim-is-silent
  (let ((sfx (open-sfx #p"/nonexistent/")))
    (ok (not (sfx-available sfx)) "unavailable without files")
    (sfx-play sfx :eat)
    (sfx-set sfx t)
    (ok (not (sfx-available sfx)) "still unavailable")
    (sfx-close sfx)))

(deftest every-cue-reaches-the-output
  (let ((sfx (open-sfx)))
    (if (not (sfx-available sfx))
        (skip "audio shim not built")
        (progn
          (dolist (entry *durations*)
            (let* ((cue (car entry))
                   (wanted (cdr entry))
                   (before (released))
                   (start (seconds))
                   (deadline (+ start 2.0)))
              (sfx-play sfx cue)
              (loop while (and (<= (released) before) (< (seconds) deadline))
                    do (sleep 0.002))
              (ok (> (released) before) "~a never returned its buffer" cue)
              (let ((elapsed (- (seconds) start)))
                (ok (>= elapsed (* 0.6 wanted))
                    "~a played for only ~,3fs of ~,3fs" cue elapsed wanted))))
          (sfx-close sfx)))))

(deftest enabling-twice-keeps-one-queue
  (let ((sfx (open-sfx)))
    (if (not (sfx-available sfx))
        (skip "audio shim not built")
        (progn
          (sfx-set sfx t)
          (ok (sfx-available sfx) "still available")
          (let ((before (released)))
            (sfx-play sfx :eat)
            (loop while (<= (released) before) do (sleep 0.002))
            (ok (> (released) before) "plays after a repeated enable"))
          (sfx-close sfx)))))

(deftest closing-twice-is-safe
  (let ((sfx (open-sfx)))
    (sfx-close sfx)
    (sfx-close sfx)
    (sfx-play sfx :eat)
    (ok (not (sfx-available sfx)) "closed")))