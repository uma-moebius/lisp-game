(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "audio" (merge-pathnames "../lib/audio.lisp" *load-truename*))

(defpackage #:snake-sound
  (:use #:cl #:snake-core)
  (:export #:sfx #:sfx-p #:sfx-available #:sfx-directory #:with-sfx
           #:open-sfx #:sfx-set #:sfx-play #:sfx-close))

(in-package #:snake-sound)

(defparameter *sounds*
  (merge-pathnames "sounds/" (make-pathname :name nil :type nil :defaults *load-truename*)))

(defparameter +names+ '("eat.wav" "die.wav" "clear.wav"))

(defstruct (sfx (:constructor %make-sfx (player directory)))
  (player nil)
  (directory *sounds*))

(defun cue-name (cue)
  (ecase cue
    (:eat "eat.wav")
    (:die "die.wav")
    (:clear "clear.wav")))

(defun sfx-available (sfx)
  (let ((player (sfx-player sfx)))
    (and player (audio:ready-p player))))

(defun sfx-set (sfx enabled)
  (cond (enabled
         (unless (sfx-player sfx)
           (setf (sfx-player sfx)
                 (audio:open-audio (sfx-directory sfx) +names+))))
        ((sfx-player sfx)
         (audio:close-audio (sfx-player sfx))
         (setf (sfx-player sfx) nil)))
  (values))

(defun sfx-play (sfx cue)
  (when (sfx-available sfx)
    (audio:play (sfx-player sfx) (cue-name cue)))
  (values))

(defun open-sfx (&optional (directory *sounds*))
  (let ((sfx (%make-sfx nil directory)))
    (sfx-set sfx t)
    sfx))

(defun sfx-close (sfx)
  (sfx-set sfx nil))

(defmacro with-sfx ((var) &body body)
  `(let ((,var (open-sfx)))
     (unwind-protect (progn ,@body)
       (sfx-close ,var))))

(provide "snake-sound")
