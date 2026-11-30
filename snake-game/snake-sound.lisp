(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))

(defpackage #:snake-sound
  (:use #:cl #:snake-core)
  (:export #:sfx #:sfx-p #:sfx-available #:sfx-directory #:with-sfx #:open-sfx #:sfx-set #:sfx-play #:sfx-close))

(in-package #:snake-sound)

(defparameter *here* (make-pathname :name nil :type nil :defaults *load-truename*))

(defparameter *shim* (merge-pathnames "audio-shim.dylib" *here*))

(defparameter *sounds* (merge-pathnames "sounds/" *here*))

(defstruct (sfx (:constructor make-sfx (available directory)))
  (available nil :type boolean)
  directory)

(declaim
 (ftype (function (t) fixnum) cue-index)
 (ftype (function (t) boolean) shim-open)
 (ftype (function () (values)) shim-close)
 (ftype (function (sfx boolean) (values)) sfx-set)
 (ftype (function (sfx t) (values)) sfx-play)
 (ftype (function (&optional t) sfx) open-sfx)
 (ftype (function (sfx) (values)) sfx-close))

(defmacro call-shim (name type &rest arguments)
  `(handler-case (sb-alien:alien-funcall (sb-alien:extern-alien ,name ,type) ,@arguments)
     (error () nil)))

(defun cue-index (cue)
  (ecase cue
    (:eat 0)
    (:die 1)
    (:clear 2)))

(defun shim-open (directory)
  (and (ignore-errors (sb-alien:load-shared-object (namestring *shim*)))
       (= 1 (or (call-shim "snake_audio_open"
                           (function sb-alien:int sb-alien:c-string)
                           (namestring directory))
                0))))

(defun shim-close ()
  (call-shim "snake_audio_close" (function sb-alien:void))
  (values))

(defun sfx-set (sfx enabled)
  (cond (enabled
         (unless (sfx-available sfx)
           (setf (sfx-available sfx) (shim-open (sfx-directory sfx)))))
        ((sfx-available sfx)
         (shim-close)
         (setf (sfx-available sfx) nil)))
  (values))

(defun sfx-play (sfx cue)
  (when (sfx-available sfx)
    (unless (eql 0 (call-shim "snake_audio_play"
                              (function sb-alien:int sb-alien:int)
                              (cue-index cue)))
      (setf (sfx-available sfx) nil)))
  (values))

(defun open-sfx (&optional (directory *sounds*))
  (let ((sfx (make-sfx nil directory)))
    (sfx-set sfx t)
    sfx))

(defun sfx-close (sfx)
  (sfx-set sfx nil))

(defmacro with-sfx ((var) &body body)
  `(let ((,var (open-sfx)))
     (unwind-protect (progn ,@body)
       (sfx-close ,var))))

(provide "snake-sound")
