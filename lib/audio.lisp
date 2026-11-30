(defpackage #:audio
  (:use #:cl)
  (:export #:audio #:open-audio #:close-audio #:play #:ready-p #:released #:with-audio))

(in-package #:audio)

(defparameter *shim*
  (merge-pathnames "audio-shim.dylib"
                   (make-pathname :name nil :type nil :defaults *load-truename*)))

(defstruct (audio (:constructor %make-audio (ready slots)))
  (ready nil :type boolean)
  (slots '() :type list))

(defun open-shim (directory)
  (ignore-errors
    (sb-alien:load-shared-object (namestring *shim*))
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "audio_open" (function sb-alien:int sb-alien:c-string))
     (namestring directory))))

(defun load-slot (name)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "audio_load" (function sb-alien:int sb-alien:c-string))
   name))

(defun play-slot (slot)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "audio_play" (function sb-alien:int sb-alien:int))
   slot))

(defun released ()
  (or (ignore-errors
        (sb-alien:alien-funcall
         (sb-alien:extern-alien "audio_released" (function sb-alien:int))))
      0))

(defun close-shim ()
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "audio_close" (function sb-alien:void)))
  (values))

(defun open-audio (directory names)
  (let ((opened (ignore-errors (and (= 1 (open-shim directory)) t)))
        (slots '()))
    (when opened
      (dolist (name names)
        (let ((slot (ignore-errors (load-slot name))))
          (when (and slot (>= slot 0))
            (push (cons name slot) slots)))))
    (%make-audio (not (null opened)) (nreverse slots))))

(defun close-audio (audio)
  (when (audio-ready audio)
    (ignore-errors (close-shim))
    (setf (audio-ready audio) nil
          (audio-slots audio) '()))
  (values))

(defun play (audio name)
  (when (audio-ready audio)
    (let ((slot (cdr (assoc name (audio-slots audio) :test #'string=))))
      (when slot
        (ignore-errors (play-slot slot)))))
  (values))

(defun ready-p (audio)
  (and (audio-ready audio) (not (null (audio-slots audio)))))

(defmacro with-audio ((var directory names &key (enabled t)) &body body)
  `(let ((,var (if ,enabled (open-audio ,directory ,names) (audio::%make-audio nil nil))))
     (unwind-protect (progn ,@body)
       (close-audio ,var))))
