(defpackage #:snake-test
  (:use #:cl)
  (:export #:deftest #:ok #:ok= #:skip #:run-tests))

(in-package #:snake-test)

(defvar *checks* 0)
(defvar *failures* 0)
(defvar *skips* 0)
(defvar *tests* '())

(defmacro deftest (name &body body)
  `(progn
     (defun ,name () ,@body)
     (pushnew ',name *tests*)))

(defun ok (value control &rest args)
  (if value
      (incf *checks*)
      (progn
        (incf *failures*)
        (format t "    FAIL: ~?~%" control args))))

(defun ok= (expected actual &optional (label ""))
  (ok (equalp expected actual) "~a: expected ~s, got ~s" label expected actual))

(defun skip (control &rest args)
  (incf *skips*)
  (format t "    skip: ~?~%" control args))

(defun run-tests ()
  (dolist (test (reverse *tests*))
    (format t "~&~(~a~)~%" test)
    (handler-case (funcall test)
      (error (condition)
        (incf *failures*)
        (format t "    ERROR: ~a~%" condition))))
  (format t "~&~%~d checks, ~d failures, ~d skips~%" *checks* *failures* *skips*)
  (sb-ext:exit :code (if (zerop *failures*) 0 1)))

(provide "snake-test")
