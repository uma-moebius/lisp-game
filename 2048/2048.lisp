(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "2048-view" (merge-pathnames "2048-view.lisp" *load-truename*))
(require "term" (merge-pathnames "../lib/term.lisp" *load-truename*))

(defpackage "2048"
  (:use #:cl #:2048-core)
  (:export #:main))

(in-package "2048")

(declaim
 (ftype (function ((or null character symbol)) t) direction-of)
 (ftype (function (game fixnum fixnum) string) frame)
 (ftype (function (term:terminal game generator) t) drive)
 (ftype (function () t) main))

(defun direction-of (key)
  (case key
    ((#\h :left) :left)
    ((#\l :right) :right)
    ((#\k :up) :up)
    ((#\j :down) :down)
    (t nil)))

(defun frame (game rows cols)
  (2048-view:render game rows cols))

(defun restart-p (key)
  (eql key #\r))

(defun quit-p (key)
  (or (eql key #\q) (member key '(:quit :escape))))

(defun drive (tty game generate)
  (let ((rows 0)
        (cols 0))
    (loop
      (multiple-value-bind (height width) (term:size)
        (when (or (/= height rows) (/= width cols))
          (setf rows height
                cols width)
          (term:present tty (frame game rows cols))))
      (let ((key (term:read-key 100)))
        (cond ((null key))
              ((quit-p key) (return nil))
              ((restart-p key)
               (setf game (new-game generate))
               (term:present tty (frame game rows cols)))
              (t
               (let ((direction (direction-of key)))
                 (when direction
                   (multiple-value-bind (next moved) (move-game game direction generate)
                     (setf game next)
                     (when moved
                       (term:present tty (frame game rows cols))))))))))))

(defun main ()
  (handler-case
      (term:with-terminal (tty)
        (let ((generate (spawner (make-random-state t))))
          (drive tty (new-game generate) generate)))
    (error (condition)
      (format *error-output* "~a~%" condition)
      (sb-ext:exit :code 1)))
  (sb-ext:exit :code 0))

(provide "2048")
