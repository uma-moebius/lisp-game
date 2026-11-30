(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "2048-view" (merge-pathnames "2048-view.lisp" *load-truename*))
(require "term" (merge-pathnames "../lib/term.lisp" *load-truename*))

(defpackage "2048"
  (:use #:cl #:2048-core)
  (:export #:main))

(in-package "2048")

(declaim
 (ftype (function ((or null character symbol)) t) direction-of)
 (ftype (function (game fixnum fixnum fixnum) string) frame)
 (ftype (function ((or null character symbol) game) t) restart-p)
 (ftype (function ((or null character symbol)) boolean) quit-p undo-p)
 (ftype (function (term:terminal game generator) t) drive)
 (ftype (function (list) (values t boolean)) parse-args)
 (ftype (function () t) main))

(defun direction-of (key)
  (case key
    ((#\h #\H :left) :left)
    ((#\l #\L :right) :right)
    ((#\k #\K :up) :up)
    ((#\j #\J :down) :down)
    (t nil)))

(defun frame (game rows cols best)
  (2048-view:render game rows cols :best best))

(defun restart-p (key game)
  (or (eql key #\r)
      (eql key #\R)
      (and (game-dead game) (member key '(#\Space #\Return)))))

(defun quit-p (key)
  (or (eql key #\q) (eql key #\Q) (member key '(:quit :escape))))

(defun undo-p (key)
  (or (eql key #\u) (eql key #\U)))

(defun drive (tty game generate)
  (let ((rows 0)
        (cols 0)
        (best 0))
    (loop
      (setf best (max best (game-score game)))
      (multiple-value-bind (height width) (term:size)
        (when (or (/= height rows) (/= width cols))
          (setf rows height
                cols width)
          (term:present tty (frame game rows cols best))))
      (let ((key (term:read-key 100)))
        (cond ((null key))
              ((quit-p key) (return nil))
              ((restart-p key game)
               (setf game (new-game generate))
               (term:present tty (frame game rows cols best)))
              ((undo-p key)
               (multiple-value-bind (next undone) (undo game)
                 (when undone
                   (setf game next)
                   (term:present tty (frame game rows cols best)))))
              (t
               (let ((direction (direction-of key)))
                 (when direction
                   (multiple-value-bind (next moved) (move-game game direction generate)
                     (setf game next)
                     (when moved
                       (term:present tty (frame game rows cols best))))))))))))

(defun parse-args (args)
  (let ((seed nil))
    (loop while args
          for arg = (pop args)
          do (cond ((string= arg "--seed") (setf seed (parse-integer (pop args))))
                   (t (error "unknown option ~a" arg))))
    (values seed (not (null seed)))))

(defun main ()
  (handler-case
      (multiple-value-bind (seed seeded) (parse-args (rest sb-ext:*posix-argv*))
        (term:with-terminal (tty)
          (let ((generate (spawner (if seeded
                                       (sb-ext:seed-random-state seed)
                                       (make-random-state t)))))
            (drive tty (new-game generate) generate))))
    (error (condition)
      (format *error-output* "~a~%" condition)
      (sb-ext:exit :code 1)))
  (sb-ext:exit :code 0))

(provide "2048")
