(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "snake-session" (merge-pathnames "snake-session.lisp" *load-truename*))
(require "snake-view" (merge-pathnames "snake-view.lisp" *load-truename*))
(require "snake-term" (merge-pathnames "snake-term.lisp" *load-truename*))
(require "snake-sound" (merge-pathnames "snake-sound.lisp" *load-truename*))

(defpackage #:snake
  (:use #:cl #:snake-core)
  (:export #:main))

(in-package #:snake)

(declaim
 (ftype (function () double-float) now)
 (ftype (function (snake-session:session fixnum fixnum) string) render-frame)
 (ftype (function (snake-term:terminal snake-sound:sfx snake-session:session) t) drive)
 (ftype (function (t t boolean) t) run)
 (ftype (function (list) (values fixnum fixnum t boolean)) parse-args)
 (ftype (function () t) main))

(defun now ()
  (coerce (/ (get-internal-real-time) internal-time-units-per-second) 'double-float))

(defun render-frame (session rows cols)
  (snake-view:render (snake-session:session-game session)
                     rows cols
                     (snake-session:session-paused session)
                     (snake-session:session-muted session)))

(defun drive (tty sound session)
  (loop
    (multiple-value-bind (rows cols) (snake-term:size)
      (multiple-value-bind (next cues)
          (snake-session:step-session session (snake-term:read-key 16) rows cols (now))
        (setf session next)
        (snake-sound:sfx-set sound (not (snake-session:session-muted session)))
        (map nil (lambda (cue) (snake-sound:sfx-play sound cue)) cues)
        (when (snake-session:session-done-p session)
          (return nil))
        (snake-term:present tty (render-frame session rows cols))))))

(defun run (board seed muted)
  (snake-term:with-terminal (tty)
    (let ((sound (snake-sound:open-sfx)))
      (unwind-protect
           (multiple-value-bind (rows cols) (snake-term:size)
             (drive tty sound
                    (snake-session:start-session
                     :board board
                     :rng (if seed (sb-ext:seed-random-state seed) (make-random-state t))
                     :muted muted
                     :rows rows
                     :cols cols
                     :now (now))))
        (snake-sound:sfx-close sound)))))

(defun parse-args (args)
  (let ((width 0) (height 0) (seed nil) (muted nil))
    (loop while args
          for arg = (pop args)
          do (cond ((string= arg "--mute") (setf muted t))
                   ((string= arg "-W") (setf width (parse-integer (pop args))))
                   ((string= arg "-H") (setf height (parse-integer (pop args))))
                   ((string= arg "--seed") (setf seed (parse-integer (pop args))))
                   (t (error "unknown option ~a" arg))))
    (values width height seed muted)))

(defun main ()
  (handler-case
      (multiple-value-bind (width height seed muted) (parse-args (rest sb-ext:*posix-argv*))
        (when (< width 0) (error "width cannot be negative"))
        (when (< height 0) (error "height cannot be negative"))
        (let ((board (cond ((and (plusp width) (plusp height))
                            (make-board :width width :height height))
                           ((or (plusp width) (plusp height))
                            (error "give both -W and -H, or neither")))))
          (run board seed muted)
          (sb-ext:exit :code 0)))
    (error (condition)
      (format *error-output* "~a~%" condition)
      (sb-ext:exit :code 1))))

(provide "snake")
