(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "snake-session" (merge-pathnames "snake-session.lisp" *load-truename*))
(require "snake-view" (merge-pathnames "snake-view.lisp" *load-truename*))
(require "color" (merge-pathnames "../lib/color.lisp" *load-truename*))
(require "theme" (merge-pathnames "../lib/theme.lisp" *load-truename*))
(require "term" (merge-pathnames "../lib/term.lisp" *load-truename*))
(require "snake-sound" (merge-pathnames "snake-sound.lisp" *load-truename*))

(defpackage #:snake
  (:use #:cl #:snake-core)
  (:export #:main))

(in-package #:snake)

(declaim
 (ftype (function () double-float) now)
 (ftype (function (snake-session:session fixnum fixnum real double-float) string)
        render-frame)
 (ftype (function (term:terminal snake-sound:sfx snake-session:session double-float)
                  snake-session:session)
        drive)
 (ftype (function (t t boolean) snake-session:session) run)
 (ftype (function (list) (values fixnum fixnum t boolean)) parse-args)
 (ftype (function () t) main))

(defun now ()
  (coerce (/ (get-internal-real-time) internal-time-units-per-second) 'double-float))

(defun render-frame (session rows cols time aspect)
  (snake-view:render (snake-session:session-game session)
                     rows cols
                     (snake-session:session-paused session)
                     (snake-session:session-muted session)
                     :time time
                     :aspect aspect))

(defun drive (tty sound session aspect)
  (let ((last-rows 0)
        (last-cols 0))
    (loop
      (multiple-value-bind (rows cols) (term:size)
        (when (or (/= rows last-rows) (/= cols last-cols))
          (setf last-rows rows
                last-cols cols
                aspect (term:cell-aspect)))
        (let ((time (now)))
          (multiple-value-bind (next cues)
              (snake-session:step-session session (term:read-key 16) rows cols time
                                          :aspect aspect)
            (setf session next)
            (snake-sound:sfx-set sound (not (snake-session:session-muted session)))
            (map nil (lambda (cue) (snake-sound:sfx-play sound cue)) cues)
            (when (snake-session:session-done-p session)
              (return session))
            (term:present tty (render-frame session rows cols time aspect))))))))

(defun run (board seed muted)
  (term:with-terminal (tty)
    (let* ((color:*depth* (term:terminal-color-depth tty))
           (theme:*theme* (theme:from-background
                           (term:terminal-background tty)
                           :foreground (term:terminal-foreground tty)
                           :accent (term:terminal-accent tty)
                           :warm (term:terminal-warm tty)
                           :muted (term:terminal-muted tty)
                           :danger (term:terminal-danger tty)))
           (aspect (term:terminal-cell-aspect tty))
           (sound (snake-sound:open-sfx)))
      (unwind-protect
           (multiple-value-bind (rows cols) (term:size)
             (drive tty sound
                    (snake-session:start-session
                     :board board
                     :rng (if seed (sb-ext:seed-random-state seed) (make-random-state t))
                     :muted muted
                     :rows rows
                     :cols cols
                     :aspect aspect
                     :now (now))
                    aspect))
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
          (let ((session (run board seed muted)))
            (format t "SNAKE · score ~d~%"
                    (game-score (snake-session:session-game session)))))
        (sb-ext:exit :code 0))
    (error (condition)
      (format *error-output* "~a~%" condition)
      (sb-ext:exit :code 1))))

(provide "snake")
