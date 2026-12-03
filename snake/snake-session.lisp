(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))

(defpackage #:snake-session
  (:use #:cl #:snake-core)
  (:export #:session
           #:session-board #:session-game #:session-paused #:session-muted #:session-done-p
           #:make-session #:start-session #:step-session))

(in-package #:snake-session)

(defparameter *directions*
  (list (cons :up +up+) (cons :down +down+) (cons :left +left+) (cons :right +right+)
        (cons #\k +up+) (cons #\j +down+) (cons #\h +left+) (cons #\l +right+)
        (cons #\w +up+) (cons #\s +down+) (cons #\a +left+) (cons #\d +right+)))

(defparameter *quit-keys* (list :quit :escape #\q))
(defparameter *pause-keys* (list #\p #\Space))

(defstruct (session (:constructor make-session
                                  (&key board spawn game paused muted rows cols next-tick done-p)))
  board
  spawn
  game
  (paused nil :type boolean)
  (muted nil :type boolean)
  rows
  cols
  next-tick
  (done-p nil :type boolean))

(declaim
 (ftype (function (session t) session) handle-key)
 (ftype (function (session) session) restart-game)
 (ftype (function (session fixnum fixnum double-float) session) refit-if-resized)
 (ftype (function (session double-float) (values session list)) advance-clock)
 (ftype (function (&key (:board t) (:rng t) (:muted boolean) (:rows fixnum)
                         (:cols fixnum) (:now double-float) (:aspect double-float))
                   session)
        start-session)
 (ftype (function (session t fixnum fixnum double-float &key (:aspect double-float))
                   (values session list))
        step-session))

(defun restart-game (session)
  (let ((next (copy-session session)))
    (setf (session-game next) (fresh-game (session-board next) (session-spawn next))
          (session-paused next) nil)
    next))

(defun handle-key (session key)
  (let ((next (copy-session session)))
    (cond ((member key *quit-keys*)
           (setf (session-done-p next) t))
          ((equal key #\m)
           (setf (session-muted next) (not (session-muted next))))
          ((member key *pause-keys*)
           (multiple-value-bind (game paused)
               (toggle-pause (session-board next) (session-game next)
                             (session-paused next) (session-spawn next))
             (setf (session-game next) game
                   (session-paused next) paused)))
          ((equal key #\r)
           (setf next (restart-game session)))
          (t
           (let ((direction (cdr (assoc key *directions*))))
             (when (and direction
                        (not (game-dead (session-game next)))
                        (not (game-won-p (session-game next))))
               (setf (session-game next) (turn (session-game next) direction))))))
    next))

(defun refit-if-resized (session rows cols aspect)
  (if (and (= rows (session-rows session)) (= cols (session-cols session)))
      session
      (let ((next (copy-session session)))
        (multiple-value-bind (board game)
            (refit (session-board session) (session-game session)
                   rows cols (session-spawn session) aspect)
          (setf (session-board next) board
                (session-game next) game
                (session-rows next) rows
                (session-cols next) cols))
        next)))

(defun advance-clock (session now)
  (let ((next (copy-session session)))
    (if (session-paused session)
        (progn (setf (session-next-tick next) (+ now (tick-delay (session-game session))))
               (values next nil))
        (let* ((before (session-game session))
               (after (advance before (session-spawn session))))
          (setf (session-game next) after
                (session-next-tick next) (+ now (tick-delay after)))
          (values next (cues before after))))))

(defun start-session (&key board rng muted rows cols now (aspect 2.0d0))
  (let* ((spawn (spawner rng))
         (board (or board (fitted-board rows cols aspect))))
    (make-session :board board
                  :spawn spawn
                  :game (fresh-game board spawn)
                  :muted muted
                  :rows rows
                  :cols cols
                  :next-tick now)))

(defun step-session (session key rows cols now &key (aspect 2.0d0))
  (let ((next (refit-if-resized (handle-key session key) rows cols aspect)))
    (if (>= now (session-next-tick next))
        (advance-clock next now)
        (values next nil))))

(provide "snake-session")
