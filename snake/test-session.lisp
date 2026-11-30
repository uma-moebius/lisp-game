(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "snake-session" (merge-pathnames "snake-session.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:snake-session/test
  (:use #:cl #:snake-core #:snake-session #:test-kit))

(in-package #:snake-session/test)

(defparameter *board* (make-board :width 10 :height 10))
(defparameter *rows* 40)
(defparameter *cols* 80)

(defun no-spawn (free)
  (declare (ignore free))
  nil)

(defun a-game (&key (snake nil) (foods nil) (heading +right+) (dead nil))
  (make-game :board *board*
             :snake (or snake (start-snake *board*))
             :foods foods
             :heading heading
             :dead dead))

(defun session-with (game &key (paused nil) (muted nil) (next-tick 0.0d0))
  (make-session :board *board* :spawn #'no-spawn :game game
                :paused paused :muted muted
                :rows *rows* :cols *cols* :next-tick next-tick))

(defun settled (game)
  (session-with game :next-tick 1.0d0))

(deftest a-session-starts-with-a-fresh-game
  (let ((session (start-session :board *board* :rng (sb-ext:seed-random-state 7)
                                :muted nil :rows *rows* :cols *cols* :now 0.0d0)))
    (ok= (start-snake *board*) (game-snake (session-game session)) "snake")
    (ok (not (session-paused session)) "running")
    (ok (not (session-muted session)) "audible")
    (ok (not (session-done-p session)) "not done")))

(deftest direction-keys-turn-the-snake
  (dolist (entry (list (list :up +up+ +right+) (list #\k +up+ +right+) (list #\w +up+ +right+)
                       (list :down +down+ +right+) (list #\j +down+ +right+) (list #\s +down+ +right+)
                       (list :left +left+ +up+) (list #\h +left+ +up+) (list #\a +left+ +up+)
                       (list :right +right+ +up+) (list #\l +right+ +up+) (list #\d +right+ +up+)))
    (destructuring-bind (key heading start) entry
      (let ((session (settled (a-game :heading start))))
        (multiple-value-bind (next cues) (step-session session key *rows* *cols* 0.5d0)
          (ok= heading (game-heading (session-game next)) (format nil "~s" key))
          (ok (null cues) "no cue"))))))

(deftest reversal-is-ignored
  (let ((session (settled (a-game))))
    (multiple-value-bind (next) (step-session session :left *rows* *cols* 0.5d0)
      (ok= +right+ (game-heading (session-game next)) "heading"))))

(deftest a-tick-before-its-time-does-nothing
  (let* ((session (settled (a-game)))
         (before (game-snake (session-game session))))
    (multiple-value-bind (next cues) (step-session session nil *rows* *cols* 0.5d0)
      (ok= before (game-snake (session-game next)) "not moved")
      (ok (null cues) "no cue"))))

(deftest a-due-tick-moves-the-snake
  (let* ((session (session-with (a-game)))
         (before (game-snake (session-game session))))
    (multiple-value-bind (next cues) (step-session session nil *rows* *cols* 1.0d0)
      (ok (not (equalp before (game-snake (session-game next)))) "moved")
      (ok (null cues) "no cue"))))

(deftest an-eating-tick-returns-eat
  (let ((session (session-with (a-game :foods (list (make-point 6 5))))))
    (multiple-value-bind (next cues) (step-session session nil *rows* *cols* 1.0d0)
      (ok= '(:eat) cues "cue")
      (ok= 1 (game-score (session-game next)) "score"))))

(deftest pause-toggles-and-holds-the-clock
  (let* ((session (session-with (a-game)))
         (paused (nth-value 0 (step-session session #\p *rows* *cols* 0.0d0))))
    (ok (session-paused paused) "paused")
    (let ((before (game-snake (session-game paused))))
      (multiple-value-bind (next cues) (step-session paused nil *rows* *cols* 2.0d0)
        (ok= before (game-snake (session-game next)) "not moved")
        (ok (null cues) "no cue")))
    (let ((resumed (nth-value 0 (step-session paused #\Space *rows* *cols* 3.0d0))))
      (ok (not (session-paused resumed)) "resumed"))))

(deftest restart-key-resets-the-game
  (let* ((session (session-with (a-game :foods (list (make-point 6 5)))))
         (ate (nth-value 0 (step-session session nil *rows* *cols* 1.0d0))))
    (ok= 1 (game-score (session-game ate)) "scored")
    (let ((restarted (nth-value 0 (step-session ate #\r *rows* *cols* 1.05d0))))
      (ok= 0 (game-score (session-game restarted)) "reset")
      (ok= (start-snake *board*) (game-snake (session-game restarted)) "snake"))))

(deftest space-restarts-a-dead-game
  (let* ((dead (a-game :snake (list (make-point 0 0)) :dead t))
         (session (session-with dead :next-tick 10.0d0))
         (restarted (nth-value 0 (step-session session #\Space *rows* *cols* 1.0d0))))
    (ok (not (game-dead (session-game restarted))) "alive")
    (ok (not (session-paused restarted)) "running")))

(deftest mute-toggles
  (let* ((session (session-with (a-game)))
         (muted (nth-value 0 (step-session session #\m *rows* *cols* 0.0d0))))
    (ok (session-muted muted) "muted")
    (ok (not (session-muted (nth-value 0 (step-session muted #\m *rows* *cols* 0.0d0)))) "audible")))

(deftest a-muted-session-still-plays-the-game
  (let ((session (session-with (a-game :foods (list (make-point 6 5))) :muted t)))
    (multiple-value-bind (next cues) (step-session session nil *rows* *cols* 1.0d0)
      (ok= '(:eat) cues "cue")
      (ok (session-muted next) "still muted"))))

(deftest quit-keys-end-the-session
  (dolist (key (list :quit :escape #\q))
    (let ((session (session-with (a-game))))
      (ok (session-done-p (nth-value 0 (step-session session key *rows* *cols* 0.0d0))) (format nil "~s" key)))))

(deftest shrinking-refits-the-board-and-restarts
  (let ((session (session-with (a-game) :next-tick 10.0d0)))
    (multiple-value-bind (next) (step-session session nil 12 20 1.0d0)
      (ok (not (equalp *board* (session-board next))) "board changed")
      (ok= (start-snake (session-board next)) (game-snake (session-game next)) "restarted"))))

(deftest growing-keeps-the-board-and-progress
  (let* ((game (a-game :foods (list (make-point 6 5))))
         (session (session-with game))
         (ticked (nth-value 0 (step-session session nil *rows* *cols* 1.0d0))))
    (multiple-value-bind (next) (step-session ticked nil 60 200 1.0d0)
      (ok (equalp *board* (session-board next)) "board kept")
      (ok= (game-snake (session-game ticked)) (game-snake (session-game next)) "progress kept"))))