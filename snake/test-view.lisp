(require "snake-core" (merge-pathnames "snake-core.lisp" *load-truename*))
(require "snake-view" (merge-pathnames "snake-view.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:snake-view/test
  (:use #:cl #:snake-core #:snake-view #:test-kit))

(in-package #:snake-view/test)

(defparameter *board* (make-board :width 10 :height 10))
(defparameter *rows* 40)
(defparameter *cols* 80)

(defun no-spawn (free)
  (declare (ignore free))
  nil)

(defun a-game (&key (snake nil) (foods nil))
  (make-game :board *board*
             :snake (or snake (start-snake *board*))
             :foods foods
             :heading +right+))

(defun frame (game &key (paused nil) (muted nil))
  (render game *rows* *cols* paused muted))

(defun blank-screen ()
  (make-array (list *rows* *cols*) :initial-element #\Space))

(defun read-command (text start)
  "ESC[ の後ろを読み、(params next-index command) を返す。"
  (let ((index start) (params '()) (number 0) (digits nil))
    (loop while (< index (length text))
          for char = (char text index)
          do (cond ((digit-char-p char)
                    (setf number (+ (* number 10) (digit-char-p char))
                          digits t)
                    (incf index))
                   ((char= char #\;)
                    (push number params)
                    (setf number 0 digits nil)
                    (incf index))
                   (t
                    (when digits (push number params))
                    (return (values (nreverse params) (1+ index) char)))))))

(defun apply-frame (screen text)
  (let ((row 0) (col 0) (index 0) (length (length text)))
    (loop while (< index length)
          for char = (char text index)
          do (if (char= char #\Escape)
                 (multiple-value-bind (params next command) (read-command text (+ index 2))
                   (when (char= command #\H)
                     (destructuring-bind (line column) params
                       (setf row (1- line) col (1- column))))
                   (when (char= command #\K)
                     (loop for x from col below *cols*
                           do (setf (aref screen row x) #\Space)))
                   (setf index next))
                 (progn
                   (when (and (< row *rows*) (< col *cols*) (<= 0 row) (<= 0 col))
                     (setf (aref screen row col) char))
                   (incf col)
                   (when (= col *cols*) (setf col 0) (incf row))
                   (incf index))))
    screen))

(defun screen-after (frames)
  (reduce #'apply-frame frames :initial-value (blank-screen)))

(defun screen-lines (screen)
  (loop for row below *rows*
        collect (string-right-trim " " (coerce (loop for col below *cols*
                                                      collect (aref screen row col))
                                               'string))))

(deftest render-is-a-pure-function-of-the-game
  (let ((game (a-game :foods (list (make-point 1 1)))))
    (ok= (frame game) (frame game) "same game, same string")
    (ok (plusp (length (frame game))) "non-empty")))

(deftest screen-depends-only-on-the-latest-frame
  (let* ((start (a-game :foods (list (make-point 1 1))))
         (moved (advance start #'no-spawn))
         (moved-again (advance moved #'no-spawn)))
    (ok (not (equalp (game-snake start) (game-snake moved-again))) "snake moved")
    (ok= (screen-lines (screen-after (list (frame moved-again))))
         (screen-lines (screen-after (list (frame start) (frame moved) (frame moved-again))))
         "playing leaves no trail")))

(deftest restart-erases-the-old-board
  (let* ((start (a-game :foods (list (make-point 6 5) (make-point 2 2))))
         (eaten (advance start #'no-spawn))
         (fresh (a-game :snake (list (make-point 8 8) (make-point 7 8))
                        :foods (list (make-point 1 1)))))
    (ok= 1 (game-score eaten) "score")
    (ok (not (equalp (game-snake eaten) (game-snake fresh))) "different boards")
    (ok= (screen-lines (screen-after (list (frame fresh))))
         (screen-lines (screen-after (list (frame start) (frame eaten) (frame fresh))))
         "old pellets and body gone")))

(deftest shorter-footers-overwrite-longer-ones
  (let ((game (a-game :foods (list (make-point 1 1)))))
    (ok= (screen-lines (screen-after (list (frame game :paused t))))
         (screen-lines (screen-after (list (frame game) (frame game :paused t))))
         "pause")
    (let ((dead (a-game :snake (list (make-point 9 5) (make-point 8 5))
                        :foods (list (make-point 1 1)))))
      (ok= (screen-lines (screen-after (list (frame dead))))
           (screen-lines (screen-after (list (frame game) (frame dead))))
           "game over"))))

(deftest a-straight-snake-is-a-block
  (let ((lines (screen-lines (screen-after (list (frame (a-game)))))))
    (ok (some (lambda (line) (search "██████••" line)) lines)
        "body blocks and eyes")))

(deftest the-head-has-eyes-and-no-arrow
  (let* ((game (a-game))
         (lines (screen-lines (screen-after (list (frame game))))))
    (ok (some (lambda (line) (search "••" line)) lines) "eyes")
    (ok (not (some (lambda (line)
                     (some (lambda (glyph) (search glyph line))
                           '("▶" "◀" "▲" "▼")))
                   lines))
        "no arrow")))

(deftest the-head-leads-the-body
  (let* ((game (a-game))
         (lines (screen-lines (screen-after (list (frame game))))))
    (ok (some (lambda (line) (search "••" line)) lines) "head")
    (ok (some (lambda (line) (search "██████" line)) lines) "body")))

(deftest the-head-touches-the-wall
  (let* ((snake (list (make-point 9 5) (make-point 8 5)
                      (make-point 7 5) (make-point 6 5)))
         (game (a-game :snake snake))
         (lines (screen-lines (screen-after (list (frame game))))))
    (ok (some (lambda (line) (search "••│" line)) lines) "right edge")))

(deftest food-is-a-circle
  (let* ((game (a-game :snake (list (make-point 5 5))
                       :foods (list (make-point 1 1))))
         (lines (screen-lines (screen-after (list (frame game))))))
    (ok (some (lambda (line) (search "●" line)) lines) "circle")))
