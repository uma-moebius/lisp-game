(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "2048-view" (merge-pathnames "2048-view.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:2048-view/test
  (:use #:cl #:2048-core #:2048-view #:test-kit))

(in-package #:2048-view/test)

(defparameter +esc+ (string #\Escape))

(defun plain (text)
  (with-output-to-string (out)
    (loop with index = 0
          while (< index (length text))
          do (if (char= (char text index) #\Escape)
                 (let ((end (1+ index)))
                   (loop while (and (< end (length text))
                                    (not (alpha-char-p (char text end))))
                         do (incf end))
                   (setf index (min (length text) (1+ end))))
                 (progn (write-char (char text index) out)
                        (incf index))))))

(defun escape-end (text start)
  (let ((index (1+ start)))
    (loop while (and (< index (length text))
                     (not (alpha-char-p (char text index))))
          do (incf index))
    (min (length text) (1+ index))))

(defun chunks (text)
  (let ((result '())
        (start 0)
        (index 0))
    (loop while (< index (length text))
          do (if (char= (char text index) #\Escape)
                 (let ((end (escape-end text index)))
                   (when (and (< 0 (1- end)) (char= (char text (1- end)) #\H))
                     (push (plain (subseq text start index)) result)
                     (setf start end))
                   (setf index end))
                 (incf index)))
    (nreverse (push (plain (subseq text start)) result))))

(defun board-lines (text)
  (remove-if (lambda (chunk)
               (or (zerop (length chunk))
                   (not (find (char chunk 0) "╭├╰│"))))
             (chunks text)))

(defun occurrences (needle text)
  (loop with count = 0
        with start = 0
        for position = (search needle text :start2 start)
        while position
        do (incf count)
           (setf start (1+ position))
        finally (return count)))

(defun board-dims (text)
  (let ((lines (board-lines text)))
    (values (length lines) (and lines (length (first lines))))))

(defun a-game (&key (score 0) (dead nil))
  (make-game :board (rows->board '((2 0 0 0) (0 4 0 0) (0 0 8 0) (0 0 0 16)))
             :score score
             :dead dead))

(deftest render-is-a-pure-function-of-the-game
  (let ((game (a-game :score 32)))
    (ok= (render game 24 40) (render game 24 40) "same game, same string")))

(deftest render-shows-the-title-score-and-tiles
  (let ((text (render (a-game :score 1234) 24 40)))
    (ok (search "2 0 4 8" text) "title")
    (ok (search "Score: 1234" text) "score")
    (dolist (tile '("2" "4" "8" "16"))
      (ok (search tile text) "tile shown"))))

(deftest every-board-line-has-the-same-width
  (let* ((text (render (a-game) 24 40))
         (widths (mapcar #'length (board-lines text))))
    (multiple-value-bind (cols rows) (board-size 24 40)
      (ok (= rows (length widths)) "borders and content lines")
      (ok (apply #'= widths) "all lines align")
      (ok (= cols (first widths)) "board matches the pane"))))

(deftest the-board-grows-with-the-pane
  (multiple-value-bind (cols rows) (board-size 15 24)
    (ok= (list 24 13) (list cols rows) "small pane"))
  (multiple-value-bind (cols rows) (board-size 19 32)
    (ok= (list 32 17) (list cols rows) "medium pane"))
  (multiple-value-bind (cols rows) (board-size 23 40)
    (ok= (list 40 21) (list cols rows) "large pane"))
  (ok (null (board-size 14 24)) "too short")
  (ok (null (board-size 30 20)) "too narrow"))

(deftest the-board-stays-square
  (dolist (pane '((15 24) (19 32) (23 40) (27 48) (31 56)))
    (destructuring-bind (rows cols) pane
      (multiple-value-bind (width height) (board-size rows cols)
        (ok width "fits")
        (ok (= height (+ 5 (/ (- width 8) 2)))
            (format nil "~dx~d is square" rows cols))))))

(deftest a-small-pane-asks-for-room
  (let ((text (render (a-game) 8 20)))
    (ok (search "need 21x15" text) "hint")
    (ok (not (search "Score" text)) "no board")))

(deftest the-best-score-shows-when-there-is-room
  (ok (search "Best: 4096" (render (a-game :score 128) 24 60 :best 4096)) "best")
  (ok (not (search "Best:" (render (a-game :score 128) 24 60))) "hidden without a best"))

(deftest undo-is-advertised-only-when-available
  (ok (not (search "U undo" (render (a-game) 24 60))) "nothing to undo")
  (let ((game (make-game :board (rows->board '((2 2 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0)))
                         :previous (list (make-board) 0))))
    (ok (search "U undo" (render game 24 60)) "undo hint")))

(deftest a-slide-frame-keeps-the-board-shape
  (let* ((game (a-game))
         (trace (list (list :from '(0 . 0) :to '(3 . 0) :value 2 :merged nil))))
    (dolist (progress '(0 1/2 1))
      (let* ((text (render-slide game trace progress 24 40))
             (widths (mapcar #'length (board-lines text))))
        (multiple-value-bind (cols rows) (board-size 24 40)
          (ok (= rows (length widths)) "borders and content lines")
          (ok (= cols (first widths)) "aligned"))
        (ok (search "Score" text) "header kept")))))

(deftest a-slide-frame-repeats-the-moving-tile
  (let* ((game (a-game))
         (trace (list (list :from '(0 . 0) :to '(3 . 0) :value 2 :merged nil)))
         (plain-text (render game 24 40))
         (slide-text (render-slide game trace 1/2 24 40))
         (board-text (lambda (text) (apply #'concatenate 'string (board-lines text)))))
    (ok (not (equalp plain-text slide-text)) "the frame differs while sliding")
    (ok (= 1 (occurrences "  2  " (funcall board-text slide-text))) "the tile is drawn once")
    (ok (= 1 (occurrences "  2  " (funcall board-text plain-text))) "the settled board matches")))

(deftest a-flash-frame-highlights-the-merged-cells
  (let ((text (render-flash (a-game) '((0 . 0)) 24 40)))
    (ok (search "Score" text) "header kept")
    (multiple-value-bind (cols rows) (board-size 24 40)
      (multiple-value-bind (lines width) (board-dims text)
        (ok (= rows lines) "aligned")
        (ok (= cols width) "same width")))))

(deftest the-footer-follows-the-game-state
  (ok (search "hjkl" (render (a-game) 24 40)) "playing")
  (ok (search "Game over" (render (a-game :dead t) 24 40)) "dead"))

(deftest a-win-is-announced
  (let ((game (make-game :board (rows->board '((2048 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0))))))
    (ok (search "2048!" (render game 24 40)) "win footer")))

(deftest large-tiles-stay-inside-their-cell
  (let* ((game (make-game :board (rows->board '((131072 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0)))))
         (narrow (render game 15 24))
         (wide (render game 24 40)))
    (ok (search "131k" narrow) "compacted when the tile is small")
    (ok (search "131072" wide) "full number when the tile is wide")
    (multiple-value-bind (cols rows) (board-size 15 24)
      (multiple-value-bind (lines width) (board-dims narrow)
        (ok (= rows lines) "still aligned")
        (ok (= cols width) "same width")))))
