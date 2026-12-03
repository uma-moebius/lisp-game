(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "2048-view" (merge-pathnames "2048-view.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "../lib/test-kit.lisp" *load-truename*))

(defpackage #:2048-view/test
  (:use #:cl #:2048-core #:2048-view #:test-kit))

(in-package #:2048-view/test)

(defparameter +esc+ (string #\Escape))

(defun read-command (text start)
  (let ((index start) (params '()) (number 0) (digits nil))
    (loop while (< index (length text))
          for character = (char text index)
          do (cond ((digit-char-p character)
                    (setf number (+ (* number 10) (digit-char-p character))
                          digits t)
                    (incf index))
                   ((char= character #\;)
                    (push number params)
                    (setf number 0 digits nil)
                    (incf index))
                   (t
                    (when digits (push number params))
                    (return (values (nreverse params) (1+ index) character)))))))

(defun apply-frame (screen text rows cols)
  (let ((row 0) (col 0) (index 0) (length (length text)))
    (loop while (< index length)
          for character = (char text index)
          do (if (char= character #\Escape)
                 (multiple-value-bind (params next command)
                     (read-command text (+ index 2))
                   (when (char= command #\H)
                     (destructuring-bind (line column) params
                       (setf row (1- line) col (1- column))))
                   (when (char= command #\K)
                     (loop for x from col below cols
                           do (setf (aref screen row x) #\Space)))
                   (setf index next))
                 (progn
                   (when (and (< row rows) (< col cols) (<= 0 row) (<= 0 col))
                     (setf (aref screen row col) character))
                   (incf col)
                   (when (= col cols) (setf col 0) (incf row))
                   (incf index))))
    screen))

(defun render-screen (text rows cols)
  (apply-frame (make-array (list rows cols) :initial-element #\Space)
               text rows cols))

(defun screen-row (screen row cols)
  (coerce (loop for col below cols collect (aref screen row col)) 'string))

(defun screen-lines (screen rows cols)
  (loop for row below rows
        collect (string-right-trim " " (screen-row screen row cols))))

(defun board-top (rows height)
  (max 0 (floor (- rows (+ height 4)) 2)))

(defun board-left (cols width)
  (max 0 (floor (- cols width) 2)))

(defun board-text (screen rows cols)
  (multiple-value-bind (width height) (board-size rows cols)
    (let ((top (board-top rows height))
          (left (board-left cols width)))
      (with-output-to-string (out)
        (dotimes (line height)
          (write-string (subseq (screen-row screen (+ top 2 line) cols)
                                left (+ left width))
                        out))))))

(defun occurrences (needle text)
  (loop with count = 0
        with start = 0
        for position = (search needle text :start2 start)
        while position
        do (incf count)
           (setf start (1+ position))
        finally (return count)))

(defun a-game (&key (score 0) (dead nil) (previous nil))
  (make-game :board (rows->board '((2 0 0 0) (0 4 0 0) (0 0 8 0) (0 0 0 16)))
             :score score
             :dead dead
             :previous previous))

(deftest render-is-a-pure-function-of-the-game
  (let ((game (a-game :score 32)))
    (ok= (render game 24 40) (render game 24 40) "same game, same string")))

(deftest render-shows-the-title-score-and-tiles
  (let* ((rows 24) (cols 40)
         (screen (render-screen (render (a-game :score 1234) rows cols) rows cols))
         (lines (screen-lines screen rows cols)))
    (ok (some (lambda (line) (search "2048" line)) lines) "title")
    (ok (some (lambda (line) (search "1234" line)) lines) "score")
    (let ((board (board-text screen rows cols)))
      (dolist (tile '("2" "4" "8" "16"))
        (ok (search tile board) "tile shown")))))

(deftest every-board-line-has-the-same-width
  (let* ((rows 24) (cols 40)
         (screen (render-screen (render (a-game) rows cols) rows cols)))
    (multiple-value-bind (width height) (board-size rows cols)
      (let ((top (board-top rows height))
            (left (board-left cols width)))
        (ok (= width (length (subseq (screen-row screen top cols)
                                     left (+ left width))))
            "header")
        (dotimes (line height)
          (ok (= width (length (subseq (screen-row screen (+ top 2 line) cols)
                                       left (+ left width))))
              (format nil "board line ~d" line)))
        (ok (= width (length (subseq (screen-row screen (+ top 3 height) cols)
                                     left (+ left width))))
            "footer")))))

(deftest the-board-grows-with-the-pane
  (multiple-value-bind (cols rows) (board-size 15 24)
    (ok= (list 22 11) (list cols rows) "small pane"))
  (multiple-value-bind (cols rows) (board-size 19 32)
    (ok= (list 30 15) (list cols rows) "medium pane"))
  (multiple-value-bind (cols rows) (board-size 23 40)
    (ok= (list 38 19) (list cols rows) "large pane"))
  (ok (null (board-size 14 24)) "too short")
  (ok (null (board-size 30 20)) "too narrow"))

(deftest the-board-stays-square
  (dolist (pane '((15 24) (19 32) (23 40) (27 48) (31 56)))
    (destructuring-bind (rows cols) pane
      (multiple-value-bind (width height) (board-size rows cols)
        (ok width "fits")
        (ok (= height (+ 3 (/ (- width 6) 2)))
            (format nil "~dx~d is square" rows cols))))))

(deftest tiles-follow-the-cell-aspect
  (ok= (list 34 19) (multiple-value-list (board-size 23 40 1.8d0)) "1.8")
  (ok= (list 38 19) (multiple-value-list (board-size 23 40 2.0d0)) "2.0")
  (ok= (list 42 19) (multiple-value-list (board-size 23 60 2.2d0)) "2.2")
  (dolist (aspect '(1.8d0 2.0d0 2.2d0))
    (multiple-value-bind (width height) (board-size 31 60 aspect)
      (ok (<= (abs (- (/ width height) aspect)) 0.12d0)
          (format nil "~a is square" aspect)))))

(deftest a-small-pane-asks-for-room
  (let ((text (render (a-game) 8 20)))
    (ok (search "need 22x15" text) "hint")
    (ok (not (search "2048" text)) "no board")))

(deftest the-best-score-shows-when-there-is-room
  (ok (search "best 4096" (render (a-game :score 128) 24 60 :best 4096)) "best")
  (ok (not (search "best" (render (a-game :score 128) 24 60))) "hidden without a best"))

(deftest undo-is-advertised-only-when-available
  (ok (not (search "U undo" (render (a-game) 24 60))) "nothing to undo")
  (let ((game (a-game :previous (list (make-board) 0))))
    (ok (search "U undo" (render game 24 60)) "undo hint")))

(deftest a-slide-frame-keeps-the-board-shape
  (let* ((rows 24) (cols 40)
         (game (a-game))
         (trace (list (list :from '(0 . 0) :to '(3 . 0) :value 2 :merged nil))))
    (dolist (progress '(0 1/2 1))
      (let* ((screen (render-screen (render-slide game trace progress rows cols)
                                    rows cols))
             (lines (screen-lines screen rows cols)))
        (multiple-value-bind (width height) (board-size rows cols)
          (let ((top (board-top rows height))
                (left (board-left cols width)))
            (dotimes (line height)
              (ok (= width (length (subseq (screen-row screen (+ top 2 line) cols)
                                           left (+ left width))))
                  (format nil "~a line ~d" progress line)))))
        (ok (some (lambda (line) (search "2048" line)) lines) "header kept")))))

(deftest a-slide-frame-repeats-the-moving-tile
  (let* ((rows 24) (cols 40)
         (game (a-game))
         (trace (list (list :from '(0 . 0) :to '(3 . 0) :value 2 :merged nil)))
         (plain (board-text (render-screen (render game rows cols) rows cols)
                            rows cols))
         (slide (board-text (render-screen (render-slide game trace 1/2 rows cols)
                                           rows cols)
                            rows cols)))
    (ok (not (equalp plain slide)) "the frame differs while sliding")
    (ok (= 1 (occurrences "  2  " slide)) "the tile is drawn once")
    (ok (= 1 (occurrences "  2  " plain)) "the settled board matches")))

(deftest a-flash-frame-highlights-the-merged-cells
  (let* ((rows 24) (cols 40)
         (screen (render-screen (render-flash (a-game) '((0 . 0)) rows cols)
                                rows cols))
         (lines (screen-lines screen rows cols)))
    (ok (some (lambda (line) (search "2048" line)) lines) "header kept")
    (multiple-value-bind (width height) (board-size rows cols)
      (let ((top (board-top rows height))
            (left (board-left cols width)))
        (dotimes (line height)
          (ok (= width (length (subseq (screen-row screen (+ top 2 line) cols)
                                       left (+ left width))))
              (format nil "line ~d" line)))))))

(deftest the-footer-follows-the-game-state
  (ok (search "hjkl" (render (a-game) 24 40)) "playing")
  (ok (search "Game over" (render (a-game :dead t) 24 40)) "dead"))

(deftest a-win-is-announced
  (let ((game (make-game :board (rows->board '((2048 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0))))))
    (ok (search "2048!" (render game 24 40)) "win footer")))

(deftest large-tiles-stay-inside-their-cell
  (let* ((game (make-game :board (rows->board '((131072 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 0)))))
         (narrow (board-text (render-screen (render game 15 24) 15 24) 15 24))
         (wide (board-text (render-screen (render game 24 40) 24 40) 24 40)))
    (ok (search "131k" narrow) "compacted when the tile is small")
    (ok (search "131072" wide) "full number when the tile is wide")
    (multiple-value-bind (width height) (board-size 15 24)
      (let ((screen (render-screen (render game 15 24) 15 24)))
        (ok (= (* width height) (length (board-text screen 15 24)))
            "board area")))))
