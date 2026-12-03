(require "color" (merge-pathnames "color.lisp" *load-truename*))
(require "theme" (merge-pathnames "theme.lisp" *load-truename*))
(require "screen" (merge-pathnames "screen.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "test-kit.lisp" *load-truename*))

(defpackage #:color/test
  (:use #:cl #:test-kit))

(in-package #:color/test)

(defun channel-close-p (a b)
  (<= (abs (- a b)) 1))

(defun rgb= (a b)
  (and (= (color:rgb-r a) (color:rgb-r b))
       (= (color:rgb-g a) (color:rgb-g b))
       (= (color:rgb-b a) (color:rgb-b b))))

(deftest mix-reaches-both-ends
  (let ((black (color:rgb 0 0 0))
        (white (color:rgb 255 255 255)))
    (ok (rgb= black (color:mix black white 0)) "start")
    (ok (rgb= white (color:mix black white 1)) "end")
    (let ((middle (color:mix black white 1/2)))
      (ok (channel-close-p 128 (color:rgb-r middle)) "middle red")
      (ok (channel-close-p 128 (color:rgb-g middle)) "middle green")
      (ok (channel-close-p 128 (color:rgb-b middle)) "middle blue"))))

(deftest luminance-orders-black-and-white
  (ok (= 0 (color:luminance (color:rgb 0 0 0))) "black")
  (ok (< (color:luminance (color:rgb 0 0 0))
         (color:luminance (color:rgb 255 255 255)))
      "white is lighter"))

(deftest contrast-picks-readable-text
  (ok (rgb= (color:rgb 0 0 0)
            (color:contrast (color:rgb 255 255 255)))
      "dark on light")
  (ok (rgb= (color:rgb 255 255 255)
            (color:contrast (color:rgb 0 0 0)))
      "light on dark"))

(deftest nearest-256-finds-the-cube
  (let ((index (color:nearest-256 (color:rgb 255 0 0))))
    (ok (member index '(9 196)) "red is in the palette"))
  (let ((index (color:nearest-256 (color:xterm-rgb 100))))
    (ok (= 100 index) "an exact palette entry maps to itself")))

(defun readable-p (color)
  (or (rgb= color (color:rgb 0 0 0))
      (rgb= color (color:rgb 255 255 255))))

(deftest theme-colors-differ-by-value
  (let ((theme (theme:from-background (color:rgb 20 20 20))))
    (multiple-value-bind (low-background low-text) (theme:tile-colors theme 2)
      (multiple-value-bind (high-background high-text) (theme:tile-colors theme 2048)
        (ok (not (rgb= low-background high-background)) "the ramp moves")
        (ok (readable-p low-text) "low text is readable")
        (ok (readable-p high-text) "high text is readable")))))

(deftest theme-uses-the-accent
  (let ((theme (theme:from-background (color:rgb 0 0 0)
                                      :accent (color:rgb 255 0 0))))
    (multiple-value-bind (background text) (theme:tile-colors theme 2048)
      (declare (ignore text))
      (ok (> (color:rgb-r background) (color:rgb-g background)) "red accent")
      (ok (> (color:rgb-r background) (color:rgb-b background)) "red accent"))))

(deftest theme-uses-terminal-roles
  (let ((theme (theme:from-background
                (color:rgb 0 0 0)
                :foreground (color:rgb 200 200 200)
                :accent (color:rgb 0 255 255)
                :warm (color:rgb 255 255 0)
                :muted (color:rgb 100 100 100)
                :danger (color:rgb 255 0 0))))
    (ok (rgb= (color:rgb 255 255 0) (theme:food-color theme)) "warm")
    (ok (rgb= (color:rgb 100 100 100) (theme:border-color theme)) "muted")
    (ok (rgb= (color:rgb 255 0 0) (theme:theme-danger theme)) "danger")))

(deftest theme-rejects-a-flat-accent
  (let* ((background (color:rgb 10 10 10))
         (theme (theme:from-background background :accent background)))
    (multiple-value-bind (tile text) (theme:tile-colors theme 2048)
      (declare (ignore text))
      (ok (not (rgb= tile background)) "tiles differ from the background"))))

(deftest default-style-resets-the-cell
  (let* ((grid (screen:make-grid 1 4 ""))
         (tile (screen:style :bg (color:rgb 255 0 0))))
    (screen:grid-text grid 0 0 "##" tile)
    (let ((text (screen:grid-string grid 0 0)))
      (ok (search (concatenate 'string "##" screen:+reset+) text)
          "reset before the gap"))))

(deftest style-encodes-colors-by-depth
  (let ((color:*depth* :truecolor))
    (ok (search "38;2;1;2;3"
                (screen:style :fg (color:rgb 1 2 3)))
        "truecolor"))
  (let ((color:*depth* :256))
    (ok (search "38;5;"
                (screen:style :fg (color:rgb 1 2 3)))
        "256 colors"))
  (let ((color:*depth* :16))
    (ok (not (search "38;2;"
                     (screen:style :fg (color:rgb 1 2 3))))
        "no truecolor escape"))
  (ok (search ";2" (screen:style :dim t)) "dim"))

(test-kit:run-tests)
