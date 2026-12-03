(require "color" (merge-pathnames "color.lisp" *load-truename*))
(require "term" (merge-pathnames "term.lisp" *load-truename*))
(require "test-kit" (merge-pathnames "test-kit.lisp" *load-truename*))

(defpackage #:term/test
  (:use #:cl #:test-kit))

(in-package #:term/test)

(defun osc (spec color)
  (format nil "~a]~a;~a~a\\"
          (string #\Escape) spec color (string #\Escape)))

(defun rgb= (a b)
  (and (= (color:rgb-r a) (color:rgb-r b))
       (= (color:rgb-g a) (color:rgb-g b))
       (= (color:rgb-b a) (color:rgb-b b))))

(deftest parse-one-response
  (let ((entry (term::parse-osc-response (osc "4;6" "rgb:0000/ffff/ffff"))))
    (ok (= 4 (first entry)) "code")
    (ok (= 6 (second entry)) "index")
    (ok (rgb= (color:rgb 0 255 255) (third entry)) "color")))

(deftest parse-and-select-responses
  (let* ((texts (list (osc "10" "rgb:ffff/ffff/ffff")
                      (osc "11" "rgb:0000/0000/0000")
                      (osc "4;1" "rgb:ffff/0000/0000")
                      (osc "4;3" "rgb:ffff/ffff/0000")
                      (osc "4;6" "rgb:0000/ffff/ffff")
                      (osc "4;8" "rgb:8080/8080/8080")))
         (responses (term::parse-osc-responses texts)))
    (ok (= 6 (length responses)) "all parsed")
    (ok (rgb= (color:rgb 255 255 255) (term::osc-color responses 10)) "foreground")
    (ok (rgb= (color:rgb 0 0 0) (term::osc-color responses 11)) "background")
    (ok (rgb= (color:rgb 255 0 0) (term::osc-color responses 4 1)) "red")
    (ok (rgb= (color:rgb 255 255 0) (term::osc-color responses 4 3)) "yellow")
    (ok (rgb= (color:rgb 0 255 255) (term::osc-color responses 4 6)) "cyan")
    (ok (rgb= (color:rgb 128 128 128) (term::osc-color responses 4 8)) "bright black")))

(deftest malformed-responses-are-skipped
  (ok (null (term::parse-osc-responses
             (list "garbage"
                   (osc "11" "not-a-color"))))
      "skipped"))

(test-kit:run-tests)
