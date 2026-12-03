(require "color" (merge-pathnames "color.lisp" *load-truename*))

(defpackage #:theme
  (:use #:cl)
  (:import-from #:color
                #:rgb #:rgb-p #:rgb-r #:rgb-g #:rgb-b
                #:mix #:luminance #:contrast)
  (:export
   #:theme #:theme-p #:*theme* #:from-background
   #:theme-background #:theme-foreground #:theme-accent
   #:theme-warm #:theme-muted #:theme-danger #:theme-dark-p
   #:tile-colors #:empty-color #:flash-color #:body-color
   #:food-color #:border-color))

(in-package #:theme)

(defparameter +dark-background+ (rgb 24 24 27))
(defparameter +dark-foreground+ (rgb 228 228 231))
(defparameter +light-background+ (rgb 250 250 250))
(defparameter +light-foreground+ (rgb 39 39 42))
(defparameter +dark-accent+ (rgb 45 212 191))
(defparameter +light-accent+ (rgb 15 118 110))
(defparameter +dark-warm+ (rgb 251 146 60))
(defparameter +light-warm+ (rgb 194 65 12))
(defparameter +dark-muted+ (rgb 113 113 122))
(defparameter +light-muted+ (rgb 113 113 122))
(defparameter +dark-danger+ (rgb 248 113 113))
(defparameter +light-danger+ (rgb 185 28 28))

(defstruct (theme (:constructor %make-theme
                                (background foreground accent warm muted danger dark-p)))
  background
  foreground
  accent
  warm
  muted
  danger
  (dark-p t :type boolean))

(defun visible-color (color background fallback &optional (threshold 0.08d0))
  (if (and color
           (> (abs (- (luminance color) (luminance background))) threshold))
      color
      fallback))

(defun from-background (background &key foreground accent warm muted danger)
  (let* ((dark-p (if background
                     (< (luminance background) 0.5d0)
                     t))
         (background (or background
                         (if dark-p +dark-background+ +light-background+)))
         (foreground (or foreground
                         (if dark-p +dark-foreground+ +light-foreground+)))
         (fallback-accent (if dark-p +dark-accent+ +light-accent+))
         (fallback-warm (if dark-p +dark-warm+ +light-warm+))
         (fallback-muted (if dark-p +dark-muted+ +light-muted+))
         (fallback-danger (if dark-p +dark-danger+ +light-danger+))
         (accent (visible-color accent background fallback-accent 0.08d0))
         (warm (visible-color warm background fallback-warm 0.08d0))
         (muted (visible-color muted background fallback-muted 0.05d0))
         (danger (visible-color danger background fallback-danger 0.08d0)))
    (%make-theme background foreground accent warm muted danger dark-p)))

(defvar *theme* (from-background nil))

(defun empty-color (theme)
  (mix (theme-background theme)
       (theme-foreground theme)
       (if (theme-dark-p theme) 0.05d0 0.07d0)))

(defun tile-weight (value)
  (if (<= value 0)
      0.0d0
      (let ((power (log value 2)))
        (min 1.0d0 (+ 0.10d0 (* 0.82d0 (/ power 11.0d0)))))))

(defun tile-colors (theme value)
  (if (<= value 0)
      (values (empty-color theme) nil)
      (let ((background (mix (theme-background theme)
                             (theme-accent theme)
                             (tile-weight value))))
        (values background (contrast background)))))

(defun flash-color (theme)
  (let ((background (mix (theme-accent theme)
                         (theme-foreground theme)
                         0.55d0)))
    (values background (contrast background))))

(defun body-color (theme)
  (mix (theme-accent theme) (theme-background theme) 0.30d0))

(defun food-color (theme)
  (theme-warm theme))

(defun border-color (theme)
  (theme-muted theme))

(provide "theme")
