(require "2048-core" (merge-pathnames "2048-core.lisp" *load-truename*))
(require "2048-view" (merge-pathnames "2048-view.lisp" *load-truename*))
(require "color" (merge-pathnames "../lib/color.lisp" *load-truename*))
(require "theme" (merge-pathnames "../lib/theme.lisp" *load-truename*))
(require "audio" (merge-pathnames "../lib/audio.lisp" *load-truename*))
(require "term" (merge-pathnames "../lib/term.lisp" *load-truename*))

(defpackage "2048"
  (:use #:cl #:2048-core)
  (:export #:main))

(in-package "2048")

(defparameter +slide-frames+ 5)
(defparameter +slide-delay+ 16)
(defparameter +flash-frames+ 3)
(defparameter +flash-delay+ 26)

(defparameter *here* (make-pathname :name nil :type nil :defaults *load-truename*))
(defparameter *sounds* (merge-pathnames "sounds/" *here*))

(defun sound-names ()
  (append (list "tick.wav")
          (loop for index below 11 collect (format nil "merge-~d.wav" index))
          (list "over.wav" "win.wav")))

(defun ease (progress)
  (- 1.0d0 (expt (- 1.0d0 progress) 3)))

(defun direction-of (key)
  (case key
    ((#\h #\H :left) :left)
    ((#\l #\L :right) :right)
    ((#\k #\K :up) :up)
    ((#\j #\J :down) :down)
    (t nil)))

(defun restart-p (key game)
  (or (eql key #\r)
      (eql key #\R)
      (and (game-dead game) (member key '(#\Space #\Return)))))

(defun quit-p (key)
  (or (eql key #\q) (eql key #\Q) (member key '(:quit :escape))))

(defun undo-p (key)
  (or (eql key #\u) (eql key #\U)))

(defun merged-cells (trace)
  (remove-duplicates
   (loop for move in trace when (getf move :merged) collect (getf move :to))
   :test #'equal))

(defun merged-value (trace)
  (loop for move in trace when (getf move :merged)
        maximize (* 2 (getf move :value))))

(defun merge-index (value)
  (max 0 (min 10 (- (integer-length (1- value)) 2))))

(defun move-sounds (game trace gain won)
  (let ((merged (merged-value trace)))
    (cond ((and (game-won-p game) (not won)) '("win.wav"))
          ((game-dead game) '("over.wav"))
          (merged (list (format nil "merge-~d.wav" (merge-index merged))))
          ((plusp gain) '("merge-0.wav"))
          (t '("tick.wav")))))

(defun settle (tty game trace rows cols best aspect)
  (loop for frame from 1 to +slide-frames+
        for progress = (ease (/ (coerce frame 'double-float) +slide-frames+))
        do (term:present tty
                         (2048-view:render-slide game trace progress rows cols
                                                 :best best :aspect aspect))
           (let ((key (term:read-key +slide-delay+)))
             (when key (return-from settle key))))
  (let ((cells (merged-cells trace)))
    (when cells
      (loop repeat +flash-frames+
            do (term:present tty
                             (2048-view:render-flash game cells rows cols
                                                     :best best :aspect aspect))
               (let ((key (term:read-key +flash-delay+)))
                 (when key (return-from settle key))))))
  nil)

(defun draw (tty game rows cols best aspect)
  (term:present tty (2048-view:render game rows cols :best best :aspect aspect)))

(defun drive (tty game generate snd aspect)
  (let ((rows 0)
        (cols 0)
        (best 0)
        (won nil)
        (pending nil))
    (loop
      (setf best (max best (game-score game)))
      (multiple-value-bind (height width) (term:size)
        (when (or (/= height rows) (/= width cols))
          (setf rows height
                cols width
                aspect (term:cell-aspect))
          (term:clear tty)
          (draw tty game rows cols best aspect)))
      (let ((key (or pending (term:read-key 100))))
        (setf pending nil)
        (cond
          ((null key))
          ((quit-p key) (return game))
          ((restart-p key game)
           (setf game (new-game generate)
                 won nil)
           (draw tty game rows cols best aspect))
          ((undo-p key)
           (multiple-value-bind (next undone) (undo game)
             (when undone
               (setf game next
                     won (game-won-p next))
               (draw tty game rows cols best aspect))))
          (t
           (let ((direction (direction-of key)))
             (when direction
               (multiple-value-bind (next moved gain trace)
                   (move-game game direction generate)
                 (when moved
                   (dolist (name (move-sounds next trace gain won))
                     (audio:play snd name))
                   (setf won (or won (game-won-p next)))
                   (setf best (max best (game-score next)))
                   (setf pending (settle tty next trace rows cols best aspect))
                   (setf game next)
                   (draw tty game rows cols best aspect)))))))))))

(defun parse-args (args)
  (let ((seed nil)
        (muted nil))
    (loop while args
          for arg = (pop args)
          do (cond ((string= arg "--seed") (setf seed (parse-integer (pop args))))
                   ((string= arg "--mute") (setf muted t))
                   (t (error "unknown option ~a" arg))))
    (values seed (not (null seed)) muted)))

(defun main ()
  (handler-case
      (multiple-value-bind (seed seeded muted) (parse-args (rest sb-ext:*posix-argv*))
        (let ((game (term:with-terminal (tty)
                      (let* ((color:*depth* (term:terminal-color-depth tty))
                             (theme:*theme*
                               (theme:from-background
                                (term:terminal-background tty)
                                :foreground (term:terminal-foreground tty)
                                :accent (term:terminal-accent tty)
                                :warm (term:terminal-warm tty)
                                :muted (term:terminal-muted tty)
                                :danger (term:terminal-danger tty)))
                             (aspect (term:terminal-cell-aspect tty))
                             (generate (spawner (if seeded
                                                    (sb-ext:seed-random-state seed)
                                                    (make-random-state t))))
                             (game (new-game generate)))
                        (audio:with-audio (snd *sounds* (sound-names)
                                               :enabled (not muted))
                          (drive tty game generate snd aspect))))))
          (format t "2048 · score ~d~%" (game-score game))))
    (error (condition)
      (format *error-output* "~a~%" condition)
      (sb-ext:exit :code 1)))
  (sb-ext:exit :code 0))

(provide "2048")
