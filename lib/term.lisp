(require "color" (merge-pathnames "color.lisp" *load-truename*))

(defpackage #:term
  (:use #:cl)
  (:export #:terminal #:with-terminal #:read-key #:present #:size #:clear
           #:terminal-background #:terminal-foreground #:terminal-accent
           #:terminal-warm #:terminal-muted #:terminal-danger
           #:cell-aspect #:terminal-cell-aspect #:terminal-dark-p
           #:terminal-color-depth #:terminal-sync-p))

(in-package #:term)

(sb-alien:load-shared-object "/usr/lib/libSystem.B.dylib")

(defparameter +esc+ (string #\Escape))
(defparameter +sync-begin+ (concatenate 'string +esc+ "[?2026h"))
(defparameter +sync-end+ (concatenate 'string +esc+ "[?2026l"))

(sb-alien:define-alien-type pollfd
  (sb-alien:struct pollfd
    (descriptor sb-alien:int)
    (events sb-alien:short)
    (revents sb-alien:short)))

(defconstant +tiocgwinsz+ #x40087468)
(defconstant +tiocgeta+ #x40487413)
(defconstant +tiocseta+ #x80487414)
(defconstant +poll-in+ 1)

(defconstant +winsize-size+ 8)
(defconstant +termios-size+ 72)
(defconstant +iflag+ 0)
(defconstant +oflag+ 8)
(defconstant +cflag+ 16)
(defconstant +lflag+ 24)
(defconstant +control+ 32)
(defconstant +control-count+ 20)

(defconstant +escape+ 27)
(defconstant +interrupt+ 3)
(defconstant +return+ 13)

(defconstant +brkint+ #x2)
(defconstant +icrnl+ #x100)
(defconstant +inpck+ #x10)
(defconstant +istrip+ #x20)
(defconstant +ixon+ #x200)
(defconstant +opost+ #x1)
(defconstant +echo+ #x8)
(defconstant +icanon+ #x100)
(defconstant +iexten+ #x400)
(defconstant +isig+ #x80)
(defconstant +csize+ #x300)
(defconstant +cs8+ #x300)
(defconstant +vmin+ 16)
(defconstant +vtime+ 17)

(defstruct (palette (:constructor %make-palette
                                 (background foreground accent warm muted danger)))
  background
  foreground
  accent
  warm
  muted
  danger)

(defstruct (terminal (:constructor %make-terminal
                                   (saved output palette dark-p
                                          color-depth sync-p cell-aspect)))
  saved
  (output nil)
  palette
  (dark-p t :type boolean)
  (color-depth :truecolor :type keyword)
  (sync-p t :type boolean)
  (cell-aspect 2.0d0 :type double-float))

(defun terminal-background (terminal)
  (palette-background (terminal-palette terminal)))

(defun terminal-foreground (terminal)
  (palette-foreground (terminal-palette terminal)))

(defun terminal-accent (terminal)
  (palette-accent (terminal-palette terminal)))

(defun terminal-warm (terminal)
  (palette-warm (terminal-palette terminal)))

(defun terminal-muted (terminal)
  (palette-muted (terminal-palette terminal)))

(defun terminal-danger (terminal)
  (palette-danger (terminal-palette terminal)))

(declaim
 (ftype (function (fixnum) boolean) poll-readable)
 (ftype (function (fixnum) (or null (unsigned-byte 8))) read-octet)
 (ftype (function (&optional fixnum) (or null (unsigned-byte 8))) next-octet)
 (ftype (function () t) parse-escape)
 (ftype (function (fixnum) t) read-key)
 (ftype (function () (values fixnum fixnum)) size)
 (ftype (function () (values fixnum fixnum)) pixel-size)
 (ftype (function () double-float) cell-aspect)
 (ftype (function () list) get-termios)
 (ftype (function (list) list) raw-mode)
 (ftype (function (list) t) set-termios)
 (ftype (function (terminal string) t) present)
 (ftype (function () terminal) enter)
 (ftype (function (terminal) t) leave))

(defvar *pending* nil)

(defun blank (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defun poll-readable (timeout-ms)
  (sb-alien:with-alien ((descriptor pollfd))
    (setf (sb-alien:slot descriptor 'descriptor) 0
          (sb-alien:slot descriptor 'events) +poll-in+
          (sb-alien:slot descriptor 'revents) 0)
    (plusp (sb-alien:alien-funcall
            (sb-alien:extern-alien "poll"
                                   (function sb-alien:int (* pollfd) sb-alien:unsigned-int sb-alien:int))
            (sb-alien:addr descriptor) 1 timeout-ms))))

(defun read-octet (timeout-ms)
  (when (poll-readable timeout-ms)
    (let ((buffer (blank 1)))
      (sb-sys:with-pinned-objects (buffer)
        (when (= 1 (sb-unix:unix-read 0 (sb-sys:vector-sap buffer) 1))
          (aref buffer 0))))))

(defun next-octet (&optional (timeout-ms 0))
  (if *pending*
      (prog1 *pending* (setf *pending* nil))
      (read-octet timeout-ms)))

(defun getenv (name)
  (sb-ext:posix-getenv name))

(defun env-contains-p (name needle)
  (let ((value (getenv name)))
    (and value (search needle value :test #'char-equal))))

(defparameter +truecolor-programs+
  '("iTerm.app" "WezTerm" "ghostty" "kitty" "vscode" "Rex" "WarpTerminal"
    "Alacritty" "Tabby" "Hyper" "rio"))

(defparameter +truecolor-terms+
  '("kitty" "wezterm" "ghostty" "alacritty" "contour" "foot" "rio"))

(defun detect-color-depth ()
  (let ((term (getenv "TERM"))
        (program (getenv "TERM_PROGRAM")))
    (cond
      ((or (env-contains-p "COLORTERM" "truecolor")
           (env-contains-p "COLORTERM" "24bit")
           (env-contains-p "TERM" "truecolor")
           (env-contains-p "TERM" "direct")
           (and program
                (member program +truecolor-programs+ :test #'string-equal))
           (and term
                (some (lambda (name)
                        (search name term :test #'char-equal))
                      +truecolor-terms+)))
       :truecolor)
      ((env-contains-p "TERM" "256color") :256)
      ((and term
            (not (string-equal term "dumb"))
            (search "color" term :test #'char-equal))
       :256)
      (t :16))))

(defun sync-supported-p ()
  (let ((term (getenv "TERM")))
    (not (and term (string-equal term "dumb")))))

(defun hex-channel (text)
  (let* ((text (string-trim '(#\Space #\Tab #\Return #\Newline) text))
         (end (or (position-if-not (lambda (character) (digit-char-p character 16))
                                   text)
                  (length text))))
    (when (plusp end)
      (let* ((digits end)
             (value (parse-integer text :start 0 :end end :radix 16))
             (scale (1- (expt 16 digits))))
        (if (plusp scale)
            (round (* value 255) scale)
            0)))))

(defun parse-osc-rgb (text)
  (when text
    (let ((start (search "rgb:" text :test #'char-equal)))
      (when start
        (let* ((body (subseq text (+ start 4)))
               (parts (loop with position = 0
                            for slash = (position #\/ body :start position)
                            collect (subseq body position (or slash (length body)))
                            while slash
                            do (setf position (1+ slash)))))
          (when (>= (length parts) 3)
            (let ((red (hex-channel (first parts)))
                  (green (hex-channel (second parts)))
                  (blue (hex-channel (third parts))))
              (when (and red green blue)
                (color:rgb red green blue)))))))))

(defun read-osc-responses (timeout-ms)
  (let ((responses '())
        (buffer (make-string-output-stream))
        (deadline (+ (get-internal-real-time)
                     (round (* timeout-ms internal-time-units-per-second) 1000))))
    (labels ((finish-response ()
               (let ((text (get-output-stream-string buffer)))
                 (when (plusp (length text))
                   (push text responses)))
               (setf buffer (make-string-output-stream))))
      (loop
        (when (>= (length responses) 6)
          (return (nreverse responses)))
        (let ((octet (read-octet 10)))
          (cond
            ((null octet)
             (when (>= (get-internal-real-time) deadline)
               (return (nreverse responses))))
            ((= octet 7)
             (finish-response))
            ((= octet 27)
             (let ((next (read-octet 10)))
               (cond
                 ((and next (= next 92))
                  (finish-response))
                 (next
                  (write-char (code-char octet) buffer)
                  (write-char (code-char next) buffer))
                 (t
                  (write-char (code-char octet) buffer)))))
            (t
             (write-char (code-char octet) buffer))))))))

(defun parse-osc-response (text)
  (let* ((body (if (and (>= (length text) 2)
                        (char= (char text 0) #\Escape)
                        (char= (char text 1) #\]))
                   (subseq text 2)
                   text))
         (parts (loop with position = 0
                      for separator = (position #\; body :start position)
                      collect (string-trim '(#\Space #\Tab #\Return #\Newline)
                                           (subseq body position
                                                   (or separator (length body))))
                      while separator
                      do (setf position (1+ separator)))))
    (when (>= (length parts) 2)
      (let ((code (ignore-errors (parse-integer (first parts))))
            (index (if (= (length parts) 3)
                       (ignore-errors (parse-integer (second parts)))
                       nil))
            (color-text (if (= (length parts) 3)
                            (third parts)
                            (second parts))))
        (when code
          (let ((color (ignore-errors (parse-osc-rgb color-text))))
            (when color
              (list code index color))))))))

(defun parse-osc-responses (texts)
  (remove nil (mapcar #'parse-osc-response texts)))

(defun osc-color (responses code &optional index)
  (let ((entry (find-if (lambda (response)
                          (and (= code (first response))
                               (if index
                                   (eql index (second response))
                                   (null (second response)))))
                        responses)))
    (and entry (third entry))))

(defun query-colors (output &optional (timeout-ms 100))
  (write-string (concatenate 'string
                             +esc+ "]10;?" +esc+ "\\"
                             +esc+ "]11;?" +esc+ "\\"
                             +esc+ "]4;1;?" +esc+ "\\"
                             +esc+ "]4;3;?" +esc+ "\\"
                             +esc+ "]4;6;?" +esc+ "\\"
                             +esc+ "]4;8;?" +esc+ "\\")
                output)
  (finish-output output)
  (let ((responses (parse-osc-responses (read-osc-responses timeout-ms))))
    (values (osc-color responses 10)
            (osc-color responses 11)
            (osc-color responses 4 1)
            (osc-color responses 4 3)
            (osc-color responses 4 6)
            (osc-color responses 4 8))))

(defun background-from-colorfgbg ()
  (let* ((value (getenv "COLORFGBG"))
         (separator (and value (position #\; value :from-end t))))
    (when separator
      (let ((index (ignore-errors (parse-integer value :start (1+ separator)))))
        (when (and index (<= 0 index 15))
          (color:xterm-rgb index))))))

(defun parse-escape ()
  (let ((second (next-octet 10)))
    (cond ((null second) :escape)
          ((or (= second 91) (= second 79))
           (let ((third (next-octet 10)))
             (case third
               (65 :up)
               (66 :down)
               (67 :right)
               (68 :left)
               (t nil))))
          (t (setf *pending* second) nil))))

(defun read-key (timeout-ms)
  (let ((octet (next-octet timeout-ms)))
    (cond ((null octet) nil)
          ((= octet +escape+) (parse-escape))
          ((= octet +interrupt+) :quit)
          ((= octet +return+) #\Return)
          (t (code-char octet)))))

(defun get-termios ()
  (let ((buffer (blank +termios-size+)))
    (sb-sys:with-pinned-objects (buffer)
      (let ((sap (sb-sys:vector-sap buffer)))
        (when (sb-unix:unix-ioctl 0 +tiocgeta+ sap)
          (list (sb-sys:sap-ref-64 sap +iflag+)
                (sb-sys:sap-ref-64 sap +oflag+)
                (sb-sys:sap-ref-64 sap +cflag+)
                (sb-sys:sap-ref-64 sap +lflag+)
                (loop for index below +control-count+
                      collect (sb-sys:sap-ref-8 sap (+ +control+ index)))))))))

(defun set-termios (saved)
  (destructuring-bind (iflag oflag cflag lflag control) saved
    (let ((buffer (blank +termios-size+)))
      (sb-sys:with-pinned-objects (buffer)
        (let ((sap (sb-sys:vector-sap buffer)))
          (setf (sb-sys:sap-ref-64 sap +iflag+) iflag
                (sb-sys:sap-ref-64 sap +oflag+) oflag
                (sb-sys:sap-ref-64 sap +cflag+) cflag
                (sb-sys:sap-ref-64 sap +lflag+) lflag)
          (loop for index below +control-count+
                for byte in control
                do (setf (sb-sys:sap-ref-8 sap (+ +control+ index)) byte))
          (not (null (sb-unix:unix-ioctl 0 +tiocseta+ sap))))))))

(defun raw-mode (saved)
  (destructuring-bind (iflag oflag cflag lflag control) saved
    (let ((raw (copy-list control)))
      (setf (nth +vmin+ raw) 1
            (nth +vtime+ raw) 0)
      (list (logandc2 iflag (logior +brkint+ +icrnl+ +inpck+ +istrip+ +ixon+))
            (logandc2 oflag +opost+)
            (logior (logandc2 cflag +csize+) +cs8+)
            (logandc2 lflag (logior +echo+ +icanon+ +iexten+ +isig+))
            raw))))

(defun size ()
  (let ((buffer (blank +winsize-size+)))
    (sb-sys:with-pinned-objects (buffer)
      (let ((sap (sb-sys:vector-sap buffer)))
        (if (sb-unix:unix-ioctl 1 +tiocgwinsz+ sap)
            (let ((rows (sb-sys:sap-ref-16 sap 0))
                  (cols (sb-sys:sap-ref-16 sap 2)))
              (if (and (plusp rows) (plusp cols))
                  (values rows cols)
                  (values 24 80)))
            (values 24 80))))))

(defun pixel-size ()
  (let ((buffer (blank +winsize-size+)))
    (sb-sys:with-pinned-objects (buffer)
      (let ((sap (sb-sys:vector-sap buffer)))
        (if (sb-unix:unix-ioctl 1 +tiocgwinsz+ sap)
            (values (sb-sys:sap-ref-16 sap 4)
                    (sb-sys:sap-ref-16 sap 6))
            (values 0 0))))))

(defun cell-aspect ()
  (multiple-value-bind (rows cols) (size)
    (multiple-value-bind (xpixel ypixel) (pixel-size)
      (if (and (plusp rows) (plusp cols) (plusp xpixel) (plusp ypixel))
          (/ (* (coerce ypixel 'double-float) cols)
             (* (coerce xpixel 'double-float) rows))
          2.0d0))))

(defun present (terminal text)
  (let ((output (terminal-output terminal)))
    (when (terminal-sync-p terminal)
      (write-string +sync-begin+ output))
    (write-string text output)
    (when (terminal-sync-p terminal)
      (write-string +sync-end+ output))
    (finish-output output)))

(defun clear (terminal)
  (present terminal (concatenate 'string +esc+ "[2J")))

(defun enter ()
  (let* ((saved (get-termios))
         (output (sb-sys:make-fd-stream 1 :output t :element-type 'character
                                        :external-format :utf-8 :buffering :full))
         (depth (detect-color-depth))
         (sync-p (sync-supported-p))
         (aspect (cell-aspect)))
    (set-termios (raw-mode saved))
    (write-string (concatenate 'string +esc+ "[?1049h" +esc+ "[?25l" +esc+ "[2J") output)
    (finish-output output)
    (multiple-value-bind (foreground background danger warm accent muted)
        (query-colors output)
      (let* ((background (or background (background-from-colorfgbg)))
             (dark-p (if background
                         (< (color:luminance background) 0.5d0)
                         t))
             (foreground (or foreground
                             (if dark-p
                                 (color:rgb 228 228 231)
                                 (color:rgb 39 39 42)))))
        (%make-terminal saved output
                        (%make-palette background foreground accent warm muted danger)
                        dark-p depth sync-p aspect)))))

(defun leave (terminal)
  (ignore-errors
    (let ((output (terminal-output terminal)))
      (write-string (concatenate 'string +esc+ "[?25h" +esc+ "[?1049l") output)
      (finish-output output)))
  (ignore-errors (set-termios (terminal-saved terminal)))
  (values))

(defmacro with-terminal ((var) &body body)
  `(let ((,var (enter)))
     (unwind-protect (progn ,@body)
       (leave ,var))))

(provide "term")
