(defpackage #:term
  (:use #:cl)
  (:export #:terminal #:with-terminal #:read-key #:present #:size #:clear))

(in-package #:term)

(sb-alien:load-shared-object "/usr/lib/libSystem.B.dylib")

(defparameter +esc+ (string #\Escape))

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

(defstruct (terminal (:constructor %make-terminal (saved output)))
  saved
  (output nil))

(declaim
 (ftype (function (fixnum) boolean) poll-readable)
 (ftype (function (fixnum) (or null (unsigned-byte 8))) read-octet)
 (ftype (function (&optional fixnum) (or null (unsigned-byte 8))) next-octet)
 (ftype (function () t) parse-escape)
 (ftype (function (fixnum) t) read-key)
 (ftype (function () (values fixnum fixnum)) size)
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
            (values (sb-sys:sap-ref-16 sap 0) (sb-sys:sap-ref-16 sap 2))
            (values 24 80))))))

(defun present (terminal text)
  (let ((output (terminal-output terminal)))
    (write-string text output)
    (finish-output output)))

(defun clear (terminal)
  (present terminal (concatenate 'string +esc+ "[2J")))

(defun enter ()
  (let ((saved (get-termios))
        (output (sb-sys:make-fd-stream 1 :output t :element-type 'character
                                       :external-format :utf-8 :buffering :full)))
    (set-termios (raw-mode saved))
    (write-string (concatenate 'string +esc+ "[?1049h" +esc+ "[?25l" +esc+ "[2J") output)
    (finish-output output)
    (%make-terminal saved output)))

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
