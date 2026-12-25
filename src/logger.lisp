(defpackage #:qlot/logger
  (:use #:cl)
  (:import-from #:qlot/color
                #:color-text)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:export #:*logger-message-stream*
           #:*logger-debug-stream*
           #:*debug*
           #:*enable-whisper*
           #:*terminal*
           #:whisper
           #:clear-whisper
           #:message
           #:warn-message
           #:debug-log
           #:warn-masked
           #:print-condition-backtrace
           #:enable-linewrap
           #:without-linewrap))
(in-package #:qlot/logger)

(defvar *logger-message-stream*
  (make-synonym-stream '*standard-output*))

(defvar *logger-debug-stream*
  (make-synonym-stream '*standard-output*))

(defvar *debug* nil)
(defvar *enable-whisper* t)

(defvar *previous-progress* "")

(defvar *terminal* nil)

(defun format-text (format-control format-arguments)
  "Format a text to print, without the credentials in it."
  (mask-credentials (apply #'format nil format-control format-arguments)))

(defun warn-masked (format-control &rest format-arguments)
  "Signal a warning, without the credentials in its message."
  (warn "~A" (format-text format-control format-arguments)))

(defun print-condition-backtrace (condition &key (stream uiop:*stderr*))
  "Print a backtrace and CONDITION to STREAM, without the credentials in them."
  (write-string (mask-credentials
                 (with-output-to-string (out)
                   (uiop:print-condition-backtrace condition :stream out)))
                stream)
  (finish-output stream))

(defun whisper (format-control &rest format-arguments)
  (when *enable-whisper*
    (let ((out *logger-message-stream*)
          (text (format-text format-control format-arguments)))
      (cond
        (*terminal*
         (format out "~C[2K" #\Esc)
         (write-char #\Return out))
        (t
         (fresh-line out)))
      (write-string (color-text :gray text) out)
      (force-output out)
      (setf *previous-progress* text))))

(defun clear-whisper ()
  (when (= 0 (length *previous-progress*))
    (return-from clear-whisper))
  (when *terminal*
    (format *logger-message-stream* "~C[2K" #\Esc))
  (write-char #\Return *logger-message-stream*)
  (force-output *logger-message-stream*)
  (setf *previous-progress* "")
  (values))

(defun message (format-control &rest format-arguments)
  (let ((out *logger-message-stream*)
        (text (format-text format-control format-arguments)))
    (clear-whisper)
    (write-string text out)
    (write-char #\Newline out))
  (values))

(defun warn-message (format-control &rest format-arguments)
  (let ((out *logger-message-stream*)
        (text (format-text format-control format-arguments)))
    (clear-whisper)
    (write-string (color-text :yellow text) out)
    (write-char #\Newline out))
  (values))

(defun debug-log (format-control &rest format-arguments)
  (when *debug*
    (clear-whisper)
    (format *logger-debug-stream*
            "[debug] ~A~%"
            (format-text format-control format-arguments)))
  (values))

(defun enable-linewrap ()
  (when *terminal*
    (format t "~C[?7h" #\Esc)))

(defmacro without-linewrap (() &body body)
  `(progn
     (when *terminal*
       (format t "~C[?7l" #\Esc))
     (unwind-protect (progn ,@body)
       (enable-linewrap))))
