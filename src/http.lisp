(defpackage #:qlot/http
  (:use #:cl)
  (:shadow #:get)
  (:import-from #:qlot/proxy
                #:proxy-for)
  (:import-from #:qlot/logger
                #:*debug*)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:import-from #:dexador)
  (:import-from #:trivial-gray-streams
                #:fundamental-character-output-stream
                #:stream-write-char
                #:stream-line-column
                #:stream-force-output
                #:stream-finish-output)
  #-(or mswindows win32)
  (:import-from #:cl+ssl)
  (:export #:fetch
           #:get))
(in-package #:qlot/http)

(defun call-with-retry (fn)
  (let ((retry-request (dex:retry-request 2 :interval 3))
        (retry-connect (dex:retry-request 1)))
    (handler-bind ((dex:http-request-failed
                     (lambda (e)
                       (when (<= 500 (dex:response-status e))
                         (funcall retry-request e))))
                   #-(or mswindows win32)
                   ((or usocket:host-down-error
                        usocket:host-unreachable-error)
                     retry-request)
                   (end-of-file retry-connect)
                   #+sbcl
                   ((or sb-bsd-sockets:interrupted-error
                        sb-bsd-sockets:operation-timeout-error)
                     retry-connect)
                   #-(or mswindows win32)
                   ((or usocket:connection-reset-error
                        usocket:timeout-error
                        cl+ssl::ssl-error)
                     retry-connect))
      (funcall fn))))

(defmacro with-retry (() &body body)
  `(call-with-retry (lambda () ,@body)))

;; Dexador prints the headers of a request, and the Host can have the user and password of the URL.
(defclass masking-stream (fundamental-character-output-stream)
  ((stream :initarg :stream
           :reader masking-stream-target)
   (line :initform (make-string-output-stream)
         :reader masking-stream-line)
   (column :initform 0
           :accessor masking-stream-column))
  (:documentation "Writes each line to another stream, without the credentials in it."))

(defun write-masked-line (stream)
  (write-string (mask-credentials (get-output-stream-string (masking-stream-line stream)))
                (masking-stream-target stream)))

(defmethod stream-write-char ((stream masking-stream) char)
  (write-char char (masking-stream-line stream))
  (cond
    ((char= char #\Newline)
     (setf (masking-stream-column stream) 0)
     (write-masked-line stream))
    (t
     (incf (masking-stream-column stream))))
  char)

(defmethod stream-line-column ((stream masking-stream))
  (masking-stream-column stream))

(defmethod stream-force-output ((stream masking-stream))
  (write-masked-line stream)
  (force-output (masking-stream-target stream)))

(defmethod stream-finish-output ((stream masking-stream))
  (write-masked-line stream)
  (finish-output (masking-stream-target stream)))

(defun call-with-masked-output (fn)
  (if *debug*
      (let* ((stream (make-instance 'masking-stream :stream *standard-output*))
             (*standard-output* stream))
        (unwind-protect (funcall fn)
          (finish-output stream)))
      (funcall fn)))

(defmacro with-masked-output (() &body body)
  `(call-with-masked-output (lambda () ,@body)))

(defun fetch (url file &key basic-auth)
  (with-masked-output ()
    (with-retry ()
      (apply #'dex:fetch url file
             :if-exists :supersede
             :keep-alive nil
             :proxy (proxy-for url)
             :verbose *debug*
             (and basic-auth
                  (list :basic-auth basic-auth))))))

(defun get (url &rest args &key want-stream basic-auth force-binary)
  (declare (ignore want-stream basic-auth force-binary))
  (with-masked-output ()
    (with-retry ()
      (apply #'dex:get url
             :keep-alive nil
             :proxy (proxy-for url)
             :verbose *debug*
             :connect-timeout nil
             :read-timeout 30
             args))))
