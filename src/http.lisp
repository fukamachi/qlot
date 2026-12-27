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
  (:import-from #:quri)
  (:import-from #:flexi-streams)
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

(defun response-length (headers)
  (let ((length (gethash "content-length" headers)))
    (etypecase length
      (null nil)
      (integer length)
      (string (parse-integer length)))))

(defun incomplete-response (url)
  (error "Incomplete response from ~A." (mask-credentials url)))

(defun copy-response (body status headers url out &optional progress)
  (unwind-protect
       (unless (member status '(204 304))
         (let* ((size (response-length headers))
                (expected (unless (or (gethash "content-encoding" headers)
                                      (gethash "transfer-encoding" headers))
                            size))
                (buffer (make-array 8192 :element-type '(unsigned-byte 8)))
                (total 0))
           (loop for limit = (if expected
                                 (min (length buffer) (- expected total))
                                 (length buffer))
                 until (zerop limit)
                 for count = (handler-case (read-sequence buffer body :end limit)
                               (error () (incomplete-response url)))
                 do (write-sequence buffer out :end count)
                    (incf total count)
                    (when progress
                      (funcall progress total size))
                 until (< count limit))
           (when (and expected (< total expected))
             (incomplete-response url))))
    (when (open-stream-p body)
      (close body))))

(defun response-octets (body status headers url)
  (if (streamp body)
      (flexi-streams:with-output-to-sequence (out)
        (copy-response body status headers url out))
      body))

(defun decode-response (octets headers)
  (dexador.body:decode-body (gethash "content-type" headers) octets))

(defun decode-error-body (condition url)
  (let ((headers (dex:response-headers condition))
        (body (dex:response-body condition)))
    (when (and (hash-table-p headers) body)
      (setf (slot-value condition 'dexador.error::body)
            (decode-response (response-octets body (dex:response-status condition) headers url)
                             headers)))))

(defun request-once (url args)
  (flet ((request ()
           (with-masked-output ()
             (handler-bind ((dex:http-request-failed
                              (lambda (condition)
                                (decode-error-body condition url))))
               (with-retry ()
                 (apply #'dex:get url
                        :want-stream t
                        :max-redirects 0
                        :force-binary t
                        :keep-alive nil
                        :proxy (proxy-for url)
                        :verbose *debug*
                        args))))))
    (if (eq dex:*dexador-backend* :winhttp)
        (handler-case (request)
          ((and error (not dex:http-request-failed)) (condition)
            (error "Failed to download ~A (~A)." (mask-credentials url) (type-of condition))))
        (request))))

(defun same-origin-p (first second)
  (and (string-equal (quri:uri-scheme first) (quri:uri-scheme second))
       (string-equal (quri:uri-host first) (quri:uri-host second))
       (eql (quri:uri-port first) (quri:uri-port second))))

(defun request-stream (url args)
  (loop for remaining from 5 downto 0
        do (multiple-value-bind (body status headers uri)
               (request-once url args)
             (let ((location (gethash "location" headers)))
               (unless (and (plusp remaining) location
                            (member status '(301 302 303 307 308)))
                 (return (values body status headers uri)))
               (when (streamp body) (close body))
               (let ((origin (quri:uri url))
                     (reference (quri:uri location)))
                 (setf (quri:uri-userinfo reference) nil)
                 (let ((target (quri:merge-uris reference origin)))
                   (unless (same-origin-p origin target)
                     (setf args (copy-list args))
                     (remf args :basic-auth))
                   (setf url (quri:render-uri target))))))))

(defun fetch (url file &key basic-auth progress
                            (connect-timeout dex:*default-connect-timeout*)
                            (read-timeout dex:*default-read-timeout*))
  (let ((file (merge-pathnames file)))
    (uiop:with-temporary-file (:stream out :pathname temporary
                               :directory (uiop:pathname-directory-pathname file)
                               :type (or (pathname-type file) :unspecific)
                               :element-type '(unsigned-byte 8))
      (multiple-value-bind (body status headers)
          (request-stream url (list :basic-auth basic-auth
                                    :connect-timeout connect-timeout
                                    :read-timeout read-timeout))
        (copy-response body status headers url out progress))
      :close-stream
      (uiop:rename-file-overwriting-target temporary file))))

(defun get (url &rest args &key want-stream basic-auth force-binary)
  (declare (ignore basic-auth))
  (multiple-value-bind (body status headers uri)
      (request-stream url (list* :connect-timeout nil :read-timeout 30 args))
    (let* ((octets (response-octets body status headers url))
           (result (if force-binary octets (decode-response octets headers))))
      (values (if want-stream
                  (etypecase result
                    (string (make-string-input-stream result))
                    (vector (flexi-streams:make-in-memory-input-stream result)))
                  result)
              status headers uri))))
