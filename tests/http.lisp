(defpackage #:qlot-tests/http
  (:use #:cl #:rove)
  (:import-from #:qlot/http)
  (:import-from #:qlot/fetch)
  (:import-from #:qlot/proxy #:*proxy*)
  (:import-from #:qlot/utils/tmp #:with-tmp-directory)
  (:import-from #:dexador)
  (:import-from #:bordeaux-threads)
  (:import-from #:usocket)
  (:import-from #:babel)
  (:import-from #:alexandria))
(in-package #:qlot-tests/http)

(defun response (headers body &optional (status "200 OK"))
  (babel:string-to-octets
   (with-output-to-string (out)
     (dolist (line (append (list (format nil "HTTP/1.1 ~A" status)
                                 "Connection: close") headers (list "")))
       (format out "~A~C~C" line #\Return #\Newline))
     (write-string body out))
   :encoding :utf-8))

(defun chunk (&rest lines)
  (with-output-to-string (out)
    (dolist (line lines)
      (format out "~A~C~C" line #\Return #\Newline))))

(defun request-to (response function)
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (thread (bt2:make-thread
                  (lambda ()
                    (usocket:with-connected-socket
                        (socket (usocket:socket-accept listener :element-type '(unsigned-byte 8)))
                      (let ((stream (usocket:socket-stream socket)))
                        (loop with end = '(13 10 13 10)
                              for byte = (read-byte stream nil nil)
                              while byte
                              do (setf end (cond ((eql byte (first end)) (rest end))
                                                 ((eql byte 13) '(10 13 10))
                                                 (t '(13 10 13 10))))
                              until (null end))
                        (write-sequence response stream)
                        (finish-output stream)))))))
    (unwind-protect
         (let ((*proxy* nil))
           (funcall function (format nil "http://127.0.0.1:~D/" (usocket:get-local-port listener))))
      (usocket:socket-close listener)
      (bt2:join-thread thread))))

(defun get-body (url stream-p &optional (binary-p t))
  (let ((body (qlot/http:get url :want-stream stream-p :force-binary binary-p)))
    (if stream-p
        (unwind-protect
             (cond
               (binary-p
                (coerce (loop for byte = (read-byte body nil nil) while byte collect byte)
                        '(vector (unsigned-byte 8))))
               (t
                (ok (subtypep (stream-element-type body) 'character))
                (uiop:slurp-stream-string body)))
          (close body))
        body)))

(defun download (function url file)
  (if (eq function 'qlot/fetch::fetch-file)
      (funcall function url file :quietly t)
      (funcall function url file)))

(deftest truncated-responses
  (dolist (reply (list (response '("Content-Length: 100") "0123456789")
                       (response '("Transfer-Encoding: chunked") (concatenate 'string (chunk "A") "abc"))
                       (response '("Transfer-Encoding: chunked") (chunk "3" "abc"))))
    (dolist (stream-p '(nil t))
      (request-to reply (lambda (url) (ok (signals (get-body url stream-p) 'error)))))
    (request-to reply
                (lambda (url)
                  (ok (signals (with-open-stream (in (qlot/http:get url :want-stream t :force-binary t))
                                 (read-byte in))
                               'error))))
    (dolist (function '(qlot/http:fetch qlot/fetch::fetch-file))
      (with-tmp-directory (dir)
        (let ((file (merge-pathnames "archive" dir)))
          (request-to reply (lambda (url) (ok (signals (download function url file) 'error))))
          (ok (not (probe-file file)))
          (ok (null (uiop:directory-files dir)))
          (with-open-file (out file :direction :output)
            (write-string "existing" out))
          (request-to reply (lambda (url) (ok (signals (download function url file) 'error))))
          (ok (equal "existing" (uiop:read-file-string file)))
          (ok (= 1 (length (uiop:directory-files dir)))))))))

(deftest complete-responses
  (dolist (body (list (make-string 100 :initial-element #\a) "abcdef"))
    (let ((reply (if (= 100 (length body))
                     (response '("Content-Length: 100") body)
                     (response '("Transfer-Encoding: chunked") (chunk "3" "abc" "3" "def" "0" ""))))
          (octets (babel:string-to-octets body)))
      (dolist (stream-p '(nil t))
        (ok (equalp octets (request-to reply (lambda (url) (get-body url stream-p))))))
      (dolist (function '(qlot/http:fetch qlot/fetch::fetch-file))
        (with-tmp-directory (dir)
          (let ((file (merge-pathnames "archive" dir)))
            (request-to reply (lambda (url) (download function url file)))
            (ok (equalp octets (alexandria:read-file-into-byte-vector file))))))))
  (let ((reply (response '("Content-Length: 5" "Content-Type: text/plain; charset=utf-8") "café")))
    (dolist (stream-p '(nil t))
      (ok (equal "café" (request-to reply (lambda (url) (get-body url stream-p nil))))))))

(deftest status-body
  (let ((reply (response '("Content-Length: 7" "Content-Type: text/plain; charset=utf-8")
                         "missing" "404 Not Found")))
    (dolist (stream-p '(nil t))
      (ok (equal "missing"
                 (handler-case
                     (request-to reply (lambda (url) (qlot/http:get url :want-stream stream-p)))
                   (dex:http-request-not-found (condition)
                     (dex:response-body condition))))))))
