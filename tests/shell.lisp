(defpackage #:qlot-tests/shell
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/shell
                #:safety-shell-command
                #:shell-command-error)
  (:import-from #:qlot/logger
                #:*debug*
                #:*logger-debug-stream*)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:bordeaux-threads)
  (:import-from #:usocket))
(in-package #:qlot-tests/shell)

(deftest safety-shell-command-scrubs-token-from-error
  (let ((err (handler-case
                 (safety-shell-command "git" '("ls-remote"
                                               "https://x-access-token:SECRETTOKEN@nonexistent.invalid/foo/bar"))
               (shell-command-error (e) e))))
    (ok (typep err 'shell-command-error)
        "shell-command-error is signaled")
    (ng (search "SECRETTOKEN" (princ-to-string err))
        "token must not appear in error message")
    (ok (search "nonexistent.invalid" (princ-to-string err))
        "host must appear in error message")))

(deftest safety-shell-command-scrubs-token-from-debug-log
  (let ((log-stream (make-string-output-stream)))
    (let ((*debug* t)
          (*logger-debug-stream* log-stream))
      (handler-case
          (safety-shell-command "git" '("ls-remote"
                                        "https://x-access-token:SECRETTOKEN@nonexistent.invalid/foo/bar"))
        (shell-command-error () nil)))
    (ng (search "SECRETTOKEN" (get-output-stream-string log-stream))
        "token must not appear in debug log")))

#-win32
(deftest stderr-that-is-not-utf-8-is-shown
  (flet ((run (status)
           "Run a command that writes a byte that isn't UTF-8 to stderr, and exits with STATUS."
           (safety-shell-command
            "sh" (list "-c" (format nil "echo done; printf 'caf\\351 %s\\n' \"$1\" >&2; exit ~D" status)
                       "sh" "https://alice:s3cr3t-word@example.invalid/foo.git"))))
    (dolist (debug '(t nil))
      (testing (if debug "with --debug" "without --debug")
        (let* ((*debug* debug)
               (*logger-debug-stream* (make-broadcast-stream))
               (shown (make-string-output-stream))
               (*error-output* shown))
          (ok (equal (string-right-trim '(#\Newline) (run 0)) "done")
              "a command that succeeds returns its output")
          (let* ((err (handler-case (run 1)
                        (shell-command-error (e) e)))
                 (message (princ-to-string err))
                 (output (get-output-stream-string shown)))
            (ok (typep err 'shell-command-error))
            (dolist (text (if debug (list message output) (list message)))
              (ok (search "caf" text))
              (ok (search "@example.invalid/foo.git" text))
              (ng (search "s3cr3t-word" text) text))
            (unless debug
              (ok (equal output "")))))))))

(defun call-with-404-server (function)
  "Call FUNCTION with the base URL of a local server that answers every request with 404."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (thread
           (bordeaux-threads:make-thread
            (lambda ()
              (loop
                (let* ((socket (usocket:socket-accept server))
                       (stream (usocket:socket-stream socket)))
                  (loop for line = (read-line stream nil)
                        until (or (null line)
                                  (string= "" (string-right-trim '(#\Return) line))))
                  (format stream "~{~A~C~C~}"
                          (loop for line in '("HTTP/1.1 404 Not Found"
                                              "Content-Length: 9"
                                              "Connection: close"
                                              "")
                                append (list line #\Return #\Newline)))
                  (write-string "Not Found" stream)
                  (finish-output stream)
                  (usocket:socket-close socket)))))))
    (unwind-protect
         (funcall function
                  ;; In capitals, as curl-fetch turns "http://" into "https://"
                  (format nil "HTTP://127.0.0.1:~D" (usocket:get-local-port server)))
      (bordeaux-threads:destroy-thread thread)
      (usocket:socket-close server))))

#-win32
(deftest curl-fetch-fails-on-http-error
  (let ((no-proxy (uiop:getenv "no_proxy"))
        (functions ql-http:*fetch-scheme-functions*))
    (unwind-protect
         (progn
           (setf (uiop:getenv "no_proxy") "*")
           (load (asdf:system-relative-pathname :qlot "local-init/qlot-10-https.lisp"))
           (with-tmp-directory (tmp)
             (call-with-404-server
              (lambda (url)
                (let* ((file (merge-pathnames "archive.tar.gz" tmp))
                       (condition
                         (handler-case
                             (progn
                               (uiop:symbol-call '#:qlot/local-init/https '#:curl-fetch
                                                 (format nil "~A/archive.tar.gz" url)
                                                 file
                                                 :quietly t)
                               nil)
                           (error (e) e))))
                  (ok condition "an error is signaled")
                  (ok (search "Failed to download" (princ-to-string condition))
                      "the message says the download failed")
                  (ng (uiop:file-exists-p file) "no file is left"))))))
      (setf (uiop:getenv "no_proxy") (or no-proxy "")
            ql-http:*fetch-scheme-functions* functions))))

#-win32
(deftest installer-fails-on-http-error
  (dolist (downloader '("curl" "wget"))
    (testing downloader
      (with-tmp-directory (tmp)
        (let ((bin (uiop:native-namestring (merge-pathnames "bin/" tmp))))
          (ensure-directories-exist bin)
          ;; A PATH that holds only one of the download commands
          (uiop:run-program
           (list "sh" "-c" "for c in sh tar gzip mkdir rm dirname mktemp find mv \"$2\"; do ln -s \"$(command -v $c)\" \"$1$c\"; done
printf '#!/bin/sh\\n' > \"$1sbcl\"
printf '#!/bin/sh\\necho 1000\\n' > \"$1id\"
chmod +x \"$1sbcl\" \"$1id\""
                 "sh" bin downloader))
          (call-with-404-server
           (lambda (url)
             (multiple-value-bind (output error-output status)
                 (uiop:run-program
                  (list "env" "-i"
                        (format nil "HOME=~A" (uiop:native-namestring tmp))
                        (format nil "PATH=~A" bin)
                        (format nil "QLOT2_ARCHIVE=~A/qlot.tar.gz" url)
                        (format nil "~Ash" bin)
                        (uiop:native-namestring
                         (asdf:system-relative-pathname :qlot "scripts/qlot-installer.sh")))
                  :output :string
                  :error-output :output
                  :ignore-error-status t)
               (declare (ignore error-output))
               (ok (/= status 0))
               (ok (search "Failed to download" output))
               (ng (uiop:file-exists-p (merge-pathnames ".qlot2/tmp/qlot.tar.gz" tmp))
                   "no archive is left")))))))))
