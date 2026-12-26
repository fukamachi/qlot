(defpackage #:qlot/local-init/https
  (:use #:cl))
(in-package #:qlot/local-init/https)

(defvar *fetch-script*
  (and (asdf:find-system :qlot nil)
       (uiop:native-namestring
        (asdf:system-relative-pathname :qlot #P"scripts/fetch.sh"))))

(defun https-of (url)
  (if (and (stringp url)
           (<= 7 (length url))
           (search "http://" url :end2 7))
      (format nil "https://~A" (subseq url 7))
      url))

(defun format-fetch-output (text)
  (with-output-to-string (out)
    (loop with start = 0
          for separator = (search "://" text :start2 start)
          while separator
          for authority = (+ separator 3)
          for end = (or (position-if (lambda (char)
                                       (find char '(#\Space #\Tab #\Newline #\Return
                                                    #\" #\< #\>)))
                                     text :start authority)
                        (length text))
          for authority-end = (position-if (lambda (char) (find char "/?#"))
                                           text :start authority :end end)
          for at = (position #\@ text :start authority :end (or authority-end end)
                             :from-end t)
          do (write-string text out :start start :end authority)
             (when at (write-string "***" out))
             (write-string text out :start (or at authority) :end end)
             (setf start end)
          finally (write-string text out :start start))))

(defun run-download (command url &key output)
  (let ((messages (make-string-output-stream)))
    (unwind-protect
         (handler-case
             (uiop:run-program command :output output :error-output messages
                               #+sbcl :external-format #+sbcl '(:utf-8 :replacement #\?))
           (uiop:subprocess-error (e)
             (error "Failed to download '~A' (~A exited with code ~A)."
                    (format-fetch-output url) (first command)
                    (uiop:subprocess-error-code e))))
      (write-string (format-fetch-output (get-output-stream-string messages))
                    *error-output*))))

(defmacro with-logging ((url file &key quietly) &body body)
  (let ((now (gensym "NOW")))
    `(let ((,now (get-internal-real-time)))
       (unless ,quietly
         (format t "~&; Fetching '~A'.~%" (format-fetch-output ,url)))
       (prog1 (progn ,@body)
         (unless ,quietly
           (format t "~&; Done '~A' (~$KB) in ~A seconds.~%"
                   (file-namestring ,file)
                   (/ (ql-util:file-size ,file) 1024)
                   (coerce
                    (/ (- (get-internal-real-time) ,now)
                       internal-time-units-per-second)
                    'float)))))))

(defun run-fetch (url file &rest args &key quietly &allow-other-keys)
  (declare (ignore args))
  (let ((url (https-of url)))
    (run-download (list* *fetch-script*
                         url
                         (uiop:native-namestring
                          (uiop:ensure-absolute-pathname file *default-pathname-defaults*))
                         (and quietly (list "--quiet")))
                  url :output (and (not quietly) *standard-output*)))
  (values (make-instance 'ql-http::header :status 200)
          (probe-file file)))

(defun which (cmd)
  (handler-case
      (let* ((cmd-output
               (with-output-to-string (s)
                 (uiop:run-program #+win32
                                   `("where" ,cmd)
                                   #-win32
                                   `("sh" "-c" "command -v \"$1\"" "sh" ,cmd)
                                   :output s)))
             (trim-at (position-if
                       (lambda (c)
                         (find c '(#\Newline #\Return)))
                       cmd-output)))
        (subseq cmd-output 0 trim-at))
    (uiop/run-program:subprocess-error ()
      nil)))

(defun curl-fetch (url file &rest args &key quietly &allow-other-keys)
  (declare (ignore args))
  (let ((url (https-of url)))
    (with-logging (url file :quietly quietly)
      (run-download (list "curl" "-fsSL" url "-o" (uiop:native-namestring file))
                    url)))
  (values (make-instance 'ql-http::header :status 200)
          (probe-file file)))

(defun wget-fetch (url file &rest args &key quietly &allow-other-keys)
  (declare (ignore args))
  (let ((url (https-of url)))
    (with-logging (url file :quietly quietly)
      (run-download (list "wget" url "-O" (uiop:native-namestring file))
                    url)))
  (values (make-instance 'ql-http::header :status 200)
          (probe-file file)))

(defun add-to-fetch-scheme-functions ()
  (let* ((preference (uiop:getenvp "QLOT_FETCH"))
         (fn (cond
               ((and (null preference)
                     *fetch-script*
                     (uiop:file-exists-p *fetch-script*)
                     (or (uiop:file-exists-p
                          (asdf:system-relative-pathname :qlot #P".bundle-libs/bundle.lisp"))
                         (uiop:file-exists-p
                          (asdf:system-relative-pathname :qlot #P".qlot/setup.lisp"))))
                'run-fetch)
               ((which "curl")
                'curl-fetch)
               ((which "wget")
                'wget-fetch))))
    (when fn
      (setf ql-http:*fetch-scheme-functions*
            (append `(("https" . ,fn)
                      ("http" . ,fn))
                    ql-http:*fetch-scheme-functions*)))))

(add-to-fetch-scheme-functions)
