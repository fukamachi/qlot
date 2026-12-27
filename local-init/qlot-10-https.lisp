(defpackage #:qlot/local-init/https
  (:use #:cl))
(in-package #:qlot/local-init/https)

#+(and sbcl (not (or win32 mswindows)))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defvar *windows-input-p* #+(or win32 mswindows) t #-(or win32 mswindows) nil)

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

(defun url-userinfo (url)
  (let* ((separator (search "://" url))
         (start (and separator (+ separator 3)))
         (end (and start (position-if (lambda (char) (find char "/?#"))
                                      url :start start)))
         (at (and start (position #\@ url :start start :end end :from-end t))))
    (when at (subseq url start at))))

(defun format-download-url (url)
  (let ((userinfo (url-userinfo url)))
    (if userinfo
        (let ((start (+ (search "://" url) 3)))
          (concatenate 'string (subseq url 0 start) "***"
                       (subseq url (+ start (length userinfo)))))
        url)))

(defun curl-input (url)
  (with-output-to-string (out)
    (write-string "url = \"" out)
    (loop for char across url
          do (when (find char '(#\\ #\")) (write-char #\\ out))
             (write-char char out))
    (write-char #\" out)))

(defun call-with-download-input (text function)
  (when (some (lambda (char) (find char '(#\Newline #\Return #\Null))) text)
    (error "Invalid download URL."))
  (if *windows-input-p*
      (uiop:with-temporary-file (:stream out :pathname file :direction :output)
        (write-line text out)
        (close out)
        (funcall function file))
      (#+(and sbcl (not (or win32 mswindows))) sb-sys:without-interrupts
       #-(and sbcl (not (or win32 mswindows))) progn
        (let* ((template (uiop:native-namestring
                          (merge-pathnames "qlot-fetch-XXXXXX" (uiop:temporary-directory))))
               (name #+(and sbcl (not (or win32 mswindows))) (sb-posix:mkdtemp template)
                     #-(and sbcl (not (or win32 mswindows)))
                     (string-right-trim '(#\Newline #\Return)
                                        (uiop:run-program (list "mktemp" "-d" template) :output :string)))
               (directory (uiop:ensure-directory-pathname (uiop:parse-native-namestring name)))
               (file (merge-pathnames "input" directory)))
          (unwind-protect
               (#+(and sbcl (not (or win32 mswindows))) sb-sys:with-local-interrupts
                #-(and sbcl (not (or win32 mswindows))) progn
                 (uiop:run-program (list "chmod" "700" (uiop:native-namestring directory)))
                 (with-open-file (out file :direction :output :if-exists :error)
                   (uiop:run-program (list "chmod" "600" (uiop:native-namestring file)))
                   (write-line text out))
                 (funcall function file))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))))

(defun run-download (command url &key output input)
  (let ((messages (make-string-output-stream)))
    (unwind-protect
         (handler-case
             (uiop:run-program command :input input :output output :error-output messages
                               #+sbcl :external-format #+sbcl '(:utf-8 :replacement #\?))
           (uiop:subprocess-error (e)
             (error "Failed to download '~A' (~A exited with code ~A)."
                    (format-download-url url) (first command)
                    (uiop:subprocess-error-code e))))
      (write-string (format-fetch-output (get-output-stream-string messages))
                    *error-output*))))

(defun download-with-input (command url input &key output)
  (if input
      (call-with-download-input
       input (lambda (file) (run-download command url :input file :output output)))
      (run-download command url :output output)))

(defmacro with-logging ((url file &key quietly) &body body)
  (let ((now (gensym "NOW")))
    `(let ((,now (get-internal-real-time)))
       (unless ,quietly
         (format t "~&; Fetching '~A'.~%" (format-download-url ,url)))
       (prog1 (progn ,@body)
         (unless ,quietly
           (format t "~&; Done '~A' (~$KB) in ~A seconds.~%"
                   (file-namestring ,file)
                   (/ (ql-util:file-size ,file) 1024)
                   (coerce
                    (/ (- (get-internal-real-time) ,now)
                       internal-time-units-per-second)
                    'float)))))))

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

(defun fetch-script-input-p ()
  (and *fetch-script*
       (uiop:file-exists-p *fetch-script*)
       (multiple-value-bind (output errors status)
           (uiop:run-program (list *fetch-script* "--supports-url-input")
                             :output :string :ignore-error-status t)
         (declare (ignore errors))
         (and (zerop status)
              (string= "url-input" (string-right-trim '(#\Newline #\Return) output))))))

(defun wget-userinfo-p (userinfo)
  (let ((unreserved "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~"))
    (loop for index from 0 below (length userinfo)
          for char = (char userinfo index)
          always (cond
                   ((find char unreserved) t)
                   ((find char "!$&'()*+,;=:") t)
                   ((and (char= char #\%) (< (+ index 2) (length userinfo)))
                    (let* ((high (digit-char-p (char userinfo (1+ index)) 16))
                           (low (digit-char-p (char userinfo (+ index 2)) 16))
                           (decoded (and high low (code-char (+ (* high 16) low)))))
                      (and decoded (find decoded unreserved))))))))

(defun wget-input-p (url)
  (let ((userinfo (url-userinfo url)))
    (and (wget-userinfo-p userinfo)
         (which "wget")
         (let ((version (uiop:run-program '("wget" "--version")
                                          :output :string :ignore-error-status t)))
           (eql 0 (search "GNU Wget" version))))))

(defun download-alternative (url file quietly excluded)
  (let ((method
          (cond
            ((which "curl") 'curl-fetch)
            ((and (not (eq excluded 'wget-fetch)) (wget-input-p url)) 'wget-fetch)
            ((and (not (eq excluded 'run-fetch)) (fetch-script-input-p)) 'run-fetch)
            (t (error "This URL requires curl or another compatible download tool.")))))
    (funcall method url file :quietly quietly)))

(defun run-fetch (url file &rest args &key quietly &allow-other-keys)
  (declare (ignore args))
  (let* ((url (https-of url))
         (input (and (url-userinfo url) url)))
    (when (and input (not (fetch-script-input-p)))
      (return-from run-fetch (download-alternative url file quietly 'run-fetch)))
    (download-with-input
     (list* *fetch-script* (if input "-" url)
            (uiop:native-namestring
             (uiop:ensure-absolute-pathname file *default-pathname-defaults*))
            (and quietly (list "--quiet")))
     url input :output (and (not quietly) *standard-output*)))
  (values (make-instance 'ql-http::header :status 200)
          (probe-file file)))

(defun curl-fetch (url file &rest args &key quietly &allow-other-keys)
  (declare (ignore args))
  (let* ((url (https-of url))
         (input (and (url-userinfo url) (curl-input url))))
    (with-logging (url file :quietly quietly)
      (download-with-input
       (append (list "curl" "-fsSL") (if input '("-K" "-") (list url))
               (list "-o" (uiop:native-namestring file)))
       url input)))
  (values (make-instance 'ql-http::header :status 200)
          (probe-file file)))

(defun wget-fetch (url file &rest args &key quietly &allow-other-keys)
  (declare (ignore args))
  (let* ((url (https-of url))
         (input (and (url-userinfo url) url)))
    (when (and input (not (wget-input-p url)))
      (return-from wget-fetch (download-alternative url file quietly 'wget-fetch)))
    (with-logging (url file :quietly quietly)
      (download-with-input
       (append (list "wget") (if input '("-i" "-") (list url))
               (list "-O" (uiop:native-namestring file)))
       url input)))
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
               ((and (equal preference "wget") (which "wget"))
                'wget-fetch)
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
