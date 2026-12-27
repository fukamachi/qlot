(defpackage #:qlot-tests/credentials
  (:use #:cl #:rove)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:import-from #:qlot/logger
                #:*debug*
                #:*logger-debug-stream*)
  (:import-from #:qlot/progress
                #:make-progress
                #:add-line
                #:refresh-progress-line)
  (:import-from #:qlot/source/base
                #:make-source)
  (:import-from #:qlot/utils/shell
                #:launch-lisp
                #:run-lisp
                #:shell-command-error
                #:*qlot-source-directory*)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/utils/git)
  (:import-from #:qlot/http)
  (:import-from #:qlot/cache)
  (:import-from #:qlot/install)
  (:import-from #:bordeaux-threads)
  (:import-from #:usocket))
(in-package #:qlot-tests/credentials)

;;; Every credential here is invented.

(defparameter *credential-variables*
  '("http_proxy" "HTTP_PROXY" "https_proxy" "HTTPS_PROXY" "all_proxy" "ALL_PROXY" "GITHUB_TOKEN"))

(defun set-env (name value)
  (if value
      (setf (uiop:getenv name) value)
      #+sbcl (uiop:symbol-call '#:sb-posix '#:unsetenv name)
      #-sbcl (setf (uiop:getenv name) "")))

(defmacro with-credential-variables ((&rest bindings) &body body)
  "Evaluate BODY with the environment variables BINDINGS and no other credential."
  (let ((originals (gensym "ORIGINALS")))
    `(let ((,originals (mapcar #'uiop:getenv *credential-variables*)))
       (unwind-protect
            (progn
              (dolist (name *credential-variables*)
                (set-env name nil))
              ,@(loop for (name value) in bindings
                      collect `(set-env ,name ,value))
              ,@body)
         (mapc #'set-env *credential-variables* ,originals)))))

(defmacro with-function ((name function) &body body)
  "Evaluate BODY with FUNCTION as the global definition of NAME."
  (let ((original (gensym "ORIGINAL")))
    `(let ((,original (fdefinition ',name)))
       (unwind-protect
            (progn
              (setf (fdefinition ',name) ,function)
              ,@body)
         (setf (fdefinition ',name) ,original)))))

(defun signaled-by-masking (text)
  "The condition that masking TEXT signals, or NIL."
  (handler-case (progn (assert (stringp (mask-credentials text))) nil)
    ((or error storage-condition) (e) e)))

(deftest masking-signals-for-no-text
  (with-credential-variables ()
    (dolist (text (list "basic-auth ()" ":basic-auth ()" "basic-auth (" "basic-auth \"\"" "basic-auth \""
                        "Authorization:" "Authorization: " "Authorization: \"\"" "Authorization: Basic"
                        "Authorization: Basic " "(:authorization)" "(:authorization . \"\")" "bearer-auth ( )"
                        "://" "http://" "http://@" "http://:@" "http://:@h" "http://a:" "http://[" "http://[::1"
                        "\"http://a:b" "\"://\\" "%" "%4" "%zz" "\\" "\"" "" "..."
                        (make-array 13 :element-type 'character :fill-pointer 13 :adjustable t
                                       :initial-contents "basic-auth ()")
                        (coerce "basic-auth ()" 'simple-base-string)))
      (let ((condition (signaled-by-masking text)))
        (ng condition (format nil "~S~@[ signals ~A~]" text condition)))))
  (testing "a long user and password"
    (with-credential-variables ()
      (let* ((password (format nil "~{%25x~D~}" (loop for i below 10000 collect i)))
             (text (format nil "https://alice:~A@example.invalid/ ~:*~A" password)))
        (ng (signaled-by-masking text))
        (ng (search "%25x99" (mask-credentials text))))))
  (testing "texts and variables put together at random"
    (let ((pieces (vector "basic-auth" "Authorization" "bearer-auth" "Host: " "Basic " "http://" "://" ":" "@" "/" "#" "?"
                          "%" "%25" "%40" "(" ")" "\"" "\\" " " (string #\Newline) "." "..." "=" "[" "]" "nil"
                          "alice" "s3cr3t-word" "é" (string (code-char #x1F600)) "112 97 115" "7" "-" ""))
          (state 1)
          (failures '()))
      (labels ((next (limit)
                 (setf state (mod (+ (* state 1103515245) 12345) (expt 2 31)))
                 (mod (ash state -8) limit))
               (text (limit)
                 (format nil "~{~A~}" (loop repeat (next limit)
                                            collect (aref pieces (next (length pieces)))))))
        (loop repeat 100
              for proxy = (text 8)
              for token = (text 4)
              do (with-credential-variables (("https_proxy" proxy) ("GITHUB_TOKEN" token))
                   (loop repeat 50
                         for text = (text 14)
                         for condition = (signaled-by-masking text)
                         when condition
                           do (push (list proxy token text condition) failures)))))
      (ng failures (format nil "~D failures~@[, such as ~S~]" (length failures) (first failures))))))

;; An HTTP client can take the user and password of a URL for a part of the host
(deftest user-and-password-in-a-host-header-are-masked
  (with-credential-variables ()
    (loop for (text masked) in
          '(("Host: alice:s3cr3t-word@example.invalid" "Host: ***@example.invalid")
            ("host:a:b@example.invalid:8080 " "host:***@example.invalid:8080 ")
            ("Host: tok3n-alone@example.invalid" "Host: ***@example.invalid")
            ("(\"Host: alice:p@ss/w@example.invalid\" \"p@ss/w\")" "(\"Host: ***@example.invalid\" \"***\")"))
          do (ok (equal (mask-credentials text) masked) text))
    (dolist (text '("Host: example.invalid" "Host: example.invalid:8080" "Host: [::1]:8080" "Host:"
                    "Host: foo:bar" "Host: foo. Write to me@example.invalid" "localhost:a@b"))
      (ok (equal (mask-credentials text) text) text))))

(deftest passwords-cut-off-at-a-fragment-are-masked
  (with-credential-variables ()
    (loop for (url . pieces) in
          '(("http://alice:Kx@9fWq2#Lm7@127.0.0.1:1/foo.git" "9fWq2" "Lm7")
            ("http://alice:Kx9/fWq2#Lm7@127.0.0.1:1/foo.git" "fWq2" "Lm7"))
          do (dolist (text (list url (subseq url 0 (position #\# url))))
               (let ((masked (mask-credentials text)))
                 (dolist (piece pieces)
                   (ng (search piece masked) masked)))))
    (let ((url "http://alice:Kx@9fWq2#Lm7@127.0.0.1:1/foo.git"))
      (qlot/utils/git::call-with-git-access
       url (lambda (git-url options)
             (let ((masked (mask-credentials (format nil "~A ~S" git-url options)))
                   (fatal (mask-credentials "fatal: unable to access 'http://9fWq2#Lm7@127.0.0.1:1/foo.git/': Could not resolve host: 9fWq2")))
               (dolist (piece '("9fWq2" "Lm7"))
                 (ng (search piece masked) masked)
                 (ng (search piece fatal) fatal))))))))

(deftest passwords-that-start-like-a-port-after-a-dotted-user-are-masked
  (with-credential-variables ()
    (let ((url "https://john.doe:12/34word@example.invalid/foo"))
      (ng (search "34word" (mask-credentials url))))
    (dolist (url '("https://host.example:8080/path"
                   "https://github.com/owner/repo.git"
                   "https://example.com:8080/foo@v1"
                   "https://example.com:8080/path?mail=a@example.com"))
      (ok (equal url (mask-credentials url)) url))))

#-win32
(defun request-trace (status)
  "What a request with --debug prints, to a local server that answers with STATUS."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (output (make-string-output-stream))
         (server (bt2:make-thread
                  (lambda ()
                    (usocket:with-connected-socket (socket (usocket:socket-accept listener))
                      (let ((stream (usocket:socket-stream socket)))
                        (loop for line = (read-line stream nil "")
                              until (equal "" (string-right-trim '(#\Return) line)))
                        (dolist (line (list (format nil "HTTP/1.1 ~A" status)
                                            "Content-Length: 0" "Connection: close" ""))
                          (format stream "~A~C~C" line #\Return #\Newline))
                        (finish-output stream)))))))
    (unwind-protect
         (handler-case
             (let ((*debug* t)
                   (*standard-output* output))
               (qlot/http:get (format nil "http://alice:s3cr3t-w%40rd@127.0.0.1:~D/foo"
                                      (usocket:get-local-port listener))))
           (error () nil))
      (usocket:socket-close listener)
      (ignore-errors (bt2:join-thread server)))
    (get-output-stream-string output)))

#-win32
(deftest request-traces-hold-no-credentials
  (with-credential-variables ()
    (dolist (status '("200 OK" "403 Forbidden"))
      (let ((trace (request-trace status)))
        (ok (search "GET /foo HTTP/1.1" trace) status)
        (ok (search status trace))
        (ok (or (search "Host: ***@127.0.0.1" trace)
                (search "Host: 127.0.0.1:" trace))
            trace)
        (ng (search "s3cr3t" trace))
        (ng (search "alice" trace))))))

(deftest masked-secrets-follow-the-environment
  (with-credential-variables (("GITHUB_TOKEN" "invented-t0ken"))
    (ok (equal (mask-credentials "a invented-t0ken b") "a *** b"))
    (set-env "GITHUB_TOKEN" "an0ther-one")
    (ok (equal (mask-credentials "a invented-t0ken b") "a invented-t0ken b"))
    (ok (equal (mask-credentials "a an0ther-one b") "a *** b"))
    (set-env "GITHUB_TOKEN" nil)
    (ok (equal (mask-credentials "a an0ther-one b") "a an0ther-one b"))))

(deftest percent-signs-in-a-secret-are-masked-in-each-form
  (loop for (password . forms) in '(("p%25q%z" "p%25q%z" "p%2525q%25z" "p%25q%25z")
                                    ("p%2525q" "p%2525q" "p%252525q" "p%25q" "p%q")
                                    ("p%q%%r" "p%q%%r" "p%25q%25%25r"))
        do (with-credential-variables (("GITHUB_TOKEN" password))
             (dolist (form forms)
               (unless (equal form "p%q")
                 (ok (equal (mask-credentials (format nil "a ~A b" form)) "a *** b")
                     (format nil "~A for ~A" form password)))))))

(deftest text-without-credentials-is-cheap
  (with-credential-variables (("GITHUB_TOKEN" "ghs_inventedInvented0123456789")
                              ("https_proxy" "http://alice:s3cr3t-word@proxy.invalid:8080"))
    (dolist (text (list "" "[12/34] alexandria" "Installing a new release \"mylib\"."
                        "Downloading \"https://example.com/archive/foo-1.0.tgz\""
                        (format nil "● été ~D 50%" 105)))
      (ok (eq (mask-credentials text) text) (format nil "~S is returned itself" text))
      #+sbcl
      (let ((before (sb-ext:get-bytes-consed)))
        (loop repeat 1000 do (mask-credentials text))
        ;; What is left is reading the variables
        (let ((bytes (round (- (sb-ext:get-bytes-consed) before) 1000)))
          (ok (< bytes 4096) (format nil "~D bytes for ~S" bytes text)))))))

(deftest progress-lines-are-masked-once
  (with-credential-variables ()
    (let ((calls '())
          (mask #'mask-credentials)
          (output (make-string-output-stream))
          (url "https://alice:s3cr3t-word@example.invalid/foo"))
      (with-function (mask-credentials (lambda (text)
                                         (push text calls)
                                         (funcall mask text)))
        (let* ((manager (make-progress nil :stream output))
               (line (add-line manager (format nil "foo ~A" url)))
               (body (format nil "Downloading ~A" url)))
          (loop repeat 10
                do (refresh-progress-line manager line body))
          (ok (= 1 (count body calls :test #'equal)) "the body")
          (ok (= 1 (count (format nil "foo ~A" url) calls :test #'equal)) "the header")
          (refresh-progress-line manager line (format nil "Downloaded ~A" url))))
      (let ((output (get-output-stream-string output)))
        (ok (search "Downloading https://***@example.invalid/foo" output))
        (ok (search "Downloaded https://***@example.invalid/foo" output))
        (ng (search "s3cr3t-word" output) output)))))

(defun warnings-of (function)
  "The messages of the warnings that FUNCTION signals."
  (let ((messages '()))
    (handler-bind ((warning (lambda (condition)
                              (push (princ-to-string condition) messages)
                              (muffle-warning condition))))
      (funcall function))
    messages))

(define-condition file-with-url-error (file-error) ()
  (:report (lambda (condition stream)
             (format stream "Can't open ~A" (file-error-pathname condition)))))

(define-condition storage-with-url-condition (storage-condition)
  ((url :initarg :url))
  (:report (lambda (condition stream)
             (format stream "No space for ~A" (slot-value condition 'url)))))

(defun put-file (path)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output)
    (write-line "; test" out)))

(defun make-release (dist-directory)
  "A release of a dist in DIST-DIRECTORY, whose installation does nothing."
  (flet ((in-ql-dist (name)
           (uiop:find-symbol* name '#:ql-dist)))
    ;; The class is defined when the test runs, once the ql-dist package exists.
    #+mallet (declaim (mallet:suppress-next :no-eval))
    (eval
     `(progn
        (defclass release-installed-by-nothing (,(in-ql-dist '#:release)) ())
        (defmethod ,(in-ql-dist '#:install) ((release release-installed-by-nothing))
          release)))
    (make-instance 'release-installed-by-nothing
                   :project-name "foo"
                   :archive-url "http://example.invalid/foo.tgz"
                   :archive-md5 "0"
                   :prefix "foo-1"
                   :dist (make-instance (in-ql-dist '#:dist)
                                        :canonical-distinfo-url "http://example.invalid/foo.txt"
                                        :base-directory dist-directory))))

(deftest cache-warnings-hold-no-credentials
  (with-credential-variables ()
    (with-tmp-directory (tmp)
      (let* ((qlot/cache:*cache-directory* (merge-pathnames "cache/" tmp))
             (qlot/cache:*cache-enabled* t)
             (dist (merge-pathnames "dist/" tmp))
             (source (make-source :git "foo" "http://example.invalid/foo.git"))
             (url "https://alice:s3cr3t-word@example.invalid/foo")
             (fail (lambda (&rest args)
                     (declare (ignore args))
                     (error 'file-with-url-error :pathname url)))
             (run-out (lambda (&rest args)
                        (declare (ignore args))
                        (error 'storage-with-url-condition :url url))))
        (setf (qlot/source/base:source-version source) "git-1")
        (dolist (file '("distinfo.txt" "systems.txt" "releases.txt" "software/foo-1/foo.asd"))
          (put-file (merge-pathnames file dist)))
        (flet ((check (description function &rest beginnings)
                 (testing description
                   (let ((messages (warnings-of function)))
                     (ok (= (length beginnings) (length messages)))
                     (dolist (beginning beginnings)
                       (ok (find beginning messages :test #'uiop:string-prefix-p) beginning))
                     (dolist (message messages)
                       (ok (search "https://***@example.invalid/foo" message) message)
                       (ng (search "s3cr3t-word" message) message)))))
               (save ()
                 (qlot/cache:save-to-cache source dist)))
          (with-function (qlot/cache:cache-metadata-path fail)
            (check "saving" #'save "Failed to cache foo: Can't open"))
          (with-function (qlot/cache:cache-metadata-path run-out)
            (check "saving without space" #'save "Failed to cache foo: storage error"))
          (with-function (qlot/cache:cache-metadata-path fail)
            (check "restoring"
                   (lambda ()
                     (qlot/cache:restore-from-cache source (merge-pathnames "restored/" tmp)))
                   "Cache for foo is unusable"))
          ;; The libraries are in the cache by the time a link is to replace them
          (with-function (qlot/cache:remove-path fail)
            (check "putting a library back" #'save
                   "Failed to restore foo-1" "Failed to cache foo: Can't open"))
          (qlot/install:load-release-cache-method)
          (let ((release (make-release dist)))
            (with-function (qlot/cache:save-release-to-cache fail)
              (check "saving a release"
                     (lambda ()
                       (qlot/install:with-release-cache
                         (uiop:symbol-call '#:ql-dist '#:install release)))
                     "Failed to cache release foo"))))))))

(defun child-error-output (form &rest args)
  "What a child Lisp that evaluates FORM writes to its standard error."
  (let* ((process (let ((*logger-debug-stream* (make-broadcast-stream)))
                    (apply #'launch-lisp (list form) args)))
         (output (uiop:slurp-stream-string (uiop:process-info-error-output process))))
    (uiop:wait-process process)
    (uiop:close-streams process)
    output))

(deftest child-lisp-errors-hold-no-credentials
  (with-credential-variables (("GITHUB_TOKEN" "invented-t0ken"))
    (let ((form '(error "Failed on ~A with ~A"
                  "https://alice:s3cr3t-word@example.invalid/foo" (uiop:getenv "GITHUB_TOKEN"))))
      (flet ((check (output)
               (ok (search "Failed on https://***@example.invalid/foo with ***" output) output)
               (ng (search "s3cr3t-word" output))
               (ng (search "invented-t0ken" output))))
        (testing "raised to the parent"
          (check (handler-case (run-lisp (list form))
                   (shell-command-error (e) (princ-to-string e)))))
        (loop for (description debug . args) in
              `(("without Qlot" nil)
                ("with a backtrace" t)
                ("with Qlot loaded" nil :systems ("qlot/credentials")
                                        :source-registry ,*qlot-source-directory*))
              do (testing description
                   (let ((output (let ((*debug* debug))
                                   (apply #'child-error-output
                                          ;; With --non-interactive, SBCL quits before it
                                          ;; calls *DEBUGGER-HOOK*
                                          `(progn
                                             #+sbcl (sb-ext:enable-debugger)
                                             ,form)
                                          args))))
                     (check output)
                     (ok (eq debug (and (search "Backtrace" output) t))))))))))
