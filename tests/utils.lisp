(defpackage #:qlot-tests/utils
  (:use #:cl
        #:rove
        #:qlot/utils)
  (:import-from #:qlot/source/base
                #:make-source)
  (:import-from #:qlot/source/git
                #:source-git-ref)
  (:import-from #:qlot/distify/git)
  (:import-from #:qlot/source/local
                #:source-local)
  (:import-from #:qlot/color
                #:*enable-color*
                #:color-text)
  (:import-from #:qlot/logger)
  (:import-from #:qlot/http)
  (:import-from #:qlot/proxy)
  (:import-from #:dexador)
  (:import-from #:flexi-streams)
  (:import-from #:qlot/progress)
  (:import-from #:qlot/cli)
  (:import-from #:qlot/utils/qlot)
  (:import-from #:qlot/utils/project
                #:project-dependencies)
  (:import-from #:qlot/utils/git
                #:git-ref)
  (:import-from #:qlot/utils/file
                #:replace-file-content)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/utils)

(deftest make-keyword-tests
  (ok (eq (make-keyword "foo") :foo))
  (ok (eq (make-keyword "FOO") :foo))
  (ok (eq (make-keyword "Foo") :foo))
  (ok (eq (make-keyword :|foo|) :foo))
  (ok (eq (make-keyword '|foo|) :foo))
  (ok (signals (make-keyword 1))))

(deftest exclude-rule-tests
  (loop for (rule name expected) in '(("*-test" "x-test" t)
                                      ("*-test" "x-test-test" t)
                                      ("*-test" "x-tests" nil)
                                      ("*-test" "-test" t)
                                      ("*-test" "test" nil)
                                      ("a*a" "a" nil)
                                      ("a*a" "aa" t)
                                      ("a*a" "abaa" t)
                                      ("a*-test*-t" "a-test-x-t" t)
                                      ("*-test*" "x-tests" t)
                                      ("x-test" "x-test" t)
                                      ("x-test" "x-test-test" nil)
                                      ("*" "x" t))
        do (with-tmp-directory (tmp)
             ;; A system that the rule excludes adds no dependency
             (with-open-file (out (merge-pathnames (format nil "~A.asd" name) tmp)
                                  :direction :output)
               (format out "(defsystem ~S :depends-on (\"alexandria\"))~%" name))
             (unwind-protect
                  (ok (eq (null (let ((qlot/logger:*logger-message-stream* (make-broadcast-stream)))
                                  (project-dependencies tmp :exclude (list rule))))
                          expected)
                      (format nil "~S ~:[does not match~;matches~] ~S" rule expected name))
               (asdf:clear-system name)))))

(deftest split-with-tests
  (ok (equal (split-with #\Space "a b c")
             '("a" "b" "c")))
  (ok (equal (split-with #\Space "  a   b c ")
             '("a" "b" "c")))
  (ok (equal (split-with #\Space "abc")
             '("abc")))
  (ok (equal (split-with #\Space "a b c " :limit 2)
             '("a" "b c "))))

(deftest scrub-url-credentials-tests
  ;; Credentialed forms — userinfo must be stripped
  (ok (equal (qlot/utils::scrub-url-credentials "https://x-access-token:TOKEN@github.com/foo/bar")
             "https://github.com/foo/bar")
      "token:password form stripped")
  (ok (equal (qlot/utils::scrub-url-credentials "https://ghp_secret@github.com/foo/bar")
             "https://github.com/foo/bar")
      "bare-token userinfo (no colon) stripped")
  (ok (equal (qlot/utils::scrub-url-credentials "https://user:pass@gitlab.com/a/b.git")
             "https://gitlab.com/a/b.git")
      "user:pass form stripped")
  ;; Non-credentialed inputs — must pass through unchanged
  (ok (equal (qlot/utils::scrub-url-credentials "https://github.com/foo/bar")
             "https://github.com/foo/bar")
      "URL without credentials unchanged")
  (ok (equal (qlot/utils::scrub-url-credentials "git@github.com:foo/bar")
             "git@github.com:foo/bar")
      "SCP form (no ://) unchanged")
  (ok (null (qlot/utils::scrub-url-credentials nil))
      "nil passes through as NIL")
  ;; @ outside authority must not be stripped
  (ok (equal (qlot/utils::scrub-url-credentials "https://github.com/foo/bar?e=a@b.com")
             "https://github.com/foo/bar?e=a@b.com")
      "@ in query string not stripped")
  ;; A literal @ inside the userinfo (e.g. a token containing @) must be
  ;; fully stripped to the last @ in the authority, leaving no residue
  (ok (equal (qlot/utils::scrub-url-credentials "https://user:p@ss@github.com/foo/bar")
             "https://github.com/foo/bar")
      "@ within userinfo stripped to the last authority @"))

(defun run-git (directory &rest args)
  (string-right-trim
   '(#\Newline #\Return)
   (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                            "-c" "user.name=qlot" "-c" "user.email=qlot@example.invalid"
                            "-c" "commit.gpgsign=false" "-c" "tag.gpgsign=false"
                            args)
                     :output :string
                     :error-output :string)))

(defun resolved-ref (repository &rest args)
  "The commit a qlfile `git` line pointing at REPOSITORY resolves to."
  (let ((source (apply #'make-source :git "app" (uiop:native-namestring repository) args)))
    (qlot/distify/git::load-source-git-version source)
    (source-git-ref source)))

(deftest git-ref-exact-name-tests
  (with-tmp-directory (repo)
    (flet ((commit (message)
             (run-git repo "commit" "--quiet" "--allow-empty" "-m" message)
             (run-git repo "rev-parse" "HEAD")))
      (run-git repo "init" "--quiet")
      (run-git repo "symbolic-ref" "HEAD" "refs/heads/main")
      (let ((old (commit "old"))
            (new (commit "new")))
        ;; These sort before refs/heads/main and refs/tags/v1
        (run-git repo "branch" "backup/main" old)
        (run-git repo "tag" "backup/v1" old)
        (run-git repo "tag" "v1" new)
        (run-git repo "tag" "-a" "-m" "annotated" "v2" new)
        ;; A branch and a tag sharing one name
        (run-git repo "branch" "both" old)
        (run-git repo "tag" "both" new)
        (ok (equal (resolved-ref repo :branch "main") new)
            ":branch is not taken from a branch whose name only ends with it")
        (ok (equal (resolved-ref repo) new)
            "HEAD without :branch or :tag")
        (ok (equal (resolved-ref repo :tag "v1") new)
            ":tag resolves to that tag")
        (ok (equal (resolved-ref repo :tag "v2")
                   (run-git repo "rev-parse" "refs/tags/v2"))
            "an annotated tag resolves to its tag object")
        (ok (equal (resolved-ref repo :branch "both") old)
            ":branch prefers the branch")
        (ok (equal (resolved-ref repo :tag "both") new)
            ":tag prefers the tag")
        (ok (equal (resolved-ref repo :branch "v1") new)
            ":branch naming only a tag still resolves")
        (ok (equal (git-ref (uiop:native-namestring repo) "refs/heads/main") new)
            "a full ref name")
        (dolist (args '((:branch "nothing") (:tag "nothing") (:branch "ain")
                        (:branch "ma*") (:branch "")))
          (ok (handler-case (progn (apply #'resolved-ref repo args) nil)
                (error (e)
                  (search "No git references named" (princ-to-string e))))
              (format nil "~{~S ~S~} does not exist" args)))))))

(defmacro output-of (&body body)
  "Everything BODY prints through the logger, standard or error output."
  `(with-output-to-string (out)
     (let ((*standard-output* out)
           (*error-output* out)
           (*enable-color* nil))
       ,@body)))

(deftest git-warning-with-tilde-tests
  (flet ((lookup (url)
           "The warnings and the error message of looking up a missing ref in URL."
           (let ((warnings '()))
             (let ((message
                     (handler-case
                         (handler-bind ((warning (lambda (w)
                                                   (push (princ-to-string w) warnings)
                                                   (muffle-warning w))))
                           (git-ref url "nope"))
                       (error (e) (princ-to-string e)))))
               (values warnings message)))))
    (multiple-value-bind (warnings message)
        (lookup "file:///nonexistent/~user/repo~A")
      (ok (and (= 1 (length warnings))
               (search "/nonexistent/~user/repo~A" (first warnings)))
          (format nil "~{~A~}" warnings))
      ;; The same error as for a URL without "~", whatever its wording
      (ok (and (search "nope" message)
               (equal message
                      (nth-value 1 (lookup "file:///nonexistent/user/repo"))))
          message))))

(deftest tilde-in-message-tests
  (ok (equal (let ((*enable-color* nil))
               (color-text :red "~/x ~A ~"))
             "~/x ~A ~")
      "text without arguments is not a format control")
  (ok (equal (let ((*enable-color* nil))
               (color-text :red "~A~%" "~/x"))
             (format nil "~~/x~%"))
      "a control with arguments is still formatted")
  (ok (search "Directory '~/x' does not exist."
              (output-of (qlot/logger:warn-message "Directory '~A' does not exist." "~/x")))
      "logger warning")
  (ok (search "~/x" (output-of (let ((qlot/logger:*enable-whisper* t))
                                 (qlot/logger:whisper "Loading '~A'..." "~/x"))))
      "whisper")
  (ok (search "Downloading ~/x"
              (output-of (qlot/progress:print-progress
                          (qlot/progress:make-line "app") "Downloading ~/x" *standard-output*)))
      "progress line"))

(deftest tilde-in-missing-local-directory-tests
  (with-tmp-directory (dir)
    (let ((source (make-instance 'source-local
                                 :project-name "app"
                                 :path (concatenate 'string (uiop:native-namestring dir) "~/x"))))
      (ok (search "~/x"
                  (output-of
                    (qlot/utils/qlot:dump-source-registry-conf
                     (make-broadcast-stream) (list source))))))))

(defun qlot-command-output (&rest argv)
  "Everything `qlot ARGV...` prints, without ending this process."
  (let ((quit (fdefinition 'uiop:quit)))
    (unwind-protect
         (progn
           (setf (fdefinition 'uiop:quit)
                 (lambda (&rest args)
                   (throw 'quit args)))
           (output-of
             (catch 'quit
               (apply #'qlot/cli:qlot-command argv))))
      (setf (fdefinition 'uiop:quit) quit))))

;; "~~" is a valid directive: text used as a format control loses one "~".
(deftest tilde-in-cli-message-tests
  (ok (search "~~/x" (qlot-command-output "~~/x"))
      "error message for an unknown command")
  (ok (search "add ~~/x" (qlot-command-output "install" "~~/x"))
      "the suggestion for an unknown argument")
  (with-tmp-directory (dir)
    (ensure-directories-exist (merge-pathnames ".qlot/" dir))
    (flet ((write-file (name content)
             (with-open-file (out (merge-pathnames name dir)
                                  :direction :output)
               (write-line content out))))
      (write-file "qlfile" "git a~~b https://example.invalid/a.git")
      (write-file "qlfile.lock" "")
      (write-file ".qlot/setup.lisp" ""))
    (let ((*default-pathname-defaults* *default-pathname-defaults*))
      (ok (search "a~~b" (qlot-command-output "check" "--dir" (uiop:native-namestring dir)))
          "the list of missing projects"))))

#+(and sbcl (not win32))
(deftest replace-file-content-mode-tests
  (with-tmp-directory (dir)
    (flet ((mode (file)
             (logand (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring file)))
                     #o7777)))
      (dolist (name '("qlfile" "qlfile.lock"))
        (let ((file (merge-pathnames name dir)))
          (dolist (bits '(#o600 #o664 #o400))
            (uiop:delete-file-if-exists file)
            (with-open-file (out file :direction :output)
              (write-string "old" out))
            (sb-posix:chmod (uiop:native-namestring file) bits)
            (replace-file-content file "new")
            (ok (= (mode file) bits)
                (format nil "~A stays ~O" name bits))
            (ok (equal (uiop:read-file-string file) "new")))))
      (let ((plain (merge-pathnames "plain" dir))
            (new (merge-pathnames "new" dir)))
        (with-open-file (out plain :direction :output)
          (write-string "x" out))
        (replace-file-content new "x")
        (ok (= (mode new) (mode plain))
            "a new file gets the mode of any new file")))))

(defun call-with-proxy-env (variables function)
  "Call FUNCTION with only VARIABLES among the proxy variables, without any network."
  (let* ((names '("https_proxy" "HTTPS_PROXY" "no_proxy" "NO_PROXY"))
         (saved (mapcar #'uiop:getenv names))
         (get (fdefinition 'dex:get))
         (qlot/proxy:*proxy* "http://plain:1")
         used)
    (unwind-protect
         (progn
           ;; Clear all before setting any: names differing only in case
           ;; are one variable on Windows.
           (dolist (name names)
             (setf (uiop:getenv name) ""))
           (dolist (name names)
             (let ((value (cdr (assoc name variables :test #'string=))))
               (when value
                 (setf (uiop:getenv name) value))))
           (setf (fdefinition 'dex:get)
                 (lambda (url &rest args)
                   (declare (ignore url))
                   (setf used (getf args :proxy))
                   (values (flexi-streams:make-in-memory-input-stream
                            (make-array 0 :element-type '(unsigned-byte 8)))
                           200 (make-hash-table :test 'equal))))
           (with-tmp-directory (dir)
             (funcall function
                      (lambda (url)
                        (qlot/http:fetch url (merge-pathnames "unused" dir))
                        (let ((fetched used))
                          (qlot/http:get url)
                          (if (equal fetched used)
                              used
                              (list :fetch fetched :get used)))))))
      (setf (fdefinition 'dex:get) get)
      (loop for name in names
            for value in saved
            do (setf (uiop:getenv name) (or value ""))))))

(defmacro with-proxy-env ((proxy-of &rest variables) &body body)
  `(call-with-proxy-env ',variables (lambda (,proxy-of) ,@body)))

(deftest https-proxy-tests
  ;; Windows cannot hold both cases of a name
  #-(or mswindows win32)
  (with-proxy-env (proxy-of ("https_proxy" . "http://lower:2") ("HTTPS_PROXY" . "http://upper:3"))
    (ok (equal (funcall proxy-of "https://example.com/a") "http://lower:2"))
    (ok (equal (funcall proxy-of "HTTPS://example.com/a") "http://lower:2"))
    (ok (equal (funcall proxy-of "http://example.com/a") "http://plain:1")))
  (with-proxy-env (proxy-of ("https_proxy" . "") ("HTTPS_PROXY" . "http://upper:3"))
    (ok (equal (funcall proxy-of "https://example.com/a") "http://upper:3")))
  (with-proxy-env (proxy-of)
    (ok (equal (funcall proxy-of "https://example.com/a") "http://plain:1"))
    (ok (equal (funcall proxy-of "http://example.com/a") "http://plain:1"))))

(deftest no-proxy-tests
  (dolist (entry '("example.com" ".example.com" "EXAMPLE.com" "other.test, .Example.Com ,x"))
    (call-with-proxy-env
     `(("no_proxy" . ,entry))
     (lambda (proxy-of)
       (testing entry
         (ok (null (funcall proxy-of "https://example.com/a")))
         (ok (null (funcall proxy-of "http://API.Example.COM:8080/a")))
         (ok (equal (funcall proxy-of "http://notexample.com/a") "http://plain:1"))
         (ok (equal (funcall proxy-of "http://example.com.evil.test/a") "http://plain:1"))))))
  (with-proxy-env (proxy-of ("no_proxy" . "*") ("https_proxy" . "http://lower:2"))
    (ok (null (funcall proxy-of "https://anything.test/")))
    (ok (null (funcall proxy-of "http://127.0.0.1/"))))
  (with-proxy-env (proxy-of ("no_proxy" . "") ("NO_PROXY" . "example.com"))
    (ok (null (funcall proxy-of "http://example.com/"))))
  #-(or mswindows win32)
  (with-proxy-env (proxy-of ("no_proxy" . "other.test") ("NO_PROXY" . "example.com"))
    (ok (equal (funcall proxy-of "http://example.com/") "http://plain:1")))
  (with-proxy-env (proxy-of ("no_proxy" . ",, .,0.1,::1,dot.test."))
    (ok (equal (funcall proxy-of "http://example.com/") "http://plain:1"))
    (ok (equal (funcall proxy-of "http://127.0.0.1/") "http://plain:1"))
    (ok (null (funcall proxy-of "http://[::1]:8000/")))
    (ok (null (funcall proxy-of "http://dot.test/")))))

(deftest no-proxy-curl-reading-tests
  (with-proxy-env (proxy-of ("no_proxy" . "[::1],..example.com"))
    (ok (equal (funcall proxy-of "http://[::1]/") "http://plain:1"))
    (ok (equal (funcall proxy-of "http://example.com/") "http://plain:1"))))

(defun call-with-progress-observer (observer function)
  (let ((refresh (fdefinition 'qlot/progress:refresh-progress-line)))
    (unwind-protect
         (progn
           (setf (fdefinition 'qlot/progress:refresh-progress-line)
                 (lambda (manager line body)
                   (funcall observer (bt2:current-thread))
                   (funcall refresh manager line body)))
           (funcall function))
      (setf (fdefinition 'qlot/progress:refresh-progress-line) refresh))))

(deftest parallel-progress-drains-updates
  (dolist (fail '(nil t))
    (let ((thread nil)
          (messages (loop for i below 1000 collect (format nil "update-~4,'0D!" i))))
      (let ((output
              (call-with-progress-observer
               (lambda (current-thread) (setf thread current-thread))
               (lambda ()
                 (output-of
                   (flet ((run-worker ()
                            (qlot/progress:run-in-parallel
                             (lambda (job)
                               (declare (ignore job))
                               (dolist (message messages)
                                 (qlot/progress:progress :in-progress "~A" message))
                               (when fail (error "worker failed")))
                             '(job))))
                     (if fail
                         (ok (signals (run-worker)))
                         (run-worker))))))))
        (ok thread)
        (ok (and thread (not (bt2:thread-alive-p thread))))
        (ok (every (lambda (message) (search message output)) messages)
            "All queued updates are printed before returning or signaling")))))

(deftest parallel-progress-drawing-error
  (let ((refresh (fdefinition 'qlot/progress:refresh-progress-line)))
    (unwind-protect
         (progn
           (setf (fdefinition 'qlot/progress:refresh-progress-line)
                 (lambda (&rest args)
                   (declare (ignore args))
                   (error "Drawing failed")))
           (dolist (fail '(nil t))
             (let (outcome
                   (output (make-string-output-stream)))
               (let ((*standard-output* output)
                     (*error-output* output))
                 (setf outcome
                       (handler-case
                           (progn
                             (qlot/progress:run-in-parallel
                              (lambda (job)
                                (declare (ignore job))
                                (qlot/progress:progress :done "Finished")
                                (when fail (error "Job failed")))
                              '(job))
                             :success)
                         (error (condition) (princ-to-string condition)))))
               (ok (equal outcome (if fail "Job failed" :success)))
               (ok (search "Drawing failed" (get-output-stream-string output))))))
      (setf (fdefinition 'qlot/progress:refresh-progress-line) refresh))))

#+(and sbcl (not win32))
(deftest parallel-job-failure-no-wait
  (let ((started (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore))
        (returned (sb-thread:make-semaphore))
        (held-thread nil)
        (late-progress nil)
        (queued-started nil)
        (outcome nil)
        (output (make-string-output-stream)))
    (let ((caller
            (bt2:make-thread
             (lambda ()
               (let ((*standard-output* output)
                     (*error-output* output))
                 (setf outcome
                       (handler-case
                           (qlot/progress:run-in-parallel
                            (lambda (job)
                              (ecase job
                                (:held
                                 (setf held-thread (bt2:current-thread))
                                 (qlot/progress:progress :in-progress "Held update")
                                 (sb-thread:signal-semaphore started)
                                 (sb-thread:wait-on-semaphore release)
                                 (setf late-progress
                                       (qlot/progress:progress :done "Late update")))
                                (:fail
                                 (sb-thread:wait-on-semaphore started)
                                 (error "Parallel job failed"))
                                (:queued
                                 (setf queued-started t))))
                            '(:held :queued :fail :queued)
                            :concurrency 2)
                         (error (condition) (princ-to-string condition)))))
               (sb-thread:signal-semaphore returned)))))
      (unwind-protect
           (progn
             (sb-ext:with-timeout 10
               (sb-thread:wait-on-semaphore returned))
             (ok (equal outcome "Parallel job failed"))
             (ok (search "Held update" (get-output-stream-string output))))
        (sb-thread:signal-semaphore release)
        (bt2:join-thread caller)
        (when held-thread
          (sb-ext:with-timeout 10
            (bt2:join-thread held-thread))))
      (ok (equal late-progress "Late update"))
      (ok (not queued-started)))))

#+(and sbcl (not win32))
(deftest parallel-progress-interrupt
  (let ((caller sb-thread:*current-thread*)
        (release (sb-thread:make-semaphore))
        (finished (sb-thread:make-semaphore))
        (observed (sb-thread:make-semaphore))
        (progress-thread nil))
    (unwind-protect
         (call-with-progress-observer
          (lambda (current-thread)
            (setf progress-thread current-thread)
            (sb-thread:signal-semaphore observed))
          (lambda ()
            (sb-ext:with-timeout 60
              (ok (eq :interrupted
                      (handler-case
                          (qlot/progress:run-in-parallel
                           (lambda (job)
                             (declare (ignore job))
                             (qlot/progress:progress :in-progress "Working")
                             (unless (sb-thread:wait-on-semaphore observed :timeout 30)
                               (error "Progress update was not drawn"))
                             (sb-thread:interrupt-thread
                              caller (lambda () (error 'sb-sys:interactive-interrupt)))
                             (sb-thread:wait-on-semaphore release)
                             (sb-thread:signal-semaphore finished))
                           '(job))
                        (sb-sys:interactive-interrupt () :interrupted))))
              (ok (zerop (sb-thread:semaphore-count finished))
                  "The caller unwinds while the job is still running")
              (ok (and progress-thread (not (bt2:thread-alive-p progress-thread)))))))
      (sb-thread:signal-semaphore release)
      (sb-thread:wait-on-semaphore finished :timeout 5))))

#+sbcl
(deftest worker-environment-reads-defer-interrupts
  (let ((getenvp (fdefinition 'uiop:getenvp))
        (reads nil))
    (unwind-protect
         (progn
           (setf (fdefinition 'uiop:getenvp)
                 (lambda (name)
                   (push (cons name sb-sys:*interrupts-enabled*) reads)
                   nil))
           (qlot/credentials:mask-credentials "A progress update")
           (qlot/proxy:proxy-for "https://example.invalid/")
           (ok (assoc "GITHUB_TOKEN" reads :test #'string=))
           (ok (assoc "no_proxy" reads :test #'string=))
           (ok (assoc "https_proxy" reads :test #'string=))
           (ok (notany #'cdr reads)))
      (setf (fdefinition 'uiop:getenvp) getenvp))))
