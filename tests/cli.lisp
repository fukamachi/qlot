(defpackage #:qlot-tests/cli
  (:use #:cl #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/errors
                #:qlfile-lock-not-found
                #:qlfile-parse-failed)
  (:import-from #:qlot/parser
                #:parse-qlfile
                #:parse-qlfile-lock
                #:read-qlfile-for-install)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-version)
  (:import-from #:qlot/cli
                #:qlot-command)
  (:import-from #:qlot/install
                #:apply-qlfile-to-qlhome)
  (:import-from #:qlot/install/quicklisp
                #:install-quicklisp)
  (:import-from #:qlot/cache
                #:*cache-directory*
                #:*cache-enabled*
                #:create-symlink
                #:symlink-p)
  (:import-from #:qlot/check
                #:check-project)
  (:import-from #:qlot/init
                #:init-project)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:import-from #:qlot/main)
  (:import-from #:bordeaux-threads)
  (:import-from #:ironclad))
(in-package #:qlot-tests/cli)

(defun make-missing-lock-fixture (dir)
  "A project with an (empty) qlfile and a stub .qlot/setup.lisp but NO
   qlfile.lock. check-qlfile signals qlfile-lock-not-found before touching any
   dist, so a stub setup.lisp (enough for check-local-quicklisp) suffices."
  (ensure-directories-exist (merge-pathnames ".qlot/" dir))
  (flet ((touch (name)
           (with-open-file (s (merge-pathnames name dir)
                              :direction :output :if-does-not-exist :create))))
    (touch "qlfile")
    (touch ".qlot/setup.lisp")))

(defun known-system-source-directories ()
  "Absolute source directories of qlot/cli's and qlot/check's full load
   closures, so a child process started with a bare Lisp (no inherited registry)
   can resolve everything exec touches, wherever it lives (a project-local
   install or a global registry). We load qlot/check here too because exec loads
   it lazily and it pulls qlot/http -> dexador; collecting already-loaded
   systems (rather than ASDF's source-registry) is what works when deps are
   resolved by a search function, as under Quicklisp/Roswell."
  (asdf:load-system :qlot/cli)
  (asdf:load-system :qlot/check)
  (let ((dirs '()))
    (flet ((collect (sys)
             ;; Package-inferred sub-systems have no own source file; fall back
             ;; to the primary system's directory (where the .asd lives).
             (when sys
               (let ((dir (asdf:system-source-directory sys)))
                 (when dir
                   (pushnew (namestring dir) dirs :test #'equal))))))
      (dolist (name (asdf:already-loaded-systems))
        (collect (asdf:find-system name nil))
        (collect (asdf:find-system (asdf:primary-system-name name) nil))))
    (nreverse dirs)))

(defun child-lisp-command (lisp-args)
  (if (find-package "ROSWELL")
      (list* "ros" "run" "--" lisp-args)
      (list* #+sbcl (namestring sb-ext:*runtime-pathname*)
             #-sbcl "sbcl"
             lisp-args)))

(defun run-exec-subprocess (project-dir inner-cmd)
  "Run qlot-command-exec in a fresh SBCL chdir'd to PROJECT-DIR, with INNER-CMD
   as the command. Returns (values stdout stderr exit-code). A subprocess is
   required because exec ends in execvp, replacing the process image.

   The child's source-registry inherits nothing and points at the source
   directories of every system ASDF can find here, so it resolves qlot/cli (the
   version under test) and its runtime deps without a network.

   When this process runs under Roswell (as it does in CI), the child is
   launched with `ros run' rather than a bare Lisp: qlot's fasls were compiled
   with the ROSWELL package present (e.g. src/utils/shell references it), so a
   bare Lisp cannot load them. Otherwise the child reuses this process's Lisp
   executable, since a bare \"sbcl\" is not necessarily on PATH."
  (let* ((dir-str (namestring project-dir))
         (setup-form
           (format nil
             "(progn (uiop:chdir ~A) ~
                     (setf *default-pathname-defaults* ~
                           (uiop:ensure-directory-pathname ~A)))"
             (prin1-to-string dir-str)
             (prin1-to-string dir-str)))
         (exec-form
           (format nil "(qlot/cli::qlot-command-exec (list ~{~A~^ ~}))"
                   (mapcar #'prin1-to-string inner-cmd)))
         (directory-forms
           (format nil "~{(:directory ~S)~^ ~}"
                   (known-system-source-directories)))
         (src-reg
           (format nil
             "(asdf:initialize-source-registry '(:source-registry ~A :ignore-inherited-configuration))"
             directory-forms))
         (lisp-args (list "--noinform" "--non-interactive"
                          "--eval" "(require :asdf)"
                          "--eval" src-reg
                          "--eval" "(asdf:load-system :qlot/cli)"
                          "--eval" setup-form
                          "--eval" exec-form))
         (command (child-lisp-command lisp-args)))
    (uiop:run-program command
                      :output :string
                      :error-output :string
                      :ignore-error-status t)))

;; check-project still signals on a missing lock; the fix only relaxes exec.
(deftest check-project-signals-on-missing-lock
  (testing "qlot/check:check-project signals qlfile-lock-not-found when qlfile.lock is absent"
    (with-tmp-directory (tmp)
      (make-missing-lock-fixture tmp)
      (ok (signals (check-project tmp) 'qlfile-lock-not-found)
          "check-project must signal qlfile-lock-not-found when qlfile.lock is absent"))))

;; Missing lock with .qlot/ present: exec warns about 'qlot2 install' but still
;; runs the command. Before the fix it aborted with qlfile-lock-not-found.
(deftest exec-warns-and-continues-when-lock-is-missing
  (with-tmp-directory (tmp)
    (make-missing-lock-fixture tmp)
    (multiple-value-bind (stdout stderr exit-code)
        (run-exec-subprocess tmp (list "sh" "-c" "echo QLOT-MISSING-LOCK-MARKER"))
      (testing "inner command runs to completion (exit 0)"
        (ok (zerop exit-code)
            (format nil "exit code should be 0 (got ~A); stderr: ~A"
                    exit-code (or stderr ""))))
      (testing "inner command output appears on stdout"
        (ok (search "QLOT-MISSING-LOCK-MARKER" (or stdout ""))
            "marker should appear on stdout"))
      (testing "qlot-install advisory is emitted to stderr"
        (ok (search "qlot2 install" (or stderr ""))
            "stderr should contain 'qlot2 install' advisory")))))

(defun lock-error-message (content)
  "The message of the error signaled when a qlfile.lock holding CONTENT is read."
  (with-tmp-directory (tmp)
    (let ((lock (merge-pathnames "qlfile.lock" tmp)))
      (with-open-file (out lock :direction :output)
        (write-string content out))
      (handler-case (progn (parse-qlfile-lock lock) nil)
        (qlfile-parse-failed (e)
          (princ-to-string e))))))

(deftest unreadable-lock-names-the-file-and-the-reason
  (let ((message (lock-error-message "(\"datafly\" . (:class")))
    (ok (search "qlfile.lock'" message))
    (ok (search "end of file" message :test #'char-equal))
    (ng (search "at line" message))
    (ng (search "NIL" message))))

(deftest unusable-lock-entry-names-the-file-and-the-reason
  (testing "an unknown source class keeps the entry's line number"
    (let ((message (lock-error-message
                    "(\"a\" .
 (:class qlot/source/git:source-git
  :initargs (:remote-url \"https://example.com/a.git\")))
(\"b\" .
 (:class no-such-class
  :initargs ()))")))
      (ok (search "qlfile.lock' at line 4:" message))
      (ok (search "NO-SUCH-CLASS" message))
      (ng (search "NIL" message))))
  (testing "an entry that is not a list"
    (let ((message (lock-error-message "\"datafly\"")))
      (ok (search "qlfile.lock'" message))
      (ok (search "datafly" message)))))

(defun run-linked-qlot (tmp &key direct)
  "Run this checkout's bin/qlot2 with --version through a symbolic link named
   qlot-next, while the source registry holds an older qlot.asd, as an installed
   release does. Returns (values stdout stderr)."
  (let* ((source-dir (asdf:system-source-directory :qlot))
         (release-dir (merge-pathnames "release/" tmp))
         (link (merge-pathnames "qlot-next" tmp))
         (setup-file (merge-pathnames "setup.lisp" tmp))
         (dependency-dirs (remove (namestring source-dir)
                                  (known-system-source-directories)
                                  :test #'equal)))
    (ensure-directories-exist release-dir)
    (with-open-file (out (merge-pathnames "qlot.asd" release-dir) :direction :output)
      (write-line "(format t \"Loaded the released qlot.asd~%\")" out)
      (write-line "(defsystem \"qlot\" :version \"0.0.1\")" out)
      (write-line "(defsystem \"qlot/cli\")" out))
    (with-open-file (out setup-file :direction :output)
      (format out "(require :asdf)~%~S~%"
              `(asdf:initialize-source-registry
                '(:source-registry
                  ,@(loop for dir in (cons (namestring release-dir) dependency-dirs)
                          collect `(:directory ,dir))
                  :ignore-inherited-configuration)))
      ;; As local-init/qlot-10-https.lisp does while .qlot/setup.lisp is loaded
      (format out "(asdf:find-system :qlot nil)~%"))
    (uiop:run-program (list "ln" "-s"
                            (namestring (merge-pathnames "bin/qlot2" source-dir))
                            (namestring link)))
    (uiop:run-program (append (list "env"
                                    (format nil "QLOT_SETUP_FILE=~A" (namestring setup-file)))
                              ;; The fasls of a Roswell process need Roswell.
                              (and (find-package "ROSWELL") (list "LISP=ros"))
                              (list (namestring (if direct (merge-pathnames "bin/qlot2" source-dir) link)) "--version"))
                      :output :string
                      :error-output :string)))

(deftest qlot2-runs-through-a-link
  ;; MSYS2 copies the file instead of linking it
  (cond
    ((uiop:os-windows-p)
     (skip "No symbolic links on Windows"))
    (t
     (ng (uiop:file-exists-p (merge-pathnames "bin/qlot" (asdf:system-source-directory :qlot))))
     (dolist (direct '(nil t))
       (with-tmp-directory (tmp)
         (multiple-value-bind (stdout stderr)
             (run-linked-qlot tmp :direct direct)
           (ok (search (format nil "Qlot ~A" (asdf:component-version (asdf:find-system :qlot))) stdout)
               (format nil "stdout: ~S stderr: ~A" stdout stderr))
           (ng (search "Loaded the released qlot.asd" stdout)
               "the other qlot.asd is not even read")))))))

(defun install-error-message (qlfile-lines &key lock ignore-lock)
  "The message of the qlfile error signaled when a qlfile holding QLFILE-LINES is
   installed (updated when IGNORE-LOCK), or NIL."
  (with-tmp-directory (tmp)
    (let ((qlfile (merge-pathnames "qlfile" tmp)))
      (with-open-file (out qlfile :direction :output)
        (format out "~{~A~%~}" qlfile-lines))
      (when lock
        (with-open-file (out (merge-pathnames "qlfile.lock" tmp) :direction :output)
          (write-string lock out)))
      (handler-case
          (progn (apply-qlfile-to-qlhome qlfile (merge-pathnames ".qlot/" tmp)
                                                       :ignore-lock ignore-lock)
                 nil)
        (qlfile-parse-failed (e)
          (princ-to-string e))))))

(deftest two-library-lines-for-one-project-are-rejected
  (dolist (lines '(("github a/lsx" "github b/lsx")
                   ("git lsx https://localhost/lsx.git" "local lsx ./lsx")
                   ("ql lsx" "ultralisp lsx")
                   ("ql-dist one lsx" "ql-dist two lsx")
                   ("ql lsx" "ql lsx")))
    (testing (format nil "~{~A~^ / ~}" lines)
      (let ((message (install-error-message (list (first lines) "# comment" (second lines)))))
        (ok (search (format nil "line 1: ~A" (first lines)) message))
        (ok (search (format nil "line 3: ~A" (second lines)) message))
        (ok (search "Remove one of them" message))))))

(deftest lock-with-two-entries-for-one-project-states-the-reason
  (let ((lines '("github a/lsx" "github b/lsx"))
        (lock "(\"lsx\" .
 (:class qlot/source/github:source-github
  :initargs (:repos \"a/lsx\" :ref nil :branch nil :tag nil)
  :version \"github-1\"))
(\"lsx\" .
 (:class qlot/source/github:source-github
  :initargs (:repos \"b/lsx\" :ref nil :branch nil :tag nil)
  :version \"github-2\"))"))
    (dolist (ignore-lock '(nil t))
      (testing (if ignore-lock "update" "install")
        (let ((message (install-error-message lines :lock lock :ignore-lock ignore-lock)))
          (ok (search "Duplicate project: lsx" message))
          (ok (search "Remove one of them" message)))))
  ;; Following the message is enough: the old lock may keep both entries
  (loop for (line version) in '(("github a/lsx" "github-1")
                                ("github b/lsx" "github-2"))
        do (testing (format nil "only ~A is left" line)
             (with-tmp-directory (tmp)
               (let ((qlfile (merge-pathnames "qlfile" tmp)))
                 (with-open-file (out qlfile :direction :output)
                   (format out "~A~%" line))
                 (with-open-file (out (merge-pathnames "qlfile.lock" tmp) :direction :output)
                   (write-string lock out))
                 (flet ((lsx-sources (&rest args)
                          (remove "lsx" (apply #'read-qlfile-for-install qlfile args)
                                  :key #'source-project-name
                                  :test-not #'equal)))
                   (let ((installed (lsx-sources)))
                     (ok (= 1 (length installed)))
                     (ok (equal (source-version (first installed)) version)))
                   (ok (= 1 (length (lsx-sources :ignore-lock t))))
                   (ok (= 1 (length (lsx-sources :ignore-lock t :projects '("lsx"))))))))))))

(deftest lines-for-different-projects-are-read
  (with-tmp-directory (tmp)
    (let ((qlfile (merge-pathnames "qlfile" tmp)))
      (with-open-file (out qlfile :direction :output)
        ;; A dist and a library may share a name, and names are compared as derived
        (format out "~{~A~%~}" '("dist lsx https://localhost/lsx.txt"
                                 "github a/lsx"
                                 "github b/LSX"
                                 "github c/lsx.git")))
      (ok (= 4 (length (parse-qlfile qlfile)))))))

#-win32
(defun run-failing-installer (dir setup-status install-status)
  "Run scripts/qlot-installer.sh on an archive, made in DIR, whose setup.sh and
   install.sh exit with the given statuses. Everything it writes stays in DIR.
   Returns (values output exit-code)."
  (flet ((path (name)
           (uiop:native-namestring (merge-pathnames name dir)))
         (write-script (name &rest lines)
           (let ((file (merge-pathnames name dir)))
             (ensure-directories-exist file)
             (with-open-file (out file :direction :output)
               (format out "#!/bin/sh~%~{~A~%~}" lines))
             (uiop:run-program (list "chmod" "+x" (uiop:native-namestring file))))))
    (write-script "release/qlot/scripts/setup.sh"
                  "echo output of setup.sh >&2"
                  (format nil "exit ~D" setup-status))
    (write-script "release/qlot/scripts/install.sh"
                  "echo output of install.sh >&2"
                  (format nil "exit ~D" install-status))
    ;; The installer only looks for sbcl before running the scripts.
    (write-script "release/qlot/bin/qlot2")
    (write-script "stubs/sbcl")
    (write-script "stubs/id" "echo 1000")
    (ensure-directories-exist (merge-pathnames "home/" dir))
    (ensure-directories-exist (merge-pathnames "tmp/" dir))
    (uiop:run-program (list "tar" "czf" (path "qlot.tar.gz") "-C" (path "release/") "qlot"))
    (multiple-value-bind (output error-output status)
        (uiop:run-program (list "env" "-i"
                                (format nil "HOME=~A" (path "home"))
                                (format nil "TMPDIR=~A" (path "tmp/"))
                                (format nil "PATH=~A:/usr/bin:/bin" (path "stubs"))
                                (format nil "QLOT2_ARCHIVE=file://~A" (path "qlot.tar.gz"))
                                "sh"
                                (uiop:native-namestring
                                 (asdf:system-relative-pathname :qlot "scripts/qlot-installer.sh")))
                          :output :string
                          :error-output :output
                          :ignore-error-status t)
      (declare (ignore error-output))
      (values output status))))

#-win32
(deftest installer-names-the-log-file-on-failure
  (loop for (script setup-status install-status) in '(("setup.sh" 3 0)
                                                     ("install.sh" 0 4))
        do (testing (format nil "~A fails" script)
             (with-tmp-directory (tmp)
               (multiple-value-bind (output status)
                   (run-failing-installer tmp setup-status install-status)
                 (ok (= status (max setup-status install-status)))
                 (let ((logs (directory (merge-pathnames "home/.qlot2/logs/install-*.log" tmp))))
                   (ok (= 1 (length logs)))
                   (when logs
                     (ok (search (uiop:native-namestring (first logs)) output))
                     (ok (search (format nil "output of ~A" script)
                                 (uiop:read-file-string (first logs)))))))))))

(defun init-gitignore (content)
  "Run init twice in a git project whose .gitignore holds CONTENT (NIL: no file)
   and return the .gitignore after each run."
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (let ((gitignore (merge-pathnames ".gitignore" tmp)))
      (when content
        (with-open-file (out gitignore :direction :output)
          (write-string content out)))
      (loop repeat 2
            do (init-project tmp)
            collect (uiop:read-file-string gitignore)))))

(deftest init-adds-qlot-directory-to-gitignore-once
  (loop for (before after) in '((nil "/.qlot/~%")
                                ("" "/.qlot/~%")
                                ("*.fasl~%" "*.fasl~%/.qlot/~%")
                                ("*.fasl" "*.fasl~%/.qlot/~%")
                                (".qlot/~%" ".qlot/~%")
                                ("/.qlot/~%" "/.qlot/~%")
                                ("/.qlot/" "/.qlot/")
                                ("/.qlot/~C~%" "/.qlot/~C~%"))
        do (testing (format nil "~S" before)
             (let ((expected (format nil after #\Return)))
               (ok (equal (init-gitignore (and before (format nil before #\Return)))
                          (list expected expected)))))))

(defun make-git-project (directory name &key (system name) dependencies scripts)
  "Create a git repository and return its path."
  (let ((repository (merge-pathnames (format nil "repos/~A/" name) directory)))
    (ensure-directories-exist repository)
    (with-open-file (out (merge-pathnames (format nil "~A.asd" system) repository)
                         :direction :output)
      (format out "(defsystem ~S~@[ :depends-on ~S~])~%" system dependencies))
    (dolist (script scripts)
      (put-file repository (format nil "roswell/~A.ros" script) "#!/bin/sh"))
    (dolist (args '(("init" "--quiet")
                    ("add" ".")
                    ("-c" "user.name=test" "-c" "user.email=test@localhost"
                     "-c" "commit.gpgsign=false" "commit" "--quiet" "-m" "init")))
      (uiop:run-program (list* "git" "-C" (uiop:native-namestring repository) args)))
    (uiop:native-namestring repository)))

(defparameter *offline-quicklisp* "http://example.invalid/quicklisp.txt")

(defun install-empty-quicklisp-dist (project)
  "Install an empty \"quicklisp\" dist, which every qlfile includes, in PROJECT
   and lock it, to keep the installation away from the network."
  (flet ((put (name &rest lines)
           (let ((file (merge-pathnames name project)))
             (ensure-directories-exist file)
             (with-open-file (out file :direction :output)
               (format out "~{~A~%~}" lines)))))
    (put ".qlot/setup.lisp")
    (put ".qlot/dists/quicklisp/distinfo.txt"
         "name: quicklisp"
         "version: 2000-01-01"
         (format nil "distinfo-subscription-url: ~A" *offline-quicklisp*)
         "release-index-url: http://example.invalid/releases.txt"
         "system-index-url: http://example.invalid/systems.txt")
    (put ".qlot/dists/quicklisp/releases.txt" "#")
    (put ".qlot/dists/quicklisp/systems.txt" "#")
    (put "qlfile.lock"
         "(\"quicklisp\" ."
         " (:class qlot/source/dist:source-dist"
         (format nil "  :initargs (:distribution ~S :%version :latest)" *offline-quicklisp*)
         "  :version \"2000-01-01\"))")))

(defun set-env (name value)
  "Set the environment variable NAME to VALUE, or unset it when VALUE is NIL."
  (cond
    (value (setf (uiop:getenv name) value))
    (t #+sbcl (uiop:symbol-call '#:sb-posix '#:unsetenv name)
       #-sbcl (setf (uiop:getenv name) ""))))

(defun caches-written-by (command &key no-cache cache-directory)
  "Run `qlot add' or `qlot remove' with only the given cache variables set, and
   return which cache directories its installation wrote to. The installed
   projects are local git repositories, so that no network is needed."
  (with-tmp-directory (tmp)
    (install-empty-quicklisp-dist tmp)
    (let ((foo (make-git-project tmp "foo"))
          (default-directory (merge-pathnames "default-cache/" tmp))
          (custom-directory (merge-pathnames "custom-cache/" tmp))
          (original-no-cache (uiop:getenv "QLOT_NO_CACHE"))
          (original-directory (uiop:getenv "QLOT_CACHE_DIRECTORY")))
      (with-open-file (out (merge-pathnames "qlfile" tmp) :direction :output)
        (format out "(:qlot \"2.0\")~%(:dists~%  (:dist \"quicklisp\" ~S))~%"
                (princ-to-string *offline-quicklisp*))
        (when (equal command "remove")
          (format out "(:overrides~%  (\"foo\" :git ~S)~%  (\"bar\" :git ~S))~%"
                  foo (make-git-project tmp "bar"))))
      (unwind-protect
           (let ((*cache-directory* default-directory)
                 (*cache-enabled* t)
                 (*default-pathname-defaults* tmp)
                 (qlot/logger:*logger-message-stream* (make-broadcast-stream)))
             (set-env "QLOT_NO_CACHE" (and no-cache "1"))
             (set-env "QLOT_CACHE_DIRECTORY"
                      (and cache-directory
                           (uiop:native-namestring custom-directory)))
             (apply #'qlot-command
                    command
                    (if (equal command "add")
                        (list "git" "foo" foo)
                        (list "bar")))
             (flet ((written (directory)
                      (not (null (uiop:directory-exists-p directory)))))
               (list :installed (written (merge-pathnames ".qlot/dists/foo/" tmp))
                     :default (written default-directory)
                     :custom (written custom-directory))))
        (set-env "QLOT_NO_CACHE" original-no-cache)
        (set-env "QLOT_CACHE_DIRECTORY" original-directory)))))

#-win32
(deftest add-and-remove-honor-the-cache-settings
  (dolist (command '("add" "remove"))
    (testing (format nil "qlot ~A with QLOT_NO_CACHE" command)
      (ok (equal (caches-written-by command :no-cache t)
                 '(:installed t :default nil :custom nil))))
    (testing (format nil "qlot ~A with QLOT_CACHE_DIRECTORY" command)
      (ok (equal (caches-written-by command :cache-directory t)
                 '(:installed t :default nil :custom t))))))

(defun default-cache-checked-by (command &key unwritable)
  "Run `qlot COMMAND' with no cache variable set and a default cache directory whose
   VERSION is not Qlot's (Qlot's own when UNWRITABLE), and return what the command did
   to that cache."
  (with-tmp-directory (tmp)
    (install-empty-quicklisp-dist tmp)
    (let ((foo (make-git-project tmp "foo"))
          (cache (merge-pathnames "default-cache/" tmp))
          (original-no-cache (uiop:getenv "QLOT_NO_CACHE"))
          (original-directory (uiop:getenv "QLOT_CACHE_DIRECTORY")))
      (with-open-file (out (merge-pathnames "qlfile" tmp) :direction :output)
        (format out "(:qlot \"2.0\")~%(:dists~%  (:dist \"quicklisp\" ~S))~%"
                (princ-to-string *offline-quicklisp*))
        (unless (equal command "add")
          (format out "(:overrides~%  (\"foo\" :git ~S)~%  (\"bar\" :git ~S))~%"
                  foo (make-git-project tmp "bar"))))
      (with-open-file (out (ensure-directories-exist (merge-pathnames "VERSION" cache))
                           :direction :output)
        (write-string (if unwritable "1" "0") out))
      (ensure-directories-exist (merge-pathnames "metadata/old/" cache))
      (when unwritable
        (uiop:run-program (list "chmod" "a-w" (uiop:native-namestring cache))))
      (unwind-protect
           (let ((*cache-directory* cache)
                 (*cache-enabled* t)
                 (*default-pathname-defaults* tmp)
                 (qlot/logger:*logger-message-stream* (make-broadcast-stream))
                 (warnings '()))
             (set-env "QLOT_NO_CACHE" nil)
             (set-env "QLOT_CACHE_DIRECTORY" nil)
             (handler-bind ((warning (lambda (w)
                                       (push (princ-to-string w) warnings)
                                       (muffle-warning w))))
               (apply #'qlot-command
                      command
                      (cond
                        ((equal command "add") (list "git" "foo" foo))
                        ((equal command "remove") (list "bar"))
                        ((equal command "update") (list "foo"))
                        (t '()))))
             (list :installed (not (null (uiop:directory-exists-p
                                          (merge-pathnames ".qlot/dists/foo/" tmp))))
                   :version (uiop:read-file-string (merge-pathnames "VERSION" cache))
                   :old (not (null (uiop:directory-exists-p
                                    (merge-pathnames "metadata/old/" cache))))
                   :not-writable (not (null (find "is not writable" warnings
                                                  :test #'search)))
                   :not-ours (not (null (find "was not written by Qlot" warnings
                                              :test #'search)))))
        (when unwritable
          (uiop:run-program (list "chmod" "u+w" (uiop:native-namestring cache))))
        (set-env "QLOT_NO_CACHE" original-no-cache)
        (set-env "QLOT_CACHE_DIRECTORY" original-directory)))))

#-win32
(deftest installing-commands-check-the-default-cache
  (dolist (command '("install" "update" "add" "remove"))
    (testing (format nil "qlot ~A, a VERSION which is not Qlot's" command)
      (ok (equal (default-cache-checked-by command)
                 '(:installed t :version "0" :old t :not-writable nil :not-ours t))))
    (testing (format nil "qlot ~A, not writable" command)
      (ok (equal (default-cache-checked-by command :unwritable t)
                 '(:installed t :version "1" :old t :not-writable t :not-ours nil))))))

(defun run-cli (directory &rest argv)
  "Run `qlot ARGV...' in DIRECTORY without ending this process. Return the exit
   status (NIL when it returns) and everything it printed."
  (let ((quit (fdefinition 'uiop:quit))
        #+(and sbcl (not win32))
        (exit-after-install (fdefinition 'qlot/cli::exit-after-install))
        (output (make-string-output-stream))
        status)
    (unwind-protect
         (progn
           (setf (fdefinition 'uiop:quit)
                 (lambda (&optional (code 0) finish-output)
                   (declare (ignore finish-output))
                   (throw 'quit code)))
           #+(and sbcl (not win32))
           (setf (fdefinition 'qlot/cli::exit-after-install)
                 (lambda (code flush flush-p)
                   (declare (ignore flush flush-p))
                   (throw 'quit code)))
           (let ((*default-pathname-defaults* directory)
                 (*standard-output* output)
                 (*error-output* output)
                 (qlot/logger:*logger-message-stream* output))
             (setf status
                   (catch 'quit
                     (apply #'qlot-command argv)
                     nil))))
      (setf (fdefinition 'uiop:quit) quit)
      #+(and sbcl (not win32))
      (setf (fdefinition 'qlot/cli::exit-after-install) exit-after-install))
    (values status (get-output-stream-string output))))

(deftest add-accepts-every-source-type-of-a-qlfile
  (loop for (args entry) in '((("dist" "foo" "http://example.invalid/foo.txt")
                               "(:dist \"foo\" \"https://example.invalid/foo.txt\")")
                              (("git" "foo" "http://example.invalid/foo.git")
                               "(\"foo\" :git \"http://example.invalid/foo.git\")")
                              (("github" "foo" "bar/foo") "(\"foo\" :github \"bar/foo\")")
                              (("http" "foo" "http://example.invalid/foo.tar.gz")
                               "(\"foo\" :http \"http://example.invalid/foo.tar.gz\")")
                              (("local" "foo" "./foo") "(\"foo\" :path \"./foo\")")
                              (("ql" "clack") "(\"clack\")")
                              (("ql-dist" "quicklisp" "clack") "(\"clack\" :ql-dist \"quicklisp\")")
                              (("ultralisp" "foo") "(\"foo\" :ultralisp")
                              (("asdf" "3.3.6") "(:asdf \"3.3.6\")")
                              ;; A qlfile ignores the case of the source type
                              (("QL-DIST" "quicklisp" "clack") "(\"clack\" :ql-dist \"quicklisp\")")
                              ;; Without a source type
                              (("clack") "(\"clack\")"))
        do (testing (format nil "qlot add ~{~A~^ ~}" args)
             (with-tmp-directory (tmp)
               ;; Keep the project root here
               (ensure-directories-exist (merge-pathnames ".git/" tmp))
               (apply #'run-cli tmp "add" "--no-install" args)
               (ok (search entry (uiop:read-file-string (merge-pathnames "qlfile" tmp))))))))

(deftest version-and-help-succeed
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (loop for (argv expected) in '((("--version") 0)
                                   (("--help") 0)
                                   (("--no-color" "--version") 0)
                                   (("--version" "--quiet") 0)
                                   (() -1)
                                   (("--no-color") -1)
                                   (("unknown") -1)
                                   (("--unknown") -1)
                                   (("--version" "--unknown") -1)
                                   (("--help" "unknown") -1))
          do (testing (format nil "qlot ~{~A~^ ~}" argv)
               (ok (eql (apply #'run-cli tmp argv) expected))))))

(defun qlfile-backups (directory)
  (uiop:directory-files directory "qlfile-*.bak"))

(defun run-add-or-remove (command &key args qlfile)
  "Run `qlot COMMAND ARGS...' on a qlfile holding the lines QLFILE (NIL: none),
   with a temporary directory of its own. Return the exit status, the qlfile
   lines afterwards, and the backups left behind."
  (with-tmp-directory (tmp)
    (install-empty-quicklisp-dist tmp)
    (let ((file (merge-pathnames "qlfile" tmp))
          (backup-directory (merge-pathnames "backups/" tmp))
          (original-temporary-directory uiop:*temporary-directory*))
      (ensure-directories-exist backup-directory)
      (when qlfile
        (with-open-file (out file :direction :output)
          (format out "~{~A~%~}" qlfile)))
      (unwind-protect
           (progn
             (setf uiop:*temporary-directory* backup-directory)
             (let ((status (apply #'run-cli tmp command args)))
               (list status
                     (and (uiop:file-exists-p file)
                          (uiop:read-file-lines file))
                     (qlfile-backups backup-directory))))
        (setf uiop:*temporary-directory* original-temporary-directory)))))

(deftest written-header-has-the-comment
  (loop for (before . argv) in '((nil "init")
                                 (nil "add" "--no-install" "a")
                                 ("" "add" "--no-install" "a")
                                 ("ql a" "migrate")
                                 ("" "migrate"))
        do (with-tmp-directory (tmp)
             ;; Without a qlfile, this marks the project root.
             (ensure-directories-exist (merge-pathnames ".git/" tmp))
             (let ((qlfile (merge-pathnames "qlfile" tmp)))
               (when before
                 (with-open-file (out qlfile :direction :output)
                   (write-string before out)))
               (apply #'run-cli tmp argv)
               (ok (equal (first (uiop:read-file-lines qlfile))
                          "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer")
                   (format nil "~S ~S" before argv))))))

(deftest add-and-remove-leave-no-backup
  (with-tmp-directory (repositories)
    (let* ((foo (make-git-project repositories "foo"))
           (foo-entry (format nil "  (\"foo\" :git ~S)" foo))
           (missing (uiop:native-namestring (merge-pathnames "missing/" repositories)))
           (broken-entry (format nil "  (\"broken\" :git ~S)" missing))
           (head (list "(:qlot \"2.0\")"
                       "(:dists"
                       (format nil "  (:dist \"quicklisp\" ~S))" (princ-to-string *offline-quicklisp*))))
           (empty head)
           (with-foo (append head (list "(:overrides" (format nil "~A)" foo-entry))))
           (with-broken (append head (list "(:overrides" foo-entry (format nil "~A)" broken-entry)))))
      (flet ((foo-listed-p (result)
               (some (lambda (line) (search "(\"foo\"" line)) (second result))))
        #-win32
        (testing "add succeeds"
          (let ((result (run-add-or-remove "add" :args (list "git" "foo" foo) :qlfile empty)))
            (ok (null (first result)))
            (ok (foo-listed-p result))
            (ok (null (third result)))))
        (testing "add --no-install"
          (let ((result (run-add-or-remove "add" :args '("--no-install" "clack") :qlfile empty)))
            (ok (null (first result)))
            (ok (some (lambda (line) (search "(\"clack\")" line)) (second result)))
            (ok (null (third result)))))
        (testing "add fails to install"
          (ok (equal (run-add-or-remove "add" :args (list "git" "broken" missing) :qlfile empty)
                     (list -1 empty '()))))
        (testing "add of a wrong argument"
          (ok (equal (run-add-or-remove "add" :args '("git") :qlfile empty)
                     (list -1 empty '()))))
        #-win32
        (testing "remove succeeds"
          (let ((result (run-add-or-remove "remove" :args '("foo") :qlfile with-foo)))
            (ok (null (first result)))
            (ng (foo-listed-p result))
            (ok (null (third result)))))
        #-win32
        (testing "remove --no-install"
          (let ((result (run-add-or-remove "remove" :args '("--no-install" "foo") :qlfile with-foo)))
            (ok (null (first result)))
            (ng (foo-listed-p result))
            (ok (null (third result)))))
        #-win32
        (testing "remove fails to install"
          (ok (equal (run-add-or-remove "remove" :args '("foo") :qlfile with-broken)
                     (list -1 with-broken '()))))
        (testing "remove of a missing project"
          (ok (equal (run-add-or-remove "remove" :args '("bar") :qlfile empty)
                     (list 1 empty '()))))))))

(deftest errors-name-a-line-only-when-there-is-one
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (multiple-value-bind (status output)
        (run-cli tmp "add" "git")
      (ok (eql status -1))
      (ok (search "Invalid definition of 'git'" output))
      (ng (search "line NIL" output) output)))
  (ok (search "at line 2:" (install-error-message '("ql clack" "git")))))

(defun call-with-api-project (function)
  "Call FUNCTION with a new project directory that Qlot's Lisp API runs in, within
   this process."
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (let ((*features* (remove :qlot.project *features*))
          (qlot:*project-root* tmp)
          (*default-pathname-defaults* tmp)
          (qlot/logger:*logger-message-stream* (make-broadcast-stream)))
      (funcall function tmp))))

(deftest api-install-with-init
  (call-with-api-project
   (lambda (tmp)
     ;; The default "quicklisp" dist, installed already to stay away from the network
     (let ((*offline-quicklisp* (quicklisp-distinfo-url)))
       (install-empty-quicklisp-dist tmp))
     (let ((qlfile (merge-pathnames "qlfile" tmp)))
       (loop repeat 2
             do (ok (null (handler-case (progn (qlot:install :init t) nil)
                           (error (e) e)))))
       (ok (uiop:file-exists-p qlfile))
       (ok (search "/.qlot/"
                   (uiop:read-file-string (merge-pathnames ".gitignore" tmp))))))))

(deftest init-project-keeps-dist-for-a-system
  (with-tmp-directory (tmp)
    (with-open-file (out (merge-pathnames "api-init-example.asd" tmp) :direction :output)
      (write-line "(defsystem \"api-init-example\")" out))
    (asdf:load-asd (merge-pathnames "api-init-example.asd" tmp))
    (unwind-protect
         (loop for object in (list "api-init-example"
                                   :api-init-example
                                   (asdf:find-system "api-init-example"))
               do (testing (prin1-to-string object)
                    ;; An invalid URL is rejected before anything is fetched
                    (ok (signals (init-project object :dist "not-a-url")
                                 'qlot/errors:qlot-simple-error))))
      (asdf:clear-system "api-init-example"))))

(deftest outdated-says-nothing-of-a-local-source
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (ensure-directories-exist (merge-pathnames "foo/" tmp))
    (ensure-directories-exist (merge-pathnames ".qlot/" tmp))
    (with-open-file (out (merge-pathnames ".qlot/setup.lisp" tmp) :direction :output))
    (with-open-file (out (merge-pathnames "qlfile" tmp) :direction :output)
      (write-line "local foo ./foo" out))
    (dolist (argv '(("outdated") ("outdated" "foo")))
      (testing (format nil "qlot ~{~A~^ ~}" argv)
        (multiple-value-bind (status output)
            (apply #'run-cli tmp argv)
          (ok (null status) output)
          (ng (search "foo" output) output))))))

#-win32
(deftest bundle-without-dependencies
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (ensure-directories-exist (merge-pathnames ".qlot/" tmp))
    (with-open-file (out (merge-pathnames ".qlot/setup.lisp" tmp) :direction :output))
    (with-open-file (out (merge-pathnames "example.asd" tmp) :direction :output)
      (write-line "(defsystem \"example\")" out))
    (loop repeat 2
          do (multiple-value-bind (status output)
                 (run-cli tmp "bundle")
               (ok (null status) output)
               (ok (search "nothing" output :test #'char-equal) output)))
    (let ((loader (merge-pathnames ".bundle-libs/setup.lisp" tmp)))
      (ok (uiop:file-exists-p loader))
      ;; In another process: the loader adds a system searcher that would stay in
      ;; this one after the directory is gone
      (let ((lisp-args (list "--noinform" "--non-interactive"
                             "--eval" "(require :asdf)"
                             "--load" (uiop:native-namestring loader))))
        (multiple-value-bind (output error-output status)
            (uiop:run-program (child-lisp-command lisp-args)
                              :output :string
                              :error-output :string
                              :ignore-error-status t)
          (ok (eql status 0) (format nil "~A~A" output error-output)))))))

(deftest already-installed-dist-message
  (with-tmp-directory (tmp)
    (with-tmp-directory (repositories)
      (install-empty-quicklisp-dist tmp)
      (let* ((url (make-git-project repositories "foo"))
             (version (uiop:run-program
                       (list "git" "-C" url "rev-parse" "HEAD")
                       :output '(:string :stripped t)))
             (qlfile (merge-pathnames "qlfile" tmp))
             (qlhome (merge-pathnames ".qlot/" tmp))
             ;; Take the texts from PROGRESS itself: the thread that prints them
             ;; can be stopped before it prints the last one
             (progress (fdefinition 'qlot/progress:progress))
             (original qlot/logger:*logger-message-stream*)
             (texts '()))
        (with-open-file (out qlfile :direction :output)
          (format out "dist quicklisp ~A~%git foo ~A :ref ~A~%"
                  *offline-quicklisp* url version))
        (unwind-protect
             (let ((*standard-output* (make-broadcast-stream))
                   (*cache-enabled* nil))
               (setf qlot/logger:*logger-message-stream* *standard-output*)
               (apply-qlfile-to-qlhome qlfile qlhome)
               (setf (fdefinition 'qlot/progress:progress)
                     (lambda (&rest args)
                       (let ((text (apply progress args)))
                         (when (eq (first args) :done)
                           (push text texts))
                         text)))
               ;; A named project is read from the qlfile again, not from the lock
               (apply-qlfile-to-qlhome qlfile qlhome :projects '("foo")))
          (setf (fdefinition 'qlot/progress:progress) progress
                qlot/logger:*logger-message-stream* original))
        ;; The wording is free, the project name and its version are not
        (ok (find-if (lambda (text)
                       (and (search "foo" text)
                            (search (format nil "git-~A" version) text)))
                     texts)
            (format nil "~{~A~^~%~}" texts))))))

;;; qlot bundle --output

(defun put-file (directory name &rest lines)
  (let ((file (merge-pathnames name directory)))
    (with-open-file (out (ensure-directories-exist file)
                         :direction :output :if-exists :supersede)
      (format out "~{~A~%~}" lines))
    file))

(defun directory-contents (directory &key binary)
  "Every file under DIRECTORY with its content, and every subdirectory."
  (let ((contents '()))
    (labels ((relative (path) (enough-namestring path directory))
             (walk (dir)
               (dolist (file (uiop:directory-files dir))
                 (push (cons (relative file)
                             (if binary
                                 (ironclad:byte-array-to-hex-string (ironclad:digest-file :sha256 file))
                                 (uiop:read-file-string file))) contents))
               (dolist (subdirectory (uiop:subdirectories dir))
                 (push (list (relative subdirectory)) contents)
                 (walk subdirectory))))
      (walk directory))
    (sort contents #'string< :key #'car)))

(defun make-bundle-project (root &rest qlfile)
  "Make a project in ROOT, already installed, that depends on `dep' of an offline dist."
  (let ((qlot/logger:*logger-message-stream* (make-broadcast-stream)))
    (install-quicklisp (merge-pathnames ".qlot/" root)))
  (apply #'put-file root "qlfile" qlfile)
  (put-file root "app.asd" "(defsystem \"app\" :depends-on (\"dep\"))")
  (let ((dist (merge-pathnames ".qlot/dists/test/" root)))
    (put-file dist "distinfo.txt"
              "name: test"
              "version: 2026-01-01"
              "canonical-distinfo-url: http://invalid.invalid/test.txt")
    (put-file dist "enabled.txt")
    (put-file dist "releases.txt"
              "# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]"
              "dep http://invalid.invalid/dep.tgz 1 md5 sha1 dep-1 dep.asd")
    (put-file dist "systems.txt"
              "# project system-file system-name [dependency1..dependencyN]"
              "dep dep dep")
    (put-file dist "installed/releases/dep.txt" "dists/test/software/dep-1/")
    (put-file dist "installed/systems/dep.txt" "dists/test/software/dep-1/dep.asd")
    (put-file dist "software/dep-1/dep.asd" "(defsystem \"dep\")")))

(defun bundled-p (directory)
  (and (uiop:file-exists-p (merge-pathnames "setup.lisp" directory))
       (uiop:file-exists-p (merge-pathnames "system-index.txt" directory))
       (uiop:file-exists-p (merge-pathnames "software/dep-1/dep.asd" directory))
       t))

(deftest bundle-refuses-unconditional-missing-dependency
  (dolist (local-p '(nil t))
    (with-tmp-directory (root)
      (with-tmp-directory (local)
        (make-bundle-project root)
        (put-file root ".qlot/dists/test/systems.txt" "#" "dep dep dep qlot-test-absent")
        (put-file root ".qlot/dists/test/software/dep-1/dep.asd"
                  "(defsystem \"dep\" :depends-on ((:feature :miser \"qlot-test-absent\")))")
        (cond
          (local-p
           (put-file root "qlfile" "(:qlot \"2.0\")"
                     (format nil "(:overrides (\"local\" :path ~S))" (namestring local)))
           (put-file root "app.asd" "(defsystem \"app\" :depends-on (\"dep\" \"local\"))")
           (put-file local "local.asd" "(defsystem \"local\" :depends-on (\"qlot-test-absent\"))"))
          (t
           (put-file root "app.asd" "(defsystem \"app\" :depends-on (\"dep\" \"qlot-test-absent\"))")))
        (multiple-value-bind (status output) (run-cli root "bundle")
          (ok (eql status -1) output)
          (ok (search "System \"qlot-test-absent\" not found" output)))))))

(deftest bundle-refuses-to-replace-what-is-not-a-bundle
  (with-tmp-directory (root)
    (make-bundle-project root "local foo ./libs/foo/")
    (put-file root "libs/foo/foo.asd" "(defsystem \"foo\")")
    (let ((out (merge-pathnames "out/" root)))
      (loop for (named . files) in '(("software/" "software/mine.lisp")
                                     ("software/" "software")
                                     ("setup.lisp" "setup.lisp")
                                     ("bundle.lisp" "bundle.lisp")
                                     ("system-index.txt" "system-index.txt")
                                     ("bundle-info.sexp" "bundle-info.sexp")
                                     ("local-projects/asdf/" "local-projects/asdf/mine.lisp")
                                     ("local-projects/foo" "local-projects/foo/mine.lisp")
                                     ("local-projects/foo" "local-projects/foo")
                                     ;; The index is not one of a bundle
                                     ("software/" "software/mine.lisp" "setup.lisp" "system-index.txt"))
            do (testing (format nil "~{~A~^, ~}" files)
                 (dolist (file files)
                   (put-file out file "mine"))
                 (let ((before (directory-contents out)))
                   (multiple-value-bind (status output)
                       (run-cli root "bundle" "--output" "out")
                     (ok (eql status -1))
                     (ok (search named output))
                     (ok (search "--output" output)))
                   (ok (equal (directory-contents out) before)))
                 (uiop:delete-directory-tree out :validate t))))))

(deftest bundle-refuses-before-installing
  (with-tmp-directory (root)
    (put-file root "qlfile")
    (put-file root "setup.lisp" "mine")
    (let ((before (directory-contents root)))
      (ok (eql (run-cli root "bundle" "--output" ".") -1))
      (ok (equal (directory-contents root) before)))))

(deftest bundle-replaces-an-earlier-bundle
  (with-tmp-directory (root)
    (make-bundle-project root)
    (let ((out (merge-pathnames "out/" root)))
      (testing "a directory with other files, then the bundle in it"
        (put-file out "README" "mine")
        (dotimes (i 2)
          (multiple-value-bind (status output)
              (run-cli root "bundle" "--output" "out")
            (ok (null status) output))
          (ok (bundled-p out)))
        (ok (uiop:file-exists-p (merge-pathnames "README" out))))
      (loop for loader in '("setup.lisp" "bundle.lisp")
            do (testing (format nil "an earlier layout with ~A" loader)
                 (uiop:delete-directory-tree out :validate t)
                 (put-file out loader "old")
                 (put-file out "system-index.txt" "software/old-1/old.asd" "")
                 (put-file out "software/old-1/old.asd" "(defsystem \"old\")")
                 (put-file out "local-projects/.keep")
                 (multiple-value-bind (status output)
                     (run-cli root "bundle" "--output" "out")
                   (ok (null status) output))
                 (ok (bundled-p out))
                 (ng (uiop:directory-exists-p (merge-pathnames "software/old-1/" out))))))))

(deftest bundle-can-run-again-after-a-failure
  (with-tmp-directory (root)
    (make-bundle-project root)
    (loop for (description obstacle)
          in '(("after software/ is written" "local-projects")
               ("after setup.lisp is written" "local-projects/.keep/mine"))
          for out in (list (merge-pathnames "a/" root) (merge-pathnames "b/" root))
          for output-option in '("a" "b")
          do (testing description
               (let ((file (put-file out obstacle "mine"))
                     (before (directory-contents out)))
                 (ok (eql (run-cli root "bundle" "--output" output-option) -1))
                 (ok (equal (directory-contents out) before))
                 (delete-file file)
                 (uiop:delete-empty-directory (uiop:pathname-directory-pathname file)))
               (multiple-value-bind (status output)
                   (run-cli root "bundle" "--output" output-option)
                 (ok (null status) output))
               (ok (bundled-p out))))))

(deftest bundle-keeps-an-earlier-bundle-after-a-failure
  (with-tmp-directory (root)
    (make-bundle-project root)
    (let ((out (merge-pathnames "out/" root)))
      (ok (null (run-cli root "bundle" "--output" "out")))
      (ok (bundled-p out))
      ;; The run fails after software/ and setup.lisp are written
      (delete-file (merge-pathnames "local-projects/.keep" out))
      (put-file out "local-projects/.keep/mine" "mine")
      (ok (eql (run-cli root "bundle" "--output" "out") -1))
      (ok (bundled-p out)))))

(deftest bundle-keeps-local-sources-in-the-output-directory
  (with-tmp-directory (root)
    (make-bundle-project root "local foo ./out/local-projects/foo/")
    (let* ((out (merge-pathnames "out/" root))
           (foo (merge-pathnames "local-projects/foo/" out)))
      (put-file foo "foo.asd" "(defsystem \"foo\")")
      (put-file foo "src/foo.lisp" "mine")
      (let ((before (directory-contents foo)))
        (testing "not a bundle"
          (ok (eql (run-cli root "bundle" "--output" "out") -1))
          (ok (equal (directory-contents foo) before)))
        (testing "an earlier bundle"
          (put-file out "setup.lisp" "old")
          (put-file out "system-index.txt" "software/old-1/old.asd")
          (dotimes (i 2)
            (multiple-value-bind (status output)
                (run-cli root "bundle" "--output" "out")
              (ok (null status) output))
            (ok (bundled-p out))
            (ok (equal (directory-contents foo) before))))
        #-win32
        (testing "another source of the same name"
          (put-file root "other/foo/foo.asd" "(defsystem \"foo\")")
          (put-file root "qlfile"
                    "local foo ./out/local-projects/foo/"
                    "local bar ./other/foo/")
          (ok (null (run-cli root "bundle" "--output" "out")))
          (ok (equal (directory-contents foo) before)))
        (testing "a source in software/"
          (put-file root "qlfile" "local old ./out/software/old/")
          (put-file out "software/old/old.asd" "(defsystem \"old\")")
          (let ((before (directory-contents out)))
            (ok (eql (run-cli root "bundle" "--output" "out") -1))
            (ok (equal (directory-contents out) before))))))))

#-win32
(deftest bundle-replaces-a-link-to-a-local-source
  (with-tmp-directory (root)
    (make-bundle-project root "local foo ./libs/foo/")
    (put-file root "libs/foo/foo.asd" "(defsystem \"foo\")")
    (let ((link (merge-pathnames "out/local-projects/foo" root)))
      (ensure-directories-exist link)
      (create-symlink (uiop:native-namestring (merge-pathnames "libs/foo/" root))
                      (uiop:native-namestring link))
      (ok (null (run-cli root "bundle" "--output" "out")))
      (ok (symlink-p link))
      (ok (uiop:file-exists-p (merge-pathnames "libs/foo/foo.asd" root))))))

#-win32
(deftest bundle-does-not-copy-asdf-into-a-local-source
  (with-tmp-directory (root)
    (make-bundle-project root "local asdf ./libs/asdf/")
    (let ((mine (put-file root "libs/asdf/x.lisp" "mine")))
      (flet ((bundle ()
               (multiple-value-bind (status output)
                   (run-cli root "bundle" "--output" "out")
                 (ok (null status) output))
               (ok (symlink-p (merge-pathnames "out/local-projects/asdf" root)))))
        (bundle)
        (put-file root ".qlot/local-projects/asdf/x.lisp" "installed for an asdf line")
        (bundle))
      (ok (equal (uiop:read-file-lines mine) '("mine"))))))

;;; The error log. Every credential here is invented.

(defparameter *hard-password* "p@ss:w/r#d?x%y z\"q'\\end")

(defun percent-encode (string)
  (format nil "~{%~2,'0X~}" (map 'list #'char-code string)))

(defun call-with-environment (bindings function)
  "Call FUNCTION with the environment variables BINDINGS, and without any other credential."
  (let* ((names (union '("http_proxy" "HTTP_PROXY" "https_proxy" "HTTPS_PROXY" "GITHUB_TOKEN")
                       (mapcar #'car bindings)
                       :test #'equal))
         (originals (mapcar #'uiop:getenv names)))
    (unwind-protect
         (progn
           (dolist (name names)
             (set-env name (cdr (assoc name bindings :test #'equal))))
           (funcall function))
      (mapc #'set-env names originals))))

(defun fail-unexpectedly (message &rest arguments)
  "Fail with MESSAGE. The backtrace has ARGUMENTS in a frame."
  (declare (optimize (debug 3)))
  (error "~A~*" message arguments))

(defun output-of-failing-cli (logs message &rest arguments)
  "Run a `qlot2' command that fails unexpectedly, with LOGS as the temporary directory. Return
   what the terminal shows."
  (with-tmp-directory (tmp)
    (ensure-directories-exist (merge-pathnames ".git/" tmp))
    (let ((check (fdefinition 'check-project)))
      (unwind-protect
           (let ((uiop:*temporary-directory* logs))
             (setf (fdefinition 'check-project)
                   (lambda (&rest args)
                     (declare (ignore args))
                     (apply #'fail-unexpectedly message arguments)))
             (multiple-value-bind (status output) (run-cli tmp "check")
               (assert (eql status -1))
               output))
        (setf (fdefinition 'check-project) check)))))

(defun run-failing-cli (message &rest arguments)
  "Run a `qlot2' command that fails unexpectedly. Return what the terminal shows, and the
   content and the path of the error log."
  (with-tmp-directory (logs)
    (let ((output (apply #'output-of-failing-cli logs message arguments)))
      (let ((log (first (uiop:directory-files logs))))
        (values output (uiop:read-file-string log) log)))))

(deftest error-log-holds-no-credentials
  (loop for (kind environment secrets . arguments) in
        `(("user and password in a URL" ()
           ("alice" "s3cr3t-word") "https://alice:s3cr3t-word@example.invalid/foo.git")
          ("special characters in a URL" ()
           ("alice" "p@ss" "w/r#d" "x%y" "\\end" "z\\\"q")
           ,(format nil "https://alice:~A@example.invalid/foo.git" *hard-password*))
          ("percent-encoded characters in a URL" ()
           ("alice" ,(percent-encode *hard-password*))
           ,(format nil "https://alice:~A@example.invalid/foo.git" (percent-encode *hard-password*)))
          ("a password that starts like a port" ()
           ("alice" "12/34word") "https://alice:12/34word@example.invalid/foo.git")
          ("a URL within a qlfile" ()
           ("alice" "s3cr3t-word" "tok3n-alone")
           ,(format nil "ql clack~%git foo https://alice:s3cr3t-word@example.invalid/foo~%~
                         git bar https://tok3n-alone@example.invalid/bar~%"))
          ("proxy password apart from its URL"
           (("https_proxy" . ,(format nil "http://alice:~A@proxy.invalid:8080" *hard-password*)))
           ("p@ss" "w/r#d" "x%y" "\\end" "p%40ss" "p%40SS")
           ,*hard-password* ,(prin1-to-string *hard-password*) ,(percent-encode *hard-password*)
           ,(string-downcase (percent-encode *hard-password*)))
          ("percent-encoded proxy password, decoded"
           (("http_proxy" . "alice:s3cr%40t%2Fword@proxy.invalid:8080"))
           ("s3cr@t" "s3cr%40t" "t/word" "YWxpY2U6")
           "s3cr@t/word" "alice:s3cr%40t%2Fword"
           ,(cl-base64:string-to-base64-string "alice:s3cr@t/word")
           ,(cl-base64:string-to-base64-string "alice:s3cr%40t%2Fword"))
          ("GitHub token"
           (("GITHUB_TOKEN" . "invented-t0ken"))
           ("invented-t0ken" ,(cl-base64:string-to-base64-string "x-access-token:invented-t0ken")
            "105 110 118 101")
           "invented-t0ken" "https://x-access-token:invented-t0ken@github.com/foo/bar"
           ,(cl-base64:string-to-base64-string "x-access-token:invented-t0ken")
           ;; A request is written as octets
           ,(map 'vector #'char-code "invented-t0ken"))
          ("authorization header" ()
           ("aW52ZW50ZWQ" "b3RoZXI" "bGlzdGVk")
           ,(format nil "GET / HTTP/1.1~C~%Authorization: Basic aW52ZW50ZWQ=~C~%Accept: */*"
                    #\Return #\Return)
           "proxy-authorization: Bearer b3RoZXI"
           (("Authorization" . "Basic bGlzdGVk")) (:authorization "Basic bGlzdGVk"))
          ("basic-auth argument" ()
           ("bob" "s3cr3t-word" "s3cr3t-other")
           :basic-auth ("bob" . "s3cr3t-word") :basic-auth ("bob" . "a\")s3cr3t-other")))
        do (testing kind
             (call-with-environment
              environment
              (lambda ()
                (multiple-value-bind (output log)
                    (apply #'run-failing-cli (format nil "Failed: ~{~A~^~%~}" arguments) arguments)
                  (ok (search "FAIL-UNEXPECTEDLY" log))
                  (ok (search "***" log))
                  (ok (search "Unexpected error: Failed: " output))
                  (dolist (secret secrets)
                    (ng (search secret log) (format nil "~S in the log" secret)))
                  ;; An alist printed with ~A has no quotes left, and still no credentials
                  (dolist (secret secrets)
                    (ng (search secret output) (format nil "~S in ~A" secret output)))))))))

(deftest error-log-keeps-text-without-credentials
  ;; With CI set, the output is taken for a terminal and colored
  (dolist (ci '(nil "true"))
    (testing (if ci "in color" "without color")
      (call-with-environment
       `(("http_proxy" . "http://proxy.invalid:8080")
         ("QLOT_NO_TERMINAL" . "1")
         ("CI" . ,ci))
       (lambda ()
         (dolist (text '("https://github.com/foo/bar" "https://example.com:8080/foo@v1"
                         "https://example.com/?mail=a@example.com" "git@github.com:foo/bar"
                         "http://proxy.invalid:8080" "https://[::1]:8080/a@b"
                         "Failed on https://example.com: write to me@example.com"
                         "The authorization failed." "&key basic-auth force-binary"
                         "(:basic-auth nil)" "50% of \"C:\\dir\" a@b"))
           (multiple-value-bind (output log) (run-failing-cli text text)
             (let ((message (format nil "Unexpected error: ~A" text)))
               (ok (search (format nil "~A~%" (if ci
                                                  (format nil "~C[31m~A~C[0m" #\Esc message #\Esc)
                                                  message))
                           output)
                   text))
             (ok (search (prin1-to-string text) log)))))))))

(deftest error-log-is-private-and-new
  (multiple-value-bind (output log path) (run-failing-cli "Failed")
    (declare (ignore log))
    (ok (search (file-namestring path) output))
    (ok (search "look through" output :test #'char-equal)))
  #+(and sbcl (not win32))
  (with-tmp-directory (tmp)
    (let* ((names (list "taken" "linked" "dangling" "fresh"))
           (generate (fdefinition 'qlot/utils:generate-random-string))
           (uiop:*temporary-directory* tmp)
           (victim (put-file tmp "victim" "mine"))
           (taken (put-file tmp "qlot-error-taken.log" "mine")))
      (flet ((path (name) (uiop:native-namestring (merge-pathnames name tmp))))
        (create-symlink (path "victim") (path "qlot-error-linked.log"))
        (create-symlink (path "missing") (path "qlot-error-dangling.log"))
        (unwind-protect
             (progn
               (setf (fdefinition 'qlot/utils:generate-random-string) (lambda () (pop names)))
               (ok (search "qlot-error-fresh.log" (output-of-failing-cli tmp "Failed")))
               (let ((log (path "qlot-error-fresh.log")))
                 (ok (search "FAIL-UNEXPECTEDLY" (uiop:read-file-string log)))
                 (ok (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat log)))))))
          (setf (fdefinition 'qlot/utils:generate-random-string) generate))
        (ok (equal (uiop:read-file-lines victim) '("mine")))
        (ok (equal (uiop:read-file-lines taken) '("mine")))
        (ng (probe-file (path "missing")))))))

(deftest printed-qlfile-lines-hold-no-credentials
  (let* ((url (format nil "https://alice:~A@example.invalid/foo.git" "s3cr3t-word"))
         (line (format nil "git foo ~A" url)))
    (dolist (lines (list (list (format nil "~A :branch" line))
                         (list line (format nil "git foo ~A.git" url))))
      (let ((message (install-error-message lines)))
        (ok (search "example.invalid" message))
        (ng (search "s3cr3t-word" message) message)))
    (with-tmp-directory (tmp)
      (ensure-directories-exist (merge-pathnames ".git/" tmp))
      (loop for action in '("Add" "Update")
            do (multiple-value-bind (status output)
                   (run-cli tmp "add" "--no-install" "git" "foo" url)
                 (ok (null status))
                 (ok (search (format nil "~A 'foo'" action) output))
                 (ng (search "s3cr3t-word" output) output)))
      (ok (equal (uiop:read-file-lines (merge-pathnames "qlfile" tmp))
                 (list "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer"
                       "(:dists"
                       "  (:quicklisp :latest))"
                       "(:overrides"
                       (format nil "  (\"foo\" :git ~S))" url))))
      (ng (search "s3cr3t-word"
                  (nth-value 1 (run-cli tmp "add" "--no-install" "git" "foo" url ":branch")))))))

(deftest debug-output-holds-no-credentials
  (let ((url "https://alice:s3cr3t-word@example.invalid/foo.git"))
    (flet ((shown (function)
             (let* ((output (make-string-output-stream))
                    (qlot/logger:*debug* t)
                    (*standard-output* output)
                    (*error-output* output)
                    (uiop:*stderr* output)
                    (qlot/logger:*logger-debug-stream* output)
                    (bt2:*default-special-bindings*
                      `((qlot/logger:*debug* . t)
                        (uiop:*stderr* . ,output)
                        ,@bt2:*default-special-bindings*)))
               (handler-case (funcall function)
                 (error () nil))
               (get-output-stream-string output))))
      (dolist (output (list
                       (shown (lambda ()
                                (qlot/progress:run-in-parallel
                                 (lambda (url) (fail-unexpectedly url url))
                                 (list url)
                                 ;; Without threads, only the progress line is printed
                                 :job-header-fn #+(or ecl clasp win32) #'identity
                                                #-(or ecl clasp win32) (constantly "foo"))))
                       #-win32
                       (shown (lambda ()
                                (qlot/utils/shell:safety-shell-command
                                 "sh" (list "-c" "echo \"fatal: $1\" >&2; exit 1" "sh" url))))))
        (ok (search "example.invalid" output))
        (ng (search "s3cr3t-word" output) output)))))

(defun cache-settings ()
  (list (uiop:getenv "QLOT_CACHE_DIRECTORY")
        (uiop:getenv "QLOT_NO_CACHE")
        qlot/cache:*cache-directory*
        qlot/cache:*cache-enabled*))

(defun call-recording-cache (function &key fail)
  "Call FUNCTION, which installs or updates from Lisp, with the installation replaced
   by one that only looks at the cache settings. Return what a thread started by
   it saw, or NIL when it was not reached."
  (let ((install (fdefinition 'qlot/install:install-project))
        (update (fdefinition 'qlot/install:update-project))
        (*features* (remove :qlot.project *features*))
        (seen nil))
    (flet ((record (&rest args)
             (declare (ignore args))
             (setf seen (bt2:join-thread (bt2:make-thread #'cache-settings)))
             (when fail
               (error "installation failed"))))
      (unwind-protect
           (progn
             (setf (fdefinition 'qlot/install:install-project) #'record
                   (fdefinition 'qlot/install:update-project) #'record)
             (if fail
                 (ok (signals (funcall function)))
                 (funcall function)))
        (setf (fdefinition 'qlot/install:install-project) install
              (fdefinition 'qlot/install:update-project) update)))
    seen))

(deftest cache-option-is-kept-to-the-call
  (with-tmp-directory (tmp)
    (let ((dir (merge-pathnames "given/" tmp))
          (default (merge-pathnames "default/" tmp))
          (user (uiop:native-namestring (merge-pathnames "user/" tmp)))
          (original-directory (uiop:getenv "QLOT_CACHE_DIRECTORY"))
          (original-no-cache (uiop:getenv "QLOT_NO_CACHE"))
          ;; Set, not bound: a new thread does not see a binding.
          (original-cache qlot/cache:*cache-directory*)
          (original-enabled qlot/cache:*cache-enabled*))
      (unwind-protect
           (loop for (label env-directory env-no-cache enabled)
                   in `(("unset" nil nil t)
                        ("set by the user" ,user "1" t)
                        ("set to empty strings" "" "" t)
                        ("disabled in the image" nil nil nil))
                 do (loop for (command function)
                            in `(("install" ,(lambda () (qlot:install :cache dir)))
                                 ("update" ,(lambda () (qlot:update "foo" :cache dir))))
                          do (dolist (fail '(nil t))
                               (testing (format nil "~A, ~A~:[~;, failing~]" command label fail)
                                 (set-env "QLOT_CACHE_DIRECTORY" env-directory)
                                 (set-env "QLOT_NO_CACHE" env-no-cache)
                                 (setf qlot/cache:*cache-directory* default
                                       qlot/cache:*cache-enabled* enabled)
                                 (let ((before (cache-settings))
                                       (seen (call-recording-cache function :fail fail)))
                                   (ok (equal (first seen) (uiop:native-namestring dir)))
                                   (ok (equal (uiop:native-namestring (third seen))
                                              (uiop:native-namestring dir)))
                                   (ok (equal (cache-settings) before))
                                   (let ((next (call-recording-cache (lambda () (qlot:install)))))
                                     (ok (equal (uiop:native-namestring (third next))
                                                (if (uiop:emptyp env-directory)
                                                    (uiop:native-namestring default)
                                                    env-directory))))
                                   (ok (equal (cache-settings) before)))))))
        (set-env "QLOT_CACHE_DIRECTORY" original-directory)
        (set-env "QLOT_NO_CACHE" original-no-cache)
        (setf qlot/cache:*cache-directory* original-cache
              qlot/cache:*cache-enabled* original-enabled)))))

(deftest messages-name-qlot2
  (with-tmp-directory (tmp)
    (dolist (command '(nil "init" "install" "update" "add" "remove" "migrate"
                       "check" "outdated" "exec" "bundle"))
      (multiple-value-bind (status output)
          (apply #'run-cli tmp (append (when command (list command)) (list "--help")))
        (declare (ignore status))
        (ok (search (if command (format nil "qlot2 ~A" command) "Usage: qlot2") output) output)
        (ng (search "qlot " output) output)))
    (multiple-value-bind (status output)
        (run-cli tmp "exec")
      (declare (ignore status))
      (ok (search "qlot2:" output) output))))

#+sbcl
(deftest install-shell-command-writes-qlot2
  (with-tmp-directory (tmp)
    (put-file tmp "setup.lisp")
    (let ((old (put-file tmp "qlot" "original")))
      (dotimes (i 2)
        (qlot:install-shell-command tmp :quicklisp-home tmp)
        (ok (uiop:file-exists-p (merge-pathnames "qlot2" tmp)))
        (ok (equal (uiop:read-file-lines old) '("original")))))))

#-win32
(deftest qlot-inside-qlot2-exec-is-the-outer-one
  (with-tmp-directory (tmp)
    (make-missing-lock-fixture tmp)
    (let ((stub (put-file tmp "qlot" "#!/bin/sh" "echo original-qlot"))
           (path (uiop:getenv "PATH")))
      (uiop:run-program (list "chmod" "+x" (namestring stub)))
      (unwind-protect
           (progn
             (set-env "PATH" (format nil "~A:~A" (namestring tmp) path))
             (let ((outside (uiop:run-program '("qlot") :output :string)))
               (multiple-value-bind (stdout stderr status)
                   (run-exec-subprocess tmp '("sh" "-c" "qlot"))
                 (ok (zerop status) stderr)
                 (ok (equal stdout outside)))))
        (set-env "PATH" path)))))

#-win32
(deftest first-setup-registers-its-own-qlot
  (with-tmp-directory (tmp)
    (let ((script (merge-pathnames "scripts/setup.sh" tmp))
          (other (merge-pathnames "other/" tmp)))
      (uiop:copy-file (merge-pathnames "scripts/setup.sh" (asdf:system-source-directory :qlot))
                      (ensure-directories-exist script))
      (put-file other "qlot.asd"
                "(format t \"OTHER-ASD-EVALUATED~%\")"
                "(asdf:defsystem \"qlot\")")
      (put-file tmp "qlot.asd"
                "(asdf:defsystem \"qlot\")"
                "(asdf:defsystem \"qlot/install/quicklisp\" :components ((:file \"installer\")))")
      (put-file tmp "installer.lisp"
                "(defpackage :qlot/install/quicklisp (:use :cl) (:export :install-quicklisp))"
                "(in-package :qlot/install/quicklisp)"
                "(defun install-quicklisp (root)"
                "  (let ((setup (merge-pathnames \"setup.lisp\" root)))"
                "    (ensure-directories-exist setup)"
                "    (with-open-file (out setup :direction :output)"
                "      (write-line \"(require :asdf)\" out)"
                "      (write-line \"(asdf:find-system :qlot nil)\" out)"
                "      (write-line \"(defpackage :ql-dist (:use :cl) (:export :install-dist))\" out)"
                "      (write-line \"(defun ql-dist:install-dist (&rest args) (declare (ignore args)))\" out)"
                "      (write-line \"(defpackage :ql (:use :cl) (:export :quickload))\" out)"
                "      (write-line \"(defun ql:quickload (&rest args) (declare (ignore args)))\" out))))")
      (ensure-directories-exist
       (merge-pathnames ".qlot/local-projects/cl-plus-ssl-6f2054573e91fc786baa1284722014cf6e792524/" tmp))
      (multiple-value-bind (output stderr status)
          (uiop:run-program (list "env" (format nil "CL_SOURCE_REGISTRY=~A" other)
                                  "sh" (namestring script))
                            :output :string :error-output :string :ignore-error-status t)
        (ok (zerop status) stderr)
        (ng (search "OTHER-ASD-EVALUATED" output))))))

(deftest sectioned-duplicates-name-both-lines
  (dolist (section '(("(:overrides" "  (\"a\" :ql-dist \"one\")" "  (\"a\" :ql-dist \"two\"))")
                     ("(:dev-dependencies" "  (\"a\" :git \"https://example.org/a\")" "  (\"a\"))")
                     ("(:dists" "  (:dist \"one\" \"https://example.org/one.txt\")" "  (:dist \"one\" \"https://example.org/two.txt\"))")
                     ("(:dists" "  (:quicklisp)" "  (:dist \"quicklisp\" \"https://example.org/one.txt\"))")))
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "qlfile" tmp)))
        (with-open-file (out file :direction :output)
          (format out "(:qlot \"2.0\")~%~{~A~%~}" section))
        (multiple-value-bind (status output) (run-cli tmp "install" "--no-deps")
          (ok (eql status -1))
          (ok (search "line 3" output))
          (ok (search "line 4" output)))))))

(deftest sectioned-running-version-is-readable
  (with-tmp-directory (tmp)
    (install-empty-quicklisp-dist tmp)
    (let* ((file (merge-pathnames "qlfile" tmp))
           (system (asdf:find-system :qlot))
           (running (asdf:component-version system)))
      (flet ((check (version accepted)
               (with-open-file (out file :direction :output :if-exists :supersede)
                 (format out "(:qlot ~S)~%(:dists (:dist \"quicklisp\" ~S))~%" version *offline-quicklisp*))
               (multiple-value-bind (status output) (run-cli tmp "install" "--no-deps")
                 (ok (eq accepted (null status)) output)
                 (when (uiop:version< (asdf:component-version system) version)
                   (ok (search "Upgrade Qlot" output))))))
        (dolist (version (list "2.0" "2.0.0" running))
          (check version t))
        (check "1.9" nil)
        (unwind-protect
             (progn
               (setf (asdf:component-version system) "2.5.1")
               (dolist (version '("2.1" "2.5" "2.5.1"))
                 (check version t))
               (check "2.5.2" nil))
          (setf (asdf:component-version system) running))))))

(deftest migrate-through-lisp-api
  (call-with-api-project
   (lambda (tmp)
     (let ((file (put-file tmp "qlfile" "ql a")))
       (qlot:migrate)
       (let ((migrated (uiop:read-file-string file)))
         (ok (search "(:qlot \"2.0\")" migrated))
         (put-file tmp "qlfile" "ql a")
         (run-cli tmp "migrate")
         (ok (equal migrated (uiop:read-file-string file))))))))

#+(and sbcl (not win32))
(deftest failing-edit-keeps-link-and-mode
  (dolist (command '("add" "remove"))
    (dolist (case '((t #o644) (t #o444) (nil #o444)))
      (destructuring-bind (linked mode) case
        (with-tmp-directory (tmp)
          (install-empty-quicklisp-dist tmp)
          (let* ((file (merge-pathnames "qlfile" tmp))
                 (target (if linked (merge-pathnames "original" tmp) file))
                 (missing (namestring (merge-pathnames "missing/" tmp)))
                 (content (format nil "(:qlot \"2.0\")~%(:dists (:dist \"quicklisp\" ~S))~%(:overrides (\"a\")~A)~%"
                                  *offline-quicklisp*
                                  (if (equal command "remove")
                                      (format nil " (\"broken\" :git ~S)" missing) ""))))
            (with-open-file (out target :direction :output)
              (write-string content out))
            (when linked (create-symlink target file))
            (sb-posix:chmod (namestring target) mode)
            (multiple-value-bind (status output)
                (if (equal command "add")
                    (run-cli tmp command "git" "broken" missing)
                    (run-cli tmp command "a"))
              (ok (eql status -1))
              (ok (eq linked (not (null (symlink-p file)))))
              (ok (equal content (uiop:read-file-string target)))
              (ok (= mode (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring target))))))
              (ng (search "not writable" output)))))))))

#-win32
(deftest canonical-dist-token-is-not-a-cache-path
  (dolist (quickload-p '(nil t))
    (with-tmp-directory (tmp)
      (install-empty-quicklisp-dist tmp)
      (install-quicklisp (merge-pathnames ".qlot/" tmp))
      (let* ((dist (merge-pathnames ".qlot/dists/quicklisp/" tmp))
             (archive (ensure-directories-exist (merge-pathnames "archives/token-lib.tgz" dist)))
             (cache (merge-pathnames "cache/" tmp))
             (*cache-directory* cache)
             (*cache-enabled* t))
        (with-tmp-directory (source)
          (put-file source "token-lib-1/token-lib.asd" "(asdf:defsystem \"token-lib\")")
          (uiop:run-program (list "tar" "czf" (namestring archive) "token-lib-1") :directory source))
        (put-file dist "distinfo.txt" "name: quicklisp" "version: 2000-01-01"
                  (format nil "distinfo-subscription-url: ~A" *offline-quicklisp*)
                  "canonical-distinfo-url: https://TOKEN@example.invalid/quicklisp.txt"
                  "release-index-url: https://example.invalid/releases.txt"
                  "system-index-url: https://example.invalid/systems.txt")
        (put-file dist "enabled.txt")
        (put-file dist "systems.txt" "#" "token-lib token-lib token-lib")
        (put-file dist "releases.txt" "#"
                  (format nil "token-lib https://example.invalid/token-lib.tgz ~D ~A sha1 token-lib-1 token-lib.asd"
                          (with-open-file (in archive :element-type '(unsigned-byte 8)) (file-length in))
                          (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 archive))))
        (put-file tmp "qlfile" "(:qlot \"2.0\")"
                  (format nil "(:dists (:dist \"quicklisp\" ~S))" *offline-quicklisp*))
        (put-file tmp "app.asd" "(asdf:defsystem \"app\" :depends-on (\"token-lib\"))")
        (call-with-environment
         (list (cons "QLOT_CACHE_DIRECTORY" (namestring cache)) (cons "QLOT_NO_CACHE" nil))
         (lambda ()
           (multiple-value-bind (status output)
               (apply #'run-cli tmp "install" (when quickload-p '("--no-deps")))
             (ok (null status) output))
           (when quickload-p
             (multiple-value-bind (output stderr status)
                 (uiop:run-program (child-lisp-command
                                    (list "--noinform" "--non-interactive" "--load"
                                          (namestring (merge-pathnames ".qlot/setup.lisp" tmp))
                                          "--eval" "(ql:quickload \"token-lib\")"))
                                   :directory tmp :output :string :error-output :string :ignore-error-status t)
               (declare (ignore output))
               (ok (zerop status) stderr)))
           (ok (uiop:file-exists-p (merge-pathnames "software/token-lib-1/token-lib.asd" dist)))
           (ng (search "TOKEN" (uiop:run-program (list "find" (namestring cache) "-name" "*TOKEN*")
                                                  :output :string)))
           (unless quickload-p
             (let* ((file (put-file tmp "qlfile" "(:qlot \"2.0\")"
                                    "(:dists (:dist \"quicklisp\" \"https://TOKEN@example.invalid/quicklisp.txt\"))"
                                    "(:overrides (\"token-lib\" :ql-dist \"quicklisp\"))"))
                    (source (second (read-qlfile-for-install file :ignore-lock t :silent t)))
                    (*cache-directory* (merge-pathnames "source-cache/" tmp)))
               (setf (source-version source) "ql-dist-2000-01-01")
               (handler-bind ((warning #'muffle-warning))
                 (qlot/cache:save-to-cache source dist))
               (ng (uiop:directory-exists-p *cache-directory*))))))))))

#-win32
(deftest unreadable-cache-version-disables-cache
  (dolist (directory-p '(t nil))
    (with-tmp-directory (tmp)
      (install-empty-quicklisp-dist tmp)
      (let* ((cache (merge-pathnames "cache/" tmp))
             (version (merge-pathnames "VERSION" cache))
             (*cache-directory* cache)
             (*cache-enabled* t)
             (original-directory (uiop:getenv "QLOT_CACHE_DIRECTORY")))
        (with-open-file (out (merge-pathnames "qlfile" tmp) :direction :output)
          (format out "(:qlot \"2.0\")~%(:dists (:dist \"quicklisp\" ~S))~%" *offline-quicklisp*))
        (if directory-p
            (ensure-directories-exist (uiop:ensure-directory-pathname version))
            (progn
              (with-open-file (out (ensure-directories-exist version) :direction :output)
                (write-string "1" out))
              (uiop:run-program (list "chmod" "000" (namestring version)))))
        (unwind-protect
             (multiple-value-bind (status output)
                 (run-cli tmp "install" "--no-deps" "--cache" (namestring cache))
               (ok (null status))
               (ok (search "VERSION" output))
               (ng *cache-enabled*))
          (set-env "QLOT_CACHE_DIRECTORY" original-directory)
          (unless directory-p
            (uiop:run-program (list "chmod" "600" (namestring version)))))))))

(deftest migrated-quicklisp-keeps-aliased-lock
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp))
          (lock (merge-pathnames "qlfile.lock" tmp))
          (url (quicklisp-distinfo-url)))
      (with-open-file (out file :direction :output)
        (write-string "(:qlot \"2.0\")
(:dists (:quicklisp))
(:overrides (\"a\" :ql-dist \"quicklisp\"))
" out))
      (with-open-file (out lock :direction :output)
        (format out "(\"myql\" :class qlot/source/dist:source-dist :initargs (:distribution ~S :%version :latest) :version \"2020-01-01\")~%" url)
        (format out "(\"a\" :class qlot/source/ql-dist:source-ql-dist :initargs (:dist-name \"myql\" :%version :latest) :distribution ~S :distinfo ~S :dist-name \"myql\" :version \"ql-dist-2020-01-01\")~%" url url))
      (put-file tmp ".qlot/setup.lisp")
      (dolist (dist '(("quicklisp" "2020-01-01") ("a" "ql-dist-2020-01-01")))
        (destructuring-bind (name version) dist
          (let ((directory (merge-pathnames (format nil ".qlot/dists/~A/" name) tmp)))
            (put-file directory "distinfo.txt" (format nil "name: ~A" name)
                      (format nil "version: ~A" version)
                      (format nil "distinfo-subscription-url: ~A" url))
            (put-file directory "enabled.txt")
            (put-file directory "releases.txt" "#")
            (put-file directory "systems.txt" "#"))))
      (multiple-value-bind (status output) (run-cli tmp "install" "--no-deps")
        (ok (null status) output))
      (let ((sources (read-qlfile-for-install file :silent t)))
        (ok (equal (mapcar #'source-project-name sources) '("quicklisp" "a")))
        (ok (equal (mapcar #'source-version sources) '("2020-01-01" "ql-dist-2020-01-01")))))))

(deftest install-no-dev-path-selection
  (with-tmp-directory (tmp)
    (let ((project (merge-pathnames "project/" tmp)))
      (install-empty-quicklisp-dist project)
      (install-quicklisp (merge-pathnames ".qlot/" project))
      (put-file tmp "needed/needed.asd" "(defsystem \"needed\")" "(defsystem \"needed/sub\")")
      (put-file tmp "tool/tool.asd" "(defsystem \"tool\")")
      (put-file project "qlfile" "(:qlot \"2.0\")"
                (format nil "(:dists (:dist \"quicklisp\" ~S))" *offline-quicklisp*)
                "(:dev-dependencies (\"needed\" :path \"../needed/\") (\"tool\" :path \"../tool/\"))")
      (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"needed/sub\"))")
      (let ((qlot/utils/ql::*quicklisp-distinfo* *offline-quicklisp*))
        (multiple-value-bind (status output) (run-cli project "install" "--no-deps" "--no-dev")
          (ok (null status) output))
        (let ((registry (uiop:read-file-string (merge-pathnames ".qlot/source-registry.conf" project))))
          (ok (search "needed" registry))
          (ng (search "tool" registry))
          (ok (null (run-cli project "check" "--no-dev")))
          (put-file tmp "needed/needed.asd" "(defsystem \"needed\")")
          (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
            (ok (eql status 1) output)
            (ok (search "needed/sub" output)))
          (put-file tmp "needed/needed.asd" "(defsystem \"needed\")" "(defsystem \"needed/sub\")")
          (ok (null (run-cli project "check" "--no-dev")))
          (put-file project "app.asd" "(defsystem \"app\")")
          (ok (null (run-cli project "install" "--no-deps" "--no-dev")))
          (ok (null (run-cli project "check" "--no-dev")))
          (multiple-value-bind (stdout stderr exit-code)
              (run-exec-subprocess project '("sh" "-c" "echo ready"))
            (declare (ignore stdout))
            (ok (zerop exit-code) stderr)
            (ng (search "different from specified versions" stderr)))
          (put-file project ".qlot/source-registry.conf" registry)
          (multiple-value-bind (stdout stderr exit-code)
              (run-exec-subprocess project '("sh" "-c" "echo ready"))
            (declare (ignore stdout))
            (ok (zerop exit-code) stderr)
            (ok (search "different from specified versions" stderr))))))))

(defun call-with-no-dev-dist (directory function)
  (let* ((url "https://example.invalid/quicklisp.txt")
         (qlot/utils/ql::*quicklisp-distinfo* url)
         (fetch (fdefinition 'qlot/http:fetch))
         (get (fdefinition 'qlot/http:get)))
    (put-file directory "quicklisp.txt" "name: quicklisp" "version: 2000-01-01"
              (format nil "canonical-distinfo-url: ~A" url)
              (format nil "distinfo-subscription-url: ~A" url)
              "system-index-url: https://example.invalid/systems.txt"
              "release-index-url: https://example.invalid/releases.txt")
    (put-file directory "ordinary-1/ordinary.asd" "(defsystem \"ordinary\" :depends-on (\"transitive\"))")
    (put-file directory "needed-path-1/needed-path.asd" "(defsystem \"needed-path\")")
    (dolist (name '("ordinary" "needed-path"))
      (uiop:run-program (list "tar" "czf" (format nil "~A-1.tgz" name) (format nil "~A-1" name))
                        :directory directory))
    (put-file directory "systems.txt" "#" "ordinary ordinary ordinary transitive" "needed-path needed-path needed-path")
    (apply #'put-file directory "releases.txt" "#"
           (loop for name in '("ordinary" "needed-path")
                 for archive = (merge-pathnames (format nil "~A-1.tgz" name) directory)
                 collect (format nil "~A https://example.invalid/~A-1.tgz ~D ~A sha1 ~A-1 ~A.asd"
                                 name name
                                 (with-open-file (in archive :element-type '(unsigned-byte 8)) (file-length in))
                                 (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 archive))
                                 name name)))
    (flet ((served (url)
             (merge-pathnames (subseq url (1+ (position #\/ url :from-end t))) directory)))
      (unwind-protect
           (progn
             (setf (fdefinition 'qlot/http:fetch)
                   (lambda (url file &key &allow-other-keys)
                     (uiop:copy-file (served url) file))
                   (fdefinition 'qlot/http:get)
                   (lambda (url &key &allow-other-keys)
                     (make-string-input-stream (uiop:read-file-string (served url)))))
             (call-with-environment
              (list (cons "QLOT_CACHE_DIRECTORY" (namestring (merge-pathnames "cache/" directory)))
                    (cons "QLOT_NO_CACHE" nil))
              function))
        (setf (fdefinition 'qlot/http:fetch) fetch
              (fdefinition 'qlot/http:get) get)))))

(deftest install-no-dev-keeps-needed-sources-and-lock
  (with-tmp-directory (tmp)
    (let ((project (merge-pathnames "project/" tmp))
          (full (merge-pathnames "full/" tmp))
          (bridge (make-git-project tmp "bridge"))
          (transitive (make-git-project tmp "transitive"))
          (renamed (make-git-project tmp "renamed" :system "test-helper" :scripts '("shared")))
          (override-leaf (make-git-project tmp "override-leaf"))
          (path-leaf (make-git-project tmp "path-leaf"))
          (tool (make-git-project tmp "tool" :dependencies '("unused-leaf") :scripts '("unused" "shared")))
          (unused-leaf (make-git-project tmp "unused-leaf"))
          (needed '("bridge" "transitive" "renamed" "override-leaf" "path-leaf"))
          (omitted '("tool" "unused-leaf")))
      (put-file tmp "override/override.asd" "(defsystem \"override\" :depends-on (\"override-leaf\"))")
      (put-file tmp "needed-path/needed-path.asd" "(defsystem \"needed-path\" :depends-on (\"path-leaf\"))")
      (put-file tmp "unused-path/unused-path.asd" "(defsystem \"unused-path\")")
      (dolist (root (list project full))
        (put-file root "app.asd" "(defsystem \"app\" :depends-on (\"bridge\" \"needed-path\" \"ordinary\"))"
                  "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")
        (put-file root "qlfile" "(:qlot \"2.0\")"
                  "(:dists (:dist \"quicklisp\" \"https://example.invalid/quicklisp.txt\"))"
                  "(:overrides (\"override\" :path \"../override/\"))"
                  (format nil "(:dev-dependencies~%~{  (~S :git ~S)~%~}  (\"needed-path\" :path \"../needed-path/\")~%  (\"unused-path\" :path \"../unused-path/\"))"
                          (list "bridge" bridge "transitive" transitive "renamed" renamed
                                "override-leaf" override-leaf "path-leaf" path-leaf
                                "tool" tool "unused-leaf" unused-leaf))))
      (call-with-no-dev-dist
       (merge-pathnames "dist/" tmp)
       (lambda ()
         (flet ((installed-p (root name)
                  (uiop:directory-exists-p (merge-pathnames (format nil ".qlot/dists/~A/" name) root)))
                (registry (root)
                  (uiop:read-file-string (merge-pathnames ".qlot/source-registry.conf" root)))
                (lock (root)
                  (uiop:read-file-string (merge-pathnames "qlfile.lock" root))))
           (multiple-value-bind (status output) (run-cli project "install" "--no-dev")
             (ok (null status) output))
           (dolist (name needed) (ok (installed-p project name) name))
           (ok (uiop:file-exists-p (merge-pathnames ".qlot/dists/quicklisp/software/ordinary-1/ordinary.asd" project)))
           (ng (uiop:directory-exists-p (merge-pathnames ".qlot/dists/quicklisp/software/needed-path-1/" project)))
           (dolist (name omitted) (ng (installed-p project name) name))
           (ok (search "needed-path" (registry project)))
           (ok (search "override" (registry project)))
           (ng (search "unused-path" (registry project)))
           (ok (null (run-cli project "check" "--no-dev")))
           (let ((unused (merge-pathnames "unused-path/unused-path.asd" tmp))
                 (needed (merge-pathnames "needed-path/needed-path.asd" tmp)))
             (delete-file unused)
             (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
               (ok (null status) output))
             (put-file project "new.asd" "(defsystem \"new\" :depends-on (\"unused-path\"))")
             (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
               (ok (eql status 1) output)
               (ok (search "unused-path" output)))
             (delete-file (merge-pathnames "new.asd" project))
             (put-file tmp "unused-path/unused-path.asd" "(defsystem \"unused-path\")")
             (delete-file needed)
             (put-file tmp "needed-path/sibling.asd" "(defsystem \"sibling\")")
             (let ((before (directory-contents (merge-pathnames ".qlot/" project) :binary t)))
               (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
                 (ok (eql status 1) output)
                 (ok (search "needed-path" output)))
               (ok (equal before (directory-contents (merge-pathnames ".qlot/" project) :binary t))))
             (multiple-value-bind (status output) (run-cli project "install" "--no-dev")
               (ok (null status) output))
             (let ((before (directory-contents (merge-pathnames ".qlot/" project) :binary t)))
               (dotimes (i 2)
                 (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
                   (ok (null status) output)))
               (ok (equal before (directory-contents (merge-pathnames ".qlot/" project) :binary t))))
             (put-file tmp "needed-path/needed-path.asd" "(defsystem \"local-alias\" :depends-on (\"path-leaf\"))")
             (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"bridge\" \"local-alias\" \"ordinary\"))"
                       "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")
             (ok (null (run-cli project "install" "--no-dev")))
             (ok (null (run-cli project "check" "--no-dev")))
             (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"bridge\" \"needed-path\" \"ordinary\"))"
                       "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")
             (let ((before (directory-contents (merge-pathnames ".qlot/" project) :binary t)))
               (ok (null (run-cli project "check" "--no-dev")))
               (ok (equal before (directory-contents (merge-pathnames ".qlot/" project) :binary t))))
             (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"bridge\" \"local-alias\" \"ordinary\"))"
                       "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")
             (delete-file needed)
             (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
               (ok (eql status 1) output)
               (ok (search "local-alias" output)))
             (delete-file (merge-pathnames "needed-path/sibling.asd" tmp))
             (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
               (ok (eql status 1) output)
               (ok (search "needed-path" output)))
             (put-file tmp "needed-path/needed-path.asd" "(defsystem \"needed-path\" :depends-on (\"path-leaf\"))")
             (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"bridge\" \"needed-path\" \"ordinary\"))"
                       "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")
             (ok (null (run-cli project "check" "--no-dev"))))
           (multiple-value-bind (status output) (run-cli project "check" "--help")
             (ok (eql status -1) output)
             (ok (search "qlot2 check [--no-dev]" output)))
           (ok (eql -1 (run-cli project "check" "--invalid")))
           (multiple-value-bind (status output) (run-cli project "check")
             (ok (eql status 1) output)
             (dolist (name '("tool" "unused-leaf" "unused-path"))
               (ok (search name output)))
             (ok (search "--no-dev" output)))
           (let ((qlot:*project-root* project)
                 (*features* (remove :qlot.project *features*)))
             (qlot:check :no-dev t)
             (ok (signals (qlot:check) 'qlot/errors:missing-projects)))
           (put-file project ".qlot/tmp/distinfo-update/keep.txt" "keep")
           (let ((before (directory-contents (merge-pathnames ".qlot/" project) :binary t)))
             (ok (null (run-cli project "check" "--no-dev")))
             (ok (eql 1 (run-cli project "check")))
             (qlot/secure-downloader:with-secure-installer ()
               (ok (null (run-cli project "outdated"))))
             (multiple-value-bind (stdout stderr exit-code)
                 (run-exec-subprocess project '("sh" "-c" "echo ready"))
               (declare (ignore stdout))
               (ok (zerop exit-code) stderr))
             (ok (equal before (directory-contents (merge-pathnames ".qlot/" project) :binary t))))
           (qlot/secure-downloader:with-secure-installer ()
             (dolist (args '(("outdated") ("outdated" "tool" "unused-path")))
               (multiple-value-bind (status output) (apply #'run-cli project args)
                 (ok (null status) output)
                 (ng (search "tool" output))
                 (ng (search "unused-path" output)))))
           (multiple-value-bind (stdout stderr exit-code)
               (run-exec-subprocess project '("sh" "-c" "echo ready"))
             (ok (zerop exit-code) stderr)
             (ok (search "ready" stdout))
             (ng (search "different from specified versions" stderr)))
           (dolist (name '("bridge" "quicklisp"))
             (let* ((relative (format nil ".qlot/dists/~A/distinfo.txt" name))
                    (file (merge-pathnames relative project))
                    (original (uiop:read-file-string file)))
               (unwind-protect
                    (progn
                      (apply #'put-file project relative
                             (loop for line in (uiop:read-file-lines file)
                                   collect (if (qlot/utils:starts-with "version: " line)
                                               "version: changed"
                                               line)))
                      (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
                        (ok (eql status 1) output)
                        (ok (search name output))
                        (ok (search "qlot2 install --no-dev" output)))
                      (multiple-value-bind (stdout stderr exit-code)
                          (run-exec-subprocess project '("sh" "-c" "echo ready"))
                        (ok (zerop exit-code) stderr)
                        (ok (search "ready" stdout))
                        (ok (search "different from specified versions" stderr))
                        (ok (search "qlot2 install --no-dev" stderr)))
                      (when (equal name "bridge")
                        (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"needed-path\" \"ordinary\"))"
                                  "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")
                        (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
                          (ok (null status) output))
                        (put-file project "app.asd" "(defsystem \"app\" :depends-on (\"bridge\" \"needed-path\" \"ordinary\"))"
                                  "(defsystem \"app/tests\" :depends-on (\"test-helper\"))")))
                 (with-open-file (out file :direction :output :if-exists :supersede)
                   (write-string original out)))))
           (put-file project "new.asd" "(defsystem \"new\" :depends-on (\"tool\"))")
           (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
             (ok (eql status 1) output)
             (ok (search "tool" output))
             (ok (search "qlot2 install --no-dev" output)))
           (put-file project "new.asd" "(defsystem \"new\" :depends-on (\"unused-path\"))")
           (multiple-value-bind (status output) (run-cli project "check" "--no-dev")
             (ok (eql status 1) output)
             (ok (search " * unused-path" output))
             (ng (search " * needed-path" output))
             (ng (search " * override" output)))
           (delete-file (merge-pathnames "new.asd" project))
           (multiple-value-bind (status output) (run-cli full "install")
             (ok (null status) output))
           (ok (equal (lock full) (lock project)))
           (ok (null (run-cli full "check" "--no-dev")))
           (let ((before (lock project)))
             (multiple-value-bind (status output) (run-cli project "install" "--no-deps")
               (ok (null status) output))
             (ok (equal before (lock project)))
             (ok (null (run-cli project "check")))
             (dolist (name omitted) (ok (installed-p project name) name))
             (ok (search "unused-path" (registry project)))
             (ng (qlot/utils/qlot:omitted-development-entries (merge-pathnames ".qlot/" project)))
             (let ((tool-dist (merge-pathnames ".qlot/dists/tool/" project))
                   (target (merge-pathnames "tool-dist/" tmp))
                   (script (merge-pathnames #+unix ".qlot/bin/unused" #-unix ".qlot/bin/unused.ros" project))
                   (script-target (put-file tmp "script-target" "mine")))
               #-win32
               (progn
                 (rename-file tool-dist target)
                 (create-symlink (namestring target) (namestring tool-dist))
                 (delete-file script)
                 (create-symlink (namestring script-target) (namestring script)))
               (multiple-value-bind (status output) (run-cli project "install" "--no-deps" "--no-dev")
                 (ok (null status) output))
               #-win32
               (progn
                 (ng (symlink-p tool-dist))
                 (ok (uiop:file-exists-p (merge-pathnames "distinfo.txt" target)))
                 (ng (symlink-p script))
                 (ok (equal (uiop:read-file-lines script-target) '("mine"))))
               (ng (probe-file script))
               (ok (search "dists/renamed/" (uiop:read-file-string (merge-pathnames #+unix ".qlot/bin/shared" #-unix ".qlot/bin/shared.ros" project))))
               (dolist (name omitted) (ng (installed-p project name) name)))
             (ok (equal before (lock project)))
             (ok (uiop:file-exists-p (merge-pathnames "unused-path/unused-path.asd" tmp)))
             (multiple-value-bind (status output) (run-cli project "bundle")
               (ok (null status) output))
             (ng (uiop:directory-exists-p (merge-pathnames ".bundle-libs/local-projects/unused-path/" project)))
             (ng (uiop:directory-exists-p (merge-pathnames ".bundle-libs/software/needed-path-1/" project)))
             (ng (search "unused-leaf" (uiop:read-file-string (merge-pathnames ".bundle-libs/system-index.txt" project))))
             (let ((qlhome (merge-pathnames ".qlot/" project)))
               (put-file project "bad.asd" "(defsystem")
               (let ((contents (directory-contents qlhome :binary t)))
                 (multiple-value-bind (status output) (run-cli project "install" "--no-dev" "--no-deps")
                   (ok (eql status -1) output)
                   (ok (search "bad.asd" output))
                   (ok (search "--no-dev" output)))
                 (ok (equal contents (directory-contents qlhome :binary t)))
                 (ok (equal before (lock project)))))
             (delete-file (merge-pathnames "bad.asd" project))
             (ok (null (run-cli project "install" "--no-deps")))
             (let ((qlot:*project-root* project)
                   (*features* (remove :qlot.project *features*)))
               (qlot:install :no-dev t :no-deps t))
             (dolist (name omitted) (ng (installed-p project name) name))
             (dolist (name needed) (ok (installed-p project name) name))
             (multiple-value-bind (status output) (run-cli project "update" "--no-deps")
               (ok (null status) output))
             (dolist (name omitted) (ok (installed-p project name) name))
             (ng (qlot/utils/qlot:omitted-development-entries (merge-pathnames ".qlot/" project))))))))))

#-win32
(deftest bundle-removes-omitted-local-project-links
  (with-tmp-directory (tmp)
    (let* ((project (merge-pathnames "project/" tmp))
           (tool (put-file tmp "tool/tool.asd" "(defsystem \"tool\")"))
           (link (merge-pathnames ".bundle-libs/local-projects/tool" project)))
      (put-file project "app.asd" "(defsystem \"app\")")
      (put-file project "qlfile" "(:qlot \"2.0\")"
                "(:dev-dependencies (\"tool\" :path \"../tool/\"))")
      (call-with-no-dev-dist
       (merge-pathnames "dist/" tmp)
       (lambda ()
         (ok (null (run-cli project "install" "--no-deps")))
         (ok (null (run-cli project "bundle")))
         (ok (symlink-p link))
         (ok (null (run-cli project "install" "--no-dev" "--no-deps")))
         (dotimes (i 2)
           (ok (null (run-cli project "bundle")))
           (ng (symlink-p link))
           (ok (uiop:file-exists-p tool)))
         (ok (null (run-cli project "install" "--no-deps")))
         (ok (null (run-cli project "bundle")))
         (ok (symlink-p link)))))))

(deftest install-no-dev-reads-asd-before-creating-installation
  (with-tmp-directory (root)
    (put-file root "qlfile" "(:qlot \"2.0\")")
    (put-file root "invalid.asd" "(defsystem")
    (multiple-value-bind (status output) (run-cli root "install" "--no-dev" "--no-deps")
      (ok (eql status -1) output)
      (ok (search "invalid.asd" output))
      (ok (search "--no-dev" output)))
    (ng (probe-file (merge-pathnames ".qlot/" root)))
    (ng (probe-file (merge-pathnames "qlfile.lock" root)))))

(deftest install-no-dev-line-qlfile
  (with-tmp-directory (root)
    (install-empty-quicklisp-dist root)
    (put-file root "qlfile" "local tool ./tool/")
    (put-file root "tool/tool.asd" "(defsystem \"tool\")")
    (let ((qlot/utils/ql::*quicklisp-distinfo* *offline-quicklisp*))
      (multiple-value-bind (status output) (run-cli root "install" "--no-dev" "--no-deps")
        (ok (null status) output))
      (ok (search "tool" (uiop:read-file-string (merge-pathnames ".qlot/source-registry.conf" root))))
      (ng (qlot/utils/qlot:omitted-development-entries (merge-pathnames ".qlot/" root))))))
