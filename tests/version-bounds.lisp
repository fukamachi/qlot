(defpackage #:qlot-tests/version-bounds
  (:use #:cl #:rove)
  (:import-from #:qlot/install
                #:install-qlfile
                #:update-qlfile)
  (:import-from #:qlot/cache)
  (:import-from #:qlot/logger)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/version-bounds)

(defun write-file (root path &rest lines)
  (let ((file (merge-pathnames path root)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (format out "~{~A~%~}" lines))))

(defun git (directory &rest args)
  (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                           "-c" "user.name=test" "-c" "user.email=test@example.invalid"
                           "-c" "commit.gpgsign=false"
                           args)))

(defun make-repository (root name &rest files)
  "Make a git repository NAME under ROOT from FILES, a list of (path . lines)."
  (let ((directory (merge-pathnames (format nil "repos/~A/" name) root)))
    (loop for (path . lines) in files
          do (apply #'write-file directory path lines))
    (git directory "init" "-q")
    (git directory "add" ".")
    (git directory "commit" "-q" "-m" "init")
    (format nil "git ~A file://~A" name (uiop:native-namestring directory))))

(defun simple-repository (root name &optional (options ""))
  (make-repository root name
                   (list (format nil "~A.asd" name)
                         (format nil "(defsystem ~S ~A)" name options))))

(defun make-project (root)
  "Write a project with dist and local dependencies, and return its qlfile."
  (let ((project (merge-pathnames "project/" root)))
    (write-file
     project "qlfile"
     (simple-repository root "old" ":version \"1.0\"")
     (simple-repository root "ten" ":version \"1.10\"")
     (simple-repository root "exact" ":version \"1.2\"")
     (simple-repository root "noversion")
     (simple-repository root "computed" ":version (:read-file-form \"version.sexp\")")
     (simple-repository root "featured" ":version \"1.0\"")
     (simple-repository root "absent" ":version \"1.0\"")
     (simple-repository root "unused" ":version \"1.0\"")
     ;; Also provided by the local source "shadowed"
     (make-repository root "upstream"
                      (quote ("shadowed.asd" "(defsystem \"shadowed\" :version \"1.0\")"))
                      (quote ("outer.asd" "(defsystem \"outer\" :version \"1.0\")")))
     (simple-repository root "mine" ":version \"1.0\"")
     (simple-repository root "asdf" ":version \"1.0\"")
     (simple-repository root "uiop" ":version \"1.0\"")
     (simple-repository root "sb-fake" ":version \"1.0\"")
     (make-repository root "broken"
                      '("broken.asd" "(defsystem \"broken\" :version \"1.0\")" "(no-such-package:form)"))
     ;; Named "quicklisp" so that qlot doesn't add the real one
     (make-repository
      root "quicklisp"
      '("middle.asd"
        "(defsystem \"middle\" :depends-on ((:version \"old\" \"1.3\")))"
        ;; Not in the dependency list
        "(defsystem \"middle/test\" :depends-on ((:version \"unused\" \"9.0\")))"))
     "local shadowed vendor/shadowed"
     "local outer ../outer")
    ;; Outside the project
    (write-file root "outer/outer.asd"
                "(defsystem \"outer\" :version \"1.0\""
                "  :depends-on ((:version \"old\" \"9.2\")))")
    (write-file project "vendor/shadowed/shadowed.asd"
                "(defsystem \"shadowed\" :version \"1.0\""
                "  :depends-on ((:version \"unused\" \"9.1\")))")
    (write-file project "mine.asd" "(defsystem \"mine\" :version \"1.0\")")
    (write-file
     project "app.asd"
     "(defsystem \"app\""
     "  :depends-on (\"middle\""
     "               (:version \"old\" \"1.2\")"
     "               (:version \"old\" \"1.2\")"
     "               (:version \"ten\" \"1.2\")"
     "               (:version \"exact\" \"1.2\")"
     "               (:version \"noversion\" \"1.2\")"
     "               (:version \"computed\" \"1.2\")"
     "               (:version \"broken\" \"1.2\")"
     "               (:feature :common-lisp (:version \"featured\" \"1.2\"))"
     "               (:feature :no-such-feature (:version \"absent\" \"1.2\"))"
     "               (:version \"shadowed\" \"1.2\")"
     "               (:version \"outer\" \"1.2\")"
     "               (:version \"mine\" \"1.2\")"
     "               (:version \"asdf\" \"999\")"
     "               (:version \"uiop\" \"999\")"
     "               (:version \"sb-fake\" \"999\")))")
    (merge-pathnames "qlfile" project)))

(defun call-capturing-output (function)
  (let* ((stream (make-string-output-stream))
         (qlot/logger:*logger-message-stream* stream))
    (funcall function)
    (get-output-stream-string stream)))

(defun warnings (output)
  (with-input-from-string (in output)
    (sort (loop for line = (read-line in nil)
                while line
                when (search "requires version" line)
                  collect line)
          #'string<)))

(defparameter *expected-warnings*
  '("Warning: \"app\" requires version 1.2 of \"featured\" or later, but 1.0 is installed."
    "Warning: \"app\" requires version 1.2 of \"old\" or later, but 1.0 is installed."
    "Warning: \"middle\" requires version 1.3 of \"old\" or later, but 1.0 is installed."))

(deftest warn-unmet-version-bounds
  (with-tmp-directory (root)
    (let ((qlfile (make-project root))
          (qlot/logger:*terminal* nil)
          ;; Keep the user's cache out of the test
          (qlot/cache:*cache-enabled* nil))
      (dolist (command (list #'install-qlfile #'update-qlfile))
        (let ((output (call-capturing-output (lambda () (funcall command qlfile)))))
          (ok (search "Successfully installed." output))
          (ok (equal (warnings output) *expected-warnings*)))))))
