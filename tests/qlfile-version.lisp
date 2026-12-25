(defpackage #:qlot-tests/qlfile-version
  (:use #:cl #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/cli
                #:qlot-command)
  (:import-from #:qlot/install
                #:install-project
                #:update-project)
  (:import-from #:qlot/add
                #:add-project
                #:remove-project)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed)
  (:import-from #:qlot/parser
                #:parse-qlfile))
(in-package #:qlot-tests/qlfile-version)

(defun write-file (file content)
  (ensure-directories-exist file)
  (with-open-file (out file :direction :output :if-exists :supersede)
    (write-string content out)))

(defun snapshot (directory)
  "Return every file under DIRECTORY with its content."
  (append (loop for file in (uiop:directory-files directory)
                collect (cons (namestring file) (uiop:read-file-string file)))
          (loop for subdirectory in (uiop:subdirectories directory)
                collect (namestring subdirectory)
                append (snapshot subdirectory))))

(defvar *newer-qlfile*
  (format nil ";; Written by Qlot 2.1~%~%(:qlot \"2.1\") ; the format~%~%(:overrides (\"mito\" :github \"fukamachi/mito\"))~%"))

(defun call-with-project (function &optional (content *newer-qlfile*))
  "Call FUNCTION with a project of a newer Qlot, and check that it changes no file."
  (with-tmp-directory (tmp)
    (write-file (merge-pathnames "qlfile" tmp) content)
    (write-file (merge-pathnames "qlfile.lock" tmp) "lock content")
    ;; What the commands require before they read the qlfile
    (write-file (merge-pathnames ".qlot/setup.lisp" tmp) "")
    (let ((before (snapshot tmp)))
      (uiop:with-current-directory (tmp)
        (let ((*default-pathname-defaults* tmp))
          (funcall function tmp)))
      (ok (equal (snapshot tmp) before)
          "no file is changed"))))

(defun run-qlot (&rest argv)
  "Run `qlot2 ARGV...` and return its output and exit status, without ending this process."
  (let ((quit (fdefinition 'uiop:quit))
        (status 0))
    (unwind-protect
         (let ((output
                 (with-output-to-string (out)
                   (let ((*standard-output* out)
                         (*error-output* out))
                     (catch 'quit
                       (setf (fdefinition 'uiop:quit)
                             (lambda (&optional (code 0) &rest args)
                               (declare (ignore args))
                               (setf status code)
                               (throw 'quit nil)))
                       (apply #'qlot-command argv))))))
           (values output status))
      (setf (fdefinition 'uiop:quit) quit))))

(deftest commands-stop-on-newer-qlfile
  (dolist (argv '(("install")
                  ("update")
                  ("add" "mito")
                  ("add" "--no-install" "mito")
                  ("remove" "mito")
                  ("remove" "--no-install" "mito")
                  ("init" "--dist" "https://example.invalid/dist.txt")
                  ("check")
                  ("outdated")
                  ("bundle")))
    (testing (format nil "qlot2 ~{~A~^ ~}" argv)
      (loop for (content reason) in
            (list (list *newer-qlfile*
                        "This qlfile is of version 2.1, but this Qlot reads version 2.0.")
                  (list "(:qlot 2.0)" "Invalid header."))
            do (call-with-project
                (lambda (tmp)
                  (declare (ignore tmp))
                  (multiple-value-bind (output status)
                      (apply #'run-qlot argv)
                    (ok (not (eql status 0)) output)
                    (ok (search reason output) output)))
                content)))))

(defun signalled (function)
  (handler-case (progn (funcall function) nil)
    (error (e) e)))

(deftest functions-signal-unsupported-version
  (loop for (name function)
          in (list (list "install-project" (lambda (dir) (install-project dir)))
                   (list "update-project" (lambda (dir) (update-project dir)))
                   (list "add-project"
                         (lambda (dir)
                           (add-project '("ql" "mito") (merge-pathnames "qlfile" dir))))
                   (list "remove-project"
                         (lambda (dir)
                           (remove-project '("mito") (merge-pathnames "qlfile" dir)))))
        do (testing name
             (call-with-project
              (lambda (tmp)
                (let ((condition (signalled (lambda () (funcall function tmp)))))
                  (ok (typep condition 'qlfile-parse-failed) (princ-to-string condition))
                  (ok (and (typep condition 'qlfile-parse-failed)
                           (search "This qlfile is of version 2.1" (princ-to-string condition))))))))))

(defun parse-condition (content)
  (with-tmp-directory (tmp)
    (let ((qlfile (merge-pathnames "qlfile" tmp)))
      (write-file qlfile content)
      (signalled (lambda () (parse-qlfile qlfile))))))

(deftest version-is-read-from-the-form
  (loop for content in '("(:qlot \"2.0\")"
                         "(:qlot\"2.0\") #| comment |#")
        do (ok (null (parse-condition content)) content))
  (dolist (content (list "#| header |#(:QLOT \"2.1\")"
                         (format nil "( ; comment~% :qlot~% \"2.1\")")))
    (let ((condition (parse-condition content)))
      (ok (typep condition 'qlfile-parse-failed))
      (ok (search "This qlfile is of version 2.1" (princ-to-string condition))))))

(defvar *evaluated* nil)

(deftest newer-qlfile-without-version
  (dolist (content '("(" "(:qlot)" "(:qlot 2.0)" "(:qlot \"\")" "(:qlot \"2.0"
                     "(:qlot-foo \"2.0\")" "(:qlot-version \"2.0\")" "(:qlot#x \"2.0\")"
                     "(qlot \"2.0\")" "(dist \"x\")" "(:qlot #.(cl:setf qlot-tests/qlfile-version::*evaluated* cl:t))"
                     "#.(cl:setf qlot-tests/qlfile-version::*evaluated* cl:t) (:qlot \"2.0\")" "((:qlot \"2.0\"))"))
    (let ((condition (parse-condition content)))
      (ok (typep condition 'qlfile-parse-failed) content)
      (ng *evaluated*))))

(deftest current-format-is-unchanged
  (ok (null (parse-condition "")))
  (ok (null (parse-condition (format nil "# (comment)~%; (comment)~%ql alexandria~%"))))
  (ok (null (parse-condition (format nil "#| comment~%ql alexandria~%"))))
  (ok (search "Unknown source" (princ-to-string (parse-condition "foo (bar)")))))
