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
                #:newer-qlot-required
                #:newer-qlot-required-version)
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
  (format nil ";; Written by Qlot 2.0~%~%(:qlot \"2.0\") ; the format~%~%(github \"fukamachi/mito\")~%"))

(defun call-with-project (function)
  "Call FUNCTION with a project of a newer Qlot, and check that it changes no file."
  (with-tmp-directory (tmp)
    (write-file (merge-pathnames "qlfile" tmp) *newer-qlfile*)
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
  "Run `qlot ARGV...` and return its output and exit status, without ending this process."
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
    (testing (format nil "qlot ~{~A~^ ~}" argv)
      (call-with-project
       (lambda (tmp)
         (declare (ignore tmp))
         (multiple-value-bind (output status)
             (apply #'run-qlot argv)
           (ok (not (eql status 0)) output)
           (ok (search "This project needs Qlot 2.0 or newer. Its command is qlot2." output)
               output)))))))

(defun signalled (function)
  (handler-case (progn (funcall function) nil)
    (error (e) e)))

(deftest functions-signal-newer-qlot-required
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
                  (ok (typep condition 'newer-qlot-required) (princ-to-string condition))
                  (ok (and (typep condition 'newer-qlot-required)
                           (equal (newer-qlot-required-version condition) "2.0")))))))))

(defun parse-condition (content)
  (with-tmp-directory (tmp)
    (let ((qlfile (merge-pathnames "qlfile" tmp)))
      (write-file qlfile content)
      (signalled (lambda () (parse-qlfile qlfile))))))

(deftest version-is-read-from-the-form
  (loop for (content version)
          in `(("(:qlot \"2.0\")" "2.0")
               ("#| header |#(:QLOT \"2.1\")" "2.1")
               (,(format nil "( ; comment~%  :qlot~%  \"2.0\")") "2.0")
               ("(:qlot\"2.0\") #| comment |#" "2.0"))
        do (let ((condition (parse-condition content)))
             (ok (and (typep condition 'newer-qlot-required)
                      (equal (newer-qlot-required-version condition) version)
                      (search (format nil "Qlot ~A or newer. Its command is qlot2." version)
                              (princ-to-string condition)))
                 (format nil "~S: ~A" content condition)))))

(deftest newer-qlfile-without-version
  (dolist (content '("(" "(:qlot)" "(:qlot 2.0)" "(:qlot \"\")" "(:qlot \"2.0"
                     "(:qlot-foo \"2.0\")" "(:qlot-version \"2.0\")" "(:qlot#x \"2.0\")"
                     "(qlot \"2.0\")" "(dist \"x\")" "(:qlot #.(error \"run\"))"
                     "#.(error \"run\") (:qlot \"2.0\")" "((:qlot \"2.0\"))"))
    (let ((condition (parse-condition content)))
      (if (char= (char content 0) #\#)
          ;; '#' starts a comment in the current format
          (ok (null condition) content)
          (ok (and (typep condition 'newer-qlot-required)
                   (null (newer-qlot-required-version condition))
                   (search "needs a newer Qlot." (princ-to-string condition))
                   (not (search "qlot2" (princ-to-string condition))))
              (format nil "~S: ~A" content condition))))))

(deftest current-format-is-unchanged
  (ok (null (parse-condition "")))
  (ok (null (parse-condition (format nil "# (comment)~%; (comment)~%ql alexandria~%"))))
  (ok (null (parse-condition (format nil "#| comment~%ql alexandria~%"))))
  (ok (search "Unknown source" (princ-to-string (parse-condition "foo (bar)")))))
