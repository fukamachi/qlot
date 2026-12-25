(defpackage #:qlot-tests/add
  (:use #:cl #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/add
                #:add-project)
  (:import-from #:qlot/init
                #:init-project)
  (:import-from #:qlot/utils/qlot
                #:dump-qlfile-lock)
  (:import-from #:qlot/cli)
  (:import-from #:qlot/http)
  (:import-from #:qlot/source)
  (:import-from #:qlot/cache))
(in-package #:qlot-tests/add)

(defmacro with-failing-function ((name) &body body)
  "Run BODY with the function NAME replaced by one that signals an error."
  (let ((original (gensym "ORIGINAL")))
    `(let ((,original (fdefinition ',name)))
       (unwind-protect
            (progn
              (setf (fdefinition ',name)
                    (lambda (&rest args)
                      (declare (ignore args))
                      (error "Failure injected by the test")))
              ,@body)
         (setf (fdefinition ',name) ,original)))))

(defun write-file (file content)
  (with-open-file (out file :direction :output)
    (write-string content out)))

(defun read-bytes (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defun file-names (directory)
  (sort (mapcar #'file-namestring (uiop:directory-files directory)) #'string<))

(defun run-add (directory)
  (uiop:with-current-directory (directory)
    (let ((*default-pathname-defaults* directory))
      (qlot/cli::qlot-command-add '("--no-install" "dist" "https://example.invalid/dist.txt")))))

(defun run-init (directory)
  (init-project directory :dist "https://example.invalid/dist.txt"))

;; No line ending at the end and a CRLF, to catch a rewrite of the old content.
(defvar *qlfile-content*
  (format nil "; comment~C~%(:qlot \"2.0\")~%(:overrides~%  (\"alexandria\"))~%(:dists~%  (:quicklisp))" #\Return))

(deftest failed-fetch-keeps-qlfile
  (dolist (run (list #'run-add #'run-init))
    (with-tmp-directory (tmp)
      (let ((qlfile (merge-pathnames "qlfile" tmp)))
        (write-file qlfile *qlfile-content*)
        (let ((before (read-bytes qlfile)))
          (with-failing-function (qlot/http:fetch)
            (ok (signals (funcall run tmp)))
            (ok (signals (funcall run tmp))))
          (ok (equalp (read-bytes qlfile) before))
          (ok (equal (file-names tmp) '("qlfile"))))))))

(deftest failed-fetch-creates-no-qlfile
  (dolist (run (list #'run-add #'run-init))
    (with-tmp-directory (tmp)
      (with-failing-function (qlot/http:fetch)
        (ok (signals (funcall run tmp))))
      (ok (null (file-names tmp))))))

(deftest written-header-has-the-comment
  (dolist (run (list (lambda (dir) (init-project dir))
                     (lambda (dir) (add-project '("ql" "a") (merge-pathnames "qlfile" dir)))))
    (dolist (before (list nil ""))
      (with-tmp-directory (tmp)
        (let ((qlfile (merge-pathnames "qlfile" tmp)))
          (when before
            (write-file qlfile before))
          ;; init keeps a qlfile which is there.
          (funcall run tmp)
          (unless (equal (uiop:read-file-string qlfile) "")
            (ok (equal (first (uiop:read-file-lines qlfile))
                       "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer"))))))))

(deftest failed-freeze-keeps-qlfile-lock
  (with-tmp-directory (tmp)
    (let ((lock (merge-pathnames "qlfile.lock" tmp)))
      (write-file lock *qlfile-content*)
      (let ((before (read-bytes lock)))
        (with-failing-function (qlot/source:freeze-source)
          (ok (signals (dump-qlfile-lock lock (list :source)))))
        (ok (equalp (read-bytes lock) before))
        (ok (equal (file-names tmp) '("qlfile.lock")))))))

#-win32
(deftest add-keeps-symbolic-link
  (with-tmp-directory (tmp)
    (let ((link (merge-pathnames "qlfile" tmp))
          (target (merge-pathnames "shared/deps" tmp)))
      (ensure-directories-exist target)
      (write-file target (format nil "(:qlot \"2.0\")~%(:overrides~%  (\"alexandria\"))~%"))
      (uiop:run-program (list "ln" "-s" "shared/deps" (uiop:native-namestring link)))
      (add-project '("ql" "split-sequence") link)
      (ok (qlot/cache:symlink-p link))
      (ok (equal (uiop:read-file-lines target)
                 '("(:qlot \"2.0\")" "(:overrides" "  (\"alexandria\")" "  (\"split-sequence\"))")))
      (ok (equal (file-names (merge-pathnames "shared/" tmp)) '("deps"))))))
