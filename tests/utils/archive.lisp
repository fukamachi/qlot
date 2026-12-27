(defpackage #:qlot-tests/utils/archive
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/archive
                #:extract-tarball)
  (:import-from #:qlot/distify/git
                #:distify-git)
  (:import-from #:qlot/distify/github
                #:distify-github)
  (:import-from #:qlot/distify/http
                #:distify-http)
  (:import-from #:qlot/source
                #:make-source)
  (:import-from #:qlot/errors
                #:qlot-error)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot-tests/cli
                #:run-cli #:install-empty-quicklisp-dist #:call-with-environment
                #:*offline-quicklisp*)
  (:import-from #:qlot/utils/ql
                #:with-quicklisp-home)
  (:import-from #:qlot/http)
  (:import-from #:qlot/utils/shell)
  (:import-from #:qlot-tests/archive-cases
                #:tar-entry #:write-tarball #:read-cases #:write-case #:case-name))
(in-package #:qlot-tests/utils/archive)

(defun native-path (directory name)
  (concatenate 'string (uiop:native-namestring directory) name))

(defun call-with-home (home function)
  (let ((original (uiop:getenv "HOME")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "HOME") (uiop:native-namestring home))
           (funcall function))
      (setf (uiop:getenv "HOME") (or original "")))))

;; Windows writes a backslash between directories.
(defun relative-name (path root)
  (let ((name (uiop:native-namestring (uiop:enough-pathname path root))))
    (if (uiop:os-windows-p)
        (substitute #\/ #\\ name)
        name)))

(defun root-contents (root)
  (sort (mapcar (lambda (path)
                  (relative-name path root))
                (append (uiop:directory-files root)
                        (uiop:subdirectories root)))
        #'string<))

(defun file-content (directory name)
  (let ((path (uiop:parse-native-namestring (native-path directory name))))
    (and (uiop:file-exists-p path)
         (uiop:read-file-string path))))

(defun client-extraction-error (root tarball &optional force-windows)
  (let ((client (asdf:system-relative-pathname :qlot "quicklisp-client/quicklisp/"))
         (tar (merge-pathnames "test.tar" root))
         (dest (merge-pathnames "dest/" root)))
    (ensure-directories-exist dest)
    (qlot/utils/shell:run-lisp
     `((defpackage #:ql-minitar (:use #:cl))
       (defpackage #:ql-gunzipper (:use #:cl))
       (load ,(merge-pathnames "minitar.lisp" client))
       (load ,(merge-pathnames "deflate.lisp" client))
       (uiop:symbol-call :ql-gunzipper :gunzip ,tarball ,tar)
       (format t "~A" (handler-case
                           (progv (when ,force-windows (list (intern "*WINDOWS-TAR-NAMES-P*" :ql-minitar)))
                                  (list t)
                             (uiop:symbol-call :ql-minitar :unpack-tarball ,tar :directory ,dest) "")
                         (file-error (cl-user::e)
                           (format nil "~A ~A" cl-user::e (file-error-pathname cl-user::e)))
                         (error (cl-user::e) (princ-to-string cl-user::e)))))
     :output :string)))

(defun payload-below-p (directory)
  (or (some (lambda (file) (equal (uiop:read-file-string file) "payload"))
            (uiop:directory-files directory))
      (some #'payload-below-p (uiop:subdirectories directory))))

(defun check-result (entry root dest client expected message)
  (ok (equal (root-contents root)
             (if client '("dest/" "test.tar" "test.tar.gz") '("dest/" "test.tar.gz"))))
  (ok (equal (file-content dest "before") "before"))
  (cond
    ((eq expected :refused)
     (ok (plusp (length message)))
     (ok (search (case-name entry root client) message))
     (when (or (not client) (uiop:string-prefix-p "windows-" (first entry)))
       (ok (equal (root-contents dest) '("before")))))
    ;; The Lisp itself fails on the name, and its message may not include it.
    ((eq expected :failed)
     (ok (plusp (length message)))
     (ok (equal (root-contents dest) '("before"))))
    ((eq expected :contained)
     (ok (or (plusp (length message)) (payload-below-p dest))))
    (t
     (ok (string= message ""))
     (ok (equal (file-content dest "after") "after"))
     (cond
       ((eq expected :skipped)
        (ok (equal (root-contents dest) '("after" "before"))))
       ((or (string= expected "") (uiop:string-suffix-p expected "/"))
        (ok (uiop:directory-exists-p
             (uiop:parse-native-namestring (native-path dest expected) :ensure-directory t))))
       (t (ok (equal (file-content dest expected) "payload")))))))

(defun named-home-exists-p (name)
  (and (uiop:string-prefix-p "~outside/" name)
       (handler-case (uiop:native-namestring (pathname name))
         (file-error () nil))))

(defun check-case (entry client &optional force-windows)
  (destructuring-bind (id name carrier type qlot minitar &optional prefix) entry
    (declare (ignore type prefix))
    (unless (or (named-home-exists-p name)
                (and (uiop:os-windows-p)
                     (find-if (lambda (c) (find c "*?")) name)))
      (with-tmp-directory (root)
        (let ((dest (merge-pathnames "dest/" root))
              (tarball (merge-pathnames "test.tar.gz" root))
              (expected (if client minitar qlot)))
          (when (consp expected)
            (setf expected (getf expected (if (or force-windows (uiop:os-windows-p)) :windows :unix))))
          (unless (and (eq carrier :header)
                       (uiop:string-prefix-p "{root}" name)
                       (< 100 (length (case-name entry root client))))
            (testing (format nil "~A (~A~A)" id (if client "client" "qlot")
                             (if force-windows ", Windows name rules" ""))
              (write-case tarball entry root)
              (let ((message (call-with-home root
                                              (lambda ()
                                                (if client
                                                    (client-extraction-error root tarball force-windows)
                                                    (handler-case
                                                        (let ((qlot/utils/archive::*windows-tar-names-p*
                                                                (or force-windows
                                                                    qlot/utils/archive::*windows-tar-names-p*)))
                                                          (extract-tarball tarball dest) "")
                                                      (qlot-error (e) (princ-to-string e))))))))
                (check-result entry root dest client expected message)))))))))

(deftest shared-entry-tests
  (dolist (entry (read-cases (asdf:system-relative-pathname :qlot "tests/archive-cases.sexp")))
    (check-case entry nil)
    (check-case entry t)
    (when (and (not (uiop:os-windows-p))
               (uiop:string-prefix-p "windows-" (first entry)))
      (check-case entry nil t)
      (check-case entry t t))))

(deftest client-windows-features
  (let ((minitar (asdf:system-relative-pathname :qlot "quicklisp-client/quicklisp/minitar.lisp")))
    (dolist (feature '(nil :win32 :windows :mswindows))
      (testing (format nil "Client loaded with Windows feature ~S" feature)
        (ok (string= (if feature "refused" "accepted")
                     (qlot/utils/shell:run-lisp
                      `((defpackage #:ql-minitar (:use #:cl))
                        (let ((*features* (append (when ',feature (list ',feature))
                                                  (set-difference *features* '(:win32 :windows :mswindows)))))
                          (load ,minitar))
                        (format t "~A" (if (uiop:symbol-call :ql-minitar :safe-tar-path-p "pkg/nul.txt")
                                           "accepted" "refused")))
                      :output :string)))))))

(deftest extracted-path-tests
  (loop for (entries expected)
          in `(((,(tar-entry :directory "pkg/") ,(tar-entry :file "pkg/a")) "pkg/")
               ((,(tar-entry :directory "./pkg/")) "pkg/")
               ((,(tar-entry :directory "./") ,(tar-entry :file "./a")) ""))
        do (with-tmp-directory (root)
             (let* ((dest (merge-pathnames "dest/" root))
                    (path (extract-tarball
                           (write-tarball (merge-pathnames "test.tar.gz" root) entries)
                           dest))
                    (name (relative-name path dest)))
               (ok (equal name expected))))))

(defun call-with-fetch (function thunk)
  (let ((original (symbol-function 'qlot/http:fetch)))
    (unwind-protect
         (progn
           (setf (symbol-function 'qlot/http:fetch) function)
           (funcall thunk))
      (setf (symbol-function 'qlot/http:fetch) original))))

(defun write-refused-tarball (file)
  (write-tarball file (list (tar-entry :directory "pkg/")
                            (tar-entry :file "pkg/../../outside"))))

(defun distify-error (function source destination)
  "The message of the qlot-error from distifying SOURCE, or an empty string."
  (with-tmp-directory (tmp-root)
    ;; The archive is extracted below TMP-ROOT, so that a wrong entry stays in it.
    (let ((uiop:*temporary-directory* tmp-root))
      (call-with-fetch (lambda (url file &rest args)
                         (declare (ignore url args))
                         (write-refused-tarball file))
                       (lambda ()
                         (handler-case (progn (funcall function source destination) "")
                           (qlot-error (e) (princ-to-string e))))))))

(defun git (directory &rest args)
  (string-right-trim '(#\Newline #\Return)
                     (uiop:run-program
                      (list* "git" "-C" (uiop:native-namestring directory)
                             "-c" "user.name=test" "-c" "user.email=test@example.com"
                             "-c" "commit.gpgsign=false"
                             args)
                      :output :string :error-output :output)))

(deftest refused-entry-of-source-tests
  (flet ((ok-message (message source-name)
           (ok (search source-name message))
           (ok (search "pkg/../../outside" message))))
    (testing "http"
      (with-tmp-directory (destination)
        (ok-message (distify-error #'distify-http
                                   (make-source :http "http-project" "https://example.com/a.tar.gz")
                                   destination)
                    "http-project")))
    (testing "github"
      (with-tmp-directory (destination)
        (ok-message (distify-error #'distify-github
                                   (make-source :github "test-owner/github-project" :ref "test-ref")
                                   destination)
                    "github-project")))
    (testing "git"
      (with-tmp-directory (root)
        (let ((repository (merge-pathnames "repository/" root))
              (destination (merge-pathnames "dist/" root)))
          (ensure-directories-exist repository)
          (ensure-directories-exist destination)
          (git repository "init" "--quiet")
          (git repository "commit" "--quiet" "--allow-empty" "-m" "test")
          (let ((ref (git repository "rev-parse" "HEAD")))
            ;; The archive of an earlier run, whose metadata files are missing
            (write-refused-tarball
             (merge-pathnames (format nil "git-project/git-~A/archive.tar.gz" ref) destination))
            (ok-message (distify-error #'distify-git
                                       (make-source :git "git-project"
                                                    (uiop:native-namestring repository)
                                                    :ref ref)
                                       destination)
                        "git-project")))))))

(deftest http-archive-layout
  (dolist (layout '(:implicit :explicit :flat :flat-dot :flat-subdir :empty))
    (testing (format nil "HTTP archive layout ~A" layout)
      (with-tmp-directory (root)
        (install-empty-quicklisp-dist root)
        (let* ((home (merge-pathnames ".qlot/" root))
               (library (merge-pathnames "dists/mylib/software/mylib-1.0/" home))
               (prefix (if (member layout '(:flat :flat-dot :flat-subdir)) "" "mylib-1.0/"))
               (entries (append
                         (case layout
                           (:explicit (list (tar-entry :directory prefix)))
                           (:flat-dot (list (tar-entry :directory "./")))
                           (:flat-subdir (list (tar-entry :directory "src/")))
                           (otherwise nil))
                         (unless (eq layout :empty)
                           (list (tar-entry :file (concatenate 'string prefix "mylib.asd")
                                            :content "(asdf:defsystem \"mylib\" :components ((:file \"src/a\")))")
                                 (tar-entry :file (concatenate 'string prefix "src/a.lisp")
                                            :content "(in-package :cl-user)"))))))
          (with-open-file (out (merge-pathnames "qlfile" root) :direction :output)
            (format out "(:qlot \"2.0\")~%(:dists (:dist \"quicklisp\" ~S))~%(:overrides (\"mylib\" :http \"https://example.invalid/mylib.tgz\"))~%"
                    *offline-quicklisp*))
          (call-with-environment
           (list (cons "QLOT_NO_CACHE" "1"))
           (lambda ()
             (call-with-fetch
              (lambda (url file &rest args)
                (declare (ignore args))
                (assert (string= url "https://example.invalid/mylib.tgz"))
                (write-tarball file entries))
              (lambda ()
                (multiple-value-bind (status output)
                    (run-cli root "install" "--no-deps" "--jobs" "1")
                  (cond
                    ((member layout '(:implicit :explicit))
                     (ok (null status) output)
                     (ok (file-content library "mylib.asd"))
                     (ok (file-content library "src/a.lisp"))
                     (with-quicklisp-home home
                       (ok (uiop:symbol-call :ql-dist :find-system "mylib"))))
                    ((eq layout :empty)
                     (ok (null status) output))
                    (t
                     (ok (eql status -1) output)
                     (ok (some (lambda (line)
                                 (and (search "qlot2:" line)
                                      (search "mylib" line)))
                               (uiop:split-string output :separator '(#\Newline))))
                     (ng (search "Unexpected error" output))
                     (ng (uiop:directory-exists-p (merge-pathnames "dists/mylib/" home)))))))))))))))
