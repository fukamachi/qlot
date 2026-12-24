(defpackage #:qlot-tests/archive-md5
  (:use #:cl #:rove)
  (:import-from #:qlot/install)
  (:import-from #:qlot/bundle)
  (:import-from #:qlot/cache)
  (:import-from #:qlot/errors)
  (:import-from #:qlot/http)
  (:import-from #:qlot/utils/shell
                #:run-lisp
                #:with-env-vars)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:ironclad))
(in-package #:qlot-tests/archive-md5)

;;; A dist with one release, "demo", is served from the "www/" directory of a temporary
;;; directory. The served archive has the listed size; whether it has the listed MD5 is up to
;;; the test. Both archives can be unpacked, so only the MD5 tells them apart.

(defvar *root*)
(defvar *archive-fetches*)

(defun under (path) (merge-pathnames path *root*))
(defun qlhome () (under "project/.qlot/"))
(defun cache-directory () (under "cache/"))
(defun local-archive () (under "project/.qlot/dists/quicklisp/archives/demo-1.tgz"))
(defun unpacked-p () (uiop:directory-exists-p (under "project/.qlot/dists/quicklisp/software/demo-1/")))
(defun cached-p () (uiop:subdirectories (under "cache/releases/")))

(defun write-text (path control &rest args)
  (ensure-directories-exist (under path))
  (uiop:with-output-file (out (under path) :if-exists :supersede)
    (apply #'format out control args)))

(defun file-md5 (path)
  (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 (under path))))

(defun serve-archive (kind)
  (uiop:copy-file (under (ecase kind (:good "good.tgz") (:bad "bad.tgz")))
                  (under "www/demo-1.tgz")))

(defun make-archives ()
  (write-text "source/demo-1/demo.asd" "(defsystem \"demo\")~%")
  (uiop:run-program (list "tar" "czf" "good.tgz" "-C" "source" "demo-1") :directory *root*)
  (let ((bytes (with-open-file (in (under "good.tgz") :element-type '(unsigned-byte 8))
                 (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                   (read-sequence bytes in)
                   bytes))))
    ;; A byte of the modification time in the gzip header
    (setf (aref bytes 4) (logxor (aref bytes 4) 1))
    (with-open-file (out (under "bad.tgz") :direction :output :element-type '(unsigned-byte 8))
      (write-sequence bytes out))))

(defun make-dist (&key upcase-md5)
  (make-archives)
  (write-text "www/dist.txt" "name: quicklisp~%version: 1~%~
                              system-index-url: https://example.org/systems.txt~%~
                              release-index-url: https://example.org/releases.txt~%~
                              canonical-distinfo-url: https://example.org/dist.txt~%~
                              distinfo-subscription-url: https://example.org/dist.txt~%")
  (write-text "www/systems.txt" "# project system-file system-name [dependency1..dependencyN]~%demo demo demo~%")
  (write-text "www/releases.txt"
              "# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]~%~
               demo https://example.org/demo-1.tgz ~D ~:[~A~;~:@(~A~)~] 0 demo-1 demo.asd~%"
              (with-open-file (in (under "good.tgz") :element-type '(unsigned-byte 8))
                (file-length in))
              upcase-md5
              (file-md5 "good.tgz")))

(defun make-project (system-options)
  (write-text "project/qlfile" "(:qlot-version \"2.0\")~%(:dists~%  (:dist \"quicklisp\" \"https://example.org/dist.txt\"))~%")
  (write-text "project/app.asd" "(defsystem \"app\" ~A)~%" system-options)
  ;; Child processes load this after Qlot's own local-init files.
  (write-text "project/.qlot/local-init/stub-network.lisp" "
(setf ql-http:*fetch-scheme-functions*
      (list (cons \"https\" (lambda (url file &rest args)
                            (declare (ignore args))
                            (uiop:copy-file (merge-pathnames (subseq url (1+ (position #\\/ url :from-end t)))
                                                             ~S)
                                            file)
                            (values nil (probe-file file))))))~%"
              (under "www/")))

(defun call-with-stubbed-network (function)
  (let ((fetch #'qlot/http:fetch)
        (get #'qlot/http:get))
    (flet ((served (url)
             (merge-pathnames (subseq url (1+ (position #\/ url :from-end t))) (under "www/"))))
      (unwind-protect
           (progn
             (setf (symbol-function 'qlot/http:fetch)
                   (lambda (url file &key &allow-other-keys)
                     (when (uiop:string-suffix-p url ".tgz")
                       (push file *archive-fetches*))
                     (uiop:copy-file (served url) file))
                   (symbol-function 'qlot/http:get)
                   (lambda (url &key &allow-other-keys)
                     (make-string-input-stream (uiop:read-file-string (served url)))))
             ;; The client's own fetch, which `qlot bundle` uses
             (progv (list (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http))
                 (list (list (cons "https" (lambda (url file &rest args)
                                             (declare (ignore args))
                                             (uiop:copy-file (served url) file)
                                             (values nil (probe-file file))))))
               (funcall function)))
        (setf (symbol-function 'qlot/http:fetch) fetch
              (symbol-function 'qlot/http:get) get)))))

(defmacro with-project ((&key (system-options ":depends-on (\"demo\")") upcase-md5 no-cache) &body body)
  `(with-tmp-directory (tmp)
     ;; Not bound, for the threads that install
     (setf *root* tmp
           *archive-fetches* nil)
     (let ((qlot/cache:*cache-directory* (cache-directory))
           (qlot/cache:*cache-enabled* (not ,no-cache)))
       (with-env-vars (("QLOT_CACHE_DIRECTORY" (uiop:native-namestring (cache-directory)))
                       ("QLOT_NO_CACHE" (if ,no-cache "1" "")))
         (make-dist :upcase-md5 ,upcase-md5)
         (make-project ,system-options)
         (call-with-stubbed-network (lambda () ,@body))))))

(defun install (&rest options)
  (apply #'qlot/install:install-project (under "project/") options))

(defun failure (function)
  "The Qlot error FUNCTION signals, as a string."
  (handler-case (progn (funcall function) nil)
    (qlot/errors:qlot-error (e) (princ-to-string e))))

(defun check-message (message)
  (dolist (part (list "https://example.org/demo-1.tgz"
                      "\"quicklisp\""
                      (file-md5 "good.tgz")
                      (file-md5 "bad.tgz")
                      "removed"
                      (uiop:native-namestring (cache-directory))
                      (uiop:native-namestring (qlhome))))
    (ok (search part message :test #'char-equal) (format nil "The message has ~A" part))))

(defun check-nothing-left ()
  (ng (probe-file (local-archive)) "The archive is removed")
  (ng (unpacked-p) "The release is not unpacked")
  (ng (cached-p) "The release is not in the shared cache"))

(deftest install-and-update
  (dolist (no-cache '(nil t))
    (testing (format nil "qlot install~:[~; --no-cache~]" no-cache)
      (with-project (:no-cache no-cache)
        (serve-archive :bad)
        (check-message (failure #'install))
        (ok (= 2 (length *archive-fetches*)) "Fetched ahead, then by the client")
        (check-nothing-left)
        (testing "then qlot update"
          (check-message (failure (lambda () (qlot/install:update-project (under "project/")))))
          (check-nothing-left))
        (testing "then with the listed archive"
          (serve-archive :good)
          (setf *archive-fetches* nil)
          (ng (failure #'install))
          (ok (= 1 (length *archive-fetches*)))
          (ok (unpacked-p))
          (ok (eq (not no-cache) (not (null (cached-p))))))))))

(deftest prefetched-archive-replaced
  (with-project ()
    (serve-archive :bad)
    (let ((fetch #'qlot/http:fetch))
      (setf (symbol-function 'qlot/http:fetch)
            (lambda (url file &rest args)
              (when (equal file (local-archive))
                (serve-archive :good))
              (apply fetch url file args)))
      (ng (failure #'install)))
    (ok (= 2 (length *archive-fetches*)) "The client downloads again")
    (ok (unpacked-p))
    (ok (cached-p))))

(deftest while-loading-asd-files
  (dolist (options '(":defsystem-depends-on (\"demo\")"
                     ;; ASDF wraps errors of the .asd itself
                     ") (ql:quickload \"demo\" :silent t) (defsystem \"app/2\""))
    (testing options
      (with-project (:system-options options)
        (serve-archive :bad)
        (check-message (failure #'install))
        (check-nothing-left)
        (check-message (failure (lambda () (qlot/bundle:bundle-project (under "project/")))))
        (check-nothing-left)))))

(deftest bundle
  (dolist (no-cache '(nil t))
    (with-project (:no-cache no-cache)
      (serve-archive :bad)
      (install :install-deps nil)
      (check-message (failure (lambda () (qlot/bundle:bundle-project (under "project/")))))
      (check-nothing-left)
      (serve-archive :good)
      (ng (failure (lambda () (qlot/bundle:bundle-project (under "project/")))))
      (ok (uiop:file-exists-p (under "project/.bundle-libs/software/demo-1/demo.asd"))))))

(defun ensure-installed-in-plain-lisp (&rest forms)
  "Load only .qlot/setup.lisp, install \"demo\" and return the error message or \"installed\"."
  (let ((output (run-lisp `((load ,(merge-pathnames "setup.lisp" (qlhome)))
                            ,@forms
                            (format t "~&RESULT:~A"
                                    (handler-case
                                        (progn
                                          (uiop:symbol-call '#:ql-dist '#:ensure-installed
                                                            (uiop:symbol-call '#:ql-dist '#:find-system "demo"))
                                          "installed")
                                      (error (cl-user::e) (princ-to-string cl-user::e)))))
                          :output :string)))
    (subseq output (+ (search "RESULT:" output) (length "RESULT:")))))

(deftest plain-lisp
  (dolist (no-cache '(nil t))
    (with-project (:upcase-md5 t :no-cache no-cache)
      (serve-archive :bad)
      (install :install-deps nil)
      (testing "just downloaded"
        (check-message (ensure-installed-in-plain-lisp))
        (check-nothing-left))
      (testing "already on disk"
        (uiop:copy-file (under "bad.tgz") (ensure-directories-exist (local-archive)))
        (serve-archive :good)
        (check-message (ensure-installed-in-plain-lisp))
        (check-nothing-left))
      (testing "with the listed MD5"
        (ok (equal "installed" (ensure-installed-in-plain-lisp)))
        (ok (unpacked-p))
        (ok (eq (not no-cache) (not (null (cached-p)))))))))

(deftest no-md5-implementation
  (with-project ()
    (serve-archive :good)
    (install :install-deps nil)
    (ok (equal "installed"
               (ensure-installed-in-plain-lisp
                '(setf (symbol-function (find-symbol "MD5-FUNCTION" '#:qlot/local-init/cache))
                       (constantly nil)))))
    (ok (unpacked-p))
    (ng (cached-p) "An unchecked release is not saved to the shared cache")))
