(defpackage #:qlot-tests/release-bundle
  (:use #:cl #:rove)
  (:import-from #:qlot/utils/tmp #:with-tmp-directory))
(in-package #:qlot-tests/release-bundle)

(defun run-release-command (directory home command &key setup)
  (uiop:run-program
   (append (list "env" "-i"
                 (format nil "PATH=~A" (uiop:getenv "PATH"))
                 (format nil "HOME=~A" (namestring home))
                 (format nil "XDG_CACHE_HOME=~A" (namestring (merge-pathnames "cache/" home)))
                 (format nil "TMPDIR=~A" (namestring home)))
           (when setup
             (list (format nil "QLOT_SETUP_FILE=~A" (namestring setup))))
           command)
   :directory directory :output :interactive :error-output :interactive))

(defun openssl4-libraries ()
  (loop for candidate in (list (uiop:getenvp "QLOT_TEST_OPENSSL4_LIBDIR")
                               "/home/linuxbrew/.linuxbrew/opt/openssl@4/lib/"
                               "/opt/homebrew/opt/openssl@4/lib/")
        when candidate
          do (let ((directory (uiop:ensure-directory-pathname candidate)))
               (loop for (crypto-name ssl-name) in '(("libcrypto.so.4" "libssl.so.4")
                                                     ("libcrypto.4.dylib" "libssl.4.dylib"))
                     for crypto = (uiop:file-exists-p (merge-pathnames crypto-name directory))
                     for ssl = (uiop:file-exists-p (merge-pathnames ssl-name directory))
                     when (and crypto ssl)
                       do (return-from openssl4-libraries (values crypto ssl))))))

(defun install-from-release (tree project home &key setup)
  (ensure-directories-exist project)
  (let ((run (namestring (merge-pathnames "scripts/run.sh" tree))))
    (run-release-command project home (list run "install") :setup setup))
  (ok (uiop:file-exists-p (merge-pathnames ".qlot/setup.lisp" project))))

(defun install-with-openssl4 (tree tmp home)
  (multiple-value-bind (crypto ssl) (openssl4-libraries)
    (cond
      ((and crypto ssl)
       (let ((setup (merge-pathnames "openssl4-setup.lisp" tmp))
             (bundle (merge-pathnames ".bundle-libs/setup.lisp" tree)))
         (with-open-file (out setup :direction :output)
           (format out "(load ~S)~%" (namestring bundle))
           (format out "(asdf:load-system \"cl+ssl/config\")~%")
           (format out "(cl+ssl/config:define-libcrypto-path ~S)~%" (namestring crypto))
           (format out "(cl+ssl/config:define-libssl-path ~S)~%" (namestring ssl)))
         (install-from-release tree (merge-pathnames "openssl4-project/" tmp) home :setup setup)))
      (t (skip "OpenSSL 4 shared libraries were not found.")))))

(deftest install-from-release-bundle
  (with-tmp-directory (tmp)
    (let* ((source (asdf:system-source-directory "qlot"))
           (home (ensure-directories-exist (merge-pathnames "home/" tmp)))
           (build (ensure-directories-exist (merge-pathnames "build/qlot/" tmp)))
           (unpack (ensure-directories-exist (merge-pathnames "unpack/" tmp)))
           (tree (merge-pathnames "qlot/" unpack))
           (archive (namestring (merge-pathnames "qlot.tar.gz" tmp))))
      (run-release-command source home
                           (list "tar" "-czf" archive "--exclude" ".git" "--exclude" ".qlot"
                                 "--exclude" ".bundle-libs" "--exclude" "./qlfile.lock" "."))
      (run-release-command build home (list "tar" "-xzf" archive))
      (run-release-command build home '("scripts/bundle.sh"))
      (run-release-command (uiop:pathname-parent-directory-pathname build) home
                           (list "tar" "-czf" archive "--exclude" ".git" "--exclude" ".qlot"
                                 "--exclude" ".github" "qlot"))
      (run-release-command unpack home (list "tar" "-xzf" archive))
      (run-release-command tree home '("scripts/setup.sh"))
      (install-from-release tree (merge-pathnames "project/" tmp) home)
      (let ((releases (directory (merge-pathnames ".bundle-libs/software/**/cl+ssl.asd" tree))))
        (ok (= 1 (length releases)))
        (when (= 1 (length releases))
          (let* ((release (uiop:pathname-directory-pathname (first releases)))
                 (ffi (merge-pathnames "src/ffi.lisp" release)))
            (ok (and (uiop:file-exists-p ffi)
                     (search "ASN1_STRING_get0_data" (uiop:read-file-string ffi)))))))
      (install-with-openssl4 tree tmp home))))
