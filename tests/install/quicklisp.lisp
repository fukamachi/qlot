(defpackage #:qlot-tests/install/quicklisp
  (:use #:cl
        #:rove)
  (:import-from #:qlot/install/quicklisp
                #:install-quicklisp
                #:install-quicklisp-from-subdir)
  (:import-from #:qlot/utils/shell
                #:run-lisp)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/install/quicklisp)

(deftest install-quicklisp-tests
  (ok (uiop:directory-exists-p (asdf:system-relative-pathname :qlot #P"quicklisp-client/")))
  (ok (uiop:directory-files (asdf:system-relative-pathname :qlot #P"quicklisp-client/")))
  (testing "install-quicklisp-from-subdir"
    (with-tmp-directory (tmp-dir)
      (ok (install-quicklisp-from-subdir tmp-dir))
      (ok (uiop:file-exists-p (merge-pathnames #P"setup.lisp" tmp-dir)))
      (ok (uiop:directory-exists-p (merge-pathnames #P"quicklisp/" tmp-dir)))
      (ok (uiop:file-exists-p (merge-pathnames #P"quicklisp/quicklisp.asd" tmp-dir)))
      (ok (uiop:directory-exists-p (merge-pathnames #P"dists/" tmp-dir)))))
  (testing "install-quicklisp"
    (with-tmp-directory (tmp-dir)
      (ok (install-quicklisp tmp-dir))
      (ok (uiop:file-exists-p (merge-pathnames #P"setup.lisp" tmp-dir)))
      (ok (uiop:directory-exists-p (merge-pathnames #P"local-init/" tmp-dir)))
      (ok (uiop:file-exists-p (merge-pathnames #P"local-init/qlot-10-https.lisp" tmp-dir)))
      (ok (uiop:file-exists-p (merge-pathnames #P"local-init/qlot-99-setup.lisp" tmp-dir))))))

(deftest relative-source-registry
  (with-tmp-directory (tmp-dir)
    (let* ((qlhome (merge-pathnames #P"project/.qlot/" tmp-dir))
           (system-file (merge-pathnames #P"dependency/qlot-relative-registry-probe.asd"
                                         tmp-dir)))
      (install-quicklisp qlhome)
      (ensure-directories-exist system-file)
      (with-open-file (out system-file :direction :output)
        (write '(asdf:defsystem "qlot-relative-registry-probe") :stream out))
      (with-open-file (out (merge-pathnames #P"source-registry.conf" qlhome)
                           :direction :output)
        (write '(:source-registry
                 (:tree (:here #P"../../dependency/"))
                 :ignore-inherited-configuration)
               :stream out))
      (ok (eq t (read-from-string
                 (run-lisp (list (merge-pathnames #P"setup.lisp" qlhome)
                                 `(let ((cl-user::system (asdf:find-system
                                                 "qlot-relative-registry-probe" nil)))
                                    (write (and cl-user::system
                                                (equal (asdf:system-source-file cl-user::system)
                                                       ,system-file)))))
                           :output :string)))
          "Relative registry entries are resolved from the registry file"))))
