(defpackage #:qlot-tests/utils/asdf
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/asdf
                #:with-directory))
(in-package #:qlot-tests/utils/asdf)

(deftest with-directory-tests
  (let ((system-hash (make-hash-table :test 'equal)))
    (with-directory (system-file system-name dependencies)
        (asdf:system-source-directory :qlot)
      (declare (ignore dependencies))
      (push system-name (gethash system-file system-hash)))
    (ok (null (set-difference (gethash (asdf:system-source-file :qlot) system-hash)
                              '("qlot" "qlot/subcommands" "qlot/command" "qlot/local-init/cache-core" "qlot/tests")
                              :test 'equal)))
    (ok (null (set-difference (gethash (asdf:system-source-file :qlot-tests) system-hash)
                              '("qlot-tests" "qlot-tests/patched")
                              :test 'equal)))))

(deftest read-asd-form-feature-tests
  (qlot/utils/asdf:with-traversal-context
    (let ((qlot/utils/asdf::*load-asd-file* #P"/tmp/feature-deps.asd"))
      (qlot/utils/asdf::read-asd-form
       '(asdf:defsystem "feature-deps"
          :depends-on ("cl-ppcre"
                       (:feature (:or) (:version "alexandria" "1.0"))
                       (:feature :sbcl (:feature :unix "babel"))
                       (:feature :sbcl (:require "sb-posix")))))
      (ok (equal (gethash qlot/utils/asdf::*load-asd-file* qlot/utils/asdf:*registry*)
                 '(("feature-deps" "alexandria" "babel" "cl-ppcre")))))))
