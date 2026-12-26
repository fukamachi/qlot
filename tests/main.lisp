(defpackage #:qlot-tests/main
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/main)

(deftest no-core-dependencies
  (with-tmp-directory (tmp)
    (multiple-value-bind (stdout stderr status)
        (uiop:run-program
         `(#+sbcl ,(uiop:native-namestring sb-ext:*runtime-pathname*)
           #-sbcl "sbcl"
           #+sbcl "--core"
           #+sbcl ,(uiop:native-namestring sb-ext:*core-pathname*)
           "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
           "--eval" "(require :asdf)"
           "--eval" ,(format nil "(asdf:initialize-source-registry '(:source-registry (:directory ~S) :ignore-inherited-configuration))"
                             (asdf:system-source-directory :qlot))
           "--eval" ,(format nil "(asdf:initialize-output-translations '(:output-translations (t (~S :**/ :*.*.*)) :ignore-inherited-configuration))" tmp)
           "--eval" "(let ((*standard-output* *error-output*)) (mapc #'asdf:load-system '(:qlot/cli :qlot/main :qlot/utils/project :qlot/color)))"
           "--load" ,(uiop:native-namestring (asdf:system-relative-pathname :qlot #P"tests/check-dependencies-script.lisp"))
           "--eval" "(qlot-tests/check-dependencies-script:main)")
         :output :string :error-output :string :ignore-error-status t)
      (ok (zerop status) (if (zerop status) "loads in plain SBCL" stderr))
      (when (zerop status)
        (let ((*read-eval* nil))
          (ok (null (read-from-string stdout))
              "depends on no external dependencies"))))))
