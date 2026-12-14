(defpackage #:qlot-tests/bundle-script
  (:use #:cl #:rove)
  (:import-from #:qlot/parser #:parse-qlfile #:parse-qlfile-line)
  (:import-from #:qlot/source/base #:source-project-name #:source=)
  (:import-from #:qlot/source/ultralisp #:source-ultralisp)
  (:import-from #:qlot/utils/tmp))
(in-package #:qlot-tests/bundle-script)

#-(or mswindows win32)
(defun write-stub (path body)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output)
    (write-line "#!/bin/sh" out)
    (write-line "set -eu" out)
    (write-string body out))
  (uiop:run-program (list "chmod" "+x" (namestring path))))

#-(or mswindows win32)
(defun run-bundle-script (scenario)
  (qlot/utils/tmp:with-tmp-directory (root)
    (let ((script (merge-pathnames "scripts/bundle.sh" root))
          (log (merge-pathnames "calls" root))
          (source (asdf:system-relative-pathname "qlot" "scripts/bundle.sh")))
      (write-stub (merge-pathnames "scripts/setup.sh" root)
                  "printf '%s\\n' setup \"$@\" >> calls
[ ! -f fail-setup ]
")
      (write-stub (merge-pathnames "scripts/run.sh" root)
                  "printf '%s\\n' \"$@\" >> calls
[ ! -f \"fail-$1\" ]
if [ \"$1\" = bundle ]; then
    while read -r release symbol; do
        dir=.bundle-libs/software/$release
        mkdir -p \"$dir/src\"
        touch \"$dir/cl+ssl.asd\" \"$dir/cl+ssl.test.asd\"
        printf '%s\\n' \"$symbol\" > \"$dir/src/ffi.lisp\"
    done < releases
fi
")
      (when (uiop:file-exists-p source)
        (uiop:copy-file source script))
      (when (member scenario '(:setup :install :bundle))
        (with-open-file (out (merge-pathnames (format nil "fail-~(~A~)" scenario) root)
                             :direction :output)
          (write-line "fail" out)))
      (with-open-file (out (merge-pathnames "releases" root) :direction :output)
        (case scenario
          ((:fixed :duplicate) (write-line "fixed ASN1_STRING_get0_data" out))
          (:old (write-line "old ASN1_STRING_data" out)))
        (when (eq scenario :duplicate)
          (write-line "old ASN1_STRING_data" out)))
      (multiple-value-bind (output diagnostic status)
          (uiop:run-program (list "sh" (namestring script))
                            :directory (uiop:pathname-parent-directory-pathname root)
                            :output :string :error-output :string :ignore-error-status t)
        (declare (ignore output))
        (values status diagnostic
                (when (uiop:file-exists-p log)
                  (uiop:read-file-lines log)))))))

(deftest bundle-script-stages
  #+(or mswindows win32)
  (skip "Bundle shell cases require a POSIX host.")
  #-(or mswindows win32)
  (let* ((install '("setup" "install"))
         (bundle (append install '("bundle" "--exclude" "qlot-tests"
                                    "--exclude" "qlot-tests/*"))))
    (dolist (case (list (cons :setup '("setup"))
                        (cons :install install)
                        (cons :bundle bundle)
                        (cons :fixed bundle)))
      (testing (format nil "~A stage" (car case))
        (multiple-value-bind (status diagnostic calls) (run-bundle-script (car case))
          (declare (ignore diagnostic))
          (ok (equal calls (cdr case)))
          (ok (eql (zerop status) (eq (car case) :fixed))))))))

(deftest bundle-script-cl+ssl
  #+(or mswindows win32)
  (skip "Bundle shell cases require a POSIX host.")
  #-(or mswindows win32)
  (dolist (scenario '(:old :duplicate :missing))
    (testing (format nil "~A release" scenario)
      (multiple-value-bind (status diagnostic calls) (run-bundle-script scenario)
        (ok (member "bundle" calls :test #'equal))
        (ok (not (zerop status)))
        (ok (plusp (length diagnostic)))))))

(deftest release-qlfile
  (let* ((path (asdf:system-relative-pathname "qlot" "qlfile"))
         (sources (when (uiop:file-exists-p path) (parse-qlfile path)))
         (source (first sources)))
    (ok (= 1 (length sources)))
    (ok (typep source 'source-ultralisp))
    (when (typep source 'source-ultralisp)
      (ok (string= "cl-plus-ssl-cl-plus-ssl" (source-project-name source)))
      (ok (source= source (parse-qlfile-line "ultralisp cl-plus-ssl-cl-plus-ssl :latest"))))))
