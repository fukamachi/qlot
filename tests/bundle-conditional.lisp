(defpackage #:qlot-tests/bundle-conditional
  (:use #:cl
        #:rove)
  (:import-from #:qlot/bundle
                #:bundle-project)
  (:import-from #:qlot/install
                #:load-release-cache-method)
  (:import-from #:qlot/install/quicklisp
                #:install-quicklisp)
  (:import-from #:qlot/logger
                #:*logger-message-stream*)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:ironclad))
(in-package #:qlot-tests/bundle-conditional)

(defparameter *absent* "qlot-test-absent")

(defun write-file (path &rest lines)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (dolist (line lines)
      (write-line line out))))

(defun make-fake-dist (qlhome libs)
  "Make an offline dist in QLHOME. LIBS is a list of (name index-dependencies asd-text)."
  (let ((dist (merge-pathnames #P"dists/test/" qlhome))
        (releases '("# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]"))
        (systems '("# project system-file system-name [dependency1..dependencyN]")))
    (loop for (name dependencies asd) in libs
          for prefix = (format nil "~A-1" name)
          for archive = (merge-pathnames (format nil "archives/~A.tgz" prefix) dist)
          do (with-tmp-directory (source)
               (write-file (merge-pathnames (format nil "~A/~A.asd" prefix name) source) asd)
               (ensure-directories-exist archive)
               ;; Relative names: GNU tar takes "C:..." for a remote archive
               (uiop:with-current-directory (source)
                 (uiop:run-program (list "tar" "czf" "release.tgz" prefix)))
               (uiop:copy-file (merge-pathnames "release.tgz" source) archive))
             (push (format nil "~A http://invalid.invalid/~A.tgz ~D ~A sha1 ~A ~A.asd"
                           name prefix
                           (with-open-file (in archive :element-type '(unsigned-byte 8))
                             (file-length in))
                           (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 archive))
                           prefix name)
                   releases)
             (push (format nil "~A ~A ~A~{ ~A~}" name name name dependencies)
                   systems))
    (write-file (merge-pathnames "distinfo.txt" dist)
                "name: test"
                "version: 2026-01-01"
                "canonical-distinfo-url: http://invalid.invalid/test.txt")
    (write-file (merge-pathnames "enabled.txt" dist))
    (apply #'write-file (merge-pathnames "releases.txt" dist) (reverse releases))
    (apply #'write-file (merge-pathnames "systems.txt" dist) (reverse systems))))

(defun call-with-bundle (libs function &key install)
  "Call FUNCTION with a thunk that bundles a project depending on all LIBS, and the project root."
  (with-tmp-directory (root)
    (let ((qlhome (merge-pathnames #P".qlot/" root)))
      (with-output-to-string (*logger-message-stream*)
        (install-quicklisp qlhome))
      (make-fake-dist qlhome libs)
      (write-file (merge-pathnames "app.asd" root)
                  (format nil "(defsystem \"app\" :depends-on ~S)" (mapcar #'first libs)))
      ;; From here on, a release goes to the shared cache only inside WITH-RELEASE-CACHE
      (load-release-cache-method)
      (progv (list (intern (string '#:*quicklisp-home*) '#:ql)) (list qlhome)
        (dolist (name install)
          (uiop:symbol-call '#:ql-dist '#:ensure-installed
                            (uiop:symbol-call '#:ql-dist '#:find-system name))))
      (funcall function
               (lambda ()
                 (with-output-to-string (*logger-message-stream*)
                   (bundle-project root)))
               root))))

(defun asd (name &rest options)
  (format nil "(defsystem ~S ~{~A~^ ~})" name options))

(defun depends-on (control &optional (key :depends-on))
  (format nil "~S (~?)" key control (list *absent*)))

(defun count-lines-naming (name output)
  (count-if (lambda (line) (search name line))
            (uiop:split-string output :separator '(#\Newline))))

(defun bundled-p (root name)
  (uiop:file-exists-p
   (merge-pathnames (format nil ".bundle-libs/software/~A-1/~A.asd" name name) root)))

(deftest omits-feature-conditional-dependency
  (loop for (description key control)
          in '(("plain name" :depends-on "(:feature :miser ~S)")
               ("nested version" :depends-on "(:feature :miser (:version ~S \"1.0\"))")
               ("compound expression" :depends-on "(:feature (:or :miser (:and :x (:not :y))) ~S)")
               ("symbol name" :depends-on "(:feature :miser #:~A)")
               ("weakly-depends-on" :weakly-depends-on "(:feature :miser ~S)")
               ("defsystem-depends-on" :defsystem-depends-on "(:feature :miser ~S)"))
        do (testing description
             (call-with-bundle
              (list (list "asker" (list "helper" *absent*)
                          (asd "asker" (depends-on control key)))
                    (list "helper" '() (asd "helper")))
              (lambda (bundle root)
                (let ((output (funcall bundle)))
                  (ok (= 1 (count-lines-naming *absent* output)))
                  (ok (bundled-p root "asker"))
                  (ok (bundled-p root "helper"))))))))

(deftest prints-one-note-for-several-askers
  (dolist (install '(nil ("first" "second")))
    (testing (if install "installed releases" "releases not on disk")
      (call-with-bundle
       (loop for name in '("first" "second")
             collect (list name (list *absent*)
                           (asd name (depends-on "(:feature :miser ~S)"))))
       (lambda (bundle root)
         (let ((output (funcall bundle)))
           (ok (= 1 (count-lines-naming *absent* output)))
           (ok (bundled-p root "first"))
           (ok (bundled-p root "second"))))
       :install install))))

(defun fails-with-not-found-p (libs)
  (call-with-bundle
   libs
   (lambda (bundle root)
     (declare (ignore root))
     (handler-case (progn (funcall bundle) nil)
       (error (e)
         (equal (format nil "System ~S not found" *absent*)
                (princ-to-string e)))))))

(deftest fails-on-other-missing-dependency
  (let ((conditional (asd "asker" (depends-on "(:feature :miser ~S)"))))
    (loop for (description text)
            in (list (list "declared without condition" (asd "asker" (depends-on "~S")))
                     (list "declared under :version only"
                           (asd "asker" (depends-on "(:version ~S \"1.0\")")))
                     (list "declared both ways"
                           (asd "asker" (depends-on "(:feature :miser ~S)")
                                (depends-on "~S" :weakly-depends-on)))
                     (list "not declared" (asd "asker"))
                     (list "declared by another system only"
                           (format nil "~A~%~A" (asd "asker") (asd "asker/test" (depends-on "(:feature :miser ~S)"))))
                     (list "unreadable" (format nil "~A~%(" conditional)))
          do (testing description
               (ok (fails-with-not-found-p
                    (list (list "asker" (list *absent*) text))))))
    (testing "one of two askers without condition"
      (ok (fails-with-not-found-p
           (list (list "asker" (list *absent*) conditional)
                 (list "other" (list *absent*) (asd "other" (depends-on "~S")))))))))
