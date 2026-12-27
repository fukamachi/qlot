(defpackage #:qlot-tests/install/retry
  (:use #:cl #:rove)
  (:import-from #:qlot-tests/archive-md5)
  (:import-from #:qlot-tests/cli)
  (:import-from #:qlot/source)
  (:import-from #:qlot/install))
(in-package #:qlot-tests/install/retry)

#+(and sbcl (not win32))
(defvar *installing-demo* nil)

#+(and sbcl (not win32))
(defun retry-while-replacing-dist (project)
  (let* ((install-source (fdefinition 'qlot/install::install-source))
         (uninstall-symbol (uiop:find-symbol* :uninstall :ql-dist))
         (uninstall (fdefinition uninstall-symbol))
         (read-symbol (uiop:find-symbol* :make-dist-from-file :ql-dist))
         (read-dist (fdefinition read-symbol))
         (quicklisp-info (merge-pathnames ".qlot/dists/quicklisp/distinfo.txt" project))
         (reading (sb-thread:make-semaphore))
         (removed (sb-thread:make-semaphore)))
    (unwind-protect
         (progn
           (setf (fdefinition 'qlot/install::install-source)
                 (lambda (source)
                   (let ((*installing-demo* (equal "demo" (qlot/source:source-project-name source))))
                     (funcall install-source source)))
                 (fdefinition read-symbol)
                 (lambda (file &rest args)
                   (when (and *installing-demo* (uiop:pathname-equal file quicklisp-info))
                     (setf *installing-demo* nil)
                     (sb-thread:signal-semaphore reading)
                     (sb-thread:wait-on-semaphore removed :timeout 2))
                   (apply read-dist file args))
                 (fdefinition uninstall-symbol)
                 (lambda (dist)
                   (cond
                     ((equal "quicklisp" (uiop:symbol-call :ql-dist :name dist))
                      (sb-thread:wait-on-semaphore reading :timeout 2)
                      (multiple-value-prog1 (funcall uninstall dist)
                        (sb-thread:signal-semaphore removed)))
                     (t (funcall uninstall dist)))))
           (qlot-tests/cli::run-cli project "install" "--no-deps"))
      (setf (fdefinition 'qlot/install::install-source) install-source
            (fdefinition read-symbol) read-dist
            (fdefinition uninstall-symbol) uninstall))))

(deftest retry-ql-dist-after-failed-download
  (qlot-tests/archive-md5::with-project (:no-cache t)
    (qlot-tests/archive-md5::write-text
     "project/qlfile" "dist quicklisp https://example.org/dist.txt~%ql-dist quicklisp demo~%")
    (dotimes (attempt 2)
      (setf qlot-tests/archive-md5::*archive-fetches* nil)
      (ok (handler-case
              (not (null (qlot-tests/cli::run-cli
                          (qlot-tests/archive-md5::under "project/") "install" "--no-deps" "--jobs" "1")))
            (file-error () t)))
      (ok (consp qlot-tests/archive-md5::*archive-fetches*))
      (ok (probe-file (qlot-tests/archive-md5::under "project/.qlot/dists/quicklisp/distinfo.txt"))))
    (qlot-tests/archive-md5::serve-archive :good)
    #+(and sbcl (not win32))
    (multiple-value-bind (status output)
        (retry-while-replacing-dist (qlot-tests/archive-md5::under "project/"))
      (ok (null status) output))
    (dotimes (i 2)
      (multiple-value-bind (status output)
          (qlot-tests/cli::run-cli (qlot-tests/archive-md5::under "project/")
                                   "install" "--no-deps")
        (ok (null status) output))
      (ok (probe-file (qlot-tests/archive-md5::under
                       "project/.qlot/dists/demo/software/demo-1/demo.asd"))))))
