(defpackage #:qlot-tests/install
  (:use #:cl
        #:rove)
  (:import-from #:qlot-tests/archive-md5)
  (:import-from #:qlot-tests/cli)
  (:import-from #:qlot/source)
  (:import-from #:qlot/install
                #:install-qlfile
                #:update-qlfile)
  (:import-from #:qlot/migrate
                #:migrate-qlfile)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/utils/ql
                #:parse-distinfo-file)
  (:import-from #:alexandria
                #:starts-with-subseq
                #:set-equal)
  (:import-from #:assoc-utils
                #:aget))
(in-package #:qlot-tests/install)

(defun copy-qlfile (tmp-dir)
  (uiop:copy-file (asdf:system-relative-pathname :qlot #P"tests/data/qlfile5")
                  (merge-pathnames #P"qlfile" tmp-dir))
  (uiop:copy-file (asdf:system-relative-pathname :qlot #P"tests/data/qlfile5.lock")
                  (merge-pathnames #P"qlfile.lock" tmp-dir)))

(defun directory-name (path)
  (car (last (pathname-directory path))))

(deftest install-qlfile-tests
  (with-tmp-directory (tmp-dir)
    (copy-qlfile tmp-dir)

    (let ((qlhome (merge-pathnames #P".qlot/" tmp-dir))
          (qlfile (merge-pathnames #P"qlfile" tmp-dir)))
      (install-qlfile qlfile :quicklisp-home qlhome)

      (ok (set-equal (mapcar #'directory-name
                             (uiop:subdirectories (merge-pathnames #P"dists/" qlhome)))
                     '("quicklisp"
                       "ultralisp"
                       "ironclad"
                       "cl-ppcre"
                       "lsx"
                       "fukamachi-quri"
                       "mito")
                     :test 'string=)
          "dists are installed")

      (let ((data (parse-distinfo-file (merge-pathnames "dists/quicklisp/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "2018-02-28")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/ultralisp/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "20190904101505")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/ironclad/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "git-66ddf32d8afc6581315c72422bf2343eab65009e")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/cl-ppcre/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "ql-2018-08-31")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/lsx/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "github-7c7c00ddd125810a67bee18534d34b7a6fc84a0a")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/fukamachi-quri/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "ultralisp-20190904101505")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/mito/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "ql-upstream-8c795b7b4de7dc635f1d2442ef1faf8f23d283e6")))

      ;; Check if Dexador, qlot/distify depends on, is not installed in the local Quicklisp
      (ng (find-if (lambda (name)
                     (starts-with-subseq "dexador-" name))
                   (uiop:subdirectories (merge-pathnames #P"dists/quicklisp/software/" qlhome))
                   :key #'directory-name))

      (dolist (dist-name '("ironclad"
                           "cl-ppcre"
                           "lsx"
                           "fukamachi-quri"
                           "mito"))
        (ok (uiop:directory-exists-p
              (merge-pathnames (format nil "dists/~A/software/" dist-name)
                               qlhome))))

      (let ((data (parse-distinfo-file (merge-pathnames "dists/fukamachi-quri/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "ultralisp-20190904101505")))

      ;; Updating takes a qlfile in sections.
      (migrate-qlfile qlfile)

      (update-qlfile qlfile
                     :quicklisp-home qlhome
                     :projects '("fukamachi-quri"))

      (let ((data (parse-distinfo-file (merge-pathnames "dists/lsx/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "github-7c7c00ddd125810a67bee18534d34b7a6fc84a0a")))

      (update-qlfile qlfile
                     :quicklisp-home qlhome
                     :projects '("lsx"))

      (let ((data (parse-distinfo-file (merge-pathnames "dists/quicklisp/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "2018-02-28")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/ultralisp/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "20190904101505")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/ironclad/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "git-66ddf32d8afc6581315c72422bf2343eab65009e")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/cl-ppcre/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "ql-2018-08-31")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/lsx/distinfo.txt" qlhome))))
        (ng (equal (aget data "version") "github-7c7c00ddd125810a67bee18534d34b7a6fc84a0a")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/fukamachi-quri/distinfo.txt" qlhome))))
        (ng (equal (aget data "version") "ultralisp-20190904101505")))
      (let ((data (parse-distinfo-file (merge-pathnames "dists/mito/distinfo.txt" qlhome))))
        (ok (equal (aget data "version") "ql-upstream-8c795b7b4de7dc635f1d2442ef1faf8f23d283e6"))))))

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
    (ok (handler-case
            (not (null (qlot-tests/cli::run-cli
                        (qlot-tests/archive-md5::under "project/") "install" "--no-deps" "--jobs" "1")))
          (file-error () t)))
    (ok (consp qlot-tests/archive-md5::*archive-fetches*))
    (ok (probe-file (qlot-tests/archive-md5::under "project/.qlot/dists/quicklisp/distinfo.txt")))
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
