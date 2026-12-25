(defpackage #:qlot-tests/cache-releases
  (:use #:cl
        #:rove)
  (:import-from #:qlot/cache
                #:*cache-directory*
                #:*cache-enabled*
                #:canonicalize-dist-url
                #:release-cache-key
                #:release-cache-path
                #:release-cache-exists-p
                #:releases-directory
                #:save-to-cache
                #:delete-directory-tree)
  (:import-from #:qlot/source/base
                #:make-source
                #:source-version)
  (:import-from #:qlot/source/github
                #:source-github-ref)
  (:import-from #:ironclad)
  (:import-from #:qlot/http)
  (:import-from #:qlot/install)
  (:import-from #:qlot/utils/ql)
  (:import-from #:qlot/utils/qlot)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/cache-releases)

(deftest test-canonicalize-dist-url
  (testing "Quicklisp dist URL"
    (ok (equal "dist.quicklisp.org/quicklisp"
               (canonicalize-dist-url "https://dist.quicklisp.org/dist/quicklisp.txt"))))
  (testing "Ultralisp dist URL"
    (ok (equal "dist.ultralisp.org/ultralisp"
               (canonicalize-dist-url "http://dist.ultralisp.org/dist/ultralisp.txt"))))
  (testing "Custom dist URL"
    (ok (equal "example.com/my-dist"
               (canonicalize-dist-url "https://example.com/dist/my-dist.txt"))))
  (testing "URL without /dist/ prefix"
    (ok (equal "example.com/path/to/distinfo"
               (canonicalize-dist-url "https://example.com/path/to/distinfo.txt"))))
  (testing "NIL input"
    (ng (canonicalize-dist-url nil)))
  (testing "Empty string"
    (ng (canonicalize-dist-url ""))))

(deftest test-release-cache-key
  (testing "Basic cache key generation"
    (let ((key (release-cache-key "dist.quicklisp.org/quicklisp" "alexandria" "abc123")))
      (ok (equal '("dist.quicklisp.org" "quicklisp" "alexandria" "abc123") key)))))

(deftest test-release-cache-path
  (with-tmp-directory (cache-dir)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-dir)))
      (testing "Path generation"
        (let ((path (release-cache-path "dist.quicklisp.org/quicklisp" "alexandria" "abc123")))
          (ok (uiop:string-suffix-p (namestring path) "releases/dist.quicklisp.org/quicklisp/alexandria/abc123/"))))
      (testing "Distified Quicklisp release path"
        (let* ((dist-url (canonicalize-dist-url "qlot://localhost/quicklisp.txt"))
               (path (release-cache-path dist-url "alexandria" "abc123")))
          (ok (equal (merge-pathnames #P"releases/localhost/quicklisp/alexandria/abc123/"
                                      *cache-directory*)
                     path)))))))

(deftest test-release-cache-exists-p-empty
  (with-tmp-directory (cache-dir)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-dir))
          (*cache-enabled* t))
      (testing "Returns NIL for non-existent cache"
        (ng (release-cache-exists-p "dist.quicklisp.org/quicklisp" "alexandria" "abc123"))))))

(deftest test-release-cache-exists-p-with-content
  (with-tmp-directory (cache-dir)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-dir))
          (*cache-enabled* t))
      ;; Create a fake cached release
      (let* ((path (release-cache-path "dist.quicklisp.org/quicklisp" "alexandria" "abc123"))
             (prefix-dir (merge-pathnames "alexandria-20231021-git/" path)))
        (ensure-directories-exist (merge-pathnames "test.asd" prefix-dir))
        (with-open-file (out (merge-pathnames "test.asd" prefix-dir)
                             :direction :output
                             :if-does-not-exist :create)
          (write-line "; test" out)))
      (testing "Returns T for existing cache with content"
        (ok (release-cache-exists-p "dist.quicklisp.org/quicklisp" "alexandria" "abc123"))))))

(deftest test-release-cache-disabled
  (with-tmp-directory (cache-dir)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-dir))
          (*cache-enabled* nil))  ; Cache disabled
      ;; Create a fake cached release
      (let* ((path (release-cache-path "dist.quicklisp.org/quicklisp" "alexandria" "abc123"))
             (prefix-dir (merge-pathnames "alexandria-20231021-git/" path)))
        (ensure-directories-exist (merge-pathnames "test.asd" prefix-dir))
        (with-open-file (out (merge-pathnames "test.asd" prefix-dir)
                             :direction :output
                             :if-does-not-exist :create)
          (write-line "; test" out)))
      (testing "Returns NIL when cache is disabled"
        (ng (release-cache-exists-p "dist.quicklisp.org/quicklisp" "alexandria" "abc123"))))))

(deftest test-release-is-moved-back-when-publishing-fails
  (with-tmp-directory (cache-dir)
    (with-tmp-directory (software)
      (let* ((*cache-directory* (uiop:ensure-directory-pathname cache-dir))
             (*cache-enabled* t)
             (asd (merge-pathnames "lib-1/lib.asd" software))
             ;; A file where the cached release goes: publishing fails after the release
             ;; is renamed into staging
             (obstacle (merge-pathnames "releases/example.org/dist/lib/abc" *cache-directory*)))
        (dolist (file (list asd obstacle))
          (ensure-directories-exist file)
          (with-open-file (out file :direction :output)
            (write-line "; lib" out)))
        (ok (signals (qlot/cache:save-release-to-cache "example.org/dist" "lib" "abc"
                                                       software "lib-1")))
        (ok (uiop:file-exists-p asd) "the release is where it was")))))

(deftest test-releases-directory
  (with-tmp-directory (cache-dir)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-dir)))
      (testing "Returns correct releases directory"
        (ok (uiop:string-suffix-p (namestring (releases-directory)) "releases/"))))))

#+(and sbcl (not win32))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

#+(and sbcl (not win32))
(defun interrupt-release-save (package)
  "Save a release with PACKAGE's functions, interrupting the copy to another file system."
  (when (zerop (sb-posix:geteuid))
    (return-from interrupt-release-save))
  (with-tmp-directory (cache-dir)
    (with-tmp-directory (software)
      (flet ((in (name) (find-symbol (string name) package)))
        (let* ((directory-var (in '#:*cache-directory*))
               (enabled-var (in '#:*cache-enabled*))
               (copy 'qlot/local-init/cache-core::copy-directory)
               (original (fdefinition copy))
               (root (uiop:ensure-directory-pathname software))
               (asd (merge-pathnames "lib-1/lib.asd" root))
               (interrupted nil))
          (progv (list directory-var enabled-var)
              (list (uiop:ensure-directory-pathname cache-dir) t)
            (ensure-directories-exist asd)
            (with-open-file (out asd :direction :output)
              (write-line "; lib" out))
            (unwind-protect
                 (progn
                   ;; rename(2) fails, as it does across file systems.
                   (sb-posix:chmod (uiop:native-namestring root) #o555)
                   (setf (fdefinition copy)
                         (lambda (from to &key exclude)
                           (declare (ignore from exclude))
                           (ensure-directories-exist (merge-pathnames "partial" to))
                           (error 'sb-sys:interactive-interrupt)))
                   (handler-case
                       (funcall (in '#:save-release-to-cache)
                                "example.org/dist" "lib" "abc" root "lib-1")
                     (sb-sys:interactive-interrupt ()
                       (setf interrupted t))))
              (setf (fdefinition copy) original)
              (sb-posix:chmod (uiop:native-namestring root) #o755))
            (ok interrupted)
            (ng (funcall (in '#:release-cache-exists-p) "example.org/dist" "lib" "abc"))
            (ok (uiop:file-exists-p asd))
            ;; The next install saves the whole release.
            (funcall (in '#:save-release-to-cache)
                     "example.org/dist" "lib" "abc" root "lib-1")
            (ok (funcall (in '#:release-cache-exists-p) "example.org/dist" "lib" "abc"))
            (ok (uiop:file-exists-p asd))))))))

#+(and sbcl (not win32))
(deftest test-interrupted-release-save
  (testing "src/cache.lisp"
    (interrupt-release-save :qlot/cache))
  (testing "local-init"
    ;; An installed Qlot may have loaded its own copy already.
    (handler-bind ((warning #'muffle-warning))
      (load (asdf:system-relative-pathname :qlot "local-init/qlot-30-cache.lisp")))
    (interrupt-release-save :qlot/local-init/cache)))

(defun write-lines (path &rest lines)
  (uiop:with-output-file (out (ensure-directories-exist path) :if-exists :supersede)
    (format out "~{~A~%~}" lines)))

(defun cache-dist (root source &optional prefix)
  "Cache the dist of SOURCE as of its version, with the release PREFIX if given."
  (let ((name (qlot/source/base:source-project-name source))
        (dist-path (merge-pathnames (format nil "seed-~A/"
                                            (qlot/source/base:source-project-name source))
                                    root)))
    (write-lines (merge-pathnames "distinfo.txt" dist-path)
                 (format nil "name: ~A" name)
                 (format nil "version: ~A" (source-version source))
                 (format nil "distinfo-subscription-url: qlot://localhost/~A.txt" name)
                 "release-index-url: http://example.invalid/releases.txt"
                 "system-index-url: http://example.invalid/systems.txt")
    (apply #'write-lines (merge-pathnames "releases.txt" dist-path)
           "# project url size file-md5 content-sha1 prefix system-files"
           (when prefix
             (list (format nil "~A http://example.invalid/~A.tgz 1 md5 sha1 ~A ~A.asd"
                           name name prefix name))))
    (apply #'write-lines (merge-pathnames "systems.txt" dist-path)
           "# project system-file system-name dependencies"
           (when prefix
             (list (format nil "~A ~A ~A" name name name))))
    (when prefix
      (write-lines (merge-pathnames (format nil "software/~A/~A.asd" prefix name) dist-path)
                   (format nil "(defsystem ~S)" name)))
    (save-to-cache source dist-path)
    source))

(defun call-with-fake-network (ref archive function)
  "Call FUNCTION with GitHub answering REF for a branch and ARCHIVE for a download.
Without REF or ARCHIVE, such a request fails."
  (let ((get (fdefinition 'qlot/http:get))
        (fetch (fdefinition 'qlot/http:fetch))
        (schemes (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
    (flet ((reject (url &rest args)
             (declare (ignore args))
             (error "The network is down: ~A" url)))
      (unwind-protect
           (progv (list schemes)
               (list (mapcar (lambda (entry) (cons (car entry) #'reject))
                             (symbol-value schemes)))
             (setf (fdefinition 'qlot/http:get)
                   (if ref
                       (lambda (url &rest args)
                         (declare (ignore url args))
                         (make-string-input-stream
                          (format nil "{\"commit\":{\"sha\":~S,\"commit\":{\"committer\":{\"date\":\"2026-01-01T00:00:00Z\"}}}}"
                                  ref)))
                       #'reject)
                   (fdefinition 'qlot/http:fetch)
                   (if archive
                       (lambda (url file &rest args)
                         (declare (ignore url args))
                         (uiop:copy-file archive file))
                       #'reject))
             (funcall function))
        (setf (fdefinition 'qlot/http:get) get
              (fdefinition 'qlot/http:fetch) fetch)))))

;; Binds HOME, INSTALL, UPDATE, SYSTEM-FILE and SENTINEL for a project of the libraries
;; mylib and other, which are cached at aaa1111, and ARCHIVE of mylib at bbb2222.
(defun call-with-project (function)
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (make-source :dist "quicklisp" "http://example.invalid/quicklisp.txt"))
           (mylib (make-source :github "owner/mylib" :branch "main"))
           (other (make-source :github "owner/other" :branch "main"))
           (qlfile (merge-pathnames "project/qlfile" root))
           (home (merge-pathnames "project/.qlot/" root))
           (archive (merge-pathnames "mylib.tgz" root))
           (old-archive (merge-pathnames "mylib-old.tgz" root)))
      (setf (source-version quicklisp) "2000-01-01")
      (cache-dist root quicklisp)
      (dolist (source (list mylib other))
        (setf (source-github-ref source) "aaa1111"
              (source-version source) "github-aaa1111")
        (cache-dist root source (format nil "~A-aaa1111"
                                        (qlot/source/base:source-project-name source))))
      (write-lines qlfile
                   "(:qlot-version \"2.0\")"
                   "(:dists"
                   "  (:dist \"quicklisp\" \"http://example.invalid/quicklisp.txt\"))"
                   "(:overrides"
                   "  (\"mylib\" :github \"owner/mylib\" :branch \"main\")"
                   "  (\"other\" :github \"owner/other\" :branch \"main\"))")
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "project/qlfile.lock" root)
                                        (list quicklisp mylib other))
      (loop for (prefix file) in (list (list "mylib-bbb2222" archive)
                                       (list "mylib-aaa1111" old-archive))
            do (write-lines (merge-pathnames (format nil "src/~A/mylib.asd" prefix) root)
                            "(defsystem \"mylib\")")
               (uiop:run-program (list "tar" "czf" (uiop:native-namestring file)
                                       "-C" (uiop:native-namestring (merge-pathnames "src/" root))
                                       prefix)))
      (funcall function
               :home home
               :old-archive old-archive
               :archive archive
               :install (lambda ()
                          (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                              :install-deps nil :concurrency 1))
               :update (lambda ()
                         (qlot/install:update-qlfile qlfile :quicklisp-home home :projects '("mylib")
                                                            :install-deps nil :concurrency 1))
               :system-file (lambda (name)
                              (qlot/utils/ql:with-quicklisp-home home
                                (let ((system (uiop:symbol-call :ql-dist :find-system name)))
                                  (and system
                                       (uiop:symbol-call :ql-dist :installed-asdf-system-file system)))))
               ;; Lost if the dist is installed again
               :sentinel (lambda (name)
                           (merge-pathnames (format nil "dists/~A/sentinel" name) home))))))

#-win32
(deftest test-install-after-failed-update
  (call-with-project
   (lambda (&key install update system-file sentinel archive &allow-other-keys)
     (flet ((mark ()
              (dolist (name '("mylib" "other"))
                (write-lines (funcall sentinel name) "x"))))
       (call-with-fake-network nil nil install)
       (ok (funcall system-file "mylib"))
       (dotimes (i 2)
         (testing (format nil "Failed update ~D" (1+ i))
           (mark)
           (ok (signals (call-with-fake-network "bbb2222" nil update)))
           (ng (funcall system-file "mylib") "The update removed the library")
           (call-with-fake-network nil nil install)
           (ok (funcall system-file "mylib") "Installed again")
           (ng (uiop:file-exists-p (funcall sentinel "mylib")))
           (ok (uiop:file-exists-p (funcall sentinel "other")) "The intact dist is left")))
       (testing "An intact installation after a successful update"
         (call-with-fake-network "bbb2222" archive update)
         (ok (search "bbb2222" (namestring (funcall system-file "mylib"))))
         (mark)
         (call-with-fake-network nil nil install)
         (call-with-fake-network nil nil install)
         (ok (uiop:file-exists-p (funcall sentinel "mylib")))
         (ok (uiop:file-exists-p (funcall sentinel "other"))))))))

;; A dist on beta.quicklisp.org, served from the directory WWW, of the one library qlib.
(defun publish (www version revision)
  "Publish VERSION of the dist in WWW, with the release qlib-REVISION. Returns its archive."
  (let* ((url "https://beta.quicklisp.org")
         (dist (format nil "dist/quicklisp/~A/" version))
         (prefix (format nil "qlib-~A" revision))
         (archive (merge-pathnames (format nil "archive/qlib/~A/~A.tgz" version prefix) www)))
    (write-lines (merge-pathnames (format nil "src/~A/qlib.asd" prefix) www) "(defsystem \"qlib\")")
    (uiop:run-program (list "tar" "czf" (uiop:native-namestring (ensure-directories-exist archive))
                            "-C" (uiop:native-namestring (merge-pathnames "src/" www))
                            prefix))
    (dolist (distinfo (list (format nil "~Adistinfo.txt" dist) "dist/quicklisp.txt"))
      (write-lines (merge-pathnames distinfo www)
                   "name: quicklisp"
                   (format nil "version: ~A" version)
                   (format nil "system-index-url: ~A/~Asystems.txt" url dist)
                   (format nil "release-index-url: ~A/~Areleases.txt" url dist)
                   (format nil "archive-base-url: ~A/" url)
                   (format nil "canonical-distinfo-url: ~A/~Adistinfo.txt" url dist)
                   (format nil "distinfo-subscription-url: ~A/dist/quicklisp.txt" url)))
    (write-lines (merge-pathnames (format nil "~Areleases.txt" dist) www)
                 "# project url size file-md5 content-sha1 prefix system-files"
                 (format nil "qlib ~A/archive/qlib/~A/~A.tgz ~A ~A ~A ~A qlib.asd"
                         url version prefix
                         (with-open-file (in archive :element-type '(unsigned-byte 8))
                           (file-length in))
                         (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 archive))
                         prefix prefix))
    (write-lines (merge-pathnames (format nil "~Asystems.txt" dist) www)
                 "# project system-file system-name dependencies"
                 "qlib qlib qlib")
    archive))

(defun call-with-dist-server (www function)
  "Call FUNCTION with every download served from WWW. A file which isn't there fails."
  (let ((get (fdefinition 'qlot/http:get))
        (fetch (fdefinition 'qlot/http:fetch))
        (schemes (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
    (labels ((file (url)
               (let ((url (princ-to-string url)))
                 (or (uiop:file-exists-p
                      (merge-pathnames (subseq url (1+ (position #\/ url :start (+ 3 (search "://" url)))))
                                       www))
                     (error "Not found: ~A" url))))
             (download (url destination &rest args)
               (declare (ignore args))
               (uiop:copy-file (file url) destination)
               (values nil (probe-file destination))))
      (unwind-protect
           (progv (list schemes)
               (list (mapcar (lambda (entry) (cons (car entry) #'download))
                             (symbol-value schemes)))
             (setf (fdefinition 'qlot/http:get)
                   (lambda (url &rest args)
                     (declare (ignore args))
                     (open (file url)))
                   (fdefinition 'qlot/http:fetch) #'download)
             (funcall function))
        (setf (fdefinition 'qlot/http:get) get
              (fdefinition 'qlot/http:fetch) fetch)))))

(defun call-with-failed-update (qlfile-lines function)
  "Install a project of QLFILE-LINES, then update qlib with its new archive not downloadable.
FUNCTION is called with the network back."
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (www (merge-pathnames "www/" root))
           (qlfile (merge-pathnames "project/qlfile" root))
           (home (merge-pathnames "project/.qlot/" root)))
      (publish www "2026-01-01" 1)
      (apply #'write-lines qlfile qlfile-lines)
      (flet ((install ()
               (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                   :install-deps nil :concurrency 1))
             (update ()
               (qlot/install:update-qlfile qlfile :quicklisp-home home :projects '("qlib")
                                                  :install-deps nil :concurrency 1))
             (system-file ()
               (qlot/utils/ql:with-quicklisp-home home
                 (let ((system (uiop:symbol-call :ql-dist :find-system "qlib")))
                   (and system
                        (uiop:symbol-call :ql-dist :installed-asdf-system-file system))))))
        (call-with-dist-server www #'install)
        (let ((archive (publish www "2026-02-01" 2))
               (kept (merge-pathnames "kept.tgz" root)))
          (rename-file archive kept)
          (ok (signals (call-with-dist-server www #'update)))
          (uiop:copy-file kept archive))
        (call-with-dist-server www (lambda ()
                                     (funcall function #'install #'update #'system-file)))))))

#-win32
(deftest test-install-after-retried-update
  (call-with-failed-update
   '("(:qlot-version \"2.0\")"
     "(:dists"
     "  (:quicklisp))"
     "(:overrides"
     "  (\"qlib\"))")
   (lambda (install update system-file)
     ;; The dist is already of the new version, so this installs no release.
     (funcall update)
     (funcall install)
     (ok (search "qlib-2" (namestring (funcall system-file)))))))

#-win32
(deftest test-install-after-failed-update-of-ql-dist
  (call-with-failed-update
   '("(:qlot-version \"2.0\")"
     "(:dists"
     "  (:dist \"quicklisp\" \"https://beta.quicklisp.org/dist/quicklisp.txt\"))"
     "(:overrides"
     "  (\"qlib\" :ql-dist \"quicklisp\"))")
   (lambda (install update system-file)
     (declare (ignore update))
     (funcall install)
     (ok (search "qlib-1" (namestring (funcall system-file)))))))

#-win32
(deftest test-install-with-an-empty-cached-source
  (call-with-project
   (lambda (&key home install system-file old-archive &allow-other-keys)
     (call-with-fake-network nil nil install)
     (let ((cached (truename (merge-pathnames "dists/mylib/software/mylib-aaa1111/" home))))
       (delete-directory-tree cached)
       (ensure-directories-exist cached))
     (call-with-fake-network "aaa1111" old-archive install)
     (ok (funcall system-file "mylib")))))
