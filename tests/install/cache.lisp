(defpackage #:qlot-tests/install/cache
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/source/base
                #:make-source)
  (:import-from #:qlot/install
                #:source-dist-path
                #:register-dist-with-quicklisp
                #:invalidate-broken-dist
                #:format-cache-status)
  (:import-from #:qlot/cache
                #:validate-dist-installation))
(in-package #:qlot-tests/install/cache)

(deftest source-dist-path-test
  (with-tmp-directory (tmp)
    (let* ((qlhome (merge-pathnames #P".qlot/" tmp))
           (source (make-source :ql "quicklisp" :latest))
           (path (source-dist-path source qlhome)))
      (ok (uiop:pathname-equal path
                               (merge-pathnames #P"dists/quicklisp/" qlhome))))))

(deftest register-dist-with-quicklisp-test
  (with-tmp-directory (tmp)
    (let* ((qlhome (merge-pathnames #P".qlot/" tmp))
           (dist-dir (merge-pathnames #P"dists/example/" qlhome))
           (source (make-source :dist "example" "https://example.com/dist.txt")))
      (ensure-directories-exist dist-dir)
      (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
        (with-open-file (out (merge-pathnames file dist-dir)
                             :direction :output
                             :if-does-not-exist :create
                             :if-exists :supersede)
          (write-line "dummy" out)))
      (register-dist-with-quicklisp source qlhome)
      (ok (uiop:file-exists-p (merge-pathnames "enabled.txt" dist-dir)))
      (ok (uiop:file-exists-p (merge-pathnames "preference.txt" dist-dir)))
      (ok (search "example"
                  (uiop:read-file-string (merge-pathnames "enabled.txt" dist-dir))))
      (ok (search "100"
                  (uiop:read-file-string (merge-pathnames "preference.txt" dist-dir)))))))

(deftest invalidate-broken-dist-test
  (with-tmp-directory (tmp)
    (let* ((qlhome (merge-pathnames #P".qlot/" tmp))
           (dist-dir (merge-pathnames #P"dists/broken/" qlhome)))
      (ensure-directories-exist dist-dir)
      (with-open-file (out (merge-pathnames "distinfo.txt" dist-dir)
                           :direction :output
                           :if-does-not-exist :create)
        (write-line "dummy" out))
      (ok (uiop:directory-exists-p dist-dir))
      (invalidate-broken-dist dist-dir)
      (ng (uiop:directory-exists-p dist-dir)))))

(deftest broken-symlink-recovery-test
  (testing "invalidate-broken-dist removes dist directory when symlinks are broken"
    (with-tmp-directory (tmp)
      (let* ((qlhome (merge-pathnames #P".qlot/" tmp))
             (dist-dir (merge-pathnames #P"dists/example/" qlhome))
             (software-dir (merge-pathnames #P"software/" dist-dir))
             (cache-dir (merge-pathnames #P"cache/" tmp))
             (cached-lib (merge-pathnames #P"mylib/" cache-dir))
             (link-path (merge-pathnames #P"mylib" software-dir)))
        ;; Setup: Create cache directory with content
        (ensure-directories-exist cached-lib)
        (with-open-file (out (merge-pathnames "main.lisp" cached-lib)
                             :direction :output
                             :if-does-not-exist :create)
          (write-line "(defpackage :mylib)" out))
        ;; Create dist directory with required files
        (ensure-directories-exist software-dir)
        (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
          (with-open-file (out (merge-pathnames file dist-dir)
                               :direction :output
                               :if-does-not-exist :create)
            (write-line "dummy" out)))
        ;; Create symlink from software dir to cached lib
        (qlot/cache:create-symlink cached-lib link-path)
        ;; Verify installation is valid while cache exists
        (ok (validate-dist-installation dist-dir)
            "Installation should be valid with intact symlink")
        ;; Simulate user deleting the global cache
        (uiop:delete-directory-tree cache-dir :validate t)
        ;; Verify installation is now invalid (broken symlink)
        #-win32
        (ng (validate-dist-installation dist-dir)
            "Installation should be invalid after cache deletion")
        ;; Verify invalidate-broken-dist removes the broken dist
        (ok (uiop:directory-exists-p dist-dir)
            "Dist directory should exist before invalidation")
        (invalidate-broken-dist dist-dir)
        (ng (uiop:directory-exists-p dist-dir)
            "Dist directory should be removed after invalidation")))))

(deftest format-cache-status-test
  (let ((source (make-source :ql "alexandria" :latest)))
    (setf (qlot/source/base:source-version source) "20250622")
    (testing "Cache hit shows 'from cache'"
      (let ((message (format-cache-status source :hit :new 0.5f0)))
        (ok (search "alexandria" message))
        (ok (search "from cache" message))
        (ok (search "Installed" message))))
    (testing "Cache miss shows no 'from cache'"
      (let ((message (format-cache-status source :miss :new 0.5f0)))
        (ok (search "alexandria" message))
        (ng (search "from cache" message))
        (ok (search "Installed" message))))
    (testing "Update shows 'Updated'"
      (let ((message (format-cache-status source :hit :update 0.5f0)))
        (ok (search "Updated" message))
        (ok (search "from cache" message))))))

(defun seed-github-ref-cache (directory repos ref version)
  (let ((source (make-source :github repos :ref ref))
        (dist-path (merge-pathnames "seed/" directory)))
    (setf (qlot/source/base:source-version source) version)
    (ensure-directories-exist (merge-pathnames (format nil "software/quicklisp-~A/" ref)
                                               dist-path))
    (uiop:with-output-file (out (merge-pathnames "distinfo.txt" dist-path)
                                :if-exists :supersede)
      (format out "name: quicklisp~%version: ~A~%" version))
    (dolist (file '("systems.txt" "releases.txt"))
      (uiop:with-output-file (out (merge-pathnames file dist-path))
        (write-line "#" out)))
    (qlot/cache:save-to-cache source dist-path)))

(defun call-without-http-fetches (function)
  (flet ((reject-fetch (&rest args)
           (error "Unexpected HTTP request to ~S" (first args))))
    (let* ((entry-points '(qlot/http:fetch qlot/http:get))
           (originals (mapcar #'symbol-function entry-points))
           (fetch-schemes (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
      (unwind-protect
           (progv (list fetch-schemes)
               (list (mapcar (lambda (entry) (cons (car entry) #'reject-fetch))
                             (symbol-value fetch-schemes)))
             (dolist (entry-point entry-points)
               (setf (symbol-function entry-point) #'reject-fetch))
             (funcall function))
        (mapc (lambda (entry-point original)
                (setf (symbol-function entry-point) original))
              entry-points originals)))))

(deftest install-github-ref-from-cache
  (dolist (ref '("aB23456789012345678901234567890123456789" "aB23456"))
    (with-tmp-directory (tmp)
      (let ((qlot/cache:*cache-directory* (merge-pathnames "cache/" tmp))
            (qlot/cache:*cache-enabled* t)
            (repos "owner/quicklisp")
            (version (concatenate 'string "github-" ref)))
        (seed-github-ref-cache tmp repos ref version)
        (dolist (locked '(nil t))
          (testing (format nil "Install ref ~A ~:[without~;with~] a lock" ref locked)
            (let* ((root (merge-pathnames (if locked "locked/" "unlocked/") tmp))
                   (qlfile (ensure-directories-exist (merge-pathnames "qlfile" root)))
                   (home (merge-pathnames ".qlot/" root)))
              (uiop:with-output-file (out qlfile)
                (format out "github ~A :ref ~A~%" repos ref))
              (when locked
                (uiop:with-output-file (out (merge-pathnames "qlfile.lock" root))
                  (prin1 `("quicklisp" . (:class qlot/source/github:source-github
                                         :initargs (:repos ,repos :ref ,ref :branch nil :tag nil)
                                         :version ,version))
                         out)))
              (call-without-http-fetches
               (lambda ()
                 (handler-case
                     (progn
                       (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                          :install-deps nil :concurrency 1)
                       (qlot/utils/ql:with-quicklisp-home home
                         (let ((dist (uiop:symbol-call :ql-dist :find-dist "quicklisp")))
                           (ok (and dist (string= version (uiop:symbol-call :ql-dist :version dist))))))
                       (ok (equal version
                                  (getf (cdr (first (uiop:read-file-forms
                                                     (merge-pathnames "qlfile.lock" root))))
                                        :version))))
                   (unbound-slot (condition)
                     (ok nil (princ-to-string condition)))))))))))))

#+sbcl
(defun release-cache-child-registry ()
  `(:source-registry
    (:directory ,(asdf:system-source-directory :qlot))
    ,@(loop for name in (asdf:already-loaded-systems)
            for system = (asdf:find-system name nil)
            for directory = (and system (asdf:system-source-directory system))
            when directory collect (list :directory directory) into directories
            finally (return (remove-duplicates directories :test #'equal)))
    :ignore-inherited-configuration))

#+sbcl
(defun run-release-cache-child (home cache-directory &key no-cache forms)
  (let ((script (merge-pathnames "release-cache-child.lisp" home))
        (environment
          (remove-if (lambda (entry)
                       (some (lambda (prefix) (uiop:string-prefix-p prefix entry))
                             '("QLOT_NO_CACHE=" "QLOT_CACHE_DIRECTORY=")))
                     (sb-ext:posix-environ))))
    (push (concatenate 'string "QLOT_CACHE_DIRECTORY="
                       (uiop:native-namestring cache-directory))
          environment)
    (when no-cache
      (push "QLOT_NO_CACHE=1" environment))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (write-line "(require :asdf)" out)
      (when (member :ros.init *features*)
        (let ((fasls (make-pathname :directory (append (pathname-directory home) '("fasls"))
                                    :defaults home)))
          (format out "(asdf:initialize-output-translations '~S)~%"
                  `(:output-translations
                    (t (,fasls :**/ :*.*.*))
                    :ignore-inherited-configuration))))
      (write-line "(defun report-redefinition (warning)
                     (format *error-output* \"~&WARNING: ~A~%\" warning)
                     (muffle-warning warning))" out)
      (dolist (form (cons (format nil "(load ~S)" (merge-pathnames "setup.lisp" home)) forms))
        (format out "(handler-bind ((sb-kernel:redefinition-warning #'report-redefinition))
                       ~A)~%" form)))
    (uiop:with-temporary-file (:pathname stderr :directory home)
      (let ((process (sb-ext:run-program
                      (namestring sb-ext:*runtime-pathname*)
                      (list "--noinform" "--script" (uiop:native-namestring script))
                      :environment environment
                      :output nil :error stderr :if-error-exists :supersede)))
        (values (sb-ext:process-exit-code process)
                (uiop:read-file-string stderr))))))

#+sbcl
(defun make-release-cache-quicklisp-home (home)
  (qlot/install/quicklisp::install-quicklisp-from-subdir home)
  (qlot/install/quicklisp::copy-local-init-files home)
  (with-open-file (out (merge-pathnames "source-registry.conf" home)
                       :direction :output)
    (prin1 (release-cache-child-registry) out)))

#+sbcl
(defun check-release-cache-child (home cache-directory forms &key no-cache)
  (multiple-value-bind (code stderr)
      (run-release-cache-child home cache-directory :forms forms :no-cache no-cache)
    (ok (zerop code) (if (zerop code) "Child exited successfully" stderr))
    (let ((warning (find-if (lambda (line) (search "redefining QL-DIST:" line))
                            (uiop:split-string stderr :separator '(#\Newline)))))
      (ng warning (or warning "No Quicklisp method redefinition warning")))))

#+sbcl
(defparameter *release-install-method-form*
  "(find-method #'ql-dist:install '(:around) (list (find-class 'ql-dist:release)))")

#+sbcl
(defparameter *stub-release-install-form*
  "(progn
     (defvar *primary-calls* 0)
     (handler-bind ((sb-kernel:redefinition-warning #'muffle-warning))
       (defmethod ql-dist:install ((release ql-dist:release))
         (incf *primary-calls*)))
     (defparameter *release* (allocate-instance (find-class 'ql-dist:release))))")

#+sbcl
(defparameter *check-cli-release-cache-form*
  "(progn
     (defvar *cli-calls* 0)
     (defvar *local-calls* 0)
     (setf (symbol-function 'qlot/install::release-cache-install-around)
           (lambda (release next)
             (declare (ignore release))
             (incf *cli-calls*)
             (funcall next))
           (symbol-function 'qlot/local-init/cache::release-cache-install-impl)
           (lambda (release next)
             (declare (ignore release))
             (incf *local-calls*)
             (funcall next)))
     (flet ((check-calls (primary)
              (assert (= *primary-calls* primary))
              (assert (= *cli-calls* 1))
              (assert (zerop *local-calls*))))
       (let ((qlot/cache:*cache-enabled* t))
         (qlot/install:with-release-cache (ql-dist:install *release*))
         (check-calls 1)
         (ql-dist:install *release*)
         (check-calls 2)
         (qlot/install:with-release-cache
           (let ((qlot/cache:*cache-enabled* nil))
             (ql-dist:install *release*)))
         (check-calls 3))))")

#+sbcl
(deftest release-cache-method-load-order
  (with-tmp-directory (tmp)
    (let* ((home (merge-pathnames "quicklisp/" tmp))
           (cache-directory (merge-pathnames "cache/" tmp))
           (local-init (merge-pathnames "local-init/qlot-30-cache.lisp" home))
           (load-cli '("(asdf:load-system :qlot/install)"
                       "(qlot/install::load-release-cache-method)"))
           (save-method (format nil "(defparameter *method* ~A)" *release-install-method-form*))
           (check-method (format nil "(assert (eq *method* ~A))" *release-install-method-form*))
           (check-dispatch (list *stub-release-install-form* *check-cli-release-cache-form*)))
      (make-release-cache-quicklisp-home home)
      (testing "Quicklisp setup before the CLI"
        (check-release-cache-child
         home cache-directory
         (append (list save-method) load-cli
                 (list "(dolist (class '(ql-dist:release ql-dist:dist))
                          (assert (find-method #'ql-dist:uninstall '(:around)
                                               (list (find-class class)))))")
                 check-dispatch (list check-method))))
      (testing "Quicklisp setup before the CLI with the Roswell feature"
        (let ((*features* (adjoin :ros.init *features*)))
          (check-release-cache-child home cache-directory load-cli)))
      (delete-file local-init)
      (testing "CLI before the cache local-init file"
        (check-release-cache-child
         home cache-directory
         (append load-cli
                 (list save-method
                       (format nil "(load ~S)"
                               (asdf:system-relative-pathname
                                :qlot "local-init/qlot-30-cache.lisp")))
                 check-dispatch (list check-method)))))))

#+sbcl
(deftest standalone-release-cache-method
  (with-tmp-directory (tmp)
    (let* ((home (merge-pathnames "quicklisp/" tmp))
           (local-init (merge-pathnames "local-init/qlot-30-cache.lisp" home))
           (cache-directory (merge-pathnames "cache/" tmp)))
      (make-release-cache-quicklisp-home home)
      (testing "Reloading local-init without qlot preserves the method"
        (check-release-cache-child
         home cache-directory
         (list (format nil "(let ((method ~A)) (load ~S) (assert (eq method ~A)))"
                       *release-install-method-form* local-init *release-install-method-form*)
               "(assert (not (find-package :qlot/install)))"
               "(let ((url (qlot/local-init/cache::canonicalize-dist-url
                            \"qlot://localhost/quicklisp.txt\")))
                  (assert (equal \"localhost/quicklisp\" url) (url)))")))
      (dolist (no-cache '(nil t))
        (testing (if no-cache "Standalone cache disabled" "Standalone cache enabled")
          (check-release-cache-child
           home cache-directory
           (list "(assert (not (find-package :qlot/install)))"
                 *stub-release-install-form*
                 (format nil "
(let ((local-calls 0))
  (setf (symbol-function 'qlot/local-init/cache::release-cache-install-impl)
        (lambda (release next)
          (declare (ignore release))
          (incf local-calls)
          (funcall next)))
  (ql-dist:install *release*)
  (assert (= *primary-calls* 1))
  (assert (= local-calls ~D)))"
                         (if no-cache 0 1)))
           :no-cache no-cache))))))

#+sbcl
(deftest disabled-release-cache-method
  (with-tmp-directory (tmp)
    (let ((home (merge-pathnames "quicklisp/" tmp))
          (cache-directory (merge-pathnames "cache/" tmp))
          (local-init (asdf:system-relative-pathname
                       :qlot "local-init/qlot-30-cache.lisp")))
      (make-release-cache-quicklisp-home home)
      (delete-file (merge-pathnames "local-init/qlot-30-cache.lisp" home))
      (check-release-cache-child
       home cache-directory
       (list *stub-release-install-form*
             "(progn
                (defvar *existing-wrapper-calls* 0)
                (defmethod ql-dist:install :around ((release ql-dist:release))
                  (incf *existing-wrapper-calls*)
                  (call-next-method)))"
             (format nil "(let ((method ~A))
                            (load ~S)
                            (ql-dist:install *release*)
                            (let ((same-method (eq method ~A)))
                              (assert (and same-method
                                           (= *existing-wrapper-calls* 1)
                                           (= *primary-calls* 1))
                                      ()
                                      \"same-method=~~A, existing-wrapper-calls=~~A, primary-calls=~~A\"
                                      same-method *existing-wrapper-calls* *primary-calls*)))"
                     *release-install-method-form* local-init *release-install-method-form*))
       :no-cache t))))

(defun write-lines (path &rest lines)
  (uiop:with-output-file (out (ensure-directories-exist path) :if-exists :supersede)
    (format out "~{~A~%~}" lines)))

(defun seed-switch-cache (tmp source version &key archive (prefix (format nil "mylib-~A" version)))
  "Cache VERSION of SOURCE's dist and of its only release, without the network.
With ARCHIVE, the release is left out of the cache and the dist lists that file."
  (let* ((name (qlot/source/base:source-dist-name source))
         (url (format nil "http://example.invalid/~A.txt" name))
         (md5 (if archive
                  (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 archive))
                  (format nil "md5-~A" version)))
         (size (if archive
                   (with-open-file (in archive :element-type '(unsigned-byte 8))
                     (file-length in))
                   1))
         (dist-path (merge-pathnames (format nil "seed-~A/" version) tmp)))
    (setf (qlot/source/base:source-version source) version)
    (write-lines (merge-pathnames "distinfo.txt" dist-path)
                 (format nil "name: ~A" name)
                 (format nil "version: ~A" version)
                 (format nil "distinfo-subscription-url: ~A" url)
                 (format nil "canonical-distinfo-url: ~A" url)
                 "release-index-url: http://example.invalid/releases.txt"
                 "system-index-url: http://example.invalid/systems.txt")
    (write-lines (merge-pathnames "releases.txt" dist-path)
                 "# project url size file-md5 content-sha1 prefix [system-file1..]"
                 (format nil "mylib http://example.invalid/mylib-~A.tgz ~A ~A sha1 ~A mylib.asd"
                         version size md5 prefix))
    (write-lines (merge-pathnames "systems.txt" dist-path)
                 "# project system-file system-name [dependency1..dependencyN]"
                 "mylib mylib mylib"
                 ;; A system which only this version has
                 (format nil "mylib mylib mylib-~A" version))
    (qlot/cache:save-to-cache source dist-path)
    (let ((release-path (qlot/cache:release-cache-path (qlot/cache:canonicalize-dist-url url)
                                                       "mylib" md5)))
      (unless archive
        (write-lines (merge-pathnames (format nil "~A/mylib.asd" prefix) release-path)
                     (format nil "(defsystem \"mylib\" :version \"~A\")" version)))
      release-path)))

(defun seed-empty-quicklisp-cache (tmp)
  "Cache an empty \"quicklisp\" dist, which every qlfile includes, and return its source."
  (let ((source (make-source :dist "quicklisp" "http://example.invalid/quicklisp.txt"))
        (dist-path (merge-pathnames "seed-quicklisp/" tmp)))
    (setf (qlot/source/base:source-version source) "2000-01-01")
    (write-lines (merge-pathnames "distinfo.txt" dist-path)
                 "name: quicklisp"
                 "version: 2000-01-01"
                 "distinfo-subscription-url: http://example.invalid/quicklisp.txt"
                 "release-index-url: http://example.invalid/releases.txt"
                 "system-index-url: http://example.invalid/systems.txt")
    (write-lines (merge-pathnames "releases.txt" dist-path) "#")
    (write-lines (merge-pathnames "systems.txt" dist-path) "#")
    (qlot/cache:save-to-cache source dist-path)
    source))

(deftest switch-to-cached-version
  (dolist (arguments '((:dist "example" "http://example.invalid/example.txt")
                       (:ql "mylib" :latest)
                       (:ultralisp "mylib")))
    (testing (format nil "~(~A~) source" (first arguments))
      (with-tmp-directory (tmp)
        (let* ((qlot/cache:*cache-directory* (merge-pathnames "cache/" tmp))
               (qlot/cache:*cache-enabled* t)
               (source (apply #'make-source arguments))
               (quicklisp (seed-empty-quicklisp-cache tmp))
               (qlfile (merge-pathnames "project/qlfile" tmp))
               (home (merge-pathnames "project/.qlot/" tmp)))
          (dolist (version '("2001-01-01" "2002-02-02"))
            (seed-switch-cache tmp source version))
          (write-lines qlfile
                       "dist quicklisp http://example.invalid/quicklisp.txt"
                       (format nil "~(~A~) ~{~A~^ ~}"
                                      (first arguments)
                                      (remove :latest (rest arguments))))
          (call-without-http-fetches
           (lambda ()
             ;; A, then B, then back to the cached A
             (dolist (version '("2001-01-01" "2002-02-02" "2001-01-01"))
               (setf (qlot/source/base:source-version source) version)
               (qlot/utils/qlot:dump-qlfile-lock
                (merge-pathnames "qlfile.lock" (uiop:pathname-directory-pathname qlfile))
                (list quicklisp source))
               (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                   :install-deps nil :concurrency 1)
               (qlot/utils/ql:with-quicklisp-home home
                 ;; What `ql:quickload` does for a system that is not installed yet
                 (qlot/install:with-release-cache
                   (uiop:symbol-call :ql-dist :ensure-installed
                                     (uiop:symbol-call :ql-dist :find-system "mylib")))
                 (let* ((system (uiop:symbol-call :ql-dist :find-system "mylib"))
                        (asd (uiop:symbol-call :ql-dist :installed-asdf-system-file system)))
                   (ok (and asd (search version (uiop:read-file-string asd)))
                       (format nil "Loads version ~A" version))
                 (ok (uiop:symbol-call :ql-dist :find-system (format nil "mylib-~A" version))
                     (format nil "Finds the system of version ~A" version))))))))))))

(defun call-with-local-download (archive function)
  "Call FUNCTION with every download answered by ARCHIVE."
  (call-without-http-fetches
   (lambda ()
     (flet ((copy-archive (url file &rest args)
              (declare (ignore url args))
              (uiop:copy-file archive file)
              (values nil (probe-file file))))
       (let ((fetch-schemes (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
         ;; CALL-WITHOUT-HTTP-FETCHES puts the original function back
         (setf (symbol-function 'qlot/http:fetch) #'copy-archive)
         (progv (list fetch-schemes)
             (list (mapcar (lambda (entry) (cons (car entry) #'copy-archive))
                           (symbol-value fetch-schemes)))
           (funcall function)))))))

(deftest switch-to-cached-version-sharing-a-directory-name
  (dolist (arguments '((:dist "example" "http://example.invalid/example.txt")
                       (:ql "mylib" :latest)
                       (:ultralisp "mylib")))
    (testing (format nil "~(~A~) source, only the metadata of the older version cached"
                     (first arguments))
      (with-tmp-directory (tmp)
        (let* ((qlot/cache:*cache-directory* (merge-pathnames "cache/" tmp))
               (qlot/cache:*cache-enabled* t)
               (source (apply #'make-source arguments))
               (quicklisp (seed-empty-quicklisp-cache tmp))
               (qlfile (merge-pathnames "project/qlfile" tmp))
               (home (merge-pathnames "project/.qlot/" tmp))
               (archive (merge-pathnames "mylib.tgz" tmp))
               (newer nil))
          (write-lines (merge-pathnames "archive/mylib/mylib.asd" tmp)
                       "(defsystem \"mylib\" :version \"2001-01-01\")")
          (write-lines (merge-pathnames "archive/mylib/older-only.lisp" tmp) ";; older")
          (uiop:run-program (list "tar" "czf" (uiop:native-namestring archive)
                                  "-C" (uiop:native-namestring (merge-pathnames "archive/" tmp))
                                  "mylib"))
          (seed-switch-cache tmp source "2001-01-01" :prefix "mylib" :archive archive)
          (setf newer (seed-switch-cache tmp source "2002-02-02" :prefix "mylib"))
          ;; As a release saved to the cache is
          (qlot/cache::make-directory-read-only newer)
          (write-lines qlfile
                       "dist quicklisp http://example.invalid/quicklisp.txt"
                       (format nil "~(~A~) ~{~A~^ ~}"
                               (first arguments)
                               (remove :latest (rest arguments))))
          (call-with-local-download
           archive
           (lambda ()
             (dolist (version '("2002-02-02" "2001-01-01"))
               (setf (qlot/source/base:source-version source) version)
               (qlot/utils/qlot:dump-qlfile-lock
                (merge-pathnames "qlfile.lock" (uiop:pathname-directory-pathname qlfile))
                (list quicklisp source))
               (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                   :install-deps nil :concurrency 1)
               (qlot/utils/ql:with-quicklisp-home home
                 (qlot/install:with-release-cache
                   (uiop:symbol-call :ql-dist :ensure-installed
                                     (uiop:symbol-call :ql-dist :find-system "mylib")))
                 (let* ((system (uiop:symbol-call :ql-dist :find-system "mylib"))
                        (asd (uiop:symbol-call :ql-dist :installed-asdf-system-file system)))
                   (ok (and asd (search version (uiop:read-file-string asd)))
                       (format nil "Loads version ~A" version)))))))
          (ok (search "2002-02-02"
                      (uiop:read-file-string (merge-pathnames "mylib/mylib.asd" newer)))
              "The newer version's cached release keeps its content")
          (ng (uiop:file-exists-p (merge-pathnames "mylib/older-only.lisp" newer))
              "Nothing is added to the newer version's cached release"))))))
