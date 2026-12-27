(defpackage #:qlot/install
  (:use #:cl)
  (:import-from #:qlot/install/no-dev
                #:select-development-entries)
  (:import-from #:qlot/install/quicklisp
                #:install-quicklisp
                #:install-local-init-files
                #:install-qlot-config-file)
  (:import-from #:qlot/source
                #:prepare-source
                #:source-dist
                #:source-dist-name
                #:source-local
                #:source-asdf
                #:source-asdf-remote-url
                #:source-project-name
                #:source-version
                #:source-install-url)
  (:import-from #:qlot/sectioned
                #:check-not-old-qlfile
                #:write-new-qlfile
                #:sectioned-qlfile-p)
  (:import-from #:qlot/parser
                #:read-qlfile-for-install
                #:parse-qlfile)
  (:import-from #:qlot/server
                #:with-qlot-server)
  (:import-from #:qlot/distify
                #:distify)
  (:import-from #:qlot/logger
                #:*debug*
                #:*enable-whisper*
                #:*terminal*
                #:message
                #:warn-masked
                #:without-linewrap)
  (:import-from #:qlot/secure-downloader
                #:with-secure-installer)
  (:import-from #:qlot/http)
  (:import-from #:qlot/proxy)
  (:import-from #:qlot/progress
                #:run-in-parallel
                #:progress)
  #+(and sbcl (not win32))
  (:import-from #:qlot/utils/cli
                #:*install-workers-alive-predicate*)
  (:import-from #:qlot/utils
                #:with-package-functions
                #:https-of)
  (:import-from #:qlot/utils/ql
                #:with-quicklisp-home)
  (:import-from #:qlot/utils/qlot
                #:dump-source-registry-conf
                #:write-qlfile-lock
                #:write-omitted-development-entries)
  (:import-from #:qlot/utils/project
                #:*qlot-directory*
                #:*default-qlfile*
                #:ensure-qlfile-pathname
                #:local-quicklisp-installed-p
                #:check-local-quicklisp
                #:local-quicklisp-home)
  (:import-from #:qlot/utils/dependencies
                #:project-dependencies-in-child-process)
  (:import-from #:qlot/utils/tmp
                #:tmp-directory
                #:with-tmp-directory
                #:delete-tmp-directory)
  (:import-from #:qlot/utils/git
                #:git-switch-tag
                #:git-clone)
  (:import-from #:qlot/cache
                #:*cache-enabled*
                #:*cache-directory*
                #:initialize-cache
                #:cache-exists-p
                #:restore-from-cache
                #:save-to-cache
                #:validate-dist-installation
                #:delete-directory-tree
                #:remove-path
                #:canonicalize-dist-url
                #:release-cache-exists-p
                #:restore-release-from-cache
                #:save-release-to-cache)
  (:import-from #:qlot/color
                #:color-text
                #:*enable-color*)
  (:import-from #:qlot/errors
                #:qlot-simple-error
                #:archive-md5-mismatch
                #:missing-projects
                #:qlfile-not-found)
  (:import-from #:bordeaux-threads)
  (:import-from #:ironclad)
  (:import-from #:lparallel)
  #+sbcl
  (:import-from #:sb-posix)
  (:export #:install-qlfile
           #:update-qlfile
           #:install-project
           #:update-project
           #:source-dist-path
           #:register-dist-with-quicklisp
           #:invalidate-broken-dist
           #:format-cache-status
           #:load-release-cache-method
           #:with-release-cache))
(in-package #:qlot/install)

;;;
;;; Release-level caching hook
;;;
;;; NOTE ON DOWNGRADE RISK:
;;; Release-level caching creates symlinks in .qlot/dists/*/software/ pointing
;;; to the shared release cache. Older Qlot versions do not have the :around
;;; methods on uninstall that replace symlinks before deletion. If a user
;;; downgrades Qlot after using this version, the old delete-directory-tree
;;; (which calls truename, resolving symlinks) could follow symlinks into the
;;; shared cache. The read-only permissions on cached files (set by
;;; make-directory-read-only) prevent actual data loss but may cause uninstall
;;; errors. Users downgrading should rm -rf .qlot/ and re-run qlot install.
;;;

(defun create-release-install-markers (release)
  "Create Quicklisp install markers for a release restored from cache.
This makes Quicklisp recognize the release as installed."
  (with-package-functions #:ql-dist (dist base-directory
                                     system-files install-metadata-file
                                     provided-systems find-system-in-dist)
    (let ((dist (dist release))
          (tracking (install-metadata-file release)))
      ;; Write release tracking file
      (ensure-directories-exist tracking)
      (with-open-file (stream tracking
                              :direction :output
                              :if-exists :supersede)
        (write-line (uiop:symbol-call '#:ql-setup '#:qenough (base-directory release)) stream))
      ;; Write system tracking files
      (let ((provided (provided-systems release)))
        (dolist (file (system-files release))
          (let ((system (find-system-in-dist (pathname-name file) dist)))
            (when (member system provided)
              (let ((system-tracking (install-metadata-file system))
                    (system-file (merge-pathnames file (base-directory release))))
                (ensure-directories-exist system-tracking)
                (with-open-file (stream system-tracking
                                        :direction :output
                                        :if-exists :supersede)
                  (write-line (uiop:symbol-call '#:ql-setup '#:qenough system-file)
                              stream))))))))))

(defun release-cache-arguments (release)
  (with-package-functions #:ql-dist (dist canonical-distinfo-url name archive-md5)
    (list (canonicalize-dist-url (canonical-distinfo-url (dist release)))
          (name release)
          (archive-md5 release))))

(defun release-cache-install-around (release next-method-fn)
  "Handle caching logic for release installation via :around method."
  (with-package-functions #:ql-dist (archive-url dist prefix relative-to)
    (when (uiop:string-prefix-p "qlot://" (archive-url release))
      (return-from release-cache-install-around (funcall next-method-fn)))
    (destructuring-bind (dist-url release-name archive-md5) (release-cache-arguments release)
      (unless dist-url
        (return-from release-cache-install-around (funcall next-method-fn)))
      (let ((prefix (prefix release))
            (software-dir (relative-to (dist release)
                                       (make-pathname :directory '(:relative "software")))))
        (cond
          ((release-cache-exists-p dist-url release-name archive-md5)
           (handler-case
               (progn
                 (restore-release-from-cache dist-url release-name archive-md5 software-dir prefix)
                 (create-release-install-markers release)
                 release)
             (error ()
               (funcall next-method-fn))))
          (t
           (funcall next-method-fn)
           (handler-case
               (save-release-to-cache dist-url release-name archive-md5 software-dir prefix)
             ((or error storage-condition) (e)
               (warn-masked "Failed to cache release ~A: ~A" release-name e)))
           release))))))

(defvar *release-cache-active* nil
  "When T, the release-level cache :around method performs caching.")

(defvar *release-cache-method-loaded* nil
  "When T, the CLI release cache hook and uninstall methods are installed.")

(defun enable-cli-release-cache ()
  ;; An earlier Qlot's local-init file may have been loaded, which doesn't check archives.
  (unless (uiop:find-symbol* '#:setup-archive-check-method '#:qlot/local-init/cache nil)
    (handler-bind (#+sbcl (sb-kernel:redefinition-warning #'muffle-warning))
      (load (asdf:system-relative-pathname :qlot #P"local-init/qlot-30-cache.lisp"))))
  (uiop:symbol-call '#:qlot/local-init/cache '#:setup-archive-check-method)
  (setf (symbol-value (uiop:find-symbol* '#:*archive-error-class* '#:qlot/local-init/cache))
        'archive-md5-mismatch
        (symbol-value (uiop:find-symbol* '#:*cache-directory-variable* '#:qlot/local-init/cache))
        '*cache-directory*)
  (uiop:symbol-call '#:qlot/local-init/cache '#:setup-release-cache-method)
  (setf (symbol-value (uiop:find-symbol* '#:*release-cache-install-hook* '#:qlot/local-init/cache))
        (lambda (release next-method)
          (if (and *release-cache-active* *cache-enabled*)
              (release-cache-install-around release next-method)
              (funcall next-method)))))

(defun use-delete-directory-tree-in-quicklisp ()
  "Make Quicklisp delete directory trees with Qlot's function, as its own follows links.
Quicklisp does it to uninstall and clean, and to replace software/ of a bundle."
  (let ((implementation (symbol-value (uiop:find-symbol* '#:*implementation* '#:ql-impl))))
    ;; The method is defined at load time, once the ql-impl-util package exists.
    #+mallet (declaim (mallet:suppress-next :no-eval))
    (eval
     `(defmethod ,(uiop:find-symbol* '#:%delete-directory-tree '#:ql-impl-util) :around
          ((implementation ,(class-name (class-of implementation))) pathname)
        (if (uiop:directory-pathname-p pathname)
            (delete-directory-tree pathname)
            (call-next-method))))))

(defun load-release-cache-method ()
  "Set up the archive check, release-level caching and the corresponding uninstall methods.
Caching itself is left to WITH-RELEASE-CACHE, so this is also for when the cache is disabled.
Should be called after Quicklisp is loaded."
  (unless *release-cache-method-loaded*
    (let ((uninstall-sym (uiop:intern* '#:uninstall '#:ql-dist))
          (release-sym (uiop:intern* '#:release '#:ql-dist))
          (dist-class-sym (uiop:intern* '#:dist '#:ql-dist))
          (base-directory-sym (uiop:intern* '#:base-directory '#:ql-dist))
          (local-archive-file-sym (uiop:intern* '#:local-archive-file '#:ql-dist)))
      ;; Patch release-level uninstall to handle cache artifacts:
      ;; - Missing archive files (from cache restoration)
      ;; - Symlinked release directories (from release-level cache)
      ;; The method is defined at load time, once the ql-dist package exists.
      #+mallet (declaim (mallet:suppress-next :no-eval))
      (eval
       `(defmethod ,uninstall-sym :around ((release ,release-sym))
          (let ((archive-file (,local-archive-file-sym release)))
            (unless (probe-file archive-file)
              (ensure-directories-exist archive-file)
              (with-open-file (out archive-file :direction :output :if-does-not-exist :create))))
          ;; Replace symlinked release directory with an empty real directory
          ;; so that Quicklisp's delete-directory-tree can rmdir it normally.
          ;; NOTE: We must delete the archive file BEFORE replacing the symlink,
          ;; because once the symlink is replaced with an empty directory,
          ;; installedp returns NIL (system files are gone), and the primary
          ;; uninstall method skips deletion entirely.
          (let* ((base-dir (,base-directory-sym release))
                 (path (uiop:native-namestring base-dir)))
            (when (qlot/cache:symlink-p path)
              (uiop:delete-file-if-exists (,local-archive-file-sym release))
              (delete-directory-tree path)
              (ensure-directories-exist base-dir)))
          (call-next-method)))
      ;; Patch dist-level uninstall to handle symlinked release directories.
      ;; When a dist is uninstalled, delete-directory-tree is called on the entire
      ;; dist directory. Symlinks in software/ would otherwise cause rmdir to fail
      ;; with ENOTEMPTY (SBCL's (directory ... :resolve-symlinks nil) does not
      ;; enumerate symlinks-to-directories on macOS) and would have followed
      ;; symlinks into the shared cache directory via truename.
      ;;
      ;; We unconditionally sweep software/ for symlinks (including orphans not
      ;; tracked in provided-releases, which accumulate when the dist metadata
      ;; gets out of sync with the on-disk state).
      ;; The method is defined at load time, once the ql-dist package exists.
      #+mallet (declaim (mallet:suppress-next :no-eval))
      (eval
       `(defmethod ,uninstall-sym :around ((dist ,dist-class-sym))
          (let ((base-dir (,base-directory-sym dist)))
            (unless (qlot/cache:symlink-p base-dir)
              (qlot/cache:remove-symlinks-in-directory (merge-pathnames "software/" base-dir))))
          (call-next-method))))
    (use-delete-directory-tree-in-quicklisp)
    (enable-cli-release-cache)
    (setf *release-cache-method-loaded* t)))

(defmacro with-release-cache (&body body)
  "Execute BODY with release-level caching enabled."
  `(cond
     (*cache-enabled*
      (let ((*release-cache-active* t))
        ,@body))
     (t
      ,@body)))

(defun archive-prefetch-job (release)
  (with-package-functions #:ql-dist (installedp archive-url local-archive-file archive-size archive-md5)
    (unless (installedp release)
      (let ((url (archive-url release)))
        (when (or (uiop:string-prefix-p "http://" url)
                  (uiop:string-prefix-p "https://" url))
          (let ((target (local-archive-file release)))
            (unless (or (probe-file target)
                        (and *cache-enabled*
                             (apply #'release-cache-exists-p (release-cache-arguments release))))
              (list (https-of url) target (archive-size release) (archive-md5 release)))))))))

(defun prefetch-archive (job)
  (destructuring-bind (url target expected-size expected-md5) job
    (handler-case
        (#+sbcl sb-sys:without-interrupts #-sbcl progn
          (uiop:with-temporary-file (:pathname temporary
                                    :directory (uiop:pathname-directory-pathname target)
                                    :type (pathname-type target)
                                    :prefix "qlot-prefetch-")
            (#+sbcl sb-sys:with-local-interrupts #-sbcl progn
              (qlot/http:fetch url temporary))
            (when (and (with-open-file (stream temporary :element-type '(unsigned-byte 8))
                         (= (file-length stream) expected-size))
                       (string-equal (ironclad:byte-array-to-hex-string
                                      (ironclad:digest-file :md5 temporary))
                                     expected-md5)
                       (not (probe-file target)))
              (rename-file temporary target))))
      (error () nil))))

#-(or ecl clasp win32)
(defun prefetch-archives-in-parallel (jobs workers)
  (let ((lock (bt2:make-lock))
        (threads nil)
        (cancelled nil)
        (completed nil))
    (flet ((prefetch (job)
             (with-simple-restart (cancel-prefetch "Cancel this archive prefetch.")
               (when (bt2:with-lock-held (lock)
                       (unless cancelled
                         (pushnew (bt2:current-thread) threads)
                         t))
                 (prefetch-archive job)))))
      (#+sbcl sb-sys:without-interrupts #-sbcl progn
        (let ((lparallel:*kernel*
                (lparallel:make-kernel workers
                                       :bindings (list* (cons 'qlot/proxy:*proxy* qlot/proxy:*proxy*)
                                                        (cons '*debug* *debug*)
                                                        bt2:*default-special-bindings*))))
          (unwind-protect
               (#+sbcl sb-sys:with-local-interrupts #-sbcl progn
                 (lparallel:pmapc #'prefetch jobs)
                 (setf completed t))
            (unwind-protect
                 (unless completed
                   (bt2:with-lock-held (lock)
                     (setf cancelled t))
                   (dolist (thread threads)
                     (bt2:interrupt-thread thread
                                           (lambda ()
                                             (let ((restart (find-restart 'cancel-prefetch)))
                                               (when restart
                                                 (invoke-restart restart)))))))
              (lparallel:end-kernel :wait t))))))))

(defun prefetch-dependency-archives (releases concurrency)
  (let* ((jobs (remove-duplicates (remove nil (mapcar #'archive-prefetch-job releases))
                                 :key #'second :test #'uiop:pathname-equal :from-end t))
         (workers (min (length jobs) (max 1 (min 4 (or concurrency 4))))))
    (declare (ignorable workers))
    (cond
      #-(or ecl clasp win32)
      ((< 1 workers)
       (prefetch-archives-in-parallel jobs workers))
      (t (mapc #'prefetch-archive jobs)))))

(defun install-dependencies (project-root qlhome &key concurrency (dependency-names nil supplied-p))
  (with-quicklisp-home qlhome
    (let ((all-dependencies (with-package-functions #:ql-dist (find-system)
                              (mapcar #'find-system
                                      (if supplied-p
                                          dependency-names
                                          (project-dependencies-in-child-process project-root qlhome))))))
      (with-package-functions #:ql-dist (ensure-installed release name)
        (let ((releases (delete-duplicates
                         (mapcar #'release all-dependencies)
                         :key #'name
                         :test 'equal)))
          (message "Ensuring ~D ~:*dependenc~[ies~;y~:;ies~] installed." (length releases))
          (prefetch-dependency-archives releases concurrency)
          (with-release-cache
            (mapc #'ensure-installed releases)))))))

(defun install-qlfile (qlfile &key quicklisp-home
                                   (install-deps t)
                                   no-dev
                                   concurrency)
  (unless (uiop:file-exists-p qlfile)
    (restart-case
        (error 'qlfile-not-found :path qlfile)
      (create-qlfile ()
        (write-new-qlfile qlfile))))
  (when (sectioned-qlfile-p qlfile)
    (parse-qlfile qlfile))

  (let* ((project-root (uiop:pathname-directory-pathname qlfile))
         (quicklisp-home (if quicklisp-home
                             (uiop:ensure-directory-pathname quicklisp-home)
                             (local-quicklisp-home project-root)))
         (quicklisp-loaded-p (find-package '#:ql)))

    (multiple-value-bind (sources omitted dist-systems)
        (when (and no-dev (sectioned-qlfile-p qlfile))
          (with-tmp-directory (staging)
            (unless (find-package '#:ql)
              (install-quicklisp staging)
              (load (merge-pathnames #P"setup.lisp" staging)))
            (with-secure-installer ()
              (select-development-entries qlfile quicklisp-home staging))))
      (cond
        ((not (local-quicklisp-installed-p project-root))
         (install-quicklisp quicklisp-home))
        (t
         (install-local-init-files quicklisp-home)
         (install-qlot-config-file quicklisp-home)))

      (unless quicklisp-loaded-p
        (load (merge-pathnames #P"setup.lisp" quicklisp-home)))

      (load-release-cache-method)

      (without-linewrap ()
        (with-secure-installer ()
          (apply-qlfile-to-qlhome qlfile quicklisp-home
                                  :sources sources :omitted omitted
                                  :concurrency concurrency)
          (when install-deps
            (apply #'install-dependencies project-root quicklisp-home :concurrency concurrency
                   (when sources (list :dependency-names (mapcar #'cdr dist-systems))))))))

    (message "Successfully installed.")))

(defun update-qlfile (qlfile &key quicklisp-home
                                  projects
                                  (install-deps t)
                                  concurrency)
  (unless (uiop:file-exists-p qlfile)
    (error 'qlfile-not-found :path qlfile))
  ;; Updating rewrites qlfile.lock from qlfile, so it's for sections only.
  (check-not-old-qlfile qlfile)
  (when (sectioned-qlfile-p qlfile)
    (parse-qlfile qlfile))

  (let* ((project-root (uiop:pathname-directory-pathname qlfile))
         (quicklisp-home (if quicklisp-home
                             (uiop:ensure-absolute-pathname quicklisp-home)
                             (local-quicklisp-home project-root))))

    (check-local-quicklisp project-root)

    (unless (find-package '#:ql)
      (load (merge-pathnames #P"setup.lisp" quicklisp-home)))

    (load-release-cache-method)

    (without-linewrap ()
      (with-secure-installer ()
        (apply-qlfile-to-qlhome qlfile quicklisp-home
                                :ignore-lock t
                                :projects projects
                                :concurrency concurrency)

        ;; Install project dependencies
        (when install-deps
          (install-dependencies project-root quicklisp-home :concurrency concurrency))))

    (message "Successfully installed.")))

(defun roswell-script-filename (script)
  (file-namestring
   (make-pathname :name (pathname-name script)
                  :type #+unix (unless (equalp (pathname-type script) "ros")
                                 (pathname-type script))
                        #-unix (pathname-type script))))

(defun install-release-roswell-scripts (release &key only)
  (let* ((qlhome (symbol-value (intern (string '#:*quicklisp-home*) '#:ql)))
         (ros-dir (merge-pathnames #P"roswell/" (uiop:symbol-call '#:ql-dist '#:base-directory release)))
         (bin-dir (merge-pathnames #P"bin/" qlhome))
         (scripts (uiop:directory-files ros-dir "*.*")))
    (when scripts
      (ensure-directories-exist bin-dir)
      (dolist (script scripts)
        (let ((to (merge-pathnames (roswell-script-filename script) bin-dir)))
          (when (or (null only) (member (file-namestring to) only :test #'equal))
            (uiop:with-output-file (out to
                                        :if-exists :supersede
                                        :if-does-not-exist :create)
              (format out "#!/bin/sh
CURRENT=$(dirname $0)
cd \"$CURRENT/../..\"
ROOT=$(pwd)
export QUICKLISP_HOME=\"$CURRENT/../\"
exec /bin/sh \"$CURRENT/../~A\" \"$@\"
"
                      ;; Use ros-dir (the symlink path under qlhome) to construct the relative path,
                      ;; not (namestring script) which may resolve through symlinks to the cache directory
                      (subseq (namestring (make-pathname :name (pathname-name script)
                                                        :type (pathname-type script)
                                                        :defaults ros-dir))
                              (length (namestring qlhome)))))
            #+(and sbcl (not win32)) (sb-posix:chmod to #o700))))))
  (values))

(defun install-release (release)
  (with-release-cache
    (uiop:symbol-call '#:ql-dist '#:ensure-installed release))
  (install-release-roswell-scripts release)
  (values))

(defun install-all-releases (source)
  (unless (typep source 'source-dist)
    (with-package-functions #:ql-dist (find-dist provided-releases name)
      (let ((dist (find-dist (source-dist-name source))))
        (progress "Getting the list of releases.")
        (let ((releases (provided-releases dist)))
          (with-release-cache
            (dolist (release releases)
              (progress "Installing a new release ~S." (name release))
              (uiop:symbol-call '#:ql-dist '#:ensure-installed release)
              (install-release-roswell-scripts release))))))))

(defun install-source (source)
  (with-package-functions #:ql-dist (install-dist version)
    (progress "Installing the new dist.")
    (let ((new-dist (let ((*standard-output* (make-broadcast-stream)))
                      (install-dist (source-install-url source)
                                    :prompt nil
                                    :replace nil))))
      (setf (source-version source) (version new-dist))
      (install-all-releases source)
      new-dist)))

(defun update-source (source tmp-dir mark-installing)
  (with-package-functions #:ql-dist (find-dist update-in-place available-update version uninstall installed-releases)
    (let ((dist (find-dist (source-dist-name source))))
      (let ((new-dist (available-update dist)))
        (cond
          (new-dist
           (funcall mark-installing)
           (map nil #'uninstall (installed-releases dist))
           (distify source tmp-dir)
           (setf dist (find-dist (source-dist-name source))
                 new-dist (available-update dist))
           (let ((*trace-output* (make-broadcast-stream)))
             (update-in-place dist new-dist))
           (setf (source-version source) (version new-dist))
           (install-all-releases source)
           (progress :done "Updated dist ~S to version ~S."
                     (source-project-name source)
                     (source-version source)))
          (t
           (setf (source-version source) (version (find-dist (source-dist-name source))))
           (progress :done "No update on dist ~S version ~S"
                     (source-dist-name source)
                     (source-version source))))
        new-dist))))

(defun progress-indicator (current max &key label)
  (concatenate 'string
               (color-text :gray
                           (format nil "[~A/~A]"
                                   (format nil "~v,' d"
                                           (length (princ-to-string max))
                                           current)
                                   max))
               (format nil "~@[ ~A~]" label)))

(defun source-dist-path (source qlhome)
  (merge-pathnames
   (make-pathname :directory (list :relative "dists" (source-dist-name source)))
   qlhome))

(defun format-cache-status (source cache-status install-type elapsed-time)
  (format nil "~A ~S version ~S~A. (~,1Fs)"
          (ecase install-type
            (:new "Installed")
            (:update "Updated"))
          (source-project-name source)
          (source-version source)
          (ecase cache-status
            (:hit " from cache")
            (:miss "")
            (:skip "")
            (:disabled ""))
          elapsed-time))

(defun register-dist-with-quicklisp (source qlhome)
  (let* ((dist-path (source-dist-path source qlhome))
         (enabled (merge-pathnames "enabled.txt" dist-path))
         (preference (merge-pathnames "preference.txt" dist-path)))
    (ensure-directories-exist enabled)
    (with-open-file (out enabled
                         :direction :output
                         :if-does-not-exist :create
                         :if-exists :supersede)
      (write-line (source-dist-name source) out))
    (with-open-file (out preference
                         :direction :output
                         :if-does-not-exist :create
                         :if-exists :supersede)
      (write-line "100" out))
    dist-path))

(defun invalidate-broken-dist (dist-path)
  ;; This hides a failure to delete the broken dist, which then stays on disk.
  #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
  (ignore-errors
    (delete-directory-tree dist-path)))

(defun restore-broken-dist-releases (dist)
  (with-package-functions #:ql-dist (base-directory find-release-in-dist install)
    (with-release-cache
      (dolist (marker (uiop:directory-files
                       (merge-pathnames "installed/releases/" (base-directory dist))
                       #P"*.txt"))
        (let ((release (find-release-in-dist (pathname-name marker) dist)))
          (when release
            (let ((directory (base-directory release)))
              (unless (uiop:directory-exists-p directory)
                (delete-directory-tree directory)
                (install release)
                (install-release-roswell-scripts release)))))))))

#+(and sbcl (not win32))
(defun recover-interrupted-dists (qlhome)
  (dolist (marker (uiop:directory-files (merge-pathnames "dists/" qlhome) "*.installing"))
    (delete-directory-tree
     (merge-pathnames (make-pathname :directory (list :relative "dists" (pathname-name marker)))
                      qlhome))
    (delete-file marker)))

#+(and sbcl (not win32))
(defun install-marker (source qlhome)
  (make-pathname :name (source-dist-name source) :type "installing"
                 :defaults (merge-pathnames "dists/" qlhome)))

(defun install-worker-with-marker (worker qlhome record-marker)
  #-(and sbcl (not win32))
  (declare (ignore qlhome record-marker))
  (lambda (source)
    (let ((marker #+(and sbcl (not win32))
                  (when record-marker (install-marker source qlhome))
                  #-(and sbcl (not win32)) nil)
          (marked nil))
      (flet ((mark-installing ()
               (when (and marker (not marked))
                 (with-open-file (out marker :direction :output :if-exists :supersede))
                 (setf marked t))))
        (multiple-value-prog1 (funcall worker source #'mark-installing)
          (when marked (delete-file marker)))))))

(defun remove-omitted-dists (omitted qlhome)
  (let ((scripts nil))
    (dolist (source omitted)
      (unless (typep source '(or source-local source-asdf))
        (let ((dist (source-dist-path source qlhome)))
          (dolist (release (uiop:subdirectories (merge-pathnames "software/" dist)))
            (dolist (script (uiop:directory-files (merge-pathnames "roswell/" release) "*.*"))
              (pushnew (roswell-script-filename script) scripts :test #'equal)))
          (remove-path dist))))
    (dolist (script scripts)
      (remove-path (merge-pathnames script (merge-pathnames "bin/" qlhome))))
    scripts))

(defun restore-kept-scripts (sources scripts qlhome)
  (when scripts
    (with-quicklisp-home qlhome
      (with-package-functions #:ql-dist (find-dist installed-releases)
        (dolist (source sources)
          (unless (typep source '(or source-local source-asdf))
            (dolist (release (installed-releases (find-dist (source-dist-name source))))
              (install-release-roswell-scripts release :only scripts))))))))

(defun apply-qlfile-to-qlhome (qlfile qlhome &key ignore-lock projects concurrency sources omitted)
  (check-type concurrency (or null (integer 0)))
  (let* ((all-sources (or sources (read-qlfile-for-install qlfile
                                                         :ignore-lock ignore-lock
                                                         :projects projects)))
         (sources (remove-if (lambda (source) (member source omitted)) all-sources))
         (removed-scripts (remove-omitted-dists omitted qlhome)))
    (when projects
      (let ((missing (set-difference projects (mapcar #'source-project-name sources)
                                     :test #'string=)))
        (when missing
          (error 'missing-projects :projects missing))))
    #+(and sbcl (not win32))
    (recover-interrupted-dists qlhome)
    (let ((tmp-dir (tmp-directory)))
      (ensure-directories-exist tmp-dir)
      ;; A source which is new or changed against the lock has no version yet.
      ;; This doesn't resolve again the ones the lock pins.
      (mapc #'prepare-source sources)
      (unwind-protect
           (let* ((sources-non-local
                    (remove-if (lambda (source)
                                 (typep source '(or source-local source-asdf)))
                               sources))
                  (sources-to-install
                    (with-quicklisp-home qlhome
                      (with-package-functions #:ql-dist (find-dist version)
                        (remove-if (lambda (source)
                                     (let* ((dist (find-dist (source-dist-name source)))
                                            (dist-path (and dist (source-dist-path source qlhome)))
                                            (unchanged
                                              (and dist
                                                   (not (member (source-project-name source)
                                                                projects
                                                                :test #'string=))
                                                   (slot-boundp source 'qlot/source/base::version)
                                                   (equal (version dist)
                                                          (source-version source))))
                                            ;; A dist of many releases installs a missing one on
                                            ;; demand. One of a single release is checked even when
                                            ;; it is to change, as an update can't start from a
                                            ;; broken one.
                                            (whole (typep source 'source-dist)))
                                       (when (and whole unchanged)
                                         (restore-broken-dist-releases dist))
                                       (when (and dist (or unchanged (not whole)))
                                         (cond
                                           ((validate-dist-installation dist-path
                                                                        :check-releases (not whole))
                                            unchanged)
                                           (t
                                            (invalidate-broken-dist dist-path)
                                            nil)))))
                                   sources-non-local))))
                  (record-install-marker
                    #+(and sbcl (not win32)) (boundp '*install-workers-alive-predicate*)
                    #-(and sbcl (not win32)) nil)
                  (bt2:*default-special-bindings* (append (when record-install-marker
                                                          `((uiop:*temporary-directory* . ,tmp-dir)))
                                                        `((*enable-color* . ,*enable-color*)
                                                            (*terminal* . ,*terminal*)
                                                            (*debug* . ,*debug*)
                                                            (*enable-whisper* . nil)
                                                            (qlot/cache:*cache-directory* . ,qlot/cache:*cache-directory*)
                                                            (qlot/cache:*cache-enabled* . ,qlot/cache:*cache-enabled*)
                                                            (,(uiop:intern* '#:*fetch-scheme-functions* '#:ql-http) . ',(symbol-value (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http))))
                                                          bt2:*default-special-bindings*))
                  (lock (bt2:make-lock))
                  (install-lock (bt2:make-lock))
                  (current-count 0)
                  (max-count (length sources-to-install)))
             (run-in-parallel
             (install-worker-with-marker
              (lambda (source mark-installing)
                (with-quicklisp-home qlhome
                  (with-package-functions #:ql-dist (find-dist version)
                    (block install-source-block
                      (let ((dist-path (source-dist-path source qlhome))
                            (start-time (get-internal-real-time))
                            (dist (bt2:with-lock-held (install-lock)
                                    (find-dist (source-dist-name source))))
                            (cache-restore-allowed (and *cache-enabled* (not ignore-lock))))
                        (labels ((elapsed ()
                                   (/ (- (get-internal-real-time) start-time)
                                      internal-time-units-per-second))
                                 (report (cache-status install-type)
                                   (progress :done "~A"
                                             (format-cache-status source cache-status install-type (elapsed))))
                                 (cache-status ()
                                   (cond
                                     ((not *cache-enabled*) :disabled)
                                     ((progn
                                        (save-to-cache source dist-path mark-installing)
                                        (cache-exists-p source))
                                      :miss)
                                     (t :skip))))
                          (when (and cache-restore-allowed
                                     (cache-exists-p source)
                                     (bt2:with-lock-held (install-lock)
                                       (when (restore-from-cache source dist-path mark-installing)
                                         (register-dist-with-quicklisp source qlhome)
                                         (install-all-releases source)
                                         t)))
                            (report :hit (if dist :update :new))
                            (return-from install-source-block))
                          (cond
                            ((not dist)
                             (progress :in-progress "Installing ~S."
                                       (source-dist-name source))
                             (with-qlot-server (source :destination tmp-dir :silent t)
                               (bt2:with-lock-held (install-lock)
                                 (funcall mark-installing)
                                 (install-source source)))
                             (report (cache-status) :new))
                            ((and (not ignore-lock)
                                  (slot-boundp source 'qlot/source/base::version)
                                  (equal (version dist)
                                         (source-version source)))
                             (progress :done "Already have dist ~S version ~S."
                                       (source-project-name source)
                                       (source-version source)))
                            ((typep source 'source-dist)
                             (with-package-functions #:ql-dist (uninstall version)
                               (let ((current-version (version dist)))
                                 (with-qlot-server (source :destination tmp-dir :silent t)
                                   (bt2:with-lock-held (install-lock)
                                     (funcall mark-installing)
                                     (uninstall (find-dist (source-dist-name source)))
                                     (install-source source)))
                                 (if (equal current-version (source-version source))
                                     (progress :done "No update on dist \"~A\" version ~S."
                                               (source-dist-name source)
                                               current-version)
                                     (progress :done "Updated dist \"~A\" version ~S -> ~S."
                                               (source-dist-name source)
                                               current-version
                                               (source-version source)))
                                 (report (cache-status) :update))))
                            (t
                             (with-qlot-server (source :destination tmp-dir
                                                       :distinfo-only t
                                                       :silent t)
                               (bt2:with-lock-held (install-lock)
                                 (update-source source tmp-dir mark-installing)))
                             (report (cache-status) :update)))))))))
              qlhome record-install-marker)
              sources-to-install
              :concurrency (or concurrency 4)
              :job-header-fn
              (lambda (source)
                (bt2:with-lock-held (lock)
                  (let ((i (incf current-count)))
                    (progress-indicator i max-count
                                        :label (source-project-name source)))))
              :failed-fn
              (lambda ()
                (progress :aborted "Failed to install")))
             (let ((preference (get-universal-time)))
               (with-quicklisp-home qlhome
                 (with-package-functions #:ql-dist (find-dist name all-dists (setf preference))
                   (dolist (source sources-non-local)
                     (let* ((dist-name (source-dist-name source))
                            (dist (find-dist dist-name)))
                       (unless dist
                         (error 'qlot-simple-error
                                :format-control "Unable to find dist with name ~S. You should use one of these names in the qlfile: ~A"
                                :format-arguments (list dist-name
                                                        (mapcar #'name (all-dists)))))
                       (setf (preference dist)
                             (incf preference))))))))
        (delete-tmp-directory tmp-dir))
      (with-quicklisp-home qlhome
        (with-package-functions #:ql-dist (uninstall name all-dists)
          (dolist (dist (all-dists))
            (unless (find (name dist) sources :test #'string= :key #'source-dist-name)
              (message "Removing dist ~S." (name dist))
              (uninstall dist))))))

    ;; ASDF
    (let ((asdf-source (find-if (lambda (source)
                                  (typep source 'source-asdf))
                                sources))
          (asdf-dir (merge-pathnames #P"local-projects/asdf/" qlhome)))
      (cond
        (asdf-source
         (cond
           ((uiop:directory-exists-p asdf-dir)
            ;; Tag switch
            (git-switch-tag asdf-dir (source-version asdf-source)))
           (t
            (message "Downloading ASDF to '~A'." asdf-dir)
            ;; Clone
            (git-clone (source-asdf-remote-url asdf-source)
                       asdf-dir
                       :checkout-to (source-version asdf-source)
                       :recursive nil))))
        (t
         (when (uiop:directory-exists-p asdf-dir)
           (message "Removing ASDF at '~A'." asdf-dir)
           (delete-directory-tree asdf-dir)))))

    (with-open-file (out (merge-pathnames #P"source-registry.conf" qlhome)
                         :direction :output
                         :if-does-not-exist :create
                         :if-exists :supersede)
      (dump-source-registry-conf out sources))
    (restore-kept-scripts sources removed-scripts qlhome)
    (write-qlfile-lock qlfile all-sources)
    (write-omitted-development-entries qlhome (mapcar #'source-project-name omitted))

    (values)))

(defun install-project (object &key (install-deps t) no-dev cache-directory concurrency)
  (when cache-directory
    (initialize-cache (uiop:ensure-absolute-pathname
                       (uiop:ensure-directory-pathname cache-directory)
                       *default-pathname-defaults*)))
  (handler-bind ((qlfile-not-found
                   (lambda (e)
                     (invoke-restart (find-restart 'create-qlfile e)))))
    (etypecase object
      ((or symbol string)
       (install-project (asdf:find-system object)
                        :install-deps install-deps
                        :no-dev no-dev
                        :cache-directory cache-directory
                        :concurrency concurrency))
      (asdf:system
       (install-qlfile (asdf:system-relative-pathname object *default-qlfile*)
                       :quicklisp-home (asdf:system-relative-pathname
                                        object *qlot-directory*)
                       :install-deps install-deps
                       :no-dev no-dev
                       :concurrency concurrency))
      (pathname
       (install-qlfile (ensure-qlfile-pathname object)
                       :install-deps install-deps
                       :no-dev no-dev
                       :concurrency concurrency)))))

(defun update-project (object &key projects
                                   (install-deps t)
                                   cache-directory
                                   concurrency)
  (when cache-directory
    (initialize-cache (uiop:ensure-absolute-pathname
                       (uiop:ensure-directory-pathname cache-directory)
                       *default-pathname-defaults*)))
  (etypecase object
    ((or symbol string)
     (update-project (asdf:find-system object)
                     :projects projects
                     :install-deps install-deps
                     :cache-directory cache-directory
                     :concurrency concurrency))
    (asdf:system
     (update-qlfile (asdf:system-relative-pathname object *default-qlfile*)
                    :quicklisp-home (asdf:system-relative-pathname object *qlot-directory*)
                    :projects projects
                    :install-deps install-deps
                    :concurrency concurrency))
    (pathname
     (update-qlfile (ensure-qlfile-pathname object)
                    :projects projects
                    :install-deps install-deps
                    :concurrency concurrency))))
