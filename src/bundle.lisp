(defpackage #:qlot/bundle
  (:use #:cl)
  (:import-from #:qlot/utils/project
                #:check-local-quicklisp
                #:qlot-directory-not-found
                #:local-quicklisp-home
                #:unconditional-project-dependency-p)
  (:import-from #:qlot/utils/dependencies
                #:project-dependencies-in-child-process)
  (:import-from #:qlot/utils/ql
                #:with-quicklisp-home)
  (:import-from #:qlot/utils/asdf
                #:with-source-registry
                #:feature-conditional-dependency-p)
  (:import-from #:qlot/secure-downloader
                #:with-secure-installer)
  (:import-from #:qlot/parser
                #:parse-qlfile)
  (:import-from #:qlot/utils/distify
                #:directory-system-entries)
  (:import-from #:qlot/utils/qlot
                #:omitted-development-entries)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-local
                #:source-local-absolute-path)
  (:import-from #:qlot/cache
                #:create-symlink
                #:remove-path
                #:symlink-p)
  (:import-from #:qlot/utils
                #:with-package-functions
                #:ensure-package-loaded)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/errors
                #:qlot-simple-error)
  (:import-from #:qlot/install
                #:load-release-cache-method)
  (:export #:bundle-project
           #:local-project-paths
           #:create-local-project-symlinks))
(in-package #:qlot/bundle)

(defun release-installed-directory (release)
  "Return the installed software directory for RELEASE."
  (uiop:symbol-call '#:ql-dist '#:relative-to
                    (uiop:symbol-call '#:ql-dist '#:dist release)
                    (make-pathname :directory (list :relative "software"
                                                    (uiop:symbol-call '#:ql-dist '#:prefix release)))))

(defun copy-installed-release (release target)
  "Copy the installed files for RELEASE to TARGET.
Uses truename to follow symlinks, so cached symlinked releases are properly copied."
  (let* ((installed-dir (release-installed-directory release))
         (prefix (uiop:symbol-call '#:ql-dist '#:prefix release))
         (target-dir (merge-pathnames (make-pathname :directory (list :relative "software" prefix))
                                      (uiop:ensure-directory-pathname target))))
    (when (uiop:directory-exists-p installed-dir)
      (uiop:symbol-call '#:ql-bundle '#:copy-directory-tree installed-dir target-dir)
      release)))

(defvar *use-qlot-unpack-release* nil
  "When T, unpack-release copies from installed directories instead of downloading archives.")

(defvar *qlot-unpack-release-method-added* nil
  "T if the :around method for unpack-release has been added.")

(defun release-has-installed-files-p (release)
  "Return T if the release's software directory exists and has files.
This works even when installedp returns NIL (e.g., when symlinks are broken)."
  (let ((dir (release-installed-directory release)))
    (and (uiop:directory-exists-p dir)
         ;; Check that truename works (not a broken symlink)
         ;; TRUENAME fails on a broken symlink, which has no installed files.
         #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
         (ignore-errors (truename dir)))))

(defun ensure-qlot-unpack-release-method ()
  "Ensure the :around method on ql-bundle::unpack-release is defined.
This is called at runtime when the ql-bundle package exists."
  (unless *qlot-unpack-release-method-added*
    ;; Use EVAL with backquote to define the method at runtime when the package exists.
    ;; We use uiop:intern* for ql-bundle symbols to avoid read-time package lookup,
    ;; since ql-bundle may not exist when this file is compiled (e.g., during installation
    ;; from the release tarball which uses .bundle-libs/ instead of .qlot/).
    ;; The method is defined at run time, once the ql-bundle package exists.
    #+mallet (declaim (mallet:suppress-next :no-eval))
    (eval
     `(defmethod ,(uiop:intern* '#:unpack-release '#:ql-bundle) :around (release target)
        "When *use-qlot-unpack-release* is T, copy from installed directories
instead of downloading archives. This handles qlot:// URLs."
        (if (and qlot/bundle::*use-qlot-unpack-release*
                 (qlot/bundle::release-has-installed-files-p release))
            (qlot/bundle::copy-installed-release release target)
            (call-next-method))))
    (setf *qlot-unpack-release-method-added* t)))

(defmacro with-qlot-unpack-release (&body body)
  "Execute BODY with ql-bundle:unpack-release overridden to copy from
installed locations for already-installed releases. This handles qlot:// URLs that
would otherwise fail because the qlot server isn't running during bundle."
  `(progn
     (ensure-qlot-unpack-release-method)
     (let ((*use-qlot-unpack-release* t))
       ,@body)))

(defun only-feature-conditional-p (name systems)
  "Return T if some of SYSTEMS require NAME, and every one of those declares it only
under a (:feature ...) form in its .asd. Their releases are installed if needed."
  (let ((askers (remove-if-not (lambda (system)
                                 (member name (uiop:symbol-call '#:ql-dist '#:required-systems system)
                                         :test #'string=))
                               systems)))
    (and askers
         (every (lambda (system)
                  ;; An .asd that can't be installed or read doesn't tell
                  ;; An .asd that can't be installed or read counts as not feature-conditional.
                  ;; This also hides download and installation errors.
                  #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
                  (ignore-errors
                    (with-secure-installer ()
                      (uiop:symbol-call '#:ql-dist '#:ensure-installed system))
                    (feature-conditional-dependency-p
                     (uiop:symbol-call '#:ql-dist '#:installed-asdf-system-file system)
                     (uiop:symbol-call '#:ql-dist '#:name system)
                     name)))
                askers))))

(defvar *default-bundle-directory-name* ".bundle-libs")

(defun local-project-paths (project-root)
  "Return absolute directory pathnames for local projects declared in the qlfile."
  (let ((qlfile (merge-pathnames #P"qlfile" project-root))
        (omitted (omitted-development-entries (local-quicklisp-home project-root))))
    (when (uiop:file-exists-p qlfile)
      (loop for source in (parse-qlfile qlfile)
            when (typep source 'source-local)
              if (member (source-project-name source) omitted :test #'equal)
                collect (source-local-absolute-path source project-root) into omitted-paths
              else
                collect (source-local-absolute-path source project-root) into kept-paths
            finally (return (values kept-paths omitted-paths))))))

(defun local-project-link-name (path)
  "Return where the local project at PATH is linked, relative to the bundle directory."
  (format nil "local-projects/~A" (car (last (pathname-directory path)))))

(defun holds-local-project-p (directory local-project-paths)
  "Return T if DIRECTORY is one of LOCAL-PROJECT-PATHS or has one somewhere in it."
  (flet ((true-directory (path)
           (let ((path (uiop:directory-exists-p path)))
             (and path
                  (pathname-directory (truename path))))))
    (let ((directory (true-directory directory)))
      (and directory
           (some (lambda (path)
                   (let* ((project (true-directory path))
                          (end (mismatch directory project :test #'equal)))
                     (and project
                          (or (null end)
                              (= end (length directory))))))
                 local-project-paths)))))

(defun bundle-write-marker (directory)
  (merge-pathnames #P".qlot-bundling" directory))

(defun interrupted-bundle-p (directory)
  (let ((marker (bundle-write-marker directory)))
    (and (not (symlink-p marker))
         (uiop:file-exists-p marker)
         (equal (uiop:read-file-lines marker :external-format :latin-1)
                '("qlot bundle")))))

(defun earlier-bundle-p (directory)
  "Return T if DIRECTORY holds a bundle written by this or an earlier version."
  (let ((index (merge-pathnames #P"system-index.txt" directory)))
    (and (uiop:file-exists-p index)
         (or (uiop:file-exists-p (merge-pathnames #P"setup.lisp" directory))
             ;; Before 1.7.0
             (uiop:file-exists-p (merge-pathnames #P"bundle.lisp" directory)))
         ;; Any file can be read as latin-1
         (every (lambda (line)
                  (or (uiop:string-prefix-p "software/" line)
                      (string= "" (string-trim '(#\Space #\Tab #\Return) line))))
                (uiop:read-file-lines index :external-format :latin-1)))))

(defun paths-to-replace (directory local-project-paths)
  "Return what exists in DIRECTORY that bundling deletes or overwrites, relative to it.
A link at the place of a local project's link doesn't count."
  (let ((fixed '("software/" "setup.lisp" "bundle.lisp" "system-index.txt"
                 "bundle-info.sexp" "local-projects/asdf/"))
        (links (remove-duplicates (mapcar #'local-project-link-name local-project-paths)
                                  :test #'string=)))
    (flet ((existsp (name)
             (let ((path (merge-pathnames (string-right-trim "/" name) directory)))
               (if (symlink-p (uiop:native-namestring path))
                   (member name fixed :test #'string=)
                   (or (uiop:directory-exists-p path)
                       (uiop:file-exists-p path))))))
      (remove-if-not #'existsp
                     (append fixed (remove "local-projects/asdf" links :test #'string=))))))

(defun check-bundle-directory (directory local-project-paths &optional omitted-paths)
  "Signal an error if bundling into DIRECTORY would lose files that are not of a bundle.
Return T if DIRECTORY holds an earlier bundle."
  (flet ((refuse (reason names)
           (error 'qlot-simple-error
                  :format-control "Can't bundle into '~A' because ~A:~%~{  ~A~%~}Choose another directory with --output."
                  :format-arguments (list (uiop:native-namestring directory) reason names))))
    (cond
      ((and (or (probe-file (bundle-write-marker directory))
                (symlink-p (bundle-write-marker directory)))
            (not (interrupted-bundle-p directory)))
       (refuse "these would be replaced" '(".qlot-bundling")))
      ((not (or (earlier-bundle-p directory)
                (interrupted-bundle-p directory)))
       (let ((names (paths-to-replace directory local-project-paths)))
         (when names
           (refuse "it is not an earlier bundle and these would be replaced" names)))
       nil)
      ((holds-local-project-p (merge-pathnames #P"software/" directory)
                             (append local-project-paths omitted-paths))
       (refuse "a local project of the qlfile is in a directory that would be replaced"
               '("software/")))
      (t t))))

(defun remove-partial-bundle (directory local-project-paths)
  "Remove what a failed run wrote to DIRECTORY, which had nothing to replace before it."
  (dolist (name (paths-to-replace directory local-project-paths))
    (let ((path (merge-pathnames (string-right-trim "/" name) directory)))
      (remove-path (if (uiop:directory-exists-p path)
                       (uiop:ensure-directory-pathname path)
                       path)))))

(defun create-local-project-symlinks (local-project-paths bundle-directory)
  "Create symlinks in BUNDLE-DIRECTORY/local-projects/ for each path in LOCAL-PROJECT-PATHS.
Each symlink is named after the directory basename of the project path.
Non-existent paths are skipped. A local project that is already there is left as it is."
  (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-directory))
  (dolist (path local-project-paths)
    (when (uiop:directory-exists-p path)
      (let ((link (merge-pathnames (local-project-link-name path) bundle-directory)))
        (unless (and (not (symlink-p (uiop:native-namestring link)))
                     (holds-local-project-p link local-project-paths))
          (create-symlink (uiop:native-namestring path)
                          (uiop:native-namestring link)))))))

(defun remove-omitted-local-project-links (omitted-paths kept-paths bundle-directory)
  (let ((kept-names (mapcar #'local-project-link-name kept-paths)))
    (dolist (path omitted-paths)
      (let* ((name (local-project-link-name path))
             (link (merge-pathnames name bundle-directory)))
        (when (and (not (member name kept-names :test #'equal))
                   (symlink-p link)
                   (or (not (probe-file link))
                       (let ((target (uiop:directory-exists-p path)))
                         (and target
                              (equal target (uiop:directory-exists-p link))))))
          (remove-path link))))))

(defun write-project-bundle (project-root bundle-directory local-project-paths omitted-paths &key exclude)
  (let ((quicklisp-home (local-quicklisp-home project-root)))
    (unless (find-package '#:ql)
      (load (merge-pathnames #P"setup.lisp" quicklisp-home)))
    (load-release-cache-method)

    (with-quicklisp-home quicklisp-home
      (let* ((local-system-names
               (when (omitted-development-entries quicklisp-home)
                 (loop for path in local-project-paths
                       append (mapcar #'third (directory-system-entries path)))))
             (dependencies (with-package-functions #:ql-dist (find-system)
                             (mapcar #'find-system
                                     (project-dependencies-in-child-process project-root quicklisp-home
                                                                            :exclude exclude
                                                                            :ignore-directories
                                                                            (list bundle-directory)
                                                                            :local-project-paths
                                                                            local-project-paths
                                                                            :local-system-names
                                                                            local-system-names))))
             (dep-releases (with-package-functions #:ql-dist (release name)
                             (delete-duplicates
                              (mapcar #'release dependencies)
                              :key #'name
                              :test 'equal))))
        (ensure-directories-exist bundle-directory)
        (if dep-releases
            (message "Bundling ~D ~:*dependenc~[ies~;y~:;ies~]..."
                     (length dep-releases))
            (message "Nothing to bundle: no dependencies from a dist."))
        (with-package-functions #:ql-dist (name)
          (let ((dependency-names (mapcar #'name dependencies))
                (omitted '()))
            (with-package-functions #:ql (bundle-systems)
              (with-source-registry (`(:source-registry :ignore-inherited-configuration
                                       (:tree ,project-root)
                                       ,@(mapcar (lambda (path) `(:tree ,path)) local-project-paths)
                                       (:also-exclude ".qlot")
                                       (:also-exclude ,(uiop:native-namestring bundle-directory))))
                (with-qlot-unpack-release
                  (handler-bind ((error
                                   (lambda (e)
                                     (when (eq (class-name (class-of e))
                                               (uiop:intern* '#:system-not-found '#:ql-bundle))
                                       (let ((name (uiop:symbol-call '#:ql-bundle '#:system-not-found-system e)))
                                         (when (or (asdf:find-system name nil)
                                                   (member name omitted :test #'string=)
                                                   (when (and (only-feature-conditional-p name dependencies)
                                                              (not (unconditional-project-dependency-p
                                                                    name project-root :exclude exclude
                                                                    :ignore-directories (list bundle-directory)))
                                                              (not (some (lambda (path)
                                                                           (unconditional-project-dependency-p
                                                                            name path :ignore-directories (list bundle-directory)))
                                                                         local-project-paths)))
                                                     (message "Omitting '~A': no dist has it, and it is only required under a feature condition."
                                                              name)
                                                     (push name omitted)))
                                           (invoke-restart (find-restart (uiop:intern* '#:omit '#:ql-bundle) e))))))))
                    (let ((ignored (uiop:find-symbol* '#:*ignored-systems* '#:ql-bundle)))
                      (progv (list ignored) (list (append local-system-names (symbol-value ignored)))
                        (bundle-systems dependency-names
                                        :to bundle-directory
                                        :overwrite t)))))))))
        ;; Delete bundle-info.sexp.
        (let ((bundle-info.sexp (merge-pathnames #P"bundle-info.sexp" bundle-directory)))
          (when (uiop:file-exists-p bundle-info.sexp)
            (delete-file bundle-info.sexp)))
        ;; Rename bundle.lisp -> setup.lisp.
        (rename-file (merge-pathnames #P"bundle.lisp" bundle-directory)
                     (merge-pathnames #P"setup.lisp" bundle-directory))
        (remove-omitted-local-project-links omitted-paths local-project-paths bundle-directory)
        ;; Copy local-projects/asdf, but not into a local project that is there or linked there.
        (let ((asdf-directory (merge-pathnames #P"local-projects/asdf/" quicklisp-home))
              (target (merge-pathnames #P"local-projects/asdf/" bundle-directory)))
          (when (and (uiop:directory-exists-p asdf-directory)
                     (not (holds-local-project-p target (append local-project-paths omitted-paths))))
            (uiop:symbol-call '#:ql-bundle '#:copy-directory-tree
                              asdf-directory
                              target)))
        ;; Keep local-projects/.
        (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-directory))
        (with-open-file (out (merge-pathnames #P"local-projects/.keep" bundle-directory)
                             :if-exists :overwrite
                             :if-does-not-exist :create
                             :direction :output))
        (create-local-project-symlinks local-project-paths bundle-directory)
        (message "Successfully bundled at '~A'." bundle-directory)))))

(defun %bundle-project (project-root &key exclude output)
  (assert (uiop:absolute-pathname-p project-root))

  (multiple-value-bind (local-project-paths omitted-paths)
      (local-project-paths project-root)
    (let ((bundle-directory (uiop:ensure-directory-pathname
                             (merge-pathnames (or output *default-bundle-directory-name*)
                                              project-root))))
      ;; The installation can write to the bundle directory, too
      (check-bundle-directory bundle-directory local-project-paths omitted-paths)

      (handler-case
          (check-local-quicklisp project-root)
        (qlot-directory-not-found ()
          (ensure-package-loaded :qlot/install)
          (uiop:symbol-call '#:qlot/install '#:install-project
                            project-root
                            :install-deps nil)))

      (let ((earlier-bundle-p (check-bundle-directory bundle-directory local-project-paths omitted-paths))
            (marker (bundle-write-marker bundle-directory))
            (done nil))
        (unless (interrupted-bundle-p bundle-directory)
          (ensure-directories-exist marker)
          (uiop:with-temporary-file (:stream out :pathname temporary :direction :output
                                     :directory bundle-directory :type :unspecific)
            (write-line "qlot bundle" out)
            :close-stream
            (rename-file temporary marker)))
        (unwind-protect
             (multiple-value-prog1
                 (write-project-bundle project-root bundle-directory local-project-paths omitted-paths
                                       :exclude exclude)
               (setf done t))
          (unless (or done earlier-bundle-p)
            (remove-partial-bundle bundle-directory local-project-paths))
          (when (or done (not earlier-bundle-p))
            (delete-file marker)))))))

(defun bundle-project (object &key exclude output)
  (etypecase object
    ((or symbol string)
     (bundle-project (asdf:find-system object)
                     :exclude exclude
                     :output output))
    (asdf:system
     (%bundle-project (asdf:system-source-directory object)
                      :exclude exclude
                      :output output))
    (pathname
     (%bundle-project object
                      :exclude exclude
                      :output output))))
