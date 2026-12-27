(defpackage #:qlot/cache
  (:use #:cl)
  (:import-from #:qlot/source/base
                #:source
                #:source-project-name
                #:source-initargs
                #:source-defrost-args
                #:source-version
                #:source-dist-name)
  (:import-from #:qlot/source/ql
                #:source-ql
                #:source-ql-upstream)
  (:import-from #:qlot/source/ql-dist
                #:source-ql-dist
                #:source-ql-dist-dist-name)
  (:import-from #:qlot/source/ultralisp
                #:source-ultralisp)
  (:import-from #:qlot/source/dist
                #:source-dist
                #:source-distribution
                #:source-dist-project
                #:source-distinfo-url)
  (:import-from #:ironclad)
  (:import-from #:babel)
  (:import-from #:qlot/source/git
                #:source-git
                #:source-git-remote-url
                #:source-git-ref)
  (:import-from #:qlot/source/http
                #:source-http
                #:source-http-url)
  (:import-from #:qlot/source/github
                #:source-github
                #:source-github-repos
                #:source-github-ref)
  (:import-from #:qlot/logger
                #:warn-masked)
  (:import-from #:qlot/local-init/cache-core
                #:reduce-cache-path
                #:split-path
                #:staging-path
                #:symlink-p
                #:run-program-in-directory
                #:delete-directory-tree
                #:remove-path
                #:create-symlink
                #:stage-directory
                #:move-directory
                #:make-directory-read-only
                #:canonicalize-dist-url
                #:url-userinfo-end
                #:scrub-url-credentials
                #:release-cache-key)
  (:export #:*cache-directory*
           #:*cache-enabled*
           #:initialize-cache
           #:cache-key
           #:cache-metadata-path
           #:cache-sources-path
           #:cache-exists-p
           #:restore-from-cache
           #:save-to-cache
           #:normalize-git-url
           #:split-path
           #:url-has-credentials-p
           #:source-has-credentials-p
           #:make-directory-read-only
           #:staging-path
           #:validate-dist-installation
           #:clear-cache
           #:with-cache-lock
           #:cache-lock-file
           ;; Release-level caching
           #:releases-directory
           #:canonicalize-dist-url
           #:release-cache-key
           #:release-cache-path
           #:release-cache-exists-p
           #:restore-release-from-cache
           #:save-release-to-cache
           #:symlink-p
           #:create-symlink
           #:delete-directory-tree
           #:remove-path
           #:remove-symlinks-in-directory))
(in-package #:qlot/cache)

(defvar *cache-directory*
  (uiop:ensure-directory-pathname
   (merge-pathnames "qlot/" (uiop:xdg-cache-home))))

(defvar *cache-enabled* t)

(defparameter *cache-format-version* 1)

(defun cache-version-file ()
  (merge-pathnames "VERSION" *cache-directory*))

(defun metadata-directory ()
  (merge-pathnames "metadata-v2/" *cache-directory*))

(defun sources-directory ()
  (merge-pathnames "sources-v2/" *cache-directory*))

(defun initialize-cache (&optional directory)
  "Set up the cache in DIRECTORY, else in QLOT_CACHE_DIRECTORY, else in *CACHE-DIRECTORY*."
  (let ((directory (or directory (uiop:getenvp "QLOT_CACHE_DIRECTORY"))))
    (when directory
      (setf *cache-directory* (uiop:ensure-directory-pathname directory))))
  (when (uiop:getenvp "QLOT_NO_CACHE")
    (setf *cache-enabled* nil))
  ;; The version is checked first, as the writability check writes in the directory.
  (when *cache-enabled*
    (check-cache-version))
  (when *cache-enabled*
    (ensure-cache-writable))
  (when *cache-enabled*
    (write-cache-version))
  (when *cache-enabled*
    (cleanup-orphaned-staging)
    (cleanup-credential-folders)))

(defun ensure-cache-writable ()
  (handler-case
      (progn
        (ensure-directories-exist *cache-directory*)
        ;; A unique name, not to overwrite a file which is already there.
        (uiop:with-temporary-file (:pathname test-file
                                   :directory *cache-directory*)
          test-file)
        t)
    (error (condition)
      (warn-masked "Cache directory ~A is not writable: ~A. Disabling cache."
                   *cache-directory* condition)
      (setf *cache-enabled* nil)
      nil)))

(defun read-cache-version ()
  (let ((version-file (cache-version-file)))
    (when (uiop:directory-exists-p (uiop:ensure-directory-pathname version-file))
      (error 'file-error :pathname version-file))
    (if (uiop:file-exists-p version-file)
        ;; Latin-1 reads any bytes, so that another's binary file is not an error.
        (string-trim '(#\Space #\Tab #\Return #\Newline)
                     (uiop:read-file-string version-file :external-format :latin-1))
        "")))

(defun write-cache-version ()
  "Write VERSION, unless the cache directory already has one."
  (when (string= (read-cache-version) "")
    (let ((version-file (cache-version-file)))
      (ensure-directories-exist version-file)
      (with-open-file (stream version-file
                              :direction :output
                              :if-exists :supersede
                              :if-does-not-exist :create)
        (write *cache-format-version* :stream stream :base 10 :radix nil)))))

(defun check-cache-version ()
  (handler-case
      (let ((version (read-cache-version)))
        (unless (or (string= version "")
                    (string= version (princ-to-string *cache-format-version*)))
          (warn "~A was not written by Qlot, as its VERSION tells. Disabling cache."
                (uiop:native-namestring *cache-directory*))
          (setf *cache-enabled* nil)))
    (file-error (condition)
      (warn-masked "Cannot read cache version file ~A: ~A. Disabling cache."
                   (cache-version-file) condition)
      (setf *cache-enabled* nil))))

(defun clear-cache ()
  "Delete what Qlot caches. Other files in the cache directory are kept."
  (dolist (directory (list (metadata-directory)
                           (sources-directory)
                           (releases-directory)))
    (delete-directory-tree directory))
  (dolist (name '("metadata/" "sources/" "releases/"))
    (delete-directory-tree (merge-pathnames name *cache-directory*))))

(defun cleanup-orphaned-staging ()
  (flet ((staging-directories (base)
           (when (and (not (symlink-p base))
                      (uiop:directory-exists-p base))
             (remove-if-not (lambda (dir)
                              (uiop:string-suffix-p (namestring dir) ".staging/"))
                            (uiop:subdirectories base)))))
    (dolist (dir (append (staging-directories (metadata-directory))
                         (staging-directories (sources-directory))))
      ;; Cleanup is best effort. A staging directory that can't be deleted stays, unreported.
      #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
      (ignore-errors
        #+sbcl (delete-directory-tree dir)
        #-sbcl (delete-directory-tree dir :in-place t)))))

(defgeneric cache-key (source)
  (:documentation "Return list components representing cache path for SOURCE."))

(defun source-uses-release-level-cache-p (source)
  "Return T if SOURCE relies on release-level caching for software.
These sources download from standard Quicklisp/Ultralisp URLs, so the
release hook handles caching. Only metadata needs source-level caching."
  (typep source 'source-ql))

(defun source-metadata-only-cache-p (source)
  "Return T if SOURCE caches only metadata at the source level.
Release-level-cached sources (like ql/ultralisp) cache releases separately,
and dist sources do not install releases during dist installation."
  (or (source-uses-release-level-cache-p source)
      (typep source 'source-dist)))

(defun valid-source-dir-name-p (name)
  (and (stringp name)
       (not (member name '("" "." "..") :test #'string=))
       (not (find #\/ name))
       (not (find #\\ name))))

(defun valid-cache-component-p (value)
  (and (valid-source-dir-name-p value)
       (not (uiop:string-suffix-p value ".staging"))))

(defmethod cache-key :around ((source source))
  (when (and (valid-cache-component-p (source-project-name source))
             (or (not (slot-boundp source 'qlot/source/base::version))
                 (valid-cache-component-p (source-version source))))
    (call-next-method)))

(defun supplied-distinfo-url (source)
  (getf (source-defrost-args source) :distinfo
        (getf (source-initargs source) :distinfo)))

(defun dist-url-digest (source distinfo)
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    :sha256
    (babel:string-to-octets
     (with-standard-io-syntax
       ;; Printed readably, a base string differs from a character string with the same text
       (let ((*print-readably* nil))
         (prin1-to-string (list (scrub-url-credentials (source-distribution source))
                                (scrub-url-credentials distinfo)))))
     :encoding :utf-8))))

(defun dist-project-cache-key (source name distinfo)
  (when (and (valid-cache-component-p name)
             (slot-boundp source 'qlot/source/base::version))
    (append (list "ql")
            (when (or distinfo (typep source 'source-ql-dist))
              (list (dist-url-digest source distinfo)))
            (list name
                  (format nil "~A-~A" (source-project-name source)
                          (source-version source))))))

(defmethod cache-key ((source source-ql))
  (dist-project-cache-key source "quicklisp" (supplied-distinfo-url source)))

(defmethod cache-key ((source source-ql-dist))
  (dist-project-cache-key source (source-ql-dist-dist-name source)
                          (source-distinfo-url source)))

(defmethod cache-key ((source source-ultralisp))
  (dist-project-cache-key source "ultralisp" (supplied-distinfo-url source)))

(defmethod cache-key ((source source-dist))
  (when (slot-boundp source 'qlot/source/base::version)
    (list "dist"
          (dist-url-digest source (supplied-distinfo-url source))
          (source-dist-name source)
          (source-version source))))

(defun project-name-component (source)
  "Return the cache key component of the project name of SOURCE.
The cached metadata names the project, so it can't serve a source under another name."
  (split-path (source-project-name source)))

(defmethod cache-key ((source source-http))
  ;; The version has the MD5 of the archive, which decides the rest of the dist.
  (when (slot-boundp source 'qlot/source/base::version)
    (append (list "http")
            (project-name-component source)
            (list (source-version source)))))

(defmethod cache-key ((source source-git))
  (let ((normalized (normalize-git-url (source-git-remote-url source))))
    (when normalized
      (append (list "git")
              (project-name-component source)
              (split-path normalized)
              (when (source-git-ref source)
                (list (source-git-ref source)))))))

(defmethod cache-key ((source source-github))
  (append (list "github")
          (project-name-component source)
          (split-path (source-github-repos source))
          (when (source-github-ref source)
            (list (source-github-ref source)))))

(defmethod cache-key ((source source-ql-upstream))
  (let ((url (source-git-remote-url source)))
    (when url
      (let ((normalized (normalize-git-url url)))
        (append (list "ql-upstream")
                (project-name-component source)
                (split-path normalized)
                (when (source-git-ref source)
                  (list (source-git-ref source))))))))

(defun cache-metadata-path (source)
  (let ((key (cache-key source)))
    (when key
      (reduce-cache-path (metadata-directory) key))))

(defun cache-sources-path (source)
  (let ((key (cache-key source)))
    (when key
      (reduce-cache-path (sources-directory) key))))

(defun http-url-p (url)
  (let ((scheme (and (stringp url) (search "://" url))))
    (and scheme
         (member (subseq url 0 scheme) '("http" "https") :test #'string-equal))))

(defun normalize-git-url (url)
  (when (and (stringp url)
             (plusp (length url)))
    (let ((result (string-right-trim "/" (if (http-url-p url)
                                              (scrub-url-credentials url)
                                              url))))
      (when (uiop:string-suffix-p result ".git")
        (setf result (subseq result 0 (- (length result) 4))))
      (cond
        ((uiop:string-prefix-p "git@" result)
         (let* ((trimmed (subseq result 4))
                (colon (position #\: trimmed)))
           (when colon
             (format nil "~A/~A"
                     (string-downcase (subseq trimmed 0 colon))
                     (subseq trimmed (1+ colon))))))
        ((uiop:string-prefix-p "ssh://git@" result)
         (let* ((trimmed (subseq result (length "ssh://git@")))
                (slash (position #\/ trimmed)))
           (when slash
             (format nil "~A~A"
                     (string-downcase (subseq trimmed 0 slash))
                     (subseq trimmed slash)))))
        ((or (uiop:string-prefix-p "https://" result)
             (uiop:string-prefix-p "http://" result))
         (let* ((scheme-length (if (uiop:string-prefix-p "https://" result)
                                   (length "https://")
                                   (length "http://")))
                (trimmed (subseq result scheme-length))
                (slash (position #\/ trimmed)))
           (when slash
             (format nil "~A~A"
                     (string-downcase (subseq trimmed 0 slash))
                     (subseq trimmed slash)))))
        (t result)))))

(defun url-has-credentials-p (url)
  (when (stringp url)
    (if (http-url-p url)
        (not (null (url-userinfo-end url)))
        (let ((at (position #\@ url))
              (scheme (search "://" url)))
          (and at scheme
               (< scheme at)
               (not (null (position #\: url :start (+ scheme 3) :end at))))))))

(defun git-url-has-password-p (url)
  (if (http-url-p url)
      (let ((end (url-userinfo-end url)))
        (and end (not (null (position #\: url :start (+ (search "://" url) 3) :end end)))))
      (url-has-credentials-p url)))

(defun source-has-credentials-p (source)
  (cond
    ((typep source 'source-git)
     (url-has-credentials-p (source-git-remote-url source)))
    ((typep source 'source-github)
     (url-has-credentials-p (source-github-repos source)))
    ;; After source-github, which is a source-http too.
    ((typep source 'source-http)
     (url-has-credentials-p (source-http-url source)))
    ((typep source '(or source-dist source-ql-dist))
     (or (url-has-credentials-p (source-distribution source))
         (url-has-credentials-p (source-distinfo-url source))))
    (t nil)))

(defun source-credentials-prevent-cache-p (source)
  (if (typep source 'source-git)
      (git-url-has-password-p (source-git-remote-url source))
      (source-has-credentials-p source)))

(defparameter +metadata-files+ '("distinfo.txt" "systems.txt" "releases.txt"))

(defun cached-release-prefixes (metadata-cache)
  (when (and metadata-cache (uiop:directory-exists-p metadata-cache))
    (remove-duplicates
     (remove-if-not #'valid-source-dir-name-p
                    (mapcar #'car (parse-releases-txt metadata-cache)))
     :test #'string=)))

(defun cache-exists-p (source)
  (when (and *cache-enabled*
             (not (source-credentials-prevent-cache-p source)))
    (let ((metadata (cache-metadata-path source))
          (sources (cache-sources-path source)))
      (and metadata
           (uiop:directory-exists-p metadata)
           (every (lambda (file) (uiop:file-exists-p (merge-pathnames file metadata)))
                  +metadata-files+)
           (or (source-metadata-only-cache-p source)
               (and sources
                    (uiop:directory-exists-p sources)
                    ;; A sibling ref can live inside the no-ref sources directory.
                    (let ((prefixes (cached-release-prefixes metadata)))
                      (if prefixes
                          (every (lambda (prefix)
                                   (let ((library (reduce-cache-path sources (list prefix))))
                                     (and (uiop:directory-exists-p library)
                                          (not (empty-directory-p library)))))
                                 prefixes)
                          (uiop:subdirectories sources)))))))))

(defun remove-symlinks-in-directory (directory)
  "Remove all top-level symbolic links in DIRECTORY.

Some Lisp/OS combinations (notably SBCL on macOS) silently drop
symlinks-to-directories and dangling symlinks from `(directory ...
:resolve-symlinks nil)`, so Quicklisp's delete-directory-tree leaves
them behind and rmdir then fails with ENOTEMPTY. Enumerate via `find`
with -print0 instead, which sees them reliably and handles paths with
embedded newlines."
  ;; Through a link, it would be the links of another directory.
  (when (and (not (symlink-p directory))
             (uiop:directory-exists-p directory))
    (let* ((dir (uiop:native-namestring directory))
           (output (handler-case
                       (uiop:run-program
                        (list "find" dir "-maxdepth" "1" "-type" "l" "-print0")
                        :output :string
                        :error-output nil
                        :ignore-error-status t)
                     (error () ""))))
      (dolist (path (uiop:split-string output :separator (string (code-char 0))))
        (when (and (string/= path "") (string/= path dir))
          (handler-case (delete-file path)
            (error (e)
              (warn-masked "Failed to remove symlink ~S: ~A" path e))))))))

(defun cache-lock-file ()
  (qlot/local-init/cache-core::cache-lock-file *cache-directory*))

(defmacro with-cache-lock ((mode) &body body)
  `(qlot/local-init/cache-core::with-cache-lock (*cache-directory* ,mode)
     ,@body))

(defun cache-child-directories (directory)
  (unless (symlink-p directory)
    (remove-if-not
     (lambda (child)
       (equal (butlast (pathname-directory child))
              (pathname-directory directory)))
     (uiop:subdirectories directory))))

(defun directory-component (directory)
  (car (last (pathname-directory directory))))

(defun looks-like-host-p (name)
  (or (find #\. name) (find #\: name) (string-equal name "localhost")))

(defun credential-authority-host (name)
  (let ((at (position #\@ name :from-end t)))
    (when (and at (< (1+ at) (length name)))
      (let* ((host (subseq name (1+ at)))
             (bracket (and (char= (char host 0) #\[)
                           (position #\] host)))
             (colon (position #\: host :start (if bracket (1+ bracket) 0))))
        (when (or (null colon)
                  (and (< (1+ colon) (length host))
                       (every #'digit-char-p (subseq host (1+ colon)))))
          host)))))

(defun git-credential-folders (directory)
  (loop for first in (cache-child-directories directory)
        for name = (directory-component first)
        if (credential-authority-host name)
          collect first
        else unless (string-equal name "ssh:")
          append (loop for second in (cache-child-directories first)
                       for host = (credential-authority-host (directory-component second))
                       when (and host (or (not (looks-like-host-p name))
                                          (looks-like-host-p host)))
                         collect second)))

(defun credential-folders ()
  (let ((root (truename *cache-directory*)))
    (append
     (remove-if-not (lambda (directory) (find #\@ (directory-component directory)))
                    (cache-child-directories (merge-pathnames "releases/" root)))
     (loop for name in '("metadata/" "sources/")
           for parent = (merge-pathnames name root)
           unless (symlink-p parent)
             append (loop for kind in '("git/" "ql-upstream/")
                          append (git-credential-folders (merge-pathnames kind parent)))))))

(defun remove-credential-folder (directory)
  (handler-case
      (let ((*error-output* (make-broadcast-stream)))
        (handler-bind ((warning #'muffle-warning))
          #+sbcl (delete-directory-tree directory)
          #-sbcl (delete-directory-tree directory :in-place t))
        t)
    ((or error storage-condition) () nil)))

(defun credential-folder-recent-p (directory)
  (cond
    ((symlink-p directory)
     (let ((output (run-program-in-directory
                    (uiop:pathname-parent-directory-pathname directory)
                    '("find" "." "-maxdepth" "1" "-mmin" "-60" "-print0")
                    :output :string :error-output :string)))
       (not (null (member (concatenate 'string "./" (directory-component directory))
                          (uiop:split-string output :separator (string (code-char 0)))
                          :test #'string=)))))
    (t
     (not (equal "" (run-program-in-directory directory
                     '("find" "." "-mmin" "-60" "-print" "-quit")
                     :output :string :error-output :string))))))

(defun remove-credential-folders ()
  (let* ((folders (credential-folders))
         (recent (remove-if-not #'credential-folder-recent-p folders))
         (eligible (set-difference folders recent))
         (removed (count-if #'remove-credential-folder eligible))
         (failed (- (length eligible) removed)))
    (when recent
      (warn "Kept ~D cache folder~:P with credentials in the folder names because they were modified within the last hour. A later run removes them."
            (length recent)))
    (when (plusp removed)
      (warn "Removed ~D cache folder~:P with credentials in the folder names. Change those credentials if the cache was shared or copied. Run qlot2 install to restore the removed entries."
            removed))
    (when (plusp failed)
      (warn "Could not remove ~D cache folder~:P with credentials in the folder names."
            failed))))

(defun cleanup-credential-folders ()
  (handler-case
      (with-cache-lock (:exclusive)
        (cond
          ((eq (qlot/local-init/cache-core::held-cache-lock-mode *cache-directory*) :exclusive)
           (remove-credential-folders))
          (t
           (let ((count (length (credential-folders))))
             (when (plusp count)
               (warn "Could not remove ~D cache folder~:P with credentials in the folder names because an exclusive cache lock is unavailable."
                     count))))))
    ((or error storage-condition) ()
      (warn "Could not clean up cache folders with credentials in their names."))))

(defun cached-source-directories (metadata-cache sources-cache)
  (let ((prefixes (cached-release-prefixes metadata-cache)))
    (if prefixes
        (loop for prefix in prefixes
              for dir = (reduce-cache-path sources-cache (list prefix))
              when (uiop:directory-exists-p dir) collect dir)
        (uiop:subdirectories sources-cache))))

(defun discard-installed-state (dist-path)
  "Delete what Quicklisp derived from the version of the dist in DIST-PATH.
It reads the cdb files and installed markers in preference to the metadata,
and unpacks a release into software/, through any link left there."
  (dolist (file '("releases.cdb" "systems.cdb"))
    (uiop:delete-file-if-exists (merge-pathnames file dist-path)))
  (let ((installed (merge-pathnames "installed/" dist-path))
        (software (merge-pathnames "software/" dist-path)))
    (when (uiop:directory-exists-p installed)
      (delete-directory-tree installed))
    (when (uiop:directory-exists-p software)
      ;; Unlink first: the targets are shared with other projects.
      (remove-symlinks-in-directory software)
      (delete-directory-tree software))))

(defun restore-from-cache (source dist-path &optional (mark-installing (constantly nil)))
  "Restore SOURCE into DIST-PATH from cache. Returns T on success, NIL on fallback."
  (let ((restored-paths nil))
    (handler-case
        (let ((metadata-cache (cache-metadata-path source)))
          (unless metadata-cache
            (return-from restore-from-cache))
          (with-cache-lock (:shared)
            (let ((sources-cache (cache-sources-path source)))
              (funcall mark-installing)
              (ensure-directories-exist dist-path)
              (discard-installed-state dist-path)
              ;; copy metadata files
              (dolist (file +metadata-files+)
                (let ((src (merge-pathnames file metadata-cache))
                      (dst (merge-pathnames file dist-path)))
                  (uiop:delete-file-if-exists dst)
                  (uiop:copy-file src dst)))
              (unless (source-metadata-only-cache-p source)
                (let ((software-dir (merge-pathnames "software/" dist-path)))
                  (ensure-directories-exist software-dir)
                  (when (and sources-cache (uiop:directory-exists-p sources-cache))
                    (dolist (project-dir (cached-source-directories metadata-cache sources-cache))
                      (let* ((dir-name (car (last (pathname-directory project-dir))))
                             (link-path (merge-pathnames
                                         (make-pathname :directory (list :relative dir-name))
                                         software-dir)))
                        (create-symlink project-dir link-path)
                        (push link-path restored-paths))))
                  (when restored-paths
                    (create-install-markers dist-path))))
              t)))
      ((or file-error type-error) (e)
        (warn-masked "Cache for ~A is unusable, will reinstall: ~A"
                     (source-project-name source) e)
        (dolist (path restored-paths)
          (when (symlink-p path)
            (handler-case (remove-path path)
              (file-error () nil))))
        ;; The restore already failed and was reported. This hides a failure to take the lock
        ;; or to delete the unusable entry, which then stays in the cache.
        #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
        (ignore-errors
          (with-cache-lock (:exclusive)
            (cleanup-incomplete-cache-entry (cache-metadata-path source) nil nil)))
        nil))))

(defun save-to-cache (source dist-path &optional (mark-installing (constantly nil)))
  "Attempt to save SOURCE from DIST-PATH into cache; non-fatal on failure."
  (when (source-credentials-prevent-cache-p source)
    (warn "Skipping cache for ~A: credentials present in URL" (source-project-name source))
    (return-from save-to-cache))
  (handler-case
      (save-to-cache-impl source dist-path mark-installing)
    (storage-condition (e)
      (warn-masked "Failed to cache ~A: storage error ~A" (source-project-name source) e))
    (error (e)
      (warn-masked "Failed to cache ~A: ~A" (source-project-name source) e))))

(defun owned-source-dir-names (dist-path)
  (let ((software (merge-pathnames "software/" dist-path)))
    (when (uiop:directory-exists-p software)
      (loop for dir in (uiop:subdirectories software)
            for name = (car (last (pathname-directory dir)))
            when (and (valid-source-dir-name-p name) (not (symlink-p dir)))
              collect name))))

(defun delete-directory-if-empty (directory)
  (unless (or (uiop:directory-files directory) (uiop:subdirectories directory))
    (uiop:delete-empty-directory directory)))

(defun cleanup-incomplete-cache-entry (metadata-cache sources-cache owned-source-dirs)
  ;; A git cache directory can also hold entries for individual refs.
  (when (and metadata-cache (uiop:directory-exists-p metadata-cache))
    (dolist (file +metadata-files+)
      (let ((path (merge-pathnames file metadata-cache)))
        (when (or (symlink-p path) (uiop:file-exists-p path))
          (delete-file path))))
    (delete-directory-if-empty metadata-cache))
  (when (and sources-cache (uiop:directory-exists-p sources-cache))
    (dolist (name owned-source-dirs)
      (let ((child (reduce-cache-path sources-cache (list name))))
        (when (or (symlink-p child) (uiop:directory-exists-p child))
          (remove-path child))))
    (delete-directory-if-empty sources-cache)))

(defun restore-staged-libraries (names software-dir sources-staging sources-cache replacing)
  "Put the libraries NAMES, staged by a failed save, back into SOFTWARE-DIR.
Returns T unless one of them is left only in the cache."
  (let ((restored t))
    (dolist (name names restored)
      (let ((library (reduce-cache-path software-dir (list name)))
            (staged (reduce-cache-path sources-staging (list name))))
        ;; A library which was copied is still there until it is replaced with a link.
        (when (or replacing
                  (symlink-p library)
                  (not (uiop:directory-exists-p library)))
          (let ((from (if (uiop:directory-exists-p staged)
                          staged
                          (reduce-cache-path sources-cache (list name)))))
            (handler-case
                (progn
                  (remove-path library)
                  (move-directory from library))
              (error (e)
                (setf restored nil)
                (warn-masked "Failed to restore ~A, which is left in ~A: ~A"
                             name (uiop:native-namestring from) e)))))))))

(defun save-to-cache-impl (source dist-path &optional (mark-installing (constantly nil)))
  (let ((metadata-cache (cache-metadata-path source))
        (sources-cache (unless (source-metadata-only-cache-p source)
                         (cache-sources-path source))))
    (unless metadata-cache
      (return-from save-to-cache-impl))
    (with-cache-lock (:exclusive)
      (when (cache-exists-p source)
        ;; ensure local software points at cache if someone else wrote it
        (when sources-cache
          (let ((software-dir (merge-pathnames "software/" dist-path)))
            (dolist (project-dir (uiop:subdirectories software-dir))
              (let* ((dir-name (car (last (pathname-directory project-dir))))
                     (cache-target (merge-pathnames
                                    (make-pathname :directory (list :relative dir-name))
                                    sources-cache)))
                (funcall mark-installing)
                (remove-path project-dir)
                (create-symlink cache-target project-dir)))))
        (return-from save-to-cache-impl))
      ;; Fail before moving local software if the old entry cannot be removed.
      (cleanup-incomplete-cache-entry metadata-cache sources-cache
                                      (when sources-cache
                                        (owned-source-dir-names dist-path)))
      (let ((metadata-staging (staging-path metadata-cache))
            (sources-staging (when sources-cache (staging-path sources-cache)))
            (software-dir (merge-pathnames "software/" dist-path))
            (staged-dir-names nil)
            (replacing nil)
            (published nil)
            (restored t))
        (delete-directory-tree metadata-staging)
        (when sources-staging
          (delete-directory-tree sources-staging))
        (unwind-protect
             (progn
               ;; metadata
               (ensure-directories-exist metadata-staging)
               (dolist (file +metadata-files+)
                 (let ((src (merge-pathnames file dist-path))
                       (dst (merge-pathnames file metadata-staging)))
                   (uiop:delete-file-if-exists dst)
                   (uiop:copy-file src dst)))
               (when sources-staging
                 (ensure-directories-exist sources-staging)
                 (dolist (dir (uiop:subdirectories software-dir))
                   (unless (symlink-p dir)
                     (let ((name (car (last (pathname-directory dir)))))
                       (funcall mark-installing)
                       (push name staged-dir-names)
                       (stage-directory dir (reduce-cache-path sources-staging (list name)))))))
               ;; Publish whole directories unless they contain nested entries.
               (when sources-staging
                 (cond
                   ((uiop:directory-exists-p sources-cache)
                    (dolist (name staged-dir-names)
                      (let ((target (reduce-cache-path sources-cache (list name))))
                        (rename-file (reduce-cache-path sources-staging (list name)) target)
                        (make-directory-read-only target))))
                   (t
                    (rename-file sources-staging sources-cache)
                    (make-directory-read-only sources-cache)))
                 (ensure-directories-exist software-dir)
                 (setf replacing t)
                 (dolist (name staged-dir-names)
                   (create-symlink (reduce-cache-path sources-cache (list name))
                                   (reduce-cache-path software-dir (list name)))))
               ;; Publish metadata last, after local software links are usable.
               (if (uiop:directory-exists-p metadata-cache)
                   (dolist (file +metadata-files+)
                     (rename-file (merge-pathnames file metadata-staging)
                                  (merge-pathnames file metadata-cache)))
                   (rename-file metadata-staging metadata-cache))
               (setf published t))
          (unless (or published (null sources-staging))
            (setf restored (restore-staged-libraries staged-dir-names software-dir
                                                     sources-staging sources-cache
                                                     replacing)))
          ;; Cleanup must not replace the error being unwound. A directory that can't be
          ;; deleted stays, unreported.
          #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
          (ignore-errors (delete-directory-tree metadata-staging))
          (when (and sources-staging restored)
            ;; Cleanup must not replace the error being unwound. A directory that can't be
            ;; deleted stays, unreported.
            #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
            (ignore-errors (delete-directory-tree sources-staging))))))))

(defun parse-releases-txt (dist-path)
  "Parse releases.txt and return an alist mapping prefix to (release-name . system-files)."
  (let ((releases-file (merge-pathnames "releases.txt" dist-path))
        (result nil))
    (when (uiop:file-exists-p releases-file)
      (with-open-file (stream releases-file)
        (loop for line = (read-line stream nil nil)
              while line
              do (unless (or (zerop (length line))
                             (char= (char line 0) #\#))
                   ;; Format: project url size file-md5 content-sha1 prefix [system-file1..]
                   (let* ((parts (uiop:split-string line :separator " "))
                          (release-name (first parts))
                          (prefix (sixth parts))
                          (system-files (nthcdr 6 parts)))
                     (when (and release-name prefix)
                       (push (cons prefix (cons release-name system-files)) result)))))))
    result))

(defun create-install-markers (dist-path)
  "Create Quicklisp install marker files for all projects in dist-path.
Paths in marker files are stored relative to qlhome (parent of dists/)."
  (let* ((installed-dir (merge-pathnames "installed/" dist-path))
         (releases-dir (merge-pathnames "releases/" installed-dir))
         (systems-dir (merge-pathnames "systems/" installed-dir))
         (software-dir (merge-pathnames "software/" dist-path))
         ;; qlhome is the parent of dists/, which is two levels up from dist-path
         ;; dist-path: .qlot/dists/<distname>/ -> qlhome: .qlot/
         (qlhome (uiop:pathname-parent-directory-pathname
                  (uiop:pathname-parent-directory-pathname dist-path)))
         ;; Get prefix -> (release-name . system-files) mapping
         (prefix-to-info (parse-releases-txt dist-path)))
    (ensure-directories-exist releases-dir)
    (ensure-directories-exist systems-dir)
    (dolist (project-path (uiop:subdirectories software-dir))
      (let* ((prefix (car (last (pathname-directory project-path))))
             ;; Get release info from releases.txt
             (release-info (cdr (assoc prefix prefix-to-info :test #'string=)))
             (release-name (or (car release-info) prefix))
             (system-files (cdr release-info)))
        ;; Create release marker
        (with-open-file (s (merge-pathnames (format nil "~A.txt" release-name) releases-dir)
                           :direction :output :if-exists :supersede)
          (write-line (enough-namestring project-path qlhome) s))
        ;; Create system markers using paths from releases.txt
        ;; This handles .asd files in subdirectories (e.g., src/foo.asd)
        (dolist (system-file system-files)
          (when (and system-file (string/= system-file ""))
            (let* ((asd-path (merge-pathnames system-file project-path))
                   (system-name (pathname-name asd-path)))
              (with-open-file (s (merge-pathnames (format nil "~A.txt" system-name) systems-dir)
                                 :direction :output :if-exists :supersede)
                (write-line (enough-namestring asd-path qlhome) s)))))))))

(defun list-directory-entries (directory)
  "List all entries (files and subdirectories) in DIRECTORY without resolving symlinks."
  (append (uiop:directory-files directory)
          (uiop:subdirectories directory)))

(defun empty-directory-p (directory)
  (null (list-directory-entries directory)))

(defun missing-release-p (dist-path)
  "Return T if a release listed in DIST-PATH's releases.txt has no files.
An update which failed leaves either no directory for it, or an empty one.
An unlisted empty directory is what an update leaves of the previous release."
  (loop for (prefix) in (parse-releases-txt dist-path)
        for directory = (merge-pathnames
                         (make-pathname :directory (list :relative "software" prefix))
                         dist-path)
        thereis (or (not (uiop:directory-exists-p directory))
                    (empty-directory-p directory))))

(defun validate-dist-installation (dist-path &key (check-releases t))
  "Validate that all entries in the dist's software directory are accessible.
With CHECK-RELEASES, also that no release of the dist is missing or empty.
Returns T if the installation is valid, NIL otherwise."
  (let ((software (merge-pathnames "software/" dist-path)))
    (and (or (not (uiop:directory-exists-p software))
             (let ((entries (list-directory-entries software)))
               (and entries
                    (loop for entry in entries
                          always (probe-file entry)))))
         (not (and check-releases (missing-release-p dist-path))))))

;;;
;;; Release-level caching
;;;
;;; Caches individual releases from standard Quicklisp distributions.
;;;

(defun releases-directory ()
  "Return the directory where release caches are stored."
  (qlot/local-init/cache-core::releases-directory *cache-directory*))

(defun release-cache-path (dist-canonical-url release-name archive-md5)
  "Return the path to a cached release directory."
  (qlot/local-init/cache-core::release-cache-path
   *cache-directory* dist-canonical-url release-name archive-md5))

(defun release-cache-exists-p (dist-canonical-url release-name archive-md5)
  "Check if a release is cached and valid."
  (qlot/local-init/cache-core::release-cache-exists-p
   *cache-directory* *cache-enabled* dist-canonical-url release-name archive-md5))

(defun restore-release-from-cache (dist-canonical-url release-name archive-md5 target-dir prefix)
  "Create symlink at TARGET-DIR/PREFIX pointing to cached release.
Returns T on success."
  (qlot/local-init/cache-core::restore-release-from-cache
   *cache-directory* dist-canonical-url release-name archive-md5 target-dir prefix))

(defun save-release-to-cache (dist-canonical-url release-name archive-md5 source-dir prefix)
  "Move installed release to cache and create symlink back."
  (qlot/local-init/cache-core::save-release-to-cache
   *cache-directory* *cache-enabled* dist-canonical-url release-name archive-md5 source-dir prefix))
