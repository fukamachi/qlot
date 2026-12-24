(defpackage #:qlot/cache
  (:use #:cl)
  (:import-from #:qlot/source/base
                #:source
                #:source-project-name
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
                #:source-distribution)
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
  (:import-from #:qlot/utils/file
                #:copy-directory)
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
  (merge-pathnames "metadata/" *cache-directory*))

(defun sources-directory ()
  (merge-pathnames "sources/" *cache-directory*))

(defun initialize-cache (&optional directory)
  "Set up the cache in DIRECTORY, else in QLOT_CACHE_DIRECTORY, else in *CACHE-DIRECTORY*."
  (let ((directory (or directory (uiop:getenvp "QLOT_CACHE_DIRECTORY"))))
    (when directory
      (setf *cache-directory* (uiop:ensure-directory-pathname directory))))
  (when (uiop:getenvp "QLOT_NO_CACHE")
    (setf *cache-enabled* nil))
  (when *cache-enabled*
    (ensure-cache-writable))
  (when *cache-enabled*
    (check-cache-version))
  (when *cache-enabled*
    (cleanup-orphaned-staging)))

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
      (warn "Cache directory ~A is not writable: ~A. Disabling cache."
            *cache-directory* condition)
      (setf *cache-enabled* nil)
      nil)))

(defun write-cache-version ()
  (let ((version-file (cache-version-file)))
    (ensure-directories-exist version-file)
    (with-open-file (stream version-file
                            :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
      (write *cache-format-version* :stream stream :base 10 :radix nil))))

(defun check-cache-version ()
  (let* ((version-file (cache-version-file))
         (content (if (uiop:file-exists-p version-file)
                      (uiop:read-file-string version-file)
                      ""))
         (version (string-trim '(#\Space #\Tab #\Return #\Newline) content)))
    (cond
      ((string= version "")
       (write-cache-version))
      ((string= version (princ-to-string *cache-format-version*)))
      ;; Qlot writes only digits, without a newline.
      ((every #'digit-char-p content)
       (warn "Cache version mismatch (~A vs ~A). Clearing cache."
             content *cache-format-version*)
       (clear-cache)
       (write-cache-version))
      (t
       (warn "~A was not written by Qlot. Disabling cache."
             (uiop:native-namestring version-file))
       (setf *cache-enabled* nil)))))

(defun clear-cache ()
  "Delete what Qlot caches. Other files in the cache directory are kept."
  (dolist (directory (list (metadata-directory)
                           (sources-directory)
                           (releases-directory)))
    (cond
      ((symlink-p directory)
       (remove-path directory))
      ((uiop:directory-exists-p directory)
       (uiop:delete-directory-tree directory :validate t)))))

(defun cleanup-orphaned-staging ()
  (flet ((staging-directories (base)
           (when (uiop:directory-exists-p base)
             (remove-if-not (lambda (dir)
                              (uiop:string-suffix-p (namestring dir) ".staging/"))
                            (uiop:subdirectories base)))))
    (dolist (dir (append (staging-directories (metadata-directory))
                         (staging-directories (sources-directory))))
      (ignore-errors
        (uiop:delete-directory-tree dir :validate t)))))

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

(defmethod cache-key ((source source-ql))
  (when (slot-boundp source 'qlot/source/base::version)
    (list "ql" "quicklisp"
          (format nil "~A-~A"
                  (source-project-name source)
                  (source-version source)))))

(defmethod cache-key ((source source-ql-dist))
  (when (slot-boundp source 'qlot/source/base::version)
    (list "ql" (source-ql-dist-dist-name source)
          (format nil "~A-~A"
                  (source-project-name source)
                  (source-version source)))))

(defmethod cache-key ((source source-ultralisp))
  (when (slot-boundp source 'qlot/source/base::version)
    (list "ql" "ultralisp"
          (format nil "~A-~A"
                  (source-project-name source)
                  (source-version source)))))

(defmethod cache-key ((source source-dist))
  (when (slot-boundp source 'qlot/source/base::version)
    (list "dist"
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

(defun reduce-cache-path (base components)
  (reduce (lambda (pathname component)
            (merge-pathnames (make-pathname :directory (list :relative component))
                             pathname))
          components
          :initial-value (uiop:ensure-directory-pathname base)))

(defun cache-metadata-path (source)
  (let ((key (cache-key source)))
    (when key
      (reduce-cache-path (metadata-directory) key))))

(defun cache-sources-path (source)
  (let ((key (cache-key source)))
    (when key
      (reduce-cache-path (sources-directory) key))))

(defun normalize-git-url (url)
  (when (and (stringp url)
             (plusp (length url)))
    (let ((result (string-right-trim "/" url)))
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

(defun split-path (path)
  (when (and path (string/= "" path))
    (remove-if (lambda (segment)
                 (member segment '("" "." "..") :test #'string=))
               (uiop:split-string path :separator "/"))))

(defun staging-path (pathname)
  (let* ((target (uiop:ensure-directory-pathname pathname))
         (directory (pathname-directory target))
         (staging-name (concatenate 'string (car (last directory)) ".staging")))
    (make-pathname :directory (append (butlast directory) (list staging-name))
                   :defaults target)))

(defun http-url-has-userinfo-p (url)
  "Return T if URL is an HTTP(S) URL with userinfo, such as a token without a colon."
  (let ((scheme (search "://" url)))
    (when (and scheme
               (member (subseq url 0 scheme) '("http" "https") :test #'string-equal))
      (let* ((start (+ scheme 3))
             (end (position-if (lambda (char) (find char "/?#")) url :start start)))
        (not (null (position #\@ url :start start :end end)))))))

(defun url-has-credentials-p (url)
  "Return T if URL carries credentials: any userinfo over HTTP(S), or a password
otherwise. A lone user name, as in ssh://git@host/, isn't a credential."
  (when (stringp url)
    (or (http-url-has-userinfo-p url)
        (let ((at (position #\@ url))
              (scheme (search "://" url)))
          (and at scheme
               (< scheme at)
               (not (null (position #\: url :start (+ scheme 3) :end at))))))))

(defun source-has-credentials-p (source)
  (cond
    ((typep source 'source-git)
     (url-has-credentials-p (source-git-remote-url source)))
    ((typep source 'source-ql-upstream)
     (url-has-credentials-p (source-git-remote-url source)))
    ((typep source 'source-github)
     (url-has-credentials-p (source-github-repos source)))
    ;; After source-github, which is a source-http too.
    ((typep source 'source-http)
     (url-has-credentials-p (source-http-url source)))
    ((typep source 'source-dist)
     (url-has-credentials-p (source-distribution source)))
    (t nil)))

(defparameter +metadata-files+ '("distinfo.txt" "systems.txt" "releases.txt"))

(defun valid-source-dir-name-p (name)
  (and (stringp name)
       (not (member name '("" "." "..") :test #'string=))
       (not (find #\/ name))
       (not (find #\\ name))))

(defun cached-release-prefixes (metadata-cache)
  (when (and metadata-cache (uiop:directory-exists-p metadata-cache))
    (remove-duplicates
     (remove-if-not #'valid-source-dir-name-p
                    (mapcar #'car (parse-releases-txt metadata-cache)))
     :test #'string=)))

(defun cache-exists-p (source)
  (when (and *cache-enabled*
             (not (source-has-credentials-p source)))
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
                                   (uiop:directory-exists-p
                                    (reduce-cache-path sources (list prefix))))
                                 prefixes)
                          (uiop:subdirectories sources)))))))))

(defun stage-directory (from to)
  "Rename FROM to TO, or copy it if it can't be renamed, keeping FROM."
  (handler-case
      (progn
        (ensure-directories-exist to)
        (rename-file from to))
    (file-error ()
      (copy-directory-tree from to))))

(defun move-directory (from to)
  (stage-directory from to)
  (when (uiop:directory-exists-p from)
    (uiop:delete-directory-tree from :validate t))
  to)

(defun copy-execute-bits (from to)
  "Give the files copied from FROM to TO the execute bits, which copying drops."
  #-(and sbcl (not win32))
  (declare (ignore from to))
  #+(and sbcl (not win32))
  (progn
    (dolist (file (uiop:directory-files from))
      (let ((bits (logand (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring file)))
                          #o111)))
        (unless (zerop bits)
          (let ((copy (uiop:native-namestring
                       (merge-pathnames (file-namestring file) to))))
            (sb-posix:chmod copy (logior bits (logand (sb-posix:stat-mode (sb-posix:stat copy))
                                                      #o7777)))))))
    (dolist (subdir (uiop:subdirectories from))
      (copy-execute-bits subdir (merge-pathnames (enough-namestring subdir from) to)))))

(defun copy-directory-tree (from to)
  (ensure-directories-exist to)
  (copy-directory from to)
  (copy-execute-bits from to))

(defun strip-trailing-slash (path)
  "Remove trailing slash from a path string."
  (let ((str (if (pathnamep path)
                 (namestring path)
                 path)))
    (if (and (< 1 (length str))
             (char= (char str (1- (length str))) #\/))
        (subseq str 0 (1- (length str)))
        str)))

(defun create-symlink (target link)
  "Create a symbolic link at LINK pointing to TARGET.
TARGET and LINK can be pathnames or strings. Directory pathnames
with trailing slashes are handled correctly."
  (remove-path link)
  #+(and sbcl win32)
  (copy-directory-tree
   (uiop:ensure-pathname target :namestring :native :ensure-directory t)
   (uiop:ensure-pathname link :namestring :native :ensure-directory t))
  #-(and sbcl win32)
  (handler-case
      (let ((target-str (strip-trailing-slash target))
            (link-str (strip-trailing-slash link)))
        #+sbcl
        (sb-posix:symlink target-str link-str)
        #-sbcl
        (uiop:run-program (list "ln" "-s" target-str link-str)
                          :ignore-error-status t))
    (error ()
      ;; Fallback to copy when symlink creation fails (e.g., restricted FS)
      (copy-directory-tree target link))))

(defun symlink-p (path)
  "Return T if PATH is a symbolic link."
  #+(and sbcl win32)
  (declare (ignore path))
  #-(and sbcl win32)
  (let ((clean-path (strip-trailing-slash path)))
    #+(and sbcl (not win32))
    (handler-case
        (let ((stat (sb-posix:lstat clean-path)))
          (= (logand (sb-posix:stat-mode stat) #o170000)
             #o120000))
      (error () nil))
    #+ccl
    (handler-case
        (eq (ccl::%file-kind clean-path nil) :symbolic-link)
      (error () nil))
    #+ecl
    (handler-case
        (eq (ext:file-kind clean-path :follow-symlinks nil) :link)
      (error () nil))
    #+abcl
    (handler-case
        (java:jstatic "isSymbolicLink"
                      "java.nio.file.Files"
                      (java:jstatic "get"
                                    "java.nio.file.Paths"
                                    clean-path
                                    (java:jnew-array "java.lang.String" 0)))
      (error () nil))
    #-(or (and sbcl (not win32)) ccl ecl abcl)
    ;; Fallback: use shell command (works on Unix-like systems)
    (handler-case
        (zerop (nth-value 2
                 (uiop:run-program (list "test" "-L" clean-path)
                                   :ignore-error-status t)))
      (error () nil))))

(defun remove-path (path)
  #+(and sbcl win32)
  (let* ((path (uiop:ensure-pathname path :namestring :native))
         (directory (uiop:ensure-directory-pathname path)))
    (cond
      ((uiop:directory-exists-p directory)
       (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))
      ((uiop:file-pathname-p path)
       (uiop:delete-file-if-exists path))
      ((stringp (car (last (pathname-directory path))))
       (uiop:delete-file-if-exists
        (uiop:parse-native-namestring
         (string-right-trim '(#\/ #\\) (uiop:native-namestring path)))))))
  #-(and sbcl win32)
  (cond
    ;; Check for symlink first (before directory check, which follows symlinks)
    ((symlink-p path)
     (delete-file (parse-namestring (string-right-trim "/" (namestring path)))))
    ((uiop:directory-exists-p path)
     (uiop:delete-directory-tree path :validate t :if-does-not-exist :ignore))
    ((probe-file path)
     (uiop:delete-file-if-exists path))
    (t nil)))

(defun remove-symlinks-in-directory (directory)
  "Remove all top-level symbolic links in DIRECTORY.

Some Lisp/OS combinations (notably SBCL on macOS) silently drop
symlinks-to-directories and dangling symlinks from `(directory ...
:resolve-symlinks nil)`, so Quicklisp's delete-directory-tree leaves
them behind and rmdir then fails with ENOTEMPTY. Enumerate via `find`
with -print0 instead, which sees them reliably and handles paths with
embedded newlines."
  (when (uiop:directory-exists-p directory)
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
              (warn "Failed to remove symlink ~S: ~A" path e))))))))

(defun make-directory-read-only (path)
  #+(and sbcl win32) (declare (ignore path))
  #+(and sbcl (not win32))
  (progn
    (dolist (file (uiop:directory-files path))
      (sb-posix:chmod (namestring file)
                      (if (logtest (sb-posix:stat-mode (sb-posix:stat (namestring file)))
                                   #o111)
                          #o555
                          #o444)))
    (dolist (subdir (uiop:subdirectories path))
      (make-directory-read-only subdir))
    (sb-posix:chmod (namestring path) #o755))
  #-sbcl
  (unless (uiop:os-windows-p)
    (uiop:run-program (list "chmod" "-R" "a-w,a+r" (uiop:native-namestring path)))))

(defun cache-lock-file ()
  (merge-pathnames "cache.lock" *cache-directory*))

(defun acquire-lock (stream mode)
  #+(and sbcl (not win32))
  (let ((fd (sb-sys:fd-stream-fd stream)))
    (ecase mode
      (:shared
       (sb-posix:fcntl fd sb-posix:f-setlkw
                       (make-instance 'sb-posix:flock
                                      :type sb-posix:f-rdlck
                                      :whence sb-posix:seek-set
                                      :start 0
                                      :len 0)))
      (:exclusive
       (sb-posix:fcntl fd sb-posix:f-setlkw
                       (make-instance 'sb-posix:flock
                                      :type sb-posix:f-wrlck
                                      :whence sb-posix:seek-set
                                      :start 0
                                      :len 0)))))
  #+ccl
  (let ((fd (ccl::stream-device stream :input)))
    (ecase mode
      (:shared (ccl::%flock fd 1))
      (:exclusive (ccl::%flock fd 2))))
  #+ecl
  (let ((fd (ext:file-stream-fd stream)))
    (ecase mode
      (:shared (ext:flock fd :shared :wait t))
      (:exclusive (ext:flock fd :exclusive :wait t))))
  #-(or (and sbcl (not win32)) ccl ecl)
  (declare (ignore stream mode)))

(defun release-lock (stream)
  #+(and sbcl (not win32))
  (let ((fd (sb-sys:fd-stream-fd stream)))
    (sb-posix:fcntl fd sb-posix:f-setlk
                    (make-instance 'sb-posix:flock
                                   :type sb-posix:f-unlck
                                   :whence sb-posix:seek-set
                                   :start 0
                                   :len 0)))
  #+ccl
  (let ((fd (ccl::stream-device stream :input)))
    (ccl::%flock fd 8))
  #+ecl
  (let ((fd (ext:file-stream-fd stream)))
    (ext:flock fd :unlock))
  #-(or (and sbcl (not win32)) ccl ecl)
  (declare (ignore stream)))

(defmacro with-cache-lock ((mode) &body body)
  (let ((lock-stream (gensym "LOCK-STREAM")))
    `(let* ((lock-file (cache-lock-file))
            (,lock-stream (progn
                            (ensure-directories-exist lock-file)
                            (open lock-file
                                  :direction :io
                                  :if-does-not-exist :create
                                  :if-exists :overwrite))))
       (unwind-protect
            (progn
              (acquire-lock ,lock-stream ,mode)
              ,@body)
         (release-lock ,lock-stream)
         (close ,lock-stream)))))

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
      (uiop:delete-directory-tree installed :validate t))
    (when (uiop:directory-exists-p software)
      ;; Unlink first: the targets are shared with other projects.
      (remove-symlinks-in-directory software)
      (uiop:delete-directory-tree software :validate t))))

(defun restore-from-cache (source dist-path)
  "Restore SOURCE into DIST-PATH from cache. Returns T on success, NIL on fallback."
  (let ((restored-paths nil))
    (handler-case
        (with-cache-lock (:shared)
          (let ((metadata-cache (cache-metadata-path source))
                (sources-cache (cache-sources-path source)))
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
            t))
      ((or file-error type-error) (e)
        (warn "Cache for ~A is unusable, will reinstall: ~A"
              (source-project-name source) e)
        (dolist (path restored-paths)
          (when (symlink-p path)
            (handler-case (remove-path path)
              (file-error () nil))))
        (ignore-errors
          (with-cache-lock (:exclusive)
            (cleanup-incomplete-cache-entry (cache-metadata-path source) nil nil)))
        nil))))

(defun save-to-cache (source dist-path)
  "Attempt to save SOURCE from DIST-PATH into cache; non-fatal on failure."
  (when (source-has-credentials-p source)
    (warn "Skipping cache for ~A: credentials present in URL" (source-project-name source))
    (return-from save-to-cache))
  (handler-case
      (save-to-cache-impl source dist-path)
    (storage-condition (e)
      (warn "Failed to cache ~A: storage error ~A" (source-project-name source) e))
    (error (e)
      (warn "Failed to cache ~A: ~A" (source-project-name source) e))))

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
                (warn "Failed to restore ~A, which is left in ~A: ~A"
                      name (uiop:native-namestring from) e)))))))))

(defun save-to-cache-impl (source dist-path)
  (let ((metadata-cache (cache-metadata-path source))
        (sources-cache (unless (source-metadata-only-cache-p source)
                         (cache-sources-path source))))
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
        (ignore-errors (uiop:delete-directory-tree metadata-staging :validate t))
        (when sources-staging
          (ignore-errors (uiop:delete-directory-tree sources-staging :validate t)))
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
                       (push name staged-dir-names)
                       (stage-directory dir (reduce-cache-path sources-staging (list name)))))))
               ;; Publish whole directories unless they contain nested entries.
               (when sources-staging
                 (if (uiop:directory-exists-p sources-cache)
                     (dolist (name staged-dir-names)
                       (let ((target (reduce-cache-path sources-cache (list name))))
                         (rename-file (reduce-cache-path sources-staging (list name)) target)
                         (make-directory-read-only target)))
                     (progn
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
          (ignore-errors (uiop:delete-directory-tree metadata-staging :validate t))
          (when (and sources-staging restored)
            (ignore-errors (uiop:delete-directory-tree sources-staging :validate t))))))))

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

(defun validate-dist-installation (dist-path)
  "Validate that all entries in the dist's software directory are accessible.
Returns T if the installation is valid, NIL otherwise."
  (let ((software (merge-pathnames "software/" dist-path)))
    (if (uiop:directory-exists-p software)
        (let ((entries (list-directory-entries software)))
          (and entries
               (loop for entry in entries
                     always (probe-file entry))))
        t)))

;;;
;;; Release-level caching
;;;
;;; Caches individual releases from standard Quicklisp distributions.
;;;

(defun releases-directory ()
  "Return the directory where release caches are stored."
  (merge-pathnames "releases/" *cache-directory*))

(defun canonicalize-dist-url (url)
  "Convert dist URL to filesystem-safe identifier.
e.g., https://dist.quicklisp.org/dist/quicklisp.txt -> dist.quicklisp.org/quicklisp"
  (when (and url (stringp url) (< 0 (length url)))
    (let ((result url))
      ;; Remove scheme
      (when (uiop:string-prefix-p "https://" result)
        (setf result (subseq result (length "https://"))))
      (when (uiop:string-prefix-p "http://" result)
        (setf result (subseq result (length "http://"))))
      (when (uiop:string-prefix-p "qlot://" result)
        (setf result (subseq result (length "qlot://"))))
      ;; Remove trailing .txt
      (when (uiop:string-suffix-p result ".txt")
        (setf result (subseq result 0 (- (length result) 4))))
      ;; Remove /dist/ prefix if present
      (setf result (uiop:split-string result :separator "/"))
      (setf result (remove-if (lambda (s) (string= s "dist")) result))
      (format nil "~{~A~^/~}" result))))

(defun release-cache-key (dist-canonical-url release-name archive-md5)
  "Generate cache key components for a release."
  (append (split-path dist-canonical-url)
          (list release-name archive-md5)))

(defun release-cache-path (dist-canonical-url release-name archive-md5)
  "Return the path to a cached release directory."
  (reduce-cache-path (releases-directory)
                     (release-cache-key dist-canonical-url release-name archive-md5)))

(defun release-cache-exists-p (dist-canonical-url release-name archive-md5)
  "Check if a release is cached and valid."
  (when *cache-enabled*
    (let ((path (release-cache-path dist-canonical-url release-name archive-md5)))
      (and path
           (uiop:directory-exists-p path)
           ;; Must have at least one subdirectory (the prefix dir)
           (uiop:subdirectories path)))))

(defun restore-release-from-cache (dist-canonical-url release-name archive-md5 target-dir prefix)
  "Create symlink at TARGET-DIR/PREFIX pointing to cached release.
Returns T on success."
  (with-cache-lock (:shared)
    (let* ((cache-path (release-cache-path dist-canonical-url release-name archive-md5))
           (cached-prefix-dir (merge-pathnames (make-pathname :directory (list :relative prefix))
                                               cache-path))
           (link-path (merge-pathnames (make-pathname :directory (list :relative prefix))
                                       target-dir)))
      (ensure-directories-exist target-dir)
      (create-symlink cached-prefix-dir link-path)
      t)))

(defun publish-release (source staging target)
  "Put SOURCE at TARGET by way of STAGING, so that TARGET is never partial.
On failure, SOURCE stays where it was."
  (let ((staging-root (uiop:pathname-parent-directory-pathname staging))
        (published nil))
    (when (uiop:directory-exists-p staging-root)
      (uiop:delete-directory-tree staging-root :validate t))
    (unwind-protect
         (progn
           (stage-directory source staging)
           (make-directory-read-only staging)
           (ensure-directories-exist (uiop:pathname-parent-directory-pathname target))
           (rename-file staging target)
           (setf published t))
      ;; SOURCE is gone if it was renamed rather than copied.
      (unless (or published (uiop:directory-exists-p source))
        (move-directory staging source))
      (when (uiop:directory-exists-p staging-root)
        (uiop:delete-directory-tree staging-root :validate t)))))

(defun save-release-to-cache (dist-canonical-url release-name archive-md5 source-dir prefix)
  "Move installed release to cache and create symlink back."
  (with-cache-lock (:exclusive)
    (let* ((cache-path (release-cache-path dist-canonical-url release-name archive-md5))
           (cached-prefix-dir (merge-pathnames (make-pathname :directory (list :relative prefix))
                                               cache-path))
           (source-prefix-dir (merge-pathnames (make-pathname :directory (list :relative prefix))
                                               source-dir)))
      ;; Check if already cached (maybe by concurrent process)
      (unless (release-cache-exists-p dist-canonical-url release-name archive-md5)
        (publish-release source-prefix-dir
                         (merge-pathnames (make-pathname :directory (list :relative prefix))
                                          (staging-path cache-path))
                         cached-prefix-dir))
      ;; Create symlink back (whether we just cached or it already existed)
      (remove-path source-prefix-dir)
      (create-symlink cached-prefix-dir source-prefix-dir))))
