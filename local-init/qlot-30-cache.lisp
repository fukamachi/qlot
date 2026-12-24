;;; qlot-30-cache.lisp - Release-level cache for ql:quickload
;;;
;;; This file is self-contained and sets up release-level caching
;;; so that ql:quickload can use the global cache after qlot install.
;;;
;;; SYNC POLICY:
;;; Many functions here are duplicated from src/cache.lisp because local-init
;;; files must be self-contained (they run in the user's Quicklisp environment
;;; where qlot's own ASDF systems are not loaded).
;;;
;;; Duplicated from src/cache.lisp:
;;;   reduce-cache-path, split-path, strip-trailing-slash, symlink-p,
;;;   remove-path, copy-directory-tree, copy-execute-bits, create-symlink,
;;;   staging-path, stage-directory, move-directory, publish-release,
;;;   make-directory-read-only, cache-lock-file, acquire-lock, release-lock,
;;;   with-cache-lock, releases-directory, canonicalize-dist-url,
;;;   release-cache-key, release-cache-path, release-cache-exists-p,
;;;   restore-release-from-cache, save-release-to-cache
;;;
;;; Duplicated from src/utils.lisp:
;;;   with-package-functions
;;;
;;; Duplicated from src/utils/file.lisp:
;;;   copy-directory
;;;
;;; Intentional divergences from src/cache.lisp:
;;;   - symlink-p, acquire-lock, release-lock: ECL-specific branches are
;;;     omitted because ext:flock is unavailable in the local-init context.
;;;     Falls back to shell commands / no-op (same as other non-SBCL/CCL).
;;;   - initialize-cache: Simpler version without ensure-cache-writable,
;;;     check-cache-version, or cleanup-orphaned-staging (handled by qlot install).
;;;
;;; This file also checks the MD5 of release archives (see "Archive check"). The qlot process
;;; loads it for that check, too.
;;;
;;; When modifying src/cache.lisp, check if changes should be propagated here.
;;;

(defpackage #:qlot/local-init/cache
  (:use #:cl))
(in-package #:qlot/local-init/cache)

;;;
;;; Configuration
;;;
;;; Cache settings are computed from environment variables and XDG defaults,
;;; matching the logic in qlot/cache.lisp's initialize-cache function.
;;;

(defvar *cache-enabled* nil
  "When T, release-level caching is enabled.")

(defvar *cache-directory* nil
  "Directory where cached releases are stored.")

(defun initialize-cache ()
  "Initialize cache settings from environment variables and XDG defaults."
  (setf *cache-enabled*
        (not (uiop:getenvp "QLOT_NO_CACHE")))
  (setf *cache-directory*
        (uiop:ensure-directory-pathname
         (or (uiop:getenvp "QLOT_CACHE_DIRECTORY")
             (merge-pathnames "qlot/" (uiop:xdg-cache-home))))))

;;;
;;; Utility macro
;;;

(defmacro with-package-functions (package-designator functions &body body)
  (let ((args (gensym "ARGS")))
    `(flet (,@(loop for fn in functions
                    collect `(,fn (&rest ,args)
                                  (apply
                                   ,(if (and (listp fn) (eq (car fn) 'setf))
                                        `(eval `(function (setf ,(intern ,(string (cadr fn)) ',package-designator))))
                                        `(symbol-function (intern ,(string fn) ',package-designator)))
                                   ,args))))
       ,@body)))

;;;
;;; Utility functions (from cache.lisp)
;;;

(defun reduce-cache-path (base components)
  (reduce (lambda (pathname component)
            (merge-pathnames (make-pathname :directory (list :relative component))
                             pathname))
          components
          :initial-value (uiop:ensure-directory-pathname base)))

(defun split-path (path)
  (when (and path (string/= "" path))
    (remove-if (lambda (segment) (string= segment ""))
               (uiop:split-string path :separator "/"))))

(defun staging-path (pathname)
  (let* ((target (uiop:ensure-directory-pathname pathname))
         (directory (pathname-directory target))
         (staging-name (concatenate 'string (car (last directory)) ".staging")))
    (make-pathname :directory (append (butlast directory) (list staging-name))
                   :defaults target)))

(defun strip-trailing-slash (path)
  "Remove trailing slash from a path string."
  (let ((str (if (pathnamep path)
                 (namestring path)
                 path)))
    (if (and (< 1 (length str))
             (char= (char str (1- (length str))) #\/))
        (subseq str 0 (1- (length str)))
        str)))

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
    #+abcl
    (handler-case
        (java:jstatic "isSymbolicLink"
                      "java.nio.file.Files"
                      (java:jstatic "get"
                                    "java.nio.file.Paths"
                                    clean-path
                                    (java:jnew-array "java.lang.String" 0)))
      (error () nil))
    #-(or (and sbcl (not win32)) ccl abcl)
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

(defun copy-directory (dir destination &key exclude)
  "Recursively copy directory."
  (let ((files
          (remove-if (or exclude (constantly nil)) (uiop:directory-files dir))))
    (when files
      (ensure-directories-exist destination)
      (dolist (file files)
        (uiop:copy-file file
                        (merge-pathnames (file-namestring file) destination)))))
  (dolist (subdir (uiop:subdirectories dir))
    (copy-directory subdir
                    (merge-pathnames (enough-namestring subdir dir) destination)
                    :exclude exclude)))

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

(defun create-symlink (target link)
  "Create a symbolic link at LINK pointing to TARGET."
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
      ;; Fallback to copy when symlink creation fails
      (copy-directory-tree target link))))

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

;;;
;;; File locking
;;;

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
  #-(or (and sbcl (not win32)) ccl)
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
  #-(or (and sbcl (not win32)) ccl)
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

;;;
;;; Release-level cache functions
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

;;;
;;; Install markers (for Quicklisp to recognize as installed)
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

;;;
;;; MD5
;;;

(defun md5-function ()
  "Return a function from a file to its MD5 octets, or NIL if this Lisp has none."
  #+sbcl (ignore-errors (require :sb-md5))
  (let ((sb-md5 (uiop:find-symbol* '#:md5sum-file '#:sb-md5 nil))
        (ironclad (uiop:find-symbol* '#:digest-file '#:ironclad nil)))
    (cond
      (sb-md5 (symbol-function sb-md5))
      (ironclad (lambda (file) (funcall ironclad :md5 file))))))

;;;
;;; Release cache hook implementation
;;;

(defun release-cache-install-impl (release default-fn)
  "Handle caching logic for release installation via hook."
  (with-package-functions #:ql-dist (archive-url dist canonical-distinfo-url name
                                     archive-md5 prefix relative-to)
    (let ((archive-url (archive-url release)))
      ;; Skip caching for qlot:// sources (already handled by dist-level cache)
      (when (uiop:string-prefix-p "qlot://" archive-url)
        (return-from release-cache-install-impl (funcall default-fn)))

      (let* ((dist (dist release))
             (dist-url (canonicalize-dist-url (canonical-distinfo-url dist)))
             (release-name (name release))
             (archive-md5 (archive-md5 release))
             (prefix (prefix release))
             (software-dir (relative-to dist
                                        (make-pathname :directory '(:relative "software")))))
        ;; Check cache first
        (cond
          ((release-cache-exists-p dist-url release-name archive-md5)
           ;; Cache hit - try to restore, fall back to normal install on failure
           (handler-case
               (progn
                 (restore-release-from-cache dist-url release-name archive-md5 software-dir prefix)
                 (create-release-install-markers release)
                 release)
             (error ()
               ;; Cache restoration failed, fall back to normal install
               (funcall default-fn))))
          (t
           ;; Cache miss - install normally then try to cache
           (funcall default-fn)
           ;; Don't share a release whose archive couldn't be checked
           (when (md5-function)
             (handler-case
                 (save-release-to-cache dist-url release-name archive-md5 software-dir prefix)
               ((or error storage-condition) (e)
                 (warn "Failed to cache release ~A: ~A" release-name e))))
           release))))))

;;;
;;; Archive check
;;;
;;; The Quicklisp client compares only the size of an archive with releases.txt.
;;;

(defvar *archive-error-class* 'simple-error
  "The condition class for a mismatch. Set by qlot to a class of its own.")

(defvar *cache-directory-variable* '*cache-directory*
  "The variable that has the cache directory in effect. Set by qlot to its own.")

(defun check-archive-md5 (release)
  "Delete the archive of RELEASE and signal an error if its MD5 isn't the one in releases.txt."
  (with-package-functions #:ql-dist (archive-url archive-md5 local-archive-file dist name)
    (let ((file (local-archive-file release))
          (md5-function (md5-function)))
      (when md5-function
        (let ((expected (archive-md5 release))
              (actual (format nil "~(~{~2,'0X~}~)" (coerce (funcall md5-function file) 'list))))
          (unless (string-equal expected actual)
            (delete-file file)
            (error *archive-error-class*
                   :format-control "The MD5 of the archive ~A is not the one listed in the dist ~S.~@
                                      ~2Texpected: ~A~@
                                      ~2Tactual:   ~A~@
                                    The archive file was removed. An earlier version of Qlot may have installed ~
                                    and cached such an archive without this check. To clear it, delete these ~
                                    directories and run 'qlot install':~@
                                      ~2T~A~@
                                      ~2T~A"
                   :format-arguments
                   (list (archive-url release) (name (dist release)) expected actual
                         (uiop:native-namestring (symbol-value *cache-directory-variable*))
                         (uiop:native-namestring
                          (symbol-value (uiop:find-symbol* '#:*quicklisp-home* '#:ql)))))))))))

(defvar *archive-check-method-defined* nil)

(defun setup-archive-check-method ()
  "Extend the client's archive check once Quicklisp is available."
  (when (and (not *archive-check-method-defined*) (find-package '#:ql-dist))
    (eval
     `(defmethod ,(uiop:find-symbol* '#:check-local-archive-file '#:ql-dist) :after
          ((release ,(uiop:find-symbol* '#:release '#:ql-dist)))
        (check-archive-md5 release)))
    (setf *archive-check-method-defined* t)))

;;;
;;; Method setup
;;;

(defvar *release-cache-method-defined* nil)

(defvar *release-cache-install-hook* nil
  "When set by qlot/install, handle release installation in place of local caching.")

(defun setup-release-cache-method ()
  "Define the release installation wrapper once Quicklisp is available."
  (when (and (not *release-cache-method-defined*) (find-package '#:ql-dist))
    (let ((install-sym (uiop:find-symbol* '#:install '#:ql-dist))
          (release-sym (uiop:find-symbol* '#:release '#:ql-dist)))
      (handler-bind (#+sbcl (sb-kernel:redefinition-warning #'muffle-warning))
        (eval
         `(defmethod ,install-sym :around ((release ,release-sym))
            (let ((next-method (lambda () (call-next-method))))
              (cond
                (*release-cache-install-hook*
                 (funcall *release-cache-install-hook* release next-method))
                (*cache-enabled*
                 (release-cache-install-impl release next-method))
                (t
                 (funcall next-method)))))))
      (setf *release-cache-method-defined* t))))

;;;
;;; Initialize on load
;;;

(initialize-cache)
(setup-archive-check-method)
(when *cache-enabled*
  (setup-release-cache-method))
