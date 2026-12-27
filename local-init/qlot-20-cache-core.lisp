;;; qlot-20-cache-core.lisp - The release cache code shared by Qlot and local-init
;;;
;;; Qlot loads this file as the system "qlot/local-init/cache-core". It is also copied to
;;; .qlot/local-init/ for qlot-30-cache.lisp, which runs in the user's Lisp without Qlot's
;;; systems. So it must use nothing but CL and UIOP.
;;;
;;; It has no settings: the cache directory and whether the cache is enabled are arguments.
;;; src/cache.lisp and qlot-30-cache.lisp each have variables for them.

;; No exports, so that loading another version's file doesn't change the package.
(defpackage #:qlot/local-init/cache-core
  (:use #:cl))
(in-package #:qlot/local-init/cache-core)

#+(and sbcl (not win32))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

;; The compiled file, which is Qlot's own, replaces definitions a project's local-init loaded.
;; Unbind them first, as each would be a redefinition warning. Compiling redefines only macros.
(eval-when (:compile-toplevel)
  (do-symbols (symbol *package*)
    (when (and (eq (symbol-package symbol) *package*)
               (macro-function symbol))
      (fmakunbound symbol))))
(eval-when (:load-toplevel)
  (do-symbols (symbol *package*)
    (when (and (eq (symbol-package symbol) *package*)
               (fboundp symbol))
      (fmakunbound symbol))))

;; The other way round, a project's file, perhaps of an earlier Qlot, must not replace what is
;; loaded. So the source is skipped then, unless it is being compiled.
;; (The reader takes a feature expression in the KEYWORD package, hence the prefixes.)
#+#.(cl:if (cl:and (cl:fboundp (uiop:find-symbol* '#:save-release-to-cache
                                                  '#:qlot/local-init/cache-core cl:nil))
                   (cl:not (cl:and cl:*compile-file-truename*
                                   (cl:equal (cl:pathname-name cl:*compile-file-truename*)
                                             "qlot-20-cache-core"))))
           '(:or)
           '(:and))
(progn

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
;;; Paths and files
;;;

(defun reduce-cache-path (base components)
  (reduce (lambda (pathname component)
            (merge-pathnames (make-pathname :directory (list :relative component))
                             pathname))
          components
          :initial-value (uiop:ensure-directory-pathname base)))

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

(defun strip-trailing-slash (path)
  "Remove trailing slash from PATH, a pathname or a native namestring."
  (let ((str (cond
               ((not (pathnamep path)) path)
               ;; Windows separates with "\\" there.
               ((uiop:os-windows-p) (substitute #\/ #\\ (uiop:native-namestring path)))
               (t (uiop:native-namestring path)))))
    (if (and (< 1 (length str))
             (char= (char str (1- (length str))) #\/))
        (subseq str 0 (1- (length str)))
        str)))

(defun run-program-in-directory (directory command &rest options)
  #+sbcl
  (apply #'uiop:run-program command :directory directory options)
  #-sbcl
  (uiop:with-current-directory (directory)
    (apply #'uiop:run-program command options)))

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
    ;; ECL uses it too: its ext:file-kind takes no keyword, so a call with one would say no for every link
    #-(or (and sbcl (not win32)) ccl abcl)
    ;; Fallback: use shell command (works on Unix-like systems)
    (handler-case
        (zerop (nth-value 2
                 (uiop:run-program '("sh" "-c" "path=$(cat; printf .); test -L \"${path%.}\"")
                                   :input (make-string-input-stream clean-path)
                                   :ignore-error-status t)))
      (error () nil))))

(defun delete-directory-tree (path &key in-place)
  "Delete the directory PATH, a pathname or a native namestring, with everything in it.
A link, PATH itself or one in the tree, is deleted as a link and its target is left as it is.
It is not an error if there is nothing at PATH.
With IN-PLACE, a command which deletes runs inside PATH."
  (declare (ignorable in-place))
  (let* ((path (merge-pathnames (uiop:ensure-pathname path :namestring :native)))
         (name (strip-trailing-slash path))
         ;; Not with :ENSURE-DIRECTORY, which escapes special characters twice.
         (directory (uiop:parse-native-namestring (concatenate 'string name "/"))))
    (flet ((existsp ()
             (or (symlink-p name)
                 (uiop:directory-exists-p directory))))
      (cond
        ((uiop:os-windows-p)
         ;; `rd' deletes links and junctions as such, but not when the name ends with a separator.
         (let ((name (string-right-trim "\\" (substitute #\\ #\/ name))))
           ;; Even in quotes, cmd.exe would replace %NAME% and delete another directory.
           (when (< 1 (count #\% name))
             (error 'file-error :pathname path))
           (uiop:run-program (format nil "rd /s /q \"~A\"" name)
                             :ignore-error-status t)))
        (#+sbcl (symlink-p name)
         #-sbcl (and in-place (symlink-p name))
         (delete-file (uiop:parse-native-namestring name)))
        ((not (existsp)))
        (t
         ;; SBCL follows no link in the tree. Others may, unlike `rm'.
         #+sbcl
         (uiop:delete-directory-tree directory :validate t)
         #-sbcl
         (cond
           (in-place
            (run-program-in-directory directory '("find" "." "-depth" "-mindepth" "1" "-delete")
                                      :error-output :string)
            (uiop:delete-empty-directory directory))
           (t
            (uiop:run-program (list "rm" "-rf" "--" name)
                              :error-output *error-output*
                              :ignore-error-status t)))))
      ;; `rd' can fail with the exit code 0.
      (when (existsp)
        (error 'file-error :pathname path))
      nil)))

(defun remove-path (path)
  "Delete the file, link or directory tree at PATH, if any. The target of a link is kept."
  #+(and sbcl win32)
  (let* ((path (uiop:ensure-pathname path :namestring :native))
         (directory (uiop:ensure-directory-pathname path)))
    (cond
      ((uiop:directory-exists-p directory)
       (delete-directory-tree directory))
      ((uiop:file-pathname-p path)
       (uiop:delete-file-if-exists path))
      ((stringp (car (last (pathname-directory path))))
       (uiop:delete-file-if-exists
        (uiop:parse-native-namestring
         (string-right-trim '(#\/ #\\) (uiop:native-namestring path)))))))
  #-(and sbcl win32)
  (let ((path (uiop:ensure-pathname path :namestring :native)))
    (cond
      ((or (symlink-p path) (uiop:directory-exists-p path))
       (delete-directory-tree path))
      ((probe-file path)
       (uiop:delete-file-if-exists path))
      (t nil))))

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
    (delete-directory-tree from))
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

(defun cache-lock-file (cache-directory)
  (merge-pathnames "cache.lock" cache-directory))

(defun acquire-lock (stream mode)
  #+(and sbcl (not win32))
  (let ((fd (sb-sys:fd-stream-fd stream)))
    (zerop (ecase mode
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
                                             :len 0))))))
  #+ccl
  (let ((fd (ccl::stream-device stream :input)))
    (ecase mode
      (:shared (ccl::%flock fd 1))
      (:exclusive (ccl::%flock fd 2)))
    t)
  #+ecl
  ;; Not every ECL has EXT:FLOCK, so it can't be named here.
  (let ((flock (find-symbol "FLOCK" "EXT")))
    (when (and flock (fboundp flock))
      (funcall flock (ext:file-stream-fd stream) mode :wait t)
      t))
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
  ;; Not every ECL has EXT:FLOCK, so it can't be named here.
  (let ((flock (find-symbol "FLOCK" "EXT")))
    (when (and flock (fboundp flock))
      (funcall flock (ext:file-stream-fd stream) :unlock)))
  #-(or (and sbcl (not win32)) ccl ecl)
  (declare (ignore stream)))

;; An fcntl lock belongs to the process, and closing any stream on the file drops it. So only one
;; thread at a time may have cache.lock open.
(defvar *cache-mutex*
  #+(and sbcl (not win32)) (sb-thread:make-mutex :name "qlot cache lock")
  #+ccl (ccl:make-lock "qlot cache lock")
  #+(and ecl threads) (mp:make-lock :name "qlot cache lock" :recursive t)
  #-(or (and sbcl (not win32)) ccl (and ecl threads)) nil)

(defvar *held-lock-files* '()
  "Alist of open cache lock files and their acquired modes in the current thread.")

(defmacro with-cache-mutex (() &body body)
  "Evaluate BODY in one thread at a time. The same thread may nest it."
  #+(and sbcl (not win32)) `(sb-thread:with-recursive-lock (*cache-mutex*) ,@body)
  #+ccl `(ccl:with-lock-grabbed (*cache-mutex*) ,@body)
  #+(and ecl threads) `(mp:with-lock (*cache-mutex*) ,@body)
  #-(or (and sbcl (not win32)) ccl (and ecl threads)) `(progn ,@body))

(defun cache-lock-name (lock-file)
  (merge-pathnames (file-namestring lock-file)
                   (truename (uiop:pathname-directory-pathname lock-file))))

(defun held-cache-lock-mode (cache-directory)
  (cdr (assoc (cache-lock-name (cache-lock-file cache-directory))
              *held-lock-files* :test #'equal)))

(defun call-with-cache-lock (cache-directory mode function)
  (let ((lock-file (cache-lock-file cache-directory)))
    (ensure-directories-exist lock-file)
    ;; The directory may be known by several names.
    (let ((held-name (cache-lock-name lock-file)))
      (if (assoc held-name *held-lock-files* :test #'equal)
          (funcall function)
          (with-cache-mutex ()
            (let ((stream (open lock-file
                                :direction :io
                                :if-does-not-exist :create
                                :if-exists :overwrite)))
              (unwind-protect
                   (let ((*held-lock-files*
                           (acons held-name (and (acquire-lock stream mode) mode)
                                  *held-lock-files*)))
                     (funcall function))
                (release-lock stream)
                (close stream))))))))

(defmacro with-cache-lock ((cache-directory mode) &body body)
  "Evaluate BODY with the cache locked in MODE, :SHARED or :EXCLUSIVE, against other processes.
Other threads of this process wait in either mode.
Nested in the same thread, it only evaluates BODY, under the lock the outer one took."
  `(call-with-cache-lock ,cache-directory ,mode (lambda () ,@body)))

;;;
;;; Releases
;;;

(defun releases-directory (cache-directory)
  "Return the directory where release caches are stored."
  (merge-pathnames "releases-v2/" cache-directory))

(defun url-userinfo-end (url)
  (let ((scheme-end (search "://" url)))
    (when scheme-end
      (let* ((start (+ scheme-end 3))
             (end (position-if (lambda (char) (find char "/?#")) url :start start)))
        (position #\@ url :start start :end end :from-end t)))))

(defun scrub-url-credentials (url)
  (let ((end (and (stringp url) (url-userinfo-end url))))
    (if end
        (concatenate 'string (subseq url 0 (+ (search "://" url) 3))
                     (subseq url (1+ end)))
        url)))

(defun canonicalize-dist-url (url)
  "Convert dist URL to filesystem-safe identifier.
e.g., https://dist.quicklisp.org/dist/quicklisp.txt -> dist.quicklisp.org/quicklisp"
  (when (and url (stringp url) (< 0 (length url)))
    (let ((result (scrub-url-credentials url)))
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

(defun release-cache-path (cache-directory dist-canonical-url release-name archive-md5)
  "Return the path to a cached release directory."
  (reduce-cache-path (releases-directory cache-directory)
                     (release-cache-key dist-canonical-url release-name archive-md5)))

(defun release-cache-exists-p (cache-directory enabled
                               dist-canonical-url release-name archive-md5)
  "Check if a release is cached and valid."
  (when (and enabled dist-canonical-url)
    (let ((path (release-cache-path cache-directory dist-canonical-url release-name archive-md5)))
      (and path
           (uiop:directory-exists-p path)
           ;; Must have at least one subdirectory (the prefix dir)
           (uiop:subdirectories path)))))

(defun restore-release-from-cache (cache-directory
                                   dist-canonical-url release-name archive-md5 target-dir prefix)
  "Create symlink at TARGET-DIR/PREFIX pointing to cached release.
Returns T on success."
  (with-cache-lock (cache-directory :shared)
    (let* ((cache-path (release-cache-path cache-directory
                                           dist-canonical-url release-name archive-md5))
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
      (delete-directory-tree staging-root))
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
        (delete-directory-tree staging-root)))))

(defun save-release-to-cache (cache-directory enabled
                              dist-canonical-url release-name archive-md5 source-dir prefix)
  "Move installed release to cache and create symlink back."
  (with-cache-lock (cache-directory :exclusive)
    (let* ((cache-path (release-cache-path cache-directory
                                           dist-canonical-url release-name archive-md5))
           (cached-prefix-dir (merge-pathnames (make-pathname :directory (list :relative prefix))
                                               cache-path))
           (source-prefix-dir (merge-pathnames (make-pathname :directory (list :relative prefix))
                                               source-dir)))
      ;; Check if already cached (maybe by concurrent process)
      (unless (release-cache-exists-p cache-directory enabled
                                      dist-canonical-url release-name archive-md5)
        (publish-release source-prefix-dir
                         (merge-pathnames (make-pathname :directory (list :relative prefix))
                                          (staging-path cache-path))
                         cached-prefix-dir))
      ;; Create symlink back (whether we just cached or it already existed)
      (remove-path source-prefix-dir)
      (create-symlink cached-prefix-dir source-prefix-dir))))

) ; progn
