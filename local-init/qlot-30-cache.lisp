;;; qlot-30-cache.lisp - Release-level cache for ql:quickload
;;;
;;; This file sets up release-level caching so that ql:quickload can use the global cache
;;; after qlot2 install. It runs in the user's Quicklisp environment, where Qlot's own ASDF
;;; systems are not loaded.
;;;
;;; What it shares with src/cache.lisp is in qlot-20-cache-core.lisp, which it loads from
;;; beside itself if needed. The core's symbols are written with their package, not imported:
;;; this package may already have functions of the same names from an earlier Qlot's file.
;;;
;;; The cache settings are separate from src/cache.lisp's, as the qlot process loads this file
;;; too. initialize-cache is simpler here, without ensure-cache-writable, check-cache-version
;;; and cleanup-orphaned-staging (handled by qlot2 install).
;;;
;;; This file also checks the MD5 of release archives (see "Archive check"). The qlot process
;;; loads it for that check, too.

(defpackage #:qlot/local-init/cache
  (:use #:cl))
(in-package #:qlot/local-init/cache)

;; Two forms, as either variable may also be bound to an unrelated file.
(eval-when (:compile-toplevel)
  (unless (fboundp (uiop:find-symbol* '#:save-release-to-cache '#:qlot/local-init/cache-core nil))
    (load (merge-pathnames "qlot-20-cache-core.lisp" *compile-file-truename*))))
(eval-when (:load-toplevel :execute)
  (unless (fboundp (uiop:find-symbol* '#:save-release-to-cache '#:qlot/local-init/cache-core nil))
    (load (merge-pathnames "qlot-20-cache-core.lisp" *load-truename*))))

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
;;; The shared functions with this file's settings
;;;

(defun cache-lock-file ()
  (qlot/local-init/cache-core::cache-lock-file *cache-directory*))

(defmacro with-cache-lock ((mode) &body body)
  `(qlot/local-init/cache-core::with-cache-lock (*cache-directory* ,mode)
     ,@body))

(defun canonicalize-dist-url (url)
  "Convert dist URL to filesystem-safe identifier."
  (qlot/local-init/cache-core::canonicalize-dist-url url))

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

;;;
;;; Install markers (for Quicklisp to recognize as installed)
;;;

(defun create-release-install-markers (release)
  "Create Quicklisp install markers for a release restored from cache.
This makes Quicklisp recognize the release as installed."
  (qlot/local-init/cache-core::with-package-functions #:ql-dist
      (dist base-directory system-files install-metadata-file provided-systems find-system-in-dist)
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
  ;; Any failure to load sb-md5 is ignored: Ironclad is tried next, and without either
  ;; the archive check is skipped.
  #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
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
  (qlot/local-init/cache-core::with-package-functions #:ql-dist
      (archive-url dist canonical-distinfo-url name archive-md5 prefix relative-to)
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
        (unless dist-url
          (return-from release-cache-install-impl (funcall default-fn)))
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
  (qlot/local-init/cache-core::with-package-functions #:ql-dist
      (archive-url archive-md5 local-archive-file dist name)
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
                                    directories and run 'qlot2 install':~@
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
    ;; The method is defined at load time, once the ql-dist package exists.
    #+mallet (declaim (mallet:suppress-next :no-eval))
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
        ;; The method is defined at load time, once the ql-dist package exists.
        #+mallet (declaim (mallet:suppress-next :no-eval))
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
