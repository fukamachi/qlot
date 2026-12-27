(defpackage #:qlot-tests/cache-core
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/install/quicklisp
                #:install-quicklisp
                #:install-local-init-files)
  (:import-from #:qlot/cache
                #:*cache-directory*
                #:*cache-enabled*))
(in-package #:qlot-tests/cache-core)

;;; The release cache code shared with local-init (local-init/qlot-20-cache-core.lisp) and its lock

#-win32
(defun make-symlink (target link)
  #+sbcl
  (sb-posix:symlink (namestring target) (namestring link))
  #-sbcl
  (uiop:run-program (list "ln" "-s"
                          (uiop:native-namestring target)
                          (uiop:native-namestring link))))

(defun test-file-content (root name)
  (let ((file (merge-pathnames name root)))
    (and (uiop:file-exists-p file)
         (uiop:read-file-string file))))

(defun write-test-lines (path &rest lines)
  (uiop:with-output-file (out (ensure-directories-exist path) :if-exists :supersede)
    (format out "~{~A~%~}" lines)))

(defun write-test-file (root name content)
  (let ((file (merge-pathnames name root)))
    (ensure-directories-exist file)
    (with-open-file (stream file :direction :output :if-exists :supersede)
      (write-string content stream))
    file))

(defun local-init-file (name)
  (asdf:system-relative-pathname :qlot (format nil "local-init/~A" name)))

#+(and sbcl (not win32))
(defun run-fresh-lisp (root &rest forms)
  "Evaluate FORMS, strings, in an SBCL which has only ASDF, with the cache in ROOT/cache/.
Return its output, and as the second value whether it succeeded."
  (let ((script (merge-pathnames "fresh.lisp" root)))
    (apply #'write-test-lines script "(require :asdf)" forms)
    (multiple-value-bind (output error-output code)
        (uiop:run-program
         (list "env" "-u" "QLOT_NO_CACHE"
               (format nil "XDG_CACHE_HOME=~Axdg/" (uiop:native-namestring root))
               (format nil "QLOT_CACHE_DIRECTORY=~Acache/" (uiop:native-namestring root))
               (uiop:native-namestring sb-ext:*runtime-pathname*)
               "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
               "--load" (uiop:native-namestring script))
         :output :string :error-output :output :ignore-error-status t)
      (declare (ignore error-output))
      (values output (zerop code)))))

(defparameter *use-release-cache-form*
  "(let* ((root (uiop:pathname-directory-pathname *load-truename*))
          (project (merge-pathnames \"project/\" root))
          (other (merge-pathnames \"other/\" root))
          (asd (merge-pathnames \"lib-1/lib.asd\" project))
          (key '(\"example.org/dist\" \"lib\" \"md5\")))
     (flet ((cached-p () (apply 'qlot/local-init/cache::release-cache-exists-p key)))
       (ensure-directories-exist asd)
       (with-open-file (out asd :direction :output) (write-string \"lib\" out))
       (assert (not (cached-p)))
       ;; The second save finds the release in the cache.
       (dotimes (i 2)
         (qlot/local-init/cache::save-release-to-cache
          \"example.org/dist\" \"lib\" \"md5\" project \"lib-1\")
         (assert (cached-p)))
       (qlot/local-init/cache::restore-release-from-cache
        \"example.org/dist\" \"lib\" \"md5\" other \"lib-1\")
       (assert (uiop:subpathp (truename (merge-pathnames \"lib-1/lib.asd\" other))
                              (truename (merge-pathnames \"cache/releases-v2/\" root))))
       (assert (equal \"lib\" (uiop:read-file-string asd)))))")

#+(and sbcl (not win32))
(deftest test-local-init-without-qlot
  (loop for (name . forms) in
        '(("Quicklisp loads all files in order"
           "(load (merge-pathnames \"home/setup.lisp\" *load-truename*))")
          ("only the cache file"
           "(load (merge-pathnames \"home/local-init/qlot-30-cache.lisp\" *load-truename*))")
          ("over the cache file of an earlier Qlot"
           "(defpackage #:qlot/local-init/cache (:use #:cl))"
           "(dolist (name '(#:split-path #:symlink-p #:copy-directory #:stage-directory
                            #:with-package-functions #:release-cache-exists-p))
              (setf (fdefinition (intern (string name) '#:qlot/local-init/cache))
                    (lambda (&rest args) (error \"Called ~S ~S\" name args))))"
           "(handler-bind ((warning #'muffle-warning))
              (load (merge-pathnames \"home/local-init/qlot-30-cache.lisp\" *load-truename*)))"))
        do (testing name
             (with-tmp-directory (root)
               (install-quicklisp (merge-pathnames "home/" root))
               (multiple-value-bind (output success)
                   (apply #'run-fresh-lisp root
                          (append forms
                                  (list "(assert (not (find-package '#:qlot/cache)))"
                                        "(assert (notany (lambda (name) (uiop:string-prefix-p \"qlot\" name))
                                                         (asdf:already-loaded-systems)))"
                                        *use-release-cache-form*)))
                 (ok success (if success "saved and restored" output)))))))

#+(and sbcl (not win32))
(deftest test-cache-core-loaded-by-qlot-and-local-init
  (let ((project "(load (merge-pathnames \"home/setup.lisp\" *load-truename*))")
        (qlot (format nil "(progn (push ~S asdf:*central-registry*)
                             (asdf:load-system \"qlot/local-init/cache-core\" :force t))"
                      (asdf:system-source-directory :qlot)))
        ;; Every function of the core, so that no name of one is needed here
        (snapshot "(defvar cl-user::*core*
                     (let ((package (find-package '#:qlot/local-init/cache-core))
                           (functions '()))
                       (do-symbols (symbol package functions)
                         (when (and (eq (symbol-package symbol) package)
                                    (fboundp symbol)
                                    (not (macro-function symbol)))
                           (push (cons symbol (fdefinition symbol)) functions)))))")
        (report "(format t \"~&kept: ~S of ~:[no~;some~] functions~%\"
                         (every (lambda (entry) (eq (cdr entry) (fdefinition (car entry)))) cl-user::*core*)
                         cl-user::*core*)"))
    (loop for (name forms expected) in
          `(("local-init after qlot keeps qlot's definitions"
             (,qlot ,snapshot ,project) "T")
            ("qlot after local-init has its own definitions"
             (,project ,snapshot ,qlot) "NIL"))
          do (testing name
               (with-tmp-directory (root)
                 (install-quicklisp (merge-pathnames "home/" root))
                 (multiple-value-bind (output success)
                     (apply #'run-fresh-lisp root (append forms (list report)))
                   (ok success (if success "loaded" output))
                   (ok (search (format nil "kept: ~A of some functions" expected) output))
                   (let ((redefined (search "redefining QLOT/" output)))
                     (ng redefined (if redefined output "no redefinition warnings")))))))))

(defun load-local-init-cache ()
  (handler-bind ((warning #'muffle-warning))
    (load (local-init-file "qlot-30-cache.lisp"))))

(defun call-with-cache-of (package directory name &rest args)
  "Call the function NAME of PACKAGE with its cache enabled in DIRECTORY."
  (flet ((in (name) (uiop:find-symbol* name package)))
    (progv (list (in '#:*cache-directory*) (in '#:*cache-enabled*))
        (list directory t)
      (apply (in name) args))))

(deftest test-release-cache-is-shared-with-local-init
  (load-local-init-cache)
  (loop for (saver restorer) in '((#:qlot/cache #:qlot/local-init/cache)
                                  (#:qlot/local-init/cache #:qlot/cache))
        do (dolist (url '("example.org/dist" "example.org/./a/../dist"))
             (testing (format nil "~A saved by ~A" url saver)
               (with-tmp-directory (root)
                 (let ((cache (merge-pathnames "cache/" root))
                       (project (merge-pathnames "project/" root))
                       (other (merge-pathnames "other/" root))
                       (key (list url "lib" "md5")))
                   (write-test-file project "lib-1/lib.asd" "lib")
                   (ng (apply #'call-with-cache-of restorer cache '#:release-cache-exists-p key))
                   (apply #'call-with-cache-of saver cache '#:save-release-to-cache
                          (append key (list project "lib-1")))
                   (ok (equal (apply #'call-with-cache-of saver cache '#:release-cache-path key)
                              (apply #'call-with-cache-of restorer cache '#:release-cache-path key)))
                   (ok (apply #'call-with-cache-of restorer cache '#:release-cache-exists-p key))
                   (apply #'call-with-cache-of restorer cache '#:restore-release-from-cache
                          (append key (list other "lib-1")))
                   (ok (equal "lib" (test-file-content other "lib-1/lib.asd")))))))))

(deftest test-loading-local-init-keeps-cache-settings
  (with-tmp-directory (root)
    (dolist (enabled '(t nil))
      (let ((*cache-directory* root)
            (*cache-enabled* enabled))
        (load-local-init-cache)
        (ok (equal root *cache-directory*))
        (ok (eq enabled *cache-enabled*))))))

(deftest test-install-local-init-files-over-earlier-version
  (with-tmp-directory (root)
    (flet ((names (directory)
             (sort (mapcar #'file-namestring (uiop:directory-files directory "*.lisp"))
                   #'string<)))
      (let ((installed (merge-pathnames "local-init/" root)))
        ;; 1.8.8 has these three; the last stands for a file that a version dropped.
        (dolist (name '("qlot-10-https.lisp" "qlot-30-cache.lisp" "qlot-99-setup.lisp"
                        "qlot-50-dropped.lisp"))
          (write-test-file installed name "old"))
        (dotimes (i 2)
          (install-local-init-files root)
          (ok (equal '("qlot-10-https.lisp" "qlot-20-cache-core.lisp"
                       "qlot-30-cache.lisp" "qlot-99-setup.lisp")
                     (names installed)))
          (dolist (name (names installed))
            (ok (equal (uiop:read-file-string (local-init-file name))
                       (test-file-content installed name))
                name)))))))

;;; ==========================================================================
;;; Tests for the cache lock
;;; ==========================================================================

#+(and sbcl (not win32))
(defun other-process-can-lock-p (root)
  "Whether another process gets an exclusive lock on cache.lock in ROOT/cache/ without waiting."
  (multiple-value-bind (output success)
      (run-fresh-lisp
       root
       "(require :sb-posix)"
       "(let ((fd (sb-posix:open (concatenate 'string (uiop:getenv \"QLOT_CACHE_DIRECTORY\") \"cache.lock\")
                                 sb-posix:o-rdwr)))
          (handler-case
              (progn
                (sb-posix:fcntl fd sb-posix:f-setlk
                                (make-instance 'sb-posix:flock
                                               :type sb-posix:f-wrlck
                                               :whence sb-posix:seek-set
                                               :start 0
                                               :len 0))
                (format t \"~&result: free~%\"))
            (sb-posix:syscall-error (e)
              (assert (member (sb-posix:syscall-errno e) (list sb-posix:eagain sb-posix:eacces)))
              (format t \"~&result: locked~%\"))))")
    (cond
      ((and success (search "result: free" output)) t)
      ((and success (search "result: locked" output)) nil)
      (t (error "The other process failed: ~A" output)))))

#+(and sbcl (not win32))
(deftest test-cache-lock-is-kept-while-other-threads-use-it
  (dolist (mode '(:shared :exclusive))
    (testing (format nil "another thread takes the ~(~A~) lock" mode)
      (with-tmp-directory (root)
        (let* ((cache (merge-pathnames "cache/" root))
               (entered (sb-thread:make-semaphore))
               (leave (sb-thread:make-semaphore))
               (holder (sb-thread:make-thread
                        (lambda ()
                          (qlot/local-init/cache-core::with-cache-lock (cache :exclusive)
                            (sb-thread:signal-semaphore entered)
                            (sb-thread:wait-on-semaphore leave :timeout 60)))))
               (other nil))
          (unwind-protect
               (progn
                 (ok (sb-thread:wait-on-semaphore entered :timeout 30))
                 (setf other (sb-thread:make-thread
                              (lambda ()
                                (qlot/local-init/cache-core::with-cache-lock (cache mode)
                                  :done))))
                 ;; Without waiting for the holder, it would be done long before this.
                 (ok (eq :waiting (sb-thread:join-thread other :timeout 1 :default :waiting))
                     "the other thread waits")
                 (ng (other-process-can-lock-p root)
                     "the file is locked while the first thread holds it"))
            (sb-thread:signal-semaphore leave))
          (sb-thread:join-thread holder :timeout 30)
          (ok (eq :done (sb-thread:join-thread other :timeout 30 :default :waiting))
              "the other thread runs after the first")
          (ok (other-process-can-lock-p root)))))))

#+(and sbcl (not win32))
(deftest test-nested-cache-lock
  (with-tmp-directory (root)
    (let ((cache (merge-pathnames "cache/" root)))
      (flet ((nest (inner-cache)
               (sb-ext:with-timeout 60
                 (qlot/local-init/cache-core::with-cache-lock (cache :exclusive)
                   (dolist (mode '(:exclusive :shared))
                     (ok (eq :inner (qlot/local-init/cache-core::with-cache-lock (inner-cache mode)
                                      :inner)))
                     (ng (other-process-can-lock-p root)
                         "locked after the inner one is left"))
                   (ok (signals (qlot/local-init/cache-core::with-cache-lock (inner-cache :shared)
                                  (error "inside"))
                                'simple-error))
                   (ng (other-process-can-lock-p root)
                       "locked after an error in the inner one")))))
        (testing "the same directory"
          (nest cache)
          (ok (other-process-can-lock-p root)))
        (testing "the same directory by another name"
          (let ((link (merge-pathnames "link" root)))
            (make-symlink cache link)
            (nest (uiop:ensure-directory-pathname link)))
          (ok (other-process-can-lock-p root)))
        (testing "another directory"
          (nest (merge-pathnames "other/" root))
          (ok (other-process-can-lock-p root)))))))

#+(and sbcl (not win32))
(deftest test-cache-lock-is-released-after-body
  (with-tmp-directory (root)
    (let ((cache (merge-pathnames "cache/" root)))
      (flet ((usable-p ()
               (and (other-process-can-lock-p root)
                    (eq :again
                        (sb-thread:join-thread
                         (sb-thread:make-thread
                          (lambda ()
                            (qlot/local-init/cache-core::with-cache-lock (cache :exclusive)
                              :again)))
                         :timeout 30 :default :blocked)))))
        (dolist (mode '(:shared :exclusive))
          (ok (equal '(1 2) (multiple-value-list
                             (qlot/local-init/cache-core::with-cache-lock (cache mode)
                               (values 1 2)))))
          (ok (usable-p) "after a normal return")
          (ok (signals (qlot/local-init/cache-core::with-cache-lock (cache mode)
                         (error "inside"))
                       'simple-error))
          (ok (usable-p) "after an error")
          (ok (eq :left (block nil
                          (qlot/local-init/cache-core::with-cache-lock (cache mode)
                            (return :left)))))
          (ok (usable-p) "after a non-local exit"))))))
