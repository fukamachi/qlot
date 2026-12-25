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
                #:releases-directory)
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
