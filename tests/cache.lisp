(defpackage #:qlot-tests/cache
  (:use #:cl
        #:rove)
  (:import-from #:qlot/cache
                #:*cache-directory*
                #:*cache-enabled*
                #:initialize-cache
                #:cache-key
                #:cache-exists-p
                #:restore-from-cache
                #:save-to-cache
                #:cache-metadata-path
                #:cache-sources-path
                #:normalize-git-url
                #:split-path
                #:url-has-credentials-p
                #:staging-path
                #:validate-dist-installation)
  (:import-from #:qlot/source/base
                #:make-source
                #:source-version)
  (:import-from #:qlot/source/git
                #:source-git-ref)
  (:import-from #:qlot/source/github
                #:source-github-ref)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  ;; For the tests which install a qlfile.
  (:import-from #:qlot/http)
  (:import-from #:qlot/cli)
  (:import-from #:usocket)
  (:import-from #:qlot/install)
  (:import-from #:qlot/parser)
  (:import-from #:qlot/utils/ql)
  (:import-from #:qlot/utils/qlot))
(in-package #:qlot-tests/cache)

#-win32
(defun make-symlink (target link)
  #+sbcl
  (sb-posix:symlink (namestring target) (namestring link))
  #-sbcl
  (uiop:run-program (list "ln" "-s"
                          (uiop:native-namestring target)
                          (uiop:native-namestring link))))

(deftest test-normalize-git-url
  (testing "HTTPS URLs"
    (ok (equal "github.com/foo/bar"
               (normalize-git-url "https://github.com/foo/bar.git")))
    (ok (equal "github.com/foo/bar"
               (normalize-git-url "https://github.com/foo/bar")))
    (ok (equal "gitlab.com/group/subgroup/project"
               (normalize-git-url "https://gitlab.com/group/subgroup/project.git"))))
  (testing "SSH URLs"
    (ok (equal "github.com/foo/bar"
               (normalize-git-url "git@github.com:foo/bar.git")))
    (ok (equal "gitlab.com/user/project"
               (normalize-git-url "ssh://git@gitlab.com/user/project.git")))
    (ok (equal "bitbucket.org/team/repo"
               (normalize-git-url "git@bitbucket.org:team/repo.git"))))
  (testing "Edge cases"
    (ok (equal "github.com/foo/bar"
               (normalize-git-url "https://github.com/foo/bar/")))
    (ok (equal "bitbucket.org/user/repo"
               (normalize-git-url "https://BITBUCKET.ORG/user/repo")))
    (ok (equal "github.com/foo/bar"
               (normalize-git-url "http://github.com/foo/bar")))
    (ok (equal "github.com/foo/bar@v1"
               (normalize-git-url "https://github.com/foo/bar@v1.git")))
    (ok (equal "github.com/foo/bar"
               (normalize-git-url "https://NAME:PASS@WORD@github.com/foo/bar.git")))
    (ng (normalize-git-url ""))
    (ng (normalize-git-url nil))))

(deftest test-split-path
  (ok (equal '("github.com" "foo" "bar")
             (split-path "github.com/foo/bar")))
  (ok (equal '("a" "b" "c")
             (split-path "a/b/c")))
  (ok (equal '("single")
             (split-path "single")))
  (ok (null (split-path ""))))

(deftest test-split-path-drops-dot-segments
  (testing "Drops .. segments"
    (ok (equal '("a" "b")
               (split-path "a/../b"))
        ".. between real segments must be dropped")
    (ng (member ".." (split-path "../../etc/passwd") :test #'string=)
        "no .. segment may survive a traversal-attack path"))
  (testing "Drops . segments"
    (ok (equal '("a" "b")
               (split-path "a/./b"))
        ". between real segments must be dropped")))

(defun http-cache-key (name version)
  (let ((source (make-source :http name "http://example.invalid/lib.tgz")))
    (setf (qlot/source/base:source-version source) version)
    (qlot/cache:cache-key source)))

(deftest test-http-cache-key-has-name-and-version
  (ok (http-cache-key "a" "http-1"))
  (ng (equal (http-cache-key "a" "http-1") (http-cache-key "b" "http-1")) "name")
  (ng (equal (http-cache-key "a" "http-1") (http-cache-key "a" "http-2")) "version"))

(deftest test-ql-upstream-cache-key-has-name
  (flet ((key (name)
           (let ((source (make-source :ql name :upstream)))
             (setf (qlot/source/git:source-git-remote-url source) "https://example.com/mono")
             (qlot/cache:cache-key source))))
    (ok (key "a"))
    (ng (equal (key "a") (key "b")))))

(deftest test-http-source-with-credentials-is-not-cached
  (with-tmp-directory (tmp)
    (let ((qlot/cache:*cache-directory* (merge-pathnames "cache/" tmp))
          (qlot/cache:*cache-enabled* t)
          (dist-path (merge-pathnames "dist/" tmp)))
      (dolist (file '("distinfo.txt" "systems.txt" "releases.txt" "software/lib/lib.asd"))
        (let ((path (merge-pathnames file dist-path)))
          (ensure-directories-exist path)
          (with-open-file (out path :direction :output)
            (write-line "#" out))))
      (flet ((save (url)
               (let ((source (make-source :http "lib" url)))
                 (setf (qlot/source/base:source-version source) "http-1")
                 (handler-bind ((warning #'muffle-warning))
                   (qlot/cache::save-to-cache source dist-path))
                 (uiop:directory-exists-p qlot/cache:*cache-directory*))))
        (ng (save "http://user:secret@example.invalid/lib.tgz"))
        (ng (save "https://token@example.invalid/lib.tgz"))
        ;; The same without credentials is written
        (ok (save "http://example.invalid/lib.tgz"))))))

(deftest test-url-has-credentials-p
  (testing "URLs with credentials"
    (ok (url-has-credentials-p "https://user:token@github.com/foo/bar"))
    (ok (url-has-credentials-p "https://user:pass@gitlab.com/foo/bar.git"))
    (ok (url-has-credentials-p "https://oauth2:token@github.com/foo/bar")))
  (testing "HTTP(S) userinfo without a colon"
    (ok (url-has-credentials-p "https://TOKEN@github.com/foo/bar"))
    (ok (url-has-credentials-p "http://TOKEN@example.com/dist.txt"))
    (ok (url-has-credentials-p "HTTPS://TOKEN@github.com/foo/bar"))
    (ok (url-has-credentials-p "https://TOKEN@example.com:8443")))
  (testing "@ outside the authority"
    (ng (url-has-credentials-p "https://github.com/foo/bar@v1"))
    (ng (url-has-credentials-p "https://example.com/dist.txt?e=a@b.com"))
    (ng (url-has-credentials-p "https://example.com#a@b")))
  (testing "URLs without credentials"
    (ng (url-has-credentials-p "https://github.com/foo/bar"))
    (ng (url-has-credentials-p "git@github.com:foo/bar.git"))
    (ng (url-has-credentials-p "ssh://git@github.com/foo/bar"))
    (ng (url-has-credentials-p nil))))

(deftest test-source-with-url-credentials-cache
  (with-tmp-directory (tmp)
    (let ((*cache-directory* (merge-pathnames "cache/" tmp))
          (*cache-enabled* t))
      (flet ((cached-after-save-p (source dist-name)
               (let ((dist-path (merge-pathnames (format nil "~A/" dist-name) tmp)))
                 (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
                   (with-open-file (out (ensure-directories-exist
                                         (merge-pathnames file dist-path))
                                        :direction :output)
                     (write-line "#" out)))
                 (with-open-file (out (ensure-directories-exist (merge-pathnames "software/lib/lib.asd" dist-path))
                                      :direction :output)
                   (write-line "(defsystem \"lib\")" out))
                 (setf (source-version source) "1")
                 (handler-bind ((warning #'muffle-warning))
                   (save-to-cache source dist-path))
                 (cache-exists-p source))))
        (ng (cached-after-save-p
             (make-source :git "lib" "https://user:password@example.com/user/lib.git" :ref "abc")
             "git-password"))
        (ng (cached-after-save-p
             (make-source :dist "lib" "https://TOKEN@example.com/dist.txt")
             "dist"))
        (ng (cached-after-save-p
             (make-instance 'qlot/source/ql-dist:source-ql-dist
                            :project-name "lib" :dist-name "private" :%version :latest
                            :distribution "https://TOKEN@example.com/dist.txt")
             "ql-dist"))
        (ng (uiop:directory-exists-p *cache-directory*)
            "Nothing is written to the cache")
        (dolist (source (list (make-source :git "lib" "https://TOKEN@example.com/user/lib.git" :ref "abc")
                              (make-instance 'qlot/source/ql:source-ql-upstream :project-name "lib"
                                             :remote-url "http://TOKEN@example.com/user/lib.git" :ref "abc")))
          (ok (cached-after-save-p source (first (cache-key source))))
          (ok (equal (rest (cache-key source)) '("lib" "example.com" "user" "lib" "abc")))
          (let ((restored (merge-pathnames (format nil "reuse-~A/" (first (cache-key source))) tmp)))
            (ok (restore-from-cache source restored))
            (ok (uiop:file-exists-p (merge-pathnames "software/lib/lib.asd" restored)))))
        (ok (cached-after-save-p
             (make-source :git "lib" "ssh://git@example.com/user/lib.git" :ref "abc")
             "ssh"))
        (ok (cached-after-save-p
             (make-source :git "lib" "git@example.org:user/lib.git" :ref "abc")
             "scp"))))))

(deftest test-release-url-userinfo
  (load (asdf:system-relative-pathname :qlot "local-init/qlot-30-cache.lisp"))
  (dolist (package '(:qlot/cache :qlot/local-init/cache))
    (dolist (url '("https://example.com/dist/lib.txt"
                   "https://USER:SECRET@example.com/dist/lib.txt"
                   "https://TOKEN@example.com/dist/lib.txt"
                   "https://USER:SEC@RET@example.com/dist/lib.txt"
                   "https://TOK@EN@example.com/dist/lib.txt"
                   "https://@example.com/dist/lib.txt"))
      (ok (equal "example.com/lib"
                 (uiop:symbol-call package :canonicalize-dist-url url))))
    (ok (equal "example.com/lib@v1"
               (uiop:symbol-call package :canonicalize-dist-url "https://example.com/lib@v1.txt")))
    (ok (equal "example.com?email=a@b"
               (uiop:symbol-call package :canonicalize-dist-url "https://example.com?email=a@b")))
    (ng (uiop:symbol-call package :canonicalize-dist-url nil))
    (ng (uiop:symbol-call package :canonicalize-dist-url ""))))

#-win32
(deftest test-release-cache-with-url-userinfo
  (load (asdf:system-relative-pathname :qlot "local-init/qlot-30-cache.lisp"))
  (with-tmp-directory (root)
    (dolist (case '((:qlot/cache :qlot/install :release-cache-install-around "cli/")
                    (:qlot/local-init/cache :qlot/local-init/cache :release-cache-install-impl "local-init/")))
      (destructuring-bind (settings package hook directory) case
        (let* ((directory (merge-pathnames directory root))
               (cache (merge-pathnames "cache/" directory))
               (first (merge-pathnames "first/" directory))
               (second (merge-pathnames "second/" directory))
               (url "https://TESTUSER:TEST@SECRET@example.com/dist/lib.txt"))
          (flet ((release (base)
                   (make-instance (uiop:find-symbol* :release :ql-dist)
                                  :dist (make-instance (uiop:find-symbol* :dist :ql-dist)
                                                       :base-directory base :canonical-distinfo-url url)
                                  :project-name "lib" :prefix "lib-1"
                                  :archive-url "https://example.com/lib.tgz" :archive-md5 "abc"
                                  :system-files nil :provided-systems nil)))
            (progv (list (uiop:find-symbol* :*cache-directory* settings)
                         (uiop:find-symbol* :*cache-enabled* settings))
                (list cache t)
              (let ((first-release (release first))
                     (second-release (release second))
                     (first-source (merge-pathnames "software/lib-1/" first))
                     (second-source (merge-pathnames "software/lib-1/" second))
                     (cached-source (merge-pathnames "releases-v2/example.com/lib/lib/abc/lib-1/" cache)))
                (uiop:symbol-call package hook first-release
                                  (lambda ()
                                    (with-open-file (out (ensure-directories-exist (merge-pathnames "lib.asd" first-source))
                                                         :direction :output)
                                      (write-line "(defsystem \"lib\")" out))
                                    first-release))
                (ok (uiop:directory-exists-p cached-source))
                (ok (equal (truename first-source) (truename cached-source)))
                (uiop:symbol-call package hook second-release
                                  (lambda () (error "Unexpected second download")))
                (ok (equal (truename first-source) (truename second-source)))))))))))

(deftest test-staging-path
  (let ((path #P"/home/user/.cache/qlot/metadata/ql/quicklisp/alexandria-20250622/"))
    (ok (equal #P"/home/user/.cache/qlot/metadata/ql/quicklisp/alexandria-20250622.staging/"
               (staging-path path)))))

(deftest test-staging-path-with-backslashes
  (let* ((path #P"/home/user/.cache/qlot/metadata/ql/quicklisp/alexandria-20250622/")
         (native-namestring (symbol-function 'uiop:native-namestring))
         (staging (unwind-protect
                       (progn
                         (setf (symbol-function 'uiop:native-namestring)
                               (lambda (pathname)
                                 (substitute #\\ #\/ (funcall native-namestring pathname))))
                         (staging-path path))
                    (setf (symbol-function 'uiop:native-namestring) native-namestring))))
    (ok (equal #P"/home/user/.cache/qlot/metadata/ql/quicklisp/alexandria-20250622.staging/"
               staging))))

(deftest test-cache-key-source-ql
  (let ((source (make-source :ql "alexandria" :latest)))
    (setf (source-version source) "20250622")
    (ok (equal '("ql" "quicklisp" "alexandria-20250622")
               (cache-key source)))))

(deftest test-cache-key-source-git
  (let ((source (make-source :git "mylib" "https://github.com/user/mylib.git"
                             :ref "abc123")))
    (setf (source-git-ref source) "abc123def456")
    (ok (equal '("git" "mylib" "github.com" "user" "mylib" "abc123def456")
               (cache-key source)))))

(deftest test-ref-git-source-has-version
  ;; cache hit skips distify, so version must already be bound -- see prepare-source.
  (let ((source (make-source :git "mylib" "https://github.com/user/mylib.git"
                             :ref "abc123def456")))
    (ok (equal "git-abc123def456" (source-version source)))
    (ok (equal '("git" "mylib" "github.com" "user" "mylib" "abc123def456")
               (cache-key source)))))

(deftest test-cache-key-source-github
  (let ((source (make-source :github "user/repo" :ref "abc123")))
    (setf (source-github-ref source) "abc123def456")
    (ok (equal '("github" "repo" "user" "repo" "abc123def456")
               (cache-key source)))))

(deftest test-cache-exists-p-empty
  (with-tmp-directory (tmp)
    (let ((*cache-directory* (uiop:ensure-directory-pathname tmp))
          (*cache-enabled* t))
      (let ((source (make-source :ql "nonexistent" :latest)))
        (setf (source-version source) "20250622")
        (ng (cache-exists-p source))))))

(deftest test-validate-dist-installation
  (testing "Valid installation"
    (with-tmp-directory (tmp-dir)
      (let ((dist-path (uiop:ensure-directory-pathname tmp-dir)))
        (ensure-directories-exist (merge-pathnames "software/mylib/" dist-path))
        (with-open-file (out (merge-pathnames "software/mylib/test.lisp" dist-path)
                             :direction :output
                             :if-does-not-exist :create)
          (write-line ";; test" out))
        (ok (validate-dist-installation dist-path)))))
  (testing "Broken symlink"
    (with-tmp-directory (tmp-dir)
      (let ((dist-path (uiop:ensure-directory-pathname tmp-dir)))
        (ensure-directories-exist (merge-pathnames "software/" dist-path))
        #-win32
        (let ((link (merge-pathnames "software/broken" dist-path)))
          (make-symlink #P"/nonexistent/path" link))
        (ng (validate-dist-installation dist-path)))))
  (testing "Symlink becomes broken after cache deletion"
    (with-tmp-directory (tmp-dir)
      (let* ((cache-dir (merge-pathnames "cache/" tmp-dir))
             (dist-path (merge-pathnames "dist/" tmp-dir))
             (cached-lib (merge-pathnames "mylib-1.0/" cache-dir))
             (software-dir (merge-pathnames "software/" dist-path))
             (link-path (merge-pathnames "software/mylib-1.0" dist-path)))
        ;; Create cache directory with content
        (ensure-directories-exist cached-lib)
        (with-open-file (out (merge-pathnames "main.lisp" cached-lib)
                             :direction :output
                             :if-does-not-exist :create)
          (write-line "(defpackage :mylib)" out))
        ;; Create symlink from project to cache
        (ensure-directories-exist software-dir)
        (qlot/cache:create-symlink cached-lib link-path)
        ;; Verify installation is valid while cache exists
        (ok (validate-dist-installation dist-path)
            "Installation should be valid with intact symlink")
        ;; Simulate user deleting the cache
        (uiop:delete-directory-tree cache-dir :validate t)
        ;; Verify installation is now invalid (broken symlink)
        #-win32
        (ng (validate-dist-installation dist-path)
            "Installation should be invalid after cache deletion")))))

(deftest test-restore-from-cache
  (with-tmp-directory (cache-root)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-root))
          (*cache-enabled* t)
          ;; Use source-git since source-ql uses release-level caching
          (source (make-source :git "test-lib" "https://github.com/test/lib")))
      (setf (qlot/source/git::source-git-ref source) "abc123")
      (setf (source-version source) "git-abc123")
      (let* ((metadata (cache-metadata-path source))
             (sources (cache-sources-path source))
             (project-dir (merge-pathnames "lib-abc123/" sources)))
        (ensure-directories-exist metadata)
        ;; Create metadata files with proper format
        (dolist (file '("distinfo.txt" "systems.txt"))
          (with-open-file (s (merge-pathnames file metadata)
                             :direction :output
                             :if-does-not-exist :create)
            (write-line "dummy" s)))
        ;; releases.txt needs proper format: project url size md5 sha1 prefix [asd-files..]
        (with-open-file (s (merge-pathnames "releases.txt" metadata)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "test-lib qlot://localhost/test-lib/git-abc123/archive.tar.gz 1234 abc123 sha1 lib-abc123 lib.asd" s))
        (ensure-directories-exist project-dir)
        (with-open-file (s (merge-pathnames "lib.asd" project-dir)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line ";; asd" s))
        (with-tmp-directory (dist-path)
          (let ((result (restore-from-cache source dist-path)))
            (ok result)
            (ok (uiop:file-exists-p (merge-pathnames "distinfo.txt" dist-path)))
            (let ((link (merge-pathnames "software/lib-abc123/" dist-path)))
              (ok (uiop:directory-exists-p link))
              (ok (or (equal (truename link) (truename project-dir))
                      (uiop:file-exists-p (merge-pathnames "lib.asd" link)))))
            ;; Install marker uses release-name from releases.txt ("test-lib"), not prefix
            (ok (uiop:file-exists-p (merge-pathnames "installed/releases/test-lib.txt"
                                                     dist-path)))
            (ok (uiop:file-exists-p (merge-pathnames "installed/systems/lib.txt"
                                                     dist-path)))))))))

(deftest test-save-to-cache
  (with-tmp-directory (cache-root)
    (let ((*cache-directory* (uiop:ensure-directory-pathname cache-root))
          (*cache-enabled* t)
          ;; Use source-git since source-ql uses release-level caching
          (source (make-source :git "serapeum" "https://github.com/test/serapeum")))
      (setf (qlot/source/git::source-git-ref source) "abc123")
      (setf (source-version source) "git-abc123")
      (with-tmp-directory (dist-path)
        (let ((metadata-dir dist-path)
              (software-dir (merge-pathnames "software/serapeum-abc123/" dist-path)))
          ;; Create metadata files with proper format
          (dolist (file '("distinfo.txt" "systems.txt"))
            (with-open-file (s (merge-pathnames file metadata-dir)
                               :direction :output
                               :if-does-not-exist :create
                               :if-exists :supersede)
              (write-line file s)))
          ;; releases.txt needs proper format: project url size md5 sha1 prefix [asd-files..]
          (with-open-file (s (merge-pathnames "releases.txt" metadata-dir)
                             :direction :output
                             :if-does-not-exist :create
                             :if-exists :supersede)
            (write-line "serapeum qlot://localhost/serapeum/git-abc123/archive.tar.gz 1234 abc123 sha1 serapeum-abc123 serapeum.asd" s))
          (ensure-directories-exist software-dir)
          (with-open-file (s (merge-pathnames "serapeum.asd" software-dir)
                             :direction :output
                             :if-does-not-exist :create)
            (write-line ";; asd" s))
          (save-to-cache source dist-path)
          (ok (cache-exists-p source))
          (let* ((cache-src (cache-sources-path source))
                 (cache-project (merge-pathnames "serapeum-abc123/" cache-src))
                 (link (merge-pathnames "software/serapeum-abc123/" dist-path)))
            (ok (uiop:directory-exists-p cache-project))
            (ok (uiop:directory-exists-p link))
            (ok (or (equal (truename link) (truename cache-project))
                    (uiop:file-exists-p (merge-pathnames "serapeum.asd" link))))))))))

;;; ==========================================================================
;;; Tests for cache-key with unbound version slots
;;; These tests ensure that cache-key returns NIL when version is unbound,
;;; rather than signalling an error.
;;; ==========================================================================

(deftest test-cache-key-source-ql-unbound-version
  (testing "cache-key returns NIL when version slot is unbound"
    (let ((source (make-source :ql "test-lib" :latest)))
      ;; Do NOT set the version - leave it unbound
      (ok (not (slot-boundp source 'qlot/source/base::version))
          "Version slot should be unbound")
      (ok (null (cache-key source))
          "cache-key should return NIL for unbound version"))))

(deftest test-cache-key-source-ultralisp-unbound-version
  (testing "cache-key returns NIL when version slot is unbound"
    (let ((source (make-source :ultralisp "test-lib")))
      ;; Do NOT set the version - leave it unbound
      (ok (not (slot-boundp source 'qlot/source/base::version))
          "Version slot should be unbound")
      (ok (null (cache-key source))
          "cache-key should return NIL for unbound version"))))

(deftest test-cache-key-source-dist-unbound-version
  (testing "cache-key returns NIL when version slot is unbound"
    (let ((source (make-source :dist "example" "https://dist.ultralisp.org/")))
      ;; Do NOT set the version - leave it unbound
      (ok (not (slot-boundp source 'qlot/source/base::version))
          "Version slot should be unbound")
      (ok (null (cache-key source))
          "cache-key should return NIL for unbound version"))))

(deftest test-cache-key-source-ultralisp-with-version
  (testing "cache-key returns correct key when version is set"
    (let ((source (make-source :ultralisp "test-lib")))
      (setf (source-version source) "20240101")
      (ok (equal '("ql" "ultralisp" "test-lib-20240101")
                 (cache-key source))))))

(deftest test-cache-key-source-dist-with-version
  (testing "cache-key returns correct key when version is set"
    (let ((source (make-source :dist "example" "https://dist.ultralisp.org/")))
      (setf (source-version source) "20240101")
      (let ((key (cache-key source)))
        (ok (listp key) "cache-key should return a list")
        (ok (equal "dist" (first key)) "First element should be 'dist'")))))

;;; ==========================================================================
;;; Tests for cache-exists-p with unbound version
;;; ==========================================================================

(deftest test-cache-exists-p-unbound-version
  (testing "cache-exists-p returns NIL (not error) when version is unbound"
    (with-tmp-directory (tmp)
      (let ((*cache-directory* (uiop:ensure-directory-pathname tmp))
            (*cache-enabled* t))
        (let ((source (make-source :ql "test-lib" :latest)))
          ;; Do NOT set the version - leave it unbound
          (ok (not (slot-boundp source 'qlot/source/base::version))
              "Version slot should be unbound")
          ;; This should return NIL, not signal an error
          (ok (null (cache-exists-p source))
              "cache-exists-p should return NIL for unbound version"))))))

(deftest test-cache-exists-p-unbound-version-ultralisp
  (testing "cache-exists-p returns NIL for ultralisp source with unbound version"
    (with-tmp-directory (tmp)
      (let ((*cache-directory* (uiop:ensure-directory-pathname tmp))
            (*cache-enabled* t))
        (let ((source (make-source :ultralisp "test-lib")))
          (ok (not (slot-boundp source 'qlot/source/base::version)))
          (ok (null (cache-exists-p source))))))))

(deftest test-cache-exists-p-unbound-version-dist
  (testing "cache-exists-p returns NIL for dist source with unbound version"
    (with-tmp-directory (tmp)
      (let ((*cache-directory* (uiop:ensure-directory-pathname tmp))
            (*cache-enabled* t))
        (let ((source (make-source :dist "https://example.com/dist/my-dist.txt")))
          (ok (not (slot-boundp source 'qlot/source/base::version)))
          (ok (null (cache-exists-p source))))))))

;;; ==========================================================================
;;; Tests for symlink-p function
;;; ==========================================================================

(deftest test-symlink-p-regular-file
  (testing "symlink-p returns NIL for regular files"
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "test.txt" tmp)))
        (with-open-file (s file :direction :output :if-does-not-exist :create)
          (write-line "test" s))
        (ng (qlot/cache::symlink-p file)
            "symlink-p should return NIL for regular files")))))

(deftest test-symlink-p-directory
  (testing "symlink-p returns NIL for directories"
    (with-tmp-directory (tmp)
      (let ((dir (merge-pathnames "subdir/" tmp)))
        (ensure-directories-exist dir)
        (ng (qlot/cache::symlink-p dir)
            "symlink-p should return NIL for directories")))))

(deftest test-symlink-p-symlink-to-file
  (testing "symlink-p returns T for symlinks to files"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target.txt" tmp))
            (link (merge-pathnames "link.txt" tmp)))
        #+win32 (declare (ignore link))
        (with-open-file (s target :direction :output :if-does-not-exist :create)
          (write-line "test" s))
        #-win32
        (make-symlink target link)
        #-win32
        (ok (qlot/cache::symlink-p link)
            "symlink-p should return T for symlinks to files")))))

(deftest test-symlink-p-symlink-to-directory
  (testing "symlink-p returns T for symlinks to directories"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target-dir/" tmp))
            (link (merge-pathnames "link-dir" tmp)))
        #+win32 (declare (ignore link))
        (ensure-directories-exist target)
        #-win32
        (make-symlink target link)
        #-win32
        (ok (qlot/cache::symlink-p link)
            "symlink-p should return T for symlinks to directories")))))

(deftest test-symlink-p-with-trailing-slash
  (testing "symlink-p handles paths with trailing slashes correctly"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target-dir/" tmp))
            (link (merge-pathnames "link-dir" tmp)))
        #+win32 (declare (ignore link))
        (ensure-directories-exist target)
        #-win32
        (make-symlink target link)
        ;; Test with trailing slash (this was a bug - trailing slash caused lstat to follow)
        #-win32
        (ok (qlot/cache::symlink-p (uiop:ensure-directory-pathname link))
            "symlink-p should work with trailing slash")))))

(deftest test-symlink-p-nonexistent
  (testing "symlink-p returns NIL for nonexistent paths"
    (with-tmp-directory (tmp)
      (let ((nonexistent (merge-pathnames "does-not-exist" tmp)))
        (ng (qlot/cache::symlink-p nonexistent)
            "symlink-p should return NIL for nonexistent paths")))))

(deftest test-symlink-p-broken-symlink
  (testing "symlink-p returns T for broken symlinks"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "nonexistent-target" tmp))
            (link (merge-pathnames "broken-link" tmp)))
        #+win32 (declare (ignore target link))
        ;; Create symlink to nonexistent target
        #-win32
        (make-symlink target link)
        #-win32
        (ok (qlot/cache::symlink-p link)
            "symlink-p should return T for broken symlinks")))))

;;; ==========================================================================
;;; Tests for strip-trailing-slash
;;; ==========================================================================

(deftest test-strip-trailing-slash
  (testing "strip-trailing-slash removes trailing slash"
    (ok (equal "/path/to/dir" (qlot/local-init/cache-core::strip-trailing-slash "/path/to/dir/"))
        "Should remove trailing slash"))
  (testing "strip-trailing-slash leaves paths without trailing slash unchanged"
    (ok (equal "/path/to/file" (qlot/local-init/cache-core::strip-trailing-slash "/path/to/file"))
        "Should leave path without trailing slash unchanged"))
  (testing "strip-trailing-slash handles single slash"
    (ok (equal "/" (qlot/local-init/cache-core::strip-trailing-slash "/"))
        "Should not remove single slash"))
  (testing "strip-trailing-slash handles pathnames"
    (ok (equal "/path/to/dir" (qlot/local-init/cache-core::strip-trailing-slash #P"/path/to/dir/"))
        "Should handle pathname objects")))

;;; ==========================================================================
;;; Tests for create-symlink
;;; ==========================================================================

(deftest test-create-symlink-basic
  (testing "create-symlink creates a working symlink"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target.txt" tmp))
            (link (merge-pathnames "link.txt" tmp)))
        #+win32 (declare (ignore link))
        (with-open-file (s target :direction :output :if-does-not-exist :create)
          (write-line "content" s))
        #-win32
        (qlot/cache::create-symlink target link)
        #-win32
        (ok (uiop:file-exists-p link)
            "Symlink should exist")
        #-win32
        (ok (qlot/cache::symlink-p link)
            "Should be a symlink")
        #-win32
        (ok (equal (with-open-file (s link) (read-line s))
                   "content")
            "Should read through symlink")))))

(deftest test-create-symlink-replaces-existing
  (testing "create-symlink replaces existing file/symlink"
    (with-tmp-directory (tmp)
      (let ((target1 (merge-pathnames "target1.txt" tmp))
            (target2 (merge-pathnames "target2.txt" tmp))
            (link (merge-pathnames "link.txt" tmp)))
        #+win32 (declare (ignore link))
        (with-open-file (s target1 :direction :output :if-does-not-exist :create)
          (write-line "content1" s))
        (with-open-file (s target2 :direction :output :if-does-not-exist :create)
          (write-line "content2" s))
        ;; Create first symlink
        #-win32
        (qlot/cache::create-symlink target1 link)
        #-win32
        (ok (equal "content1" (with-open-file (s link) (read-line s))))
        ;; Replace with new target
        #-win32
        (qlot/cache::create-symlink target2 link)
        #-win32
        (ok (equal "content2" (with-open-file (s link) (read-line s)))
            "Should read from new target after replacement")))))

;;; ==========================================================================
;;; Tests for remove-path
;;; ==========================================================================

(deftest test-remove-path-file
  (testing "remove-path removes regular files"
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "test.txt" tmp)))
        (with-open-file (s file :direction :output :if-does-not-exist :create)
          (write-line "test" s))
        (ok (uiop:file-exists-p file))
        (qlot/cache::remove-path file)
        (ng (uiop:file-exists-p file)
            "File should be removed")))))

(deftest test-remove-path-directory
  (testing "remove-path removes directories"
    (with-tmp-directory (tmp)
      (let ((dir (merge-pathnames "subdir/" tmp)))
        (ensure-directories-exist (merge-pathnames "file.txt" dir))
        (with-open-file (s (merge-pathnames "file.txt" dir)
                           :direction :output :if-does-not-exist :create)
          (write-line "test" s))
        (ok (uiop:directory-exists-p dir))
        (qlot/cache::remove-path dir)
        (ng (uiop:directory-exists-p dir)
            "Directory should be removed")))))

(deftest test-remove-path-symlink-to-directory
  (testing "remove-path removes symlinks to directories (without following)"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target-dir/" tmp))
            (link (merge-pathnames "link-dir" tmp)))
        (ensure-directories-exist (merge-pathnames "file.txt" target))
        (with-open-file (s (merge-pathnames "file.txt" target)
                           :direction :output :if-does-not-exist :create)
          (write-line "test" s))
        #-win32
        (make-symlink target link)
        #-win32
        (ok (qlot/cache::symlink-p link) "Should be a symlink before removal")
        #+win32
        (qlot/cache:create-symlink target link)
        (ok (uiop:directory-exists-p target) "Target should exist")
        (qlot/cache::remove-path link)
        (ng (probe-file link) "Symlink should be removed")
        (ok (uiop:directory-exists-p target)
            "Target directory should NOT be removed")))))

(deftest test-remove-path-nonexistent
  (testing "remove-path handles nonexistent paths gracefully"
    (with-tmp-directory (tmp)
      (let ((nonexistent (merge-pathnames "does-not-exist" tmp)))
        ;; Should not signal an error
        (ok (null (qlot/cache::remove-path nonexistent))
            "remove-path should return NIL for nonexistent paths")))))

;;; ==========================================================================
;;; Tests for remove-symlinks-in-directory
;;; ==========================================================================

;; Links are not made on Windows, so there is nothing to remove there.
#-win32
(deftest test-remove-symlinks-in-directory-removes-symlinks
  (testing "removes symlinks-to-directories that SBCL's directory misses"
    (with-tmp-directory (tmp)
      (let ((target1 (merge-pathnames "cache/target1/" tmp))
            (target2 (merge-pathnames "cache/target2/" tmp))
            (software (merge-pathnames "software/" tmp)))
        (ensure-directories-exist (merge-pathnames "file.txt" target1))
        (ensure-directories-exist (merge-pathnames "file.txt" target2))
        (with-open-file (s (merge-pathnames "file.txt" target1)
                           :direction :output :if-does-not-exist :create)
          (write-line "t1" s))
        (with-open-file (s (merge-pathnames "file.txt" target2)
                           :direction :output :if-does-not-exist :create)
          (write-line "t2" s))
        (ensure-directories-exist software)
        (make-symlink target1 (merge-pathnames "link1" software))
        (make-symlink target2 (merge-pathnames "link2" software))
        (ok (qlot/cache::symlink-p (merge-pathnames "link1" software))
            "link1 should be a symlink before removal")
        (ok (qlot/cache::symlink-p (merge-pathnames "link2" software))
            "link2 should be a symlink before removal")
        (qlot/cache::remove-symlinks-in-directory software)
        (ng (probe-file (merge-pathnames "link1" software))
            "link1 should be removed")
        (ng (probe-file (merge-pathnames "link2" software))
            "link2 should be removed")
        ;; After removal, rmdir on software/ must succeed — this is the
        ;; concrete reproducer for the ENOTEMPTY (errno 66) failure mode.
        (uiop:delete-empty-directory software)
        (ng (uiop:directory-exists-p software)
            "software/ should be removable once symlinks are gone")
        ;; Cache targets must remain untouched (no symlink-following deletion).
        (ok (uiop:file-exists-p (merge-pathnames "file.txt" target1))
            "Cache target1 file must NOT be deleted")
        (ok (uiop:file-exists-p (merge-pathnames "file.txt" target2))
            "Cache target2 file must NOT be deleted")))))

(deftest test-remove-symlinks-in-directory-preserves-non-symlinks
  (testing "preserves regular files and real subdirectories"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "cache/target/" tmp))
            (software (merge-pathnames "software/" tmp)))
        (ensure-directories-exist target)
        (ensure-directories-exist (merge-pathnames "real-subdir/" software))
        (with-open-file (s (merge-pathnames "regular.txt" software)
                           :direction :output :if-does-not-exist :create)
          (write-line "keep me" s))
        #-win32
        (make-symlink target (merge-pathnames "stale-link" software))
        (qlot/cache::remove-symlinks-in-directory software)
        (ng (probe-file (merge-pathnames "stale-link" software))
            "Symlink should be removed")
        (ok (uiop:file-exists-p (merge-pathnames "regular.txt" software))
            "Regular file should be preserved")
        (ok (uiop:directory-exists-p (merge-pathnames "real-subdir/" software))
            "Real subdirectory should be preserved")))))

(deftest test-remove-symlinks-in-directory-nonexistent
  (testing "silently succeeds when directory does not exist"
    (with-tmp-directory (tmp)
      (let ((missing (merge-pathnames "does-not-exist/" tmp)))
        ;; Must not signal — orphan dists may have been partially deleted already.
        (ok (null (qlot/cache::remove-symlinks-in-directory missing))
            "Should return NIL without erroring on missing directory")))))

(deftest test-remove-symlinks-in-directory-empty
  (testing "no-op on empty directory"
    (with-tmp-directory (tmp)
      (let ((empty (merge-pathnames "empty/" tmp)))
        (ensure-directories-exist empty)
        (qlot/cache::remove-symlinks-in-directory empty)
        (ok (uiop:directory-exists-p empty)
            "Empty directory should still exist")))))

;; Links are not made on Windows, so there is nothing to remove there.
#-win32
(deftest test-remove-symlinks-in-directory-broken-symlinks
  (testing "removes broken symlinks (the actual SBCL+macOS reproducer)"
    ;; The user-reported failure mode was an orphan dist whose software/ contained
    ;; symlinks whose targets had been wiped from ~/.cache/qlot/. On SBCL+macOS,
    ;; (uiop:subdirectories software/) returns NIL for that state, so Quicklisp's
    ;; delete-directory-tree silently leaves the broken symlinks and rmdir fails
    ;; with ENOTEMPTY. This test locks down the workaround for that exact state.
    (with-tmp-directory (tmp)
      (let ((software (merge-pathnames "software/" tmp))
            (gone (merge-pathnames "cache-was-wiped/" tmp)))
        (ensure-directories-exist software)
        (make-symlink gone (merge-pathnames "broken1" software))
        (make-symlink gone (merge-pathnames "broken2" software))
        ;; Sanity-check the bug we are working around: SBCL's standard
        ;; enumeration sees nothing here even though `ls` would.
        #+sbcl
        (ok (null (uiop:subdirectories software))
            "Sanity: SBCL uiop:subdirectories misses broken symlinks")
        (qlot/cache::remove-symlinks-in-directory software)
        (ng (probe-file (merge-pathnames "broken1" software))
            "broken1 should be removed")
        (ng (probe-file (merge-pathnames "broken2" software))
            "broken2 should be removed")
        (uiop:delete-empty-directory software)
        (ng (uiop:directory-exists-p software)
            "software/ should be removable once broken symlinks are gone")))))

;;; ==========================================================================
;;; Tests for save-to-cache with symlinks
;;; ==========================================================================

(deftest test-save-to-cache-skips-symlinks
  (testing "save-to-cache skips symlinked directories in software/"
    (with-tmp-directory (cache-root)
      (let ((*cache-directory* (uiop:ensure-directory-pathname cache-root))
            (*cache-enabled* t)
            ;; Use source-git since source-ql uses release-level caching
            (source (make-source :git "mylib" "https://github.com/test/mylib")))
        (setf (qlot/source/git::source-git-ref source) "abc123")
        (setf (source-version source) "git-abc123")
        (with-tmp-directory (dist-path)
          ;; Create metadata files with proper format
          (dolist (file '("distinfo.txt" "systems.txt"))
            (with-open-file (s (merge-pathnames file dist-path)
                               :direction :output
                               :if-does-not-exist :create)
              (write-line file s)))
          ;; releases.txt needs proper format: project url size md5 sha1 prefix [asd-files..]
          (with-open-file (s (merge-pathnames "releases.txt" dist-path)
                             :direction :output
                             :if-does-not-exist :create)
            (write-line "mylib qlot://localhost/mylib/git-abc123/archive.tar.gz 1234 abc123 sha1 real-lib-abc123 real.asd" s))
          ;; Create a real software directory
          (let ((real-dir (merge-pathnames "software/real-lib-abc123/" dist-path)))
            (ensure-directories-exist real-dir)
            (with-open-file (s (merge-pathnames "real.asd" real-dir)
                               :direction :output
                               :if-does-not-exist :create)
              (write-line "; real" s)))
          ;; Create a symlink in software/ (simulating release-level cache)
          (let ((external-target (merge-pathnames "external-target/" cache-root))
                ;; Note: symlink path should not have trailing slash
                (symlink-dir (merge-pathnames "software/symlinked-lib" dist-path)))
            #+win32 (declare (ignore symlink-dir))
            (ensure-directories-exist external-target)
            (with-open-file (s (merge-pathnames "external.asd" external-target)
                               :direction :output
                               :if-does-not-exist :create)
              (write-line "; external" s))
            ;; Ensure software/ directory exists first
            (ensure-directories-exist (merge-pathnames "software/" dist-path))
            #-win32
            (make-symlink external-target symlink-dir))
          ;; Save to cache
          (save-to-cache source dist-path)
          ;; Verify: real-lib should be in cache, symlinked-lib should NOT be
          (let ((cache-src (cache-sources-path source)))
            (ok (uiop:directory-exists-p (merge-pathnames "real-lib-abc123/" cache-src))
                "Real directory should be cached")
            #-win32
            (ng (uiop:directory-exists-p (merge-pathnames "symlinked-lib/" cache-src))
                "Symlinked directory should NOT be cached")))))))

;;; ==========================================================================
;;; Tests for copy-directory-tree (symlink fallback)
;;; ==========================================================================

(deftest test-copy-directory-tree-basic
  (testing "copy-directory-tree copies directory contents"
    (with-tmp-directory (tmp)
      (let ((source-dir (merge-pathnames "source/" tmp))
            (dest-dir (merge-pathnames "dest/" tmp)))
        ;; Create source structure
        (ensure-directories-exist source-dir)
        (with-open-file (s (merge-pathnames "file1.txt" source-dir)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "content1" s))
        (with-open-file (s (merge-pathnames "file2.lisp" source-dir)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "(defun foo () 42)" s))
        ;; Copy
        (qlot/local-init/cache-core::copy-directory-tree source-dir dest-dir)
        ;; Verify
        (ok (uiop:directory-exists-p dest-dir)
            "Destination directory should exist")
        (ok (uiop:file-exists-p (merge-pathnames "file1.txt" dest-dir))
            "file1.txt should be copied")
        (ok (uiop:file-exists-p (merge-pathnames "file2.lisp" dest-dir))
            "file2.lisp should be copied")
        (ok (equal "content1"
                   (with-open-file (s (merge-pathnames "file1.txt" dest-dir))
                     (read-line s)))
            "File content should be preserved")))))

(deftest test-copy-directory-tree-nested
  (testing "copy-directory-tree copies nested subdirectories"
    (with-tmp-directory (tmp)
      (let ((source-dir (merge-pathnames "source/" tmp))
            (dest-dir (merge-pathnames "dest/" tmp)))
        ;; Create nested structure
        (ensure-directories-exist (merge-pathnames "subdir1/subdir2/" source-dir))
        (with-open-file (s (merge-pathnames "root.txt" source-dir)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "root" s))
        (with-open-file (s (merge-pathnames "subdir1/level1.txt" source-dir)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "level1" s))
        (with-open-file (s (merge-pathnames "subdir1/subdir2/level2.txt" source-dir)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "level2" s))
        ;; Copy
        (qlot/local-init/cache-core::copy-directory-tree source-dir dest-dir)
        ;; Verify
        (ok (uiop:file-exists-p (merge-pathnames "root.txt" dest-dir))
            "Root file should be copied")
        (ok (uiop:file-exists-p (merge-pathnames "subdir1/level1.txt" dest-dir))
            "Level 1 file should be copied")
        (ok (uiop:file-exists-p (merge-pathnames "subdir1/subdir2/level2.txt" dest-dir))
            "Level 2 file should be copied")
        (ok (equal "level2"
                   (with-open-file (s (merge-pathnames "subdir1/subdir2/level2.txt" dest-dir))
                     (read-line s)))
            "Nested file content should be preserved")))))

(deftest test-copy-directory-tree-empty
  (testing "copy-directory-tree handles empty directories"
    (with-tmp-directory (tmp)
      (let ((source-dir (merge-pathnames "source/" tmp))
            (dest-dir (merge-pathnames "dest/" tmp)))
        (ensure-directories-exist source-dir)
        (qlot/local-init/cache-core::copy-directory-tree source-dir dest-dir)
        (ok (uiop:directory-exists-p dest-dir)
            "Empty destination directory should be created")))))

;;; ==========================================================================
;;; Tests for create-symlink fallback behavior
;;; ==========================================================================

(deftest test-copy-directory-tree-as-fallback
  (testing "copy-directory-tree provides same functionality as symlink"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target/" tmp))
            (link (merge-pathnames "link/" tmp)))
        ;; Create target directory with content
        (ensure-directories-exist target)
        (with-open-file (s (merge-pathnames "test.lisp" target)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "(defun hello () \"world\")" s))
        (with-open-file (s (merge-pathnames "README.md" target)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "# Test Project" s))
        ;; Directly use copy-directory-tree (the fallback mechanism)
        ;; This verifies that when symlink fails, copy provides equivalent access
        (qlot/local-init/cache-core::copy-directory-tree target link)
        ;; Verify the directory exists and contains expected files
        (ok (uiop:directory-exists-p link)
            "Copied directory should exist")
        (ok (uiop:file-exists-p (merge-pathnames "test.lisp" link))
            "test.lisp should be accessible")
        (ok (uiop:file-exists-p (merge-pathnames "README.md" link))
            "README.md should be accessible")
        (ok (equal "(defun hello () \"world\")"
                   (with-open-file (s (merge-pathnames "test.lisp" link))
                     (read-line s)))
            "File content should be accessible through copy")
        ;; Verify it's NOT a symlink (it's a real directory copy)
        (ng (qlot/cache::symlink-p link)
            "Should be a real directory, not a symlink")))))

(deftest test-copy-fallback-preserves-structure
  (testing "Fallback copy preserves full directory structure"
    (with-tmp-directory (tmp)
      (let ((target (merge-pathnames "target/" tmp))
            (link (merge-pathnames "link/" tmp)))
        ;; Create complex target structure
        (ensure-directories-exist (merge-pathnames "src/core/" target))
        (ensure-directories-exist (merge-pathnames "tests/" target))
        (with-open-file (s (merge-pathnames "package.lisp" target)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "(defpackage :test)" s))
        (with-open-file (s (merge-pathnames "src/main.lisp" target)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "(in-package :test)" s))
        (with-open-file (s (merge-pathnames "src/core/utils.lisp" target)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "(defun util () t)" s))
        (with-open-file (s (merge-pathnames "tests/main-test.lisp" target)
                           :direction :output
                           :if-does-not-exist :create)
          (write-line "(deftest test-1)" s))
        ;; Use copy-directory-tree directly (the fallback mechanism)
        (qlot/local-init/cache-core::copy-directory-tree target link)
        ;; Verify complete structure is preserved
        (ok (uiop:file-exists-p (merge-pathnames "package.lisp" link))
            "Root package.lisp should be copied")
        (ok (uiop:file-exists-p (merge-pathnames "src/main.lisp" link))
            "src/main.lisp should be copied")
        (ok (uiop:file-exists-p (merge-pathnames "src/core/utils.lisp" link))
            "Nested src/core/utils.lisp should be copied")
        (ok (uiop:file-exists-p (merge-pathnames "tests/main-test.lisp" link))
            "tests/main-test.lisp should be copied")
        ;; Verify it's not a symlink
        (ng (qlot/cache::symlink-p link)
            "Should be a real directory, not a symlink")))))

;;; ==========================================================================
;;; Tests for source-ql using release-level caching
;;; ==========================================================================

(deftest test-source-ql-metadata-only-cache
  (testing "source-ql only caches metadata, not sources (uses release-level caching)"
    (with-tmp-directory (cache-root)
      (let ((*cache-directory* (uiop:ensure-directory-pathname cache-root))
            (*cache-enabled* t)
            (source (make-source :ql "alexandria" :latest)))
        (setf (source-version source) "ql-2024-10-12")
        (with-tmp-directory (dist-path)
          ;; Create metadata files
          (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
            (with-open-file (s (merge-pathnames file dist-path)
                               :direction :output
                               :if-does-not-exist :create)
              (write-line file s)))
          ;; Create a software directory (which should NOT be cached for source-ql)
          (let ((software-dir (merge-pathnames "software/alexandria-20241012-git/" dist-path)))
            (ensure-directories-exist software-dir)
            (with-open-file (s (merge-pathnames "alexandria.asd" software-dir)
                               :direction :output
                               :if-does-not-exist :create)
              (write-line ";; asd" s)))
          ;; Save to cache
          (save-to-cache source dist-path)
          ;; Verify: metadata should be cached
          (ok (cache-exists-p source)
              "Cache should exist for source-ql")
          (let ((metadata (cache-metadata-path source)))
            (ok (uiop:file-exists-p (merge-pathnames "distinfo.txt" metadata))
                "Metadata should be cached"))
          ;; Verify: sources should NOT be cached (release-level caching handles this)
          (let ((sources (cache-sources-path source)))
            (ng (and sources (uiop:directory-exists-p sources))
                "Sources directory should NOT exist for source-ql")))))))

(deftest test-source-ql-restore-metadata-only
  (testing "source-ql restore only restores metadata, no software symlinks"
    (with-tmp-directory (cache-root)
      (let ((*cache-directory* (uiop:ensure-directory-pathname cache-root))
            (*cache-enabled* t)
            (source (make-source :ql "alexandria" :latest)))
        (setf (source-version source) "ql-2024-10-12")
        ;; Setup cached metadata (no sources)
        (let ((metadata (cache-metadata-path source)))
          (ensure-directories-exist metadata)
          (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
            (with-open-file (s (merge-pathnames file metadata)
                               :direction :output
                               :if-does-not-exist :create)
              (write-line "dummy" s))))
        ;; Verify cache exists (even without sources)
        (ok (cache-exists-p source)
            "Cache should exist with metadata only")
        ;; Restore from cache
        (with-tmp-directory (dist-path)
          (let ((result (restore-from-cache source dist-path)))
            (ok result
                "Restore should succeed")
            (ok (uiop:file-exists-p (merge-pathnames "distinfo.txt" dist-path))
                "Metadata should be restored")
            ;; No software directory should be created
            (ng (uiop:subdirectories (merge-pathnames "software/" dist-path))
                "No software symlinks should be created for source-ql")))))))

(defun write-cache-test-metadata (path &optional (prefix "mylib-abc123"))
  (ensure-directories-exist path)
  (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
    (with-open-file (out (merge-pathnames file path) :direction :output)
      (if (string= file "releases.txt")
          (format out "mylib https://example.com/lib.tgz 123 md5 sha1 ~A mylib.asd~%" prefix)
          (write-line file out)))))

(defun prepare-git-dist (path &optional (ref "abc123"))
  (let* ((url "https://github.com/test/mylib.git")
         (source (if ref
                     (make-source :git "mylib" url :ref ref)
                     (make-source :git "mylib" url)))
         (revision (or ref "head"))
         (prefix (format nil "mylib-~A" revision))
         (asd (merge-pathnames (format nil "software/~A/mylib.asd" prefix) path)))
    (setf (source-version source) (format nil "git-~A" revision))
    (write-cache-test-metadata path prefix)
    (ensure-directories-exist asd)
    (with-open-file (out asd :direction :output)
      (write-line ";; mylib" out))
    source))

(deftest test-source-dist-metadata-only-cache
  (with-tmp-directory (root)
    (let ((*cache-directory* (uiop:ensure-directory-pathname root))
          (*cache-enabled* t)
          (source (make-source :dist "quicklisp" "http://beta.quicklisp.org/dist/quicklisp.txt")))
      (setf (source-version source) "2024-01-01")
      (with-tmp-directory (dist-path)
        (write-cache-test-metadata dist-path)
        (save-to-cache source dist-path))
      (ok (cache-exists-p source))
      (ng (uiop:directory-exists-p (cache-sources-path source)))
      (with-tmp-directory (restored)
        (ok (restore-from-cache source restored))
        (dolist (file '("distinfo.txt" "systems.txt" "releases.txt"))
          (ok (uiop:file-exists-p (merge-pathnames file (cache-metadata-path source))))
          (ok (uiop:file-exists-p (merge-pathnames file restored))))
        (ng (uiop:directory-exists-p (merge-pathnames "software/" restored))))
      (ensure-directories-exist (cache-sources-path source))
      (ok (cache-exists-p source) "Older entries may have an empty sources directory")
      (delete-file (merge-pathnames "releases.txt" (cache-metadata-path source)))
      (ng (cache-exists-p source)))))

(deftest test-cache-exists-p-rejects-incomplete-git-sources
  (with-tmp-directory (root)
    (with-tmp-directory (dist-path)
      (let ((*cache-directory* (uiop:ensure-directory-pathname root))
            (*cache-enabled* t)
            (source (prepare-git-dist dist-path)))
        (write-cache-test-metadata (cache-metadata-path source))
        (ensure-directories-exist (cache-sources-path source))
        (ng (cache-exists-p source) "Empty git sources are a miss")
        (uiop:delete-empty-directory (cache-sources-path source))
        (ng (cache-exists-p source) "Missing git sources are a miss")
        (save-to-cache source dist-path)
        (ok (cache-exists-p source))
        (ok (uiop:file-exists-p (merge-pathnames "software/mylib-abc123/mylib.asd" dist-path)))))))

#-win32
(deftest test-save-to-cache-preserves-linked-release
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (dist-path (merge-pathnames "project/.qlot/dists/mylib/" root))
           (source (prepare-git-dist dist-path))
           (asd (merge-pathnames "software/mylib-abc123/mylib.asd" dist-path)))
      (save-to-cache source dist-path)
      (ok (qlot/cache:symlink-p (merge-pathnames "software/mylib-abc123/" dist-path)))
      (delete-file (merge-pathnames "distinfo.txt" (cache-metadata-path source)))
      (ng (cache-exists-p source))
      (save-to-cache source dist-path)
      (ok (equal ";; mylib"
                 (with-open-file (in asd :if-does-not-exist nil)
                   (when in (read-line in)))))
      (ok (cache-exists-p source)))))

#-win32
(deftest test-failed-restore-preserves-shared-release
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (project-b (merge-pathnames "b/.qlot/dists/mylib/" root))
           (project-a (merge-pathnames "a/.qlot/dists/mylib/" root))
           (source (prepare-git-dist project-b))
           (release-dir "software/mylib-abc123/")
           (asd (merge-pathnames "mylib.asd" (merge-pathnames release-dir project-b)))
           (blocker (merge-pathnames "installed" project-a)))
      (save-to-cache source project-b)
      (ok (cache-exists-p source))
      (ok (qlot/cache:symlink-p (merge-pathnames release-dir project-b)))
      (ensure-directories-exist blocker)
      (with-open-file (out blocker :direction :output)
        (write-line "blocks install marker directories" out))
      (handler-bind ((warning #'muffle-warning))
        (ng (restore-from-cache source project-a)))
      (ok (equal ";; mylib"
                 (with-open-file (in asd :if-does-not-exist nil)
                   (when in (read-line in)))))
      (ng (cache-exists-p source))
      (ng (qlot/cache:symlink-p (merge-pathnames release-dir project-a))))))

(deftest test-save-to-cache-preserves-nested-entries
  (with-tmp-directory (root)
    (with-tmp-directory (nested-path)
      (with-tmp-directory (parent-path)
        (let ((*cache-directory* (uiop:ensure-directory-pathname root))
              (*cache-enabled* t)
              (nested (prepare-git-dist nested-path))
              (parent (prepare-git-dist parent-path nil)))
          (save-to-cache nested nested-path)
          (ok (cache-exists-p nested))
          (write-cache-test-metadata (cache-metadata-path parent) "mylib-head")
          (ok (uiop:directory-exists-p (merge-pathnames "abc123/" (cache-sources-path parent))))
          (ng (cache-exists-p parent))
          (save-to-cache parent parent-path)
          (ok (cache-exists-p nested))
          (dolist (file '("distinfo.txt" "releases.txt"))
            (ok (uiop:file-exists-p (merge-pathnames file (cache-metadata-path nested)))))
          (ok (uiop:file-exists-p (merge-pathnames "mylib-abc123/mylib.asd"
                                                   (cache-sources-path nested))))
          (ok (cache-exists-p parent))
          (ok (uiop:file-exists-p (merge-pathnames "mylib-head/mylib.asd"
                                                   (cache-sources-path parent))))
          (ok (uiop:file-exists-p (merge-pathnames "software/mylib-head/mylib.asd" parent-path)))
          (ng (uiop:directory-exists-p (merge-pathnames "software/abc123/" parent-path)))
          (with-tmp-directory (restored-parent)
            (ok (restore-from-cache parent restored-parent))
            (ok (uiop:file-exists-p (merge-pathnames "software/mylib-head/mylib.asd"
                                                     restored-parent)))
            (ng (uiop:directory-exists-p (merge-pathnames "software/abc123/" restored-parent)))))))))

#+(and sbcl (not win32))
(deftest test-save-to-cache-does-not-swallow-cleanup-error
  (unless (zerop (sb-posix:geteuid))
    (with-tmp-directory (root)
      (with-tmp-directory (dist-path)
        (let* ((*cache-directory* (uiop:ensure-directory-pathname root))
               (*cache-enabled* t)
               (source (prepare-git-dist dist-path))
               (metadata (cache-metadata-path source))
               (asd (merge-pathnames "software/mylib-abc123/mylib.asd" dist-path))
               (warned nil))
          (write-cache-test-metadata metadata)
          (unwind-protect
               (progn
                 (sb-posix:chmod (uiop:native-namestring metadata) #o555)
                 (ok (signals (qlot/cache::save-to-cache-impl source dist-path) 'file-error))
                 (ok (uiop:file-exists-p asd))
                 (handler-bind ((warning (lambda (condition)
                                           (setf warned t)
                                           (muffle-warning condition))))
                   (save-to-cache source dist-path))
                 (ok warned)
                 (ok (uiop:file-exists-p asd)))
            (sb-posix:chmod (uiop:native-namestring metadata) #o755)))))))

(defun write-test-file (root name content)
  (let ((file (merge-pathnames name root)))
    (ensure-directories-exist file)
    (with-open-file (stream file :direction :output :if-exists :supersede)
      (write-string content stream))
    file))

(defun test-file-content (root name)
  (let ((file (merge-pathnames name root)))
    (and (uiop:file-exists-p file)
         (uiop:read-file-string file))))

(defun initialize-cache-at (root)
  "Initialize the cache at ROOT the way --cache does. Return *CACHE-ENABLED* and the
warnings."
  (let ((original (uiop:getenv "QLOT_CACHE_DIRECTORY"))
        (no-cache (uiop:getenv "QLOT_NO_CACHE"))
        (*cache-directory* *cache-directory*)
        (*cache-enabled* t)
        (warnings '()))
    (unwind-protect
         (progn
           (setf (uiop:getenv "QLOT_CACHE_DIRECTORY") (uiop:native-namestring root)
                 (uiop:getenv "QLOT_NO_CACHE") "")
           (handler-bind ((warning (lambda (condition)
                                     (push (princ-to-string condition) warnings)
                                     (muffle-warning condition))))
             (initialize-cache))
           (values *cache-enabled* warnings))
      (setf (uiop:getenv "QLOT_CACHE_DIRECTORY") (or original "")
            (uiop:getenv "QLOT_NO_CACHE") (or no-cache "")))))

(deftest test-initialize-cache-keeps-foreign-directory
  (dolist (version (list (format nil "1.8.8~%") (format nil "2~%") "release-2"
                         "0" "2" "10" "01"))
    (with-tmp-directory (tmp)
      (let ((root (uiop:ensure-directory-pathname tmp))
            (files `(("VERSION" . ,version)
                     ("notes.txt" . "notes")
                     ("write-test" . "mine")
                     ("sources/main.c" . "c")
                     ("metadata/index.staging/a.txt" . "a")
                     ("releases/dist/a/md5/a/a.asd" . "x"))))
        (loop for (name . content) in files
              do (write-test-file root name content))
        (multiple-value-bind (enabled warnings)
            (initialize-cache-at root)
          (ng enabled (format nil "the cache is disabled for VERSION ~S" version))
          (ok (find (uiop:native-namestring root) warnings :test #'search)
              (format nil "the warning names the directory for VERSION ~S" version)))
        (loop for (name . content) in files
              do (ok (equal content (test-file-content root name))
                     (format nil "~A is kept for VERSION ~S" name version)))))))

;; Bytes which aren't UTF-8 are not Qlot's either.
(deftest test-initialize-cache-keeps-directory-with-binary-version
  (with-tmp-directory (tmp)
    (let* ((root (uiop:ensure-directory-pathname tmp))
           (bytes #(255 254 0 128))
           (file (merge-pathnames "VERSION" root)))
      (with-open-file (stream file :direction :output :element-type '(unsigned-byte 8))
        (write-sequence bytes stream))
      (ng (initialize-cache-at root))
      (with-open-file (stream file :element-type '(unsigned-byte 8))
        (let ((content (make-array (file-length stream) :element-type '(unsigned-byte 8))))
          (read-sequence content stream)
          (ok (equalp bytes content)))))))

(deftest test-clear-cache-keeps-other-files
  (with-tmp-directory (tmp)
    (let* ((root (uiop:ensure-directory-pathname tmp))
           (*cache-directory* root)
           (entries '("metadata/ql/a/distinfo.txt"
                      "sources/ql/a/a.asd"
                      "releases/dist/a/md5/a/a.asd")))
      (write-test-file root "notes.txt" "notes")
      (dolist (entry entries)
        (write-test-file root entry "x"))
      (qlot/cache:clear-cache)
      (dolist (entry entries)
        (ng (test-file-content root entry)))
      (ok (equal "notes" (test-file-content root "notes.txt"))))))

#-win32
(deftest test-clear-cache-removes-only-symlinked-cache-directory
  (dolist (name '("sources" "metadata" "releases"))
    (testing name
      (with-tmp-directory (tmp)
        (let* ((tmp (uiop:ensure-directory-pathname tmp))
               (root (merge-pathnames "cache/" tmp))
               (target (merge-pathnames "target/" tmp))
               (link (merge-pathnames name root)))
          (write-test-file target "a/b/keep.txt" "keep")
          (ensure-directories-exist root)
          (make-symlink target link)
          (let ((*cache-directory* root))
            (qlot/cache:clear-cache))
          (ng (qlot/cache:symlink-p link) "the link is removed")
          (ok (equal "keep" (test-file-content target "a/b/keep.txt"))))))))


#+(and sbcl (not win32))
(defmacro with-stubbed-function ((name lambda) &body body)
  (let ((original (gensym "ORIGINAL")))
    `(let ((,original (fdefinition ',name)))
       (unwind-protect
            (progn
              (setf (fdefinition ',name) ,lambda)
              ,@body)
         (setf (fdefinition ',name) ,original)))))

#+(and sbcl (not win32))
(defun syscall-failure (&rest args)
  (declare (ignore args))
  (sb-posix:chmod "/nonexistent/qlot" 0))

#+(and sbcl (not win32))
(defun file-mode (file)
  (logand (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring file))) #o777))

(defmacro with-git-dist ((source dist-path) &body body)
  (let ((root (gensym "ROOT"))
        (dist (gensym "DIST")))
    `(with-tmp-directory (,root)
       (with-tmp-directory (,dist)
         (let* ((*cache-directory* (uiop:ensure-directory-pathname ,root))
                (*cache-enabled* t)
                (,dist-path (uiop:ensure-directory-pathname ,dist))
                (,source (prepare-git-dist ,dist-path)))
           ,@body)))))

(defun save-and-collect-warnings (source dist-path)
  (let ((warnings '()))
    (handler-bind ((warning (lambda (condition)
                              (push condition warnings)
                              (muffle-warning condition))))
      (save-to-cache source dist-path))
    warnings))

(defun project-has-library-p (dist-path)
  (let ((directory (merge-pathnames "software/mylib-abc123/" dist-path)))
    (and (not (qlot/cache:symlink-p directory))
         (uiop:file-exists-p (merge-pathnames "mylib.asd" directory)))))

#+(and sbcl (not win32))
(deftest test-failed-save-keeps-libraries
  (testing "failing to protect the cached files"
    (with-git-dist (source dist-path)
      (with-stubbed-function (qlot/cache:make-directory-read-only #'syscall-failure)
        (ok (save-and-collect-warnings source dist-path)))
      (ok (project-has-library-p dist-path))
      (ng (cache-exists-p source))
      (save-to-cache source dist-path)
      (ok (cache-exists-p source) "a later save succeeds")))
  (testing "failing after the project got links to the cache"
    (with-git-dist (source dist-path)
      (let ((metadata (cache-metadata-path source)))
        ;; A directory where a metadata file goes makes the last step fail.
        (ensure-directories-exist (merge-pathnames "nested/" metadata))
        (ensure-directories-exist (merge-pathnames "releases.txt/x" metadata))
        (ok (save-and-collect-warnings source dist-path))
        (ok (project-has-library-p dist-path))))))

#+(and sbcl (not win32))
(deftest test-save-errors-are-warnings
  (testing "system call error from the lock"
    (with-git-dist (source dist-path)
      (with-stubbed-function (qlot/local-init/cache-core::acquire-lock #'syscall-failure)
        (with-stubbed-function (qlot/local-init/cache-core::release-lock (constantly nil))
          (ok (save-and-collect-warnings source dist-path))))
      (ok (project-has-library-p dist-path))))
  (testing "stream and storage errors"
    (dolist (type '(stream-error storage-condition))
      (with-git-dist (source dist-path)
        (with-stubbed-function (qlot/cache:make-directory-read-only
                                (lambda (path)
                                  (declare (ignore path))
                                  (error type)))
          (ok (save-and-collect-warnings source dist-path)))
        (ok (project-has-library-p dist-path)))))
  (testing "keyboard interrupt"
    (with-git-dist (source dist-path)
      (with-stubbed-function (qlot/cache:make-directory-read-only
                              (lambda (path)
                                (declare (ignore path))
                                (error 'sb-sys:interactive-interrupt)))
        (ok (signals (save-to-cache source dist-path) 'sb-sys:interactive-interrupt)))
      (ok (project-has-library-p dist-path)))))

#+(and sbcl (not win32))
(deftest test-cached-executable-stays-executable
  (dolist (cross-device '(nil t))
    (unless (and cross-device (zerop (sb-posix:geteuid)))
      (testing (if cross-device "copied to another file system" "renamed")
        (with-git-dist (source dist-path)
          (let* ((software (merge-pathnames "software/" dist-path))
                 (script (write-test-file software "mylib-abc123/bin/run" "#!/bin/sh"))
                 (cached (merge-pathnames "mylib-abc123/" (cache-sources-path source))))
            (sb-posix:chmod (uiop:native-namestring script) #o755)
            (unwind-protect
                 (progn
                   (when cross-device
                     (sb-posix:chmod (uiop:native-namestring software) #o555))
                   (handler-bind ((warning #'muffle-warning))
                     (if cross-device
                         ;; The original can't be removed from a read-only
                         ;; directory, so only the copy is checked.
                         (qlot/local-init/cache-core::copy-directory-tree
                          (merge-pathnames "mylib-abc123/" software) cached)
                         (save-to-cache source dist-path)))
                   (when cross-device
                     (qlot/cache:make-directory-read-only cached)))
              (sb-posix:chmod (uiop:native-namestring software) #o755))
            (ok (= #o555 (file-mode (merge-pathnames "bin/run" cached))))
            (ok (= #o444 (file-mode (merge-pathnames "mylib.asd" cached))))))))))

(defun call-with-offline-downloads (archive function)
  "Call FUNCTION with each download answered by ARCHIVE, an error without it."
  (let* ((entry-points '(qlot/http:fetch qlot/http:get))
         (originals (mapcar #'symbol-function entry-points))
         (fetch-schemes (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
    (flet ((reject (&rest args)
             (error "Unexpected HTTP request to ~S" (first args)))
           (copy-archive (url file &rest args)
             (declare (ignore url args))
             (uiop:copy-file archive file)
             (values nil (probe-file file))))
      (unwind-protect
           (progv (list fetch-schemes)
               (list (mapcar (lambda (entry) (cons (car entry) #'reject))
                             (symbol-value fetch-schemes)))
             (setf (symbol-function 'qlot/http:fetch) (if archive #'copy-archive #'reject)
                   (symbol-function 'qlot/http:get) #'reject)
             (funcall function))
        (mapc (lambda (entry-point original)
                (setf (symbol-function entry-point) original))
              entry-points originals)))))

(defun write-test-lines (path &rest lines)
  (uiop:with-output-file (out (ensure-directories-exist path) :if-exists :supersede)
    (format out "~{~A~%~}" lines)))

(deftest test-upstream-cache-key-after-lock
  (with-tmp-directory (root)
    (let ((source (make-source :ql "lib" :upstream))
          (qlfile (merge-pathnames "qlfile" root))
          (lock (merge-pathnames "qlfile.lock" root)))
      (setf (qlot/source/git:source-git-remote-url source) "https://TOKEN@example.com/user/lib.git"
            (source-git-ref source) "abc"
            (source-version source) "ql-upstream-abc")
      (write-test-lines qlfile "ql lib :upstream")
      (qlot/utils/qlot:dump-qlfile-lock lock (list source))
      (let ((restored (find "lib" (qlot/parser:read-qlfile-for-install qlfile :silent t)
                            :key #'qlot/source/base:source-project-name :test #'equal)))
        (ok (equal (cache-key source) (cache-key restored)))))))

(defun cache-empty-quicklisp-dist (root)
  "Cache an empty \"quicklisp\" dist, which every qlfile includes, and return its source."
  (let ((source (make-source :dist "quicklisp" "http://example.invalid/quicklisp.txt"))
        (dist-path (merge-pathnames "seed-quicklisp/" root)))
    (setf (source-version source) "2000-01-01")
    (write-test-lines (merge-pathnames "distinfo.txt" dist-path)
                      "name: quicklisp"
                      "version: 2000-01-01"
                      "distinfo-subscription-url: http://example.invalid/quicklisp.txt"
                      "release-index-url: http://example.invalid/releases.txt"
                      "system-index-url: http://example.invalid/systems.txt")
    (write-test-lines (merge-pathnames "releases.txt" dist-path) "#")
    (write-test-lines (merge-pathnames "systems.txt" dist-path) "#")
    (save-to-cache source dist-path)
    source))

(defun install-offline-project (root project line quicklisp)
  "Install the qlfile LINE in ROOT/PROJECT/ and return the content of the installed mylib.asd."
  (let ((qlfile (merge-pathnames (format nil "~A/qlfile" project) root))
        (home (merge-pathnames (format nil "~A/.qlot/" project) root)))
    (write-test-lines qlfile "dist quicklisp http://example.invalid/quicklisp.txt" line)
    ;; The lock keeps the quicklisp dist away from the network.
    (unless (uiop:file-exists-p (make-pathname :type "lock" :name "qlfile" :defaults qlfile))
      (qlot/utils/qlot:dump-qlfile-lock
       (merge-pathnames "qlfile.lock" (uiop:pathname-directory-pathname qlfile))
       (list quicklisp)))
    (qlot/install:install-qlfile qlfile :quicklisp-home home
                                        :install-deps nil :concurrency 1)
    (qlot/utils/ql:with-quicklisp-home home
      (let ((system (uiop:symbol-call :ql-dist :find-system "mylib")))
        (uiop:read-file-string
         (uiop:symbol-call :ql-dist :installed-asdf-system-file system))))))

(defun git-output (directory &rest args)
  (string-trim '(#\Newline #\Space)
               (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                                        "-c" "user.name=test"
                                        "-c" "user.email=test@example.invalid"
                                        "-c" "commit.gpgsign=false"
                                        args)
                                 :output :string)))

#-win32
(deftest test-install-renamed-git-source-with-cache
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (repository (ensure-directories-exist (merge-pathnames "repository/" root))))
      (write-test-lines (merge-pathnames "mylib.asd" repository) "(defsystem \"mylib\")")
      (git-output repository "init" "--quiet")
      (git-output repository "add" "mylib.asd")
      (git-output repository "commit" "--quiet" "-m" "init")
      (let ((ref (git-output repository "rev-parse" "HEAD")))
        (call-with-offline-downloads
         nil
         (lambda ()
           (dolist (project '(("a" "first-name") ("b" "second-name") ("c" "first-name")))
             (destructuring-bind (directory name) project
               (ok (search "mylib"
                           (install-offline-project
                            root directory
                            (format nil "git ~A file://~A :ref ~A"
                                    name (uiop:native-namestring repository) ref)
                            quicklisp))
                   (format nil "Project ~A installs as ~A" directory name))
               (ok (uiop:file-exists-p
                    (merge-pathnames (format nil "~A/.qlot/dists/~A/distinfo.txt" directory name)
                                     root)))))))))))

#-win32
(deftest test-install-http-source-with-cache
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (archive (merge-pathnames "mylib.tgz" root)))
      (write-test-lines (merge-pathnames "archive/mylib/mylib.asd" root)
                        "(defsystem \"mylib\" :version \"1.0\")")
      (uiop:run-program (list "tar" "czf" (uiop:native-namestring archive)
                              "-C" (uiop:native-namestring (merge-pathnames "archive/" root))
                              "mylib"))
      (call-with-offline-downloads
       archive
       (lambda ()
         ;; A first install, a second project and a reinstall from its lock
         (dolist (project '("a" "b" "b"))
           (ok (search "1.0"
                       (install-offline-project
                        root project "http mylib http://example.invalid/mylib.tgz" quicklisp))
               (format nil "Project ~A gets the archive's content" project))
           (uiop:delete-directory-tree (merge-pathnames (format nil "~A/.qlot/" project) root)
                                       :validate t))))
      ;; The locked version is restored without downloading.
      (call-with-offline-downloads
       nil
       (lambda ()
         (ok (search "1.0"
                     (install-offline-project
                      root "a" "http mylib http://example.invalid/mylib.tgz" quicklisp))))))))

(defun undefined-function-warnings (file package)
  "Load the definitions of FILE, moved to a new package, and return the warnings about
undefined functions.  Loading the source compiles one form at a time, and the new package
keeps an earlier definition from hiding a call ahead of its defun."
  (let* ((fresh (format nil "~A/fresh" package))
         (source (uiop:read-file-string (asdf:system-relative-pathname :qlot file)))
         ;; local-init installs its Quicklisp hooks in this last section.
         (definitions (subseq source 0 (search ";;; Initialize on load" source)))
         (renamed (ppcre:regex-replace-all (format nil "#:~A(?![-/\\w])" package)
                                           definitions
                                           (format nil "#:~A" fresh)))
         (warnings '()))
    (unwind-protect
         (handler-bind ((warning (lambda (w)
                                   (let ((message (princ-to-string w)))
                                     (when (search "undefined function" message)
                                       (push message warnings)))
                                   (muffle-warning w))))
           (with-input-from-string (in renamed)
             (load in)))
      (when (find-package (string-upcase fresh))
        (delete-package (string-upcase fresh))))
    warnings))

#+sbcl
(deftest test-definitions-precede-callers
  (loop for (file package) in '(("local-init/qlot-20-cache-core.lisp"
                                 "qlot/local-init/cache-core")
                                ("src/cache.lisp" "qlot/cache")
                                ("local-init/qlot-30-cache.lisp" "qlot/local-init/cache"))
        do (testing file
             (ok (notany (lambda (message)
                           (search "COPY-EXECUTE-BITS" message))
                         (undefined-function-warnings file package))))))

#-win32
(deftest test-install-cache-directory-argument-wins
  (with-tmp-directory (root)
    (let* ((given (merge-pathnames "given/" root))
           (other (merge-pathnames "other/" root))
           (original (uiop:getenv "QLOT_CACHE_DIRECTORY"))
           (qlfile (merge-pathnames "project/qlfile" root))
           (quicklisp (let ((*cache-directory* given)
                            (*cache-enabled* t))
                        (cache-empty-quicklisp-dist root))))
      (write-test-lines qlfile "dist quicklisp http://example.invalid/quicklisp.txt")
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "project/qlfile.lock" root)
                                        (list quicklisp))
      (unwind-protect
           (let ((*cache-directory* *cache-directory*)
                 (*cache-enabled* t))
             (setf (uiop:getenv "QLOT_CACHE_DIRECTORY") (uiop:native-namestring other))
             (call-with-offline-downloads
              nil
              (lambda ()
                (ok (handler-case
                        (progn
                          (qlot/install:install-project qlfile :cache-directory given
                                                               :install-deps nil :concurrency 1)
                          t)
                      (error (e)
                        (princ e)
                        nil))
                    "installs from the given cache")))
             (ok (equal given *cache-directory*))
             (ng (uiop:directory-exists-p other)))
        (setf (uiop:getenv "QLOT_CACHE_DIRECTORY") (or original ""))))))

(defun cache-github-dist (root repos version &rest source-args)
  "Cache VERSION of the GitHub project REPOS, with one system, and return its source."
  (let* ((source (apply #'make-source :github repos source-args))
         (name (qlot/source/base:source-project-name source))
         (prefix (format nil "~A-~A" name version))
         (dist-path (merge-pathnames (format nil "seed-~A/" prefix) root)))
    ;; A branch is cached under the ref it was resolved to, as after an installation.
    (setf (source-github-ref source) (subseq version (length "github-"))
          (source-version source) version)
    (write-test-lines (merge-pathnames "distinfo.txt" dist-path)
                      (format nil "name: ~A" name)
                      (format nil "version: ~A" version))
    (write-test-lines (merge-pathnames "releases.txt" dist-path)
                      "# project url size file-md5 content-sha1 prefix system-files"
                      (format nil "~A http://example.invalid/~A.tgz 1 md5 sha1 ~A ~A.asd"
                              name prefix prefix name))
    (write-test-lines (merge-pathnames "systems.txt" dist-path)
                      "# project system-file system-name dependencies"
                      (format nil "~A ~A ~A" name name name))
    (write-test-lines (merge-pathnames (format nil "software/~A/~A.asd" prefix name) dist-path)
                      (format nil "(defsystem ~S) ; ~A" name version))
    (save-to-cache source dist-path)
    source))

(defun locked-versions (lock)
  (loop for (name . args) in (uiop:read-file-forms lock)
        collect (cons name (getf args :version))))

#-win32
(deftest test-install-changed-github-ref-from-cache
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (old (cache-github-dist root "owner/mylib" "github-aaa1111" :ref "aaa1111"))
           (other (cache-github-dist root "owner/other" "github-ccc3333" :branch "main"))
           (qlfile (merge-pathnames "project/qlfile" root))
           (lock (merge-pathnames "project/qlfile.lock" root))
           (home (merge-pathnames "project/.qlot/" root)))
      (cache-github-dist root "owner/mylib" "github-bbb2222" :ref "bbb2222")
      (ensure-directories-exist lock)
      (qlot/utils/qlot:dump-qlfile-lock lock (list quicklisp old other))
      (call-with-offline-downloads
       nil
       (lambda ()
         (flet ((install (ref)
                  (write-test-lines qlfile
                                    "(:qlot \"2.0\")"
                                    "(:dists"
                                    "  (:dist \"quicklisp\" \"http://example.invalid/quicklisp.txt\"))"
                                    "(:overrides"
                                    (format nil "  (\"mylib\" :github \"owner/mylib\" :ref ~S)" ref)
                                    "  (\"other\" :github \"owner/other\" :branch \"main\"))")
                  (handler-case
                      (progn
                        (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                            :install-deps nil :concurrency 1)
                        t)
                    (error (e)
                      (princ e)
                      nil)))
                (installed (name)
                  (qlot/utils/ql:with-quicklisp-home home
                    (uiop:symbol-call :ql-dist :version
                                      (uiop:symbol-call :ql-dist :find-dist name))))
                (system-file (name)
                  (qlot/utils/ql:with-quicklisp-home home
                    (uiop:read-file-string
                     (uiop:symbol-call :ql-dist :installed-asdf-system-file
                                       (uiop:symbol-call :ql-dist :find-system name))))))
           (ok (install "aaa1111") "installs the locked ref")
           ;; The same ref again, then the change, then a repeat and the way back.
           (dolist (ref '("aaa1111" "bbb2222" "bbb2222" "aaa1111"))
             (testing (format nil "Install ref ~A" ref)
               (let ((version (format nil "github-~A" ref)))
                 (ok (install ref))
                 (ok (equal version (installed "mylib")))
                 (ok (search version (system-file "mylib")))
                 (ok (equal "github-ccc3333" (installed "other")))
                 (ok (equal `(("quicklisp" . "2000-01-01")
                              ("mylib" . ,version)
                              ("other" . "github-ccc3333"))
                            (locked-versions lock))))))))))))

#+(and sbcl (not win32))
(deftest test-initialize-removes-credential-folders
  (with-tmp-directory (tmp)
    (let ((root (merge-pathnames "cache/" tmp))
          (outside (merge-pathnames "outside/" tmp))
          (removed (list "releases/secret@host/dist/a"
                         "releases/user:secret@host/dist/a"))
          (kept (list "releases/host/repo@v1/a"
                      "metadata/http/secret@host/a"
                      "metadata/git/secret@host.txt")))
      (dolist (base '("metadata/git/" "sources/git/"
                      "metadata/ql-upstream/" "sources/ql-upstream/"))
        (dolist (name '("secret@host/repo/a" "project/secret@host/repo/a"
                        "project/secret@host:8443/repo/a"
                        "host.example/secret@other.example/repo/a"))
          (push (concatenate 'string base name) removed))
        (dolist (name '("user@host:org/repo/a" "project/user@host:org/repo/a"
                        "user@host:org]/repo/a"
                        "project/ssh:/user@host/repo/a" "ssh:/user@host.example/repo/a"
                        "host.example/repo@v1/a" "localhost/ref@v1/a"
                        "project/host.example/ref@v1/a"))
          (push (concatenate 'string base name) kept)))
      (dolist (name (append removed kept))
        (write-test-file root name "contents"))
      (write-test-file outside "secret@host/keep" "outside")
      (make-symlink outside (merge-pathnames "sources/git/linked-project" root))
      (make-symlink outside (merge-pathnames "releases/secret@host/link" root))
      (multiple-value-bind (enabled warnings) (initialize-aged-cache-at root)
        (ok enabled)
        (ok (= 1 (length warnings)))
        (ok (some (lambda (message) (search "18" message)) warnings))
        (ng (some (lambda (message) (search "secret" message)) warnings))
        (ng (some (lambda (message) (search (namestring root) message)) warnings)))
      (dolist (name removed)
        (ng (test-file-content root name)))
      (dolist (name kept)
        (ok (equal "contents" (test-file-content root name))))
      (ok (equal "outside" (test-file-content outside "secret@host/keep")))
      (ok (qlot/cache:symlink-p (merge-pathnames "sources/git/linked-project" root)))
      (ok (null (nth-value 1 (initialize-aged-cache-at root)))))))

#+(and sbcl (not win32))
(deftest test-initialize-credential-removal-failure
  (with-tmp-directory (root)
    (write-test-file root "releases/secret@host/a" "contents")
    (let ((original (fdefinition 'qlot/cache:delete-directory-tree))
          (locked nil))
      (with-stubbed-function (qlot/local-init/cache-core::acquire-lock
                              (lambda (stream mode)
                                (declare (ignore stream))
                                (setf locked (eq mode :exclusive))))
        (with-stubbed-function (qlot/local-init/cache-core::release-lock
                                (lambda (stream)
                                  (declare (ignore stream))
                                  (setf locked nil)))
          (with-stubbed-function (qlot/cache:delete-directory-tree
                                  (lambda (path)
                                    (cond
                                      ((search "secret@" (namestring path))
                                       (ok locked)
                                       (error 'file-error :pathname path))
                                      (t (funcall original path)))))
            (multiple-value-bind (enabled warnings) (initialize-aged-cache-at root)
              (ok enabled)
              (ok warnings)
              (ng (some (lambda (message) (search "secret" message)) warnings))))))
      (ok (equal "contents" (test-file-content root "releases/secret@host/a"))))))

#+(and sbcl (not win32))
(deftest test-install-after-credential-folder-removal
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (repository (ensure-directories-exist (merge-pathnames "repository/" root)))
           (dist (merge-pathnames "project/.qlot/dists/mylib/" root)))
      (write-test-lines (merge-pathnames "mylib.asd" repository) "(defsystem \"mylib\")")
      (git-output repository "init" "--quiet")
      (git-output repository "add" "mylib.asd")
      (git-output repository "commit" "--quiet" "-m" "init")
      (let ((line (format nil "git mylib file://~A :ref ~A"
                          (uiop:native-namestring repository)
                          (git-output repository "rev-parse" "HEAD"))))
        (call-with-offline-downloads
         nil
         (lambda ()
           (ok (search "mylib" (install-offline-project root "project" line quicklisp)))
           (let* ((prefix (caar (qlot/cache::parse-releases-txt dist)))
                  (link (merge-pathnames (format nil "software/~A/" prefix) dist))
                  (target (truename link))
                  (old (merge-pathnames "sources/git/mylib/secret@host/repo/" *cache-directory*)))
             (ok (qlot/cache:symlink-p link))
             (ensure-directories-exist (uiop:pathname-parent-directory-pathname old))
             (rename-file target old)
             (qlot/cache:delete-directory-tree link)
             (qlot/cache:create-symlink old link)
             (ok (test-file-content link "mylib.asd"))
             (initialize-aged-cache-at *cache-directory*)
             (ng (uiop:directory-exists-p old))
             (ng (test-file-content link "mylib.asd"))
             (ok (search "mylib" (install-offline-project root "project" line quicklisp)))
             (ok (test-file-content link "mylib.asd")))))))))

#+(and sbcl win32)
(deftest test-initialize-credential-folders-without-lock
  (with-tmp-directory (root)
    (write-test-file root "releases/secret@host/a" "contents")
    (multiple-value-bind (enabled warnings) (initialize-cache-at root)
      (ok enabled)
      (ok (= 1 (length warnings)))
      (ok (some (lambda (message) (search "1" message)) warnings))
      (ng (some (lambda (message) (search "secret" message)) warnings)))
    (ok (equal "contents" (test-file-content root "releases/secret@host/a")))))

#+(and sbcl (not win32))
(deftest test-install-restores-previously-installed-dist-release
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (source (make-source :dist "example" "http://example.invalid/example.txt"))
           (seed (merge-pathnames "seed-example/" root))
           (qlfile (merge-pathnames "project/qlfile" root))
           (home (merge-pathnames "project/.qlot/" root))
           (software (merge-pathnames "dists/example/software/" home))
           (old (merge-pathnames "releases/secret@host/example/" *cache-directory*))
           (installed '("mylib" "other")))
      (setf (source-version source) "2000-01-01")
      (write-test-lines (merge-pathnames "distinfo.txt" seed)
                        "name: example" "version: 2000-01-01"
                        "distinfo-subscription-url: http://example.invalid/example.txt"
                        "canonical-distinfo-url: http://example.invalid/example.txt"
                        "release-index-url: http://example.invalid/releases.txt"
                        "system-index-url: http://example.invalid/systems.txt")
      (write-test-lines (merge-pathnames "releases.txt" seed)
                        "#"
                        "mylib http://example.invalid/mylib.tgz 1 md5 sha1 mylib mylib.asd"
                        "other http://example.invalid/other.tgz 1 md5 sha1 other other.asd"
                        "unused http://example.invalid/unused.tgz 1 md5 sha1 unused unused.asd")
      (write-test-lines (merge-pathnames "systems.txt" seed)
                        "#" "mylib mylib mylib" "other other other" "unused unused unused")
      (save-to-cache source seed)
      (dolist (name installed)
        (let ((clean (qlot/cache:release-cache-path "example.invalid/example" name "md5")))
          (write-test-file clean (format nil "~A/~A.asd" name name)
                           (format nil "(defsystem ~S)" name))))
      (write-test-lines qlfile "dist quicklisp http://example.invalid/quicklisp.txt"
                        "dist example http://example.invalid/example.txt")
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "project/qlfile.lock" root)
                                        (list quicklisp source))
      (call-with-offline-downloads
       nil
       (lambda ()
         (flet ((install ()
                  (qlot/install:install-qlfile qlfile :quicklisp-home home
                                                      :install-deps nil :concurrency 1)))
           (install)
           (qlot/utils/ql:with-quicklisp-home home
             (qlot/install:with-release-cache
               (dolist (name installed)
                 (uiop:symbol-call :ql-dist :ensure-installed
                                   (uiop:symbol-call :ql-dist :find-system name)))))
           (dolist (name installed)
             (let ((link (merge-pathnames (format nil "~A/" name) software))
                   (legacy (merge-pathnames (format nil "~A/md5/~A/" name name) old))
                   (asd (format nil "~A.asd" name)))
               (write-test-file legacy asd (format nil "(defsystem ~S)" name))
               (qlot/cache:delete-directory-tree link)
               (qlot/cache:create-symlink legacy link)
               (ok (test-file-content link asd))))
           (initialize-aged-cache-at *cache-directory*)
           (ng (uiop:directory-exists-p old))
           (dolist (name installed)
             (ng (test-file-content software (format nil "~A/~A.asd" name name))))
           (install)
           (qlot/utils/ql:with-quicklisp-home home
             (dolist (name installed)
               (ok (test-file-content software (format nil "~A/~A.asd" name name)))
               (ok (uiop:symbol-call :ql-dist :installedp
                                     (uiop:symbol-call :ql-dist :find-system name))))
             (ng (uiop:symbol-call :ql-dist :installedp
                                   (uiop:symbol-call :ql-dist :find-system "unused"))))))))))

#+(and sbcl (not win32))
(deftest test-initialize-credential-folders-under-existing-shared-lock
  (with-tmp-directory (root)
    (let ((*cache-directory* root))
      (write-test-file root "releases/secret@host/a" "contents")
      (qlot/cache:with-cache-lock (:shared)
        (multiple-value-bind (enabled warnings) (initialize-aged-cache-at root)
          (ok enabled)
          (ok warnings)
          (ok (equal "contents" (test-file-content root "releases/secret@host/a")))))
      (initialize-aged-cache-at root)
      (ng (test-file-content root "releases/secret@host/a")))))

#+(and sbcl (not win32))
(deftest test-initialize-keeps-credential-folders-outside-cache
  (with-tmp-directory (tmp)
    (let ((root (ensure-directories-exist (merge-pathnames "cache/" tmp)))
          (outside (merge-pathnames "outside/" tmp)))
      (write-test-file outside "git/secret@host/a" "outside")
      (write-test-file outside "keep.staging/a" "outside")
      (make-symlink outside (merge-pathnames "metadata" root))
      (ensure-directories-exist (merge-pathnames "sources/" root))
      (make-symlink (merge-pathnames "git/" outside) (merge-pathnames "sources/git" root))
      (ok (initialize-aged-cache-at root))
      (ok (equal "outside" (test-file-content outside "git/secret@host/a")))
      (ok (equal "outside" (test-file-content outside "keep.staging/a"))))))

#+(and sbcl (not win32))
(deftest test-initialize-credential-folders-under-existing-exclusive-lock
  (with-tmp-directory (root)
    (let ((*cache-directory* root))
      (write-test-file root "releases/secret@host/a" "contents")
      (qlot/cache:with-cache-lock (:exclusive)
        (ok (initialize-aged-cache-at root))
        (ng (test-file-content root "releases/secret@host/a"))))))

#+(and sbcl (not win32))
(deftest test-initialize-credential-folders-when-lock-is-a-no-op
  (with-tmp-directory (root)
    (write-test-file root "releases/secret@host/a" "contents")
    (with-stubbed-function (qlot/local-init/cache-core::acquire-lock (constantly nil))
      (with-stubbed-function (qlot/local-init/cache-core::release-lock (constantly nil))
        (multiple-value-bind (enabled warnings) (initialize-aged-cache-at root)
          (ok enabled)
          (ok (= 1 (length warnings)))
          (ok (some (lambda (message) (search "1" message)) warnings)))))
    (ok (equal "contents" (test-file-content root "releases/secret@host/a")))))

#+(and sbcl (not win32))
(defun age-credential-test-tree (root)
  (uiop:run-program (list "find" (namestring root) "-exec"
                          "touch" "-h" "-t" "200001010000" "{}" "+")))

#+(and sbcl (not win32))
(deftest test-old-cache-folder-removal-in-place
  (with-tmp-directory (root)
    (let ((run-program (symbol-function 'uiop:run-program))
          (commands '())
          (path "releases/synthetic-credential@host/sub/a")
          (link (merge-pathnames "releases/synthetic-credential@link" root))
          (recent-link (merge-pathnames "releases/synthetic-credential@recent-link" root))
          (target (merge-pathnames "outside/" root)))
      (write-test-file root path "contents")
      (write-test-file root "metadata-v2/synthetic-credential.staging/a" "contents")
      (ensure-directories-exist target)
      (make-symlink target link)
      (age-credential-test-tree root)
      (write-test-file target "recent" "outside")
      (make-symlink target recent-link)
      (with-stubbed-function (uiop:run-program
                              (lambda (command &rest args)
                                (push command commands)
                                (apply run-program command args)))
        (ng (qlot/cache::credential-folder-recent-p (uiop:ensure-directory-pathname link)))
        (ok (qlot/cache::credential-folder-recent-p (uiop:ensure-directory-pathname recent-link)))
        (ok (qlot/cache::remove-credential-folder (uiop:ensure-directory-pathname link)))
        (ok (initialize-cache-at root)))
      (ng (qlot/cache:symlink-p link))
      (ok (equal "outside" (test-file-content target "recent")))
      (ng (test-file-content root path))
      (ng (test-file-content root "metadata-v2/synthetic-credential.staging/a"))
      (dolist (command commands)
        (ng (search "synthetic-credential" (format nil "~A" command)))))))

#+(and sbcl (not win32))
(deftest test-initialize-defers-recent-credential-folders
  (with-tmp-directory (root)
    (dolist (name '("folder" "file" "directory" "link" "old"))
      (write-test-file root (format nil "releases/secret@~A/sub/a" name) "contents"))
    (make-symlink (merge-pathnames "missing/" root)
                  (merge-pathnames "releases/secret@link/sub/dangling" root))
    (age-credential-test-tree root)
    (uiop:run-program (list "touch" "-h"
                            (namestring (merge-pathnames "releases/secret@link/sub/dangling" root))))
    (dolist (path '("releases/secret@folder/"
                    "releases/secret@file/sub/a"
                    "releases/secret@directory/sub/"))
      (uiop:run-program (list "touch" (namestring (merge-pathnames path root)))))
    (multiple-value-bind (enabled warnings) (initialize-cache-at root)
      (ok enabled)
      (ok (= 2 (length warnings)))
      (ng (some (lambda (message) (search "secret@" message)) warnings)))
    (ng (test-file-content root "releases/secret@old/sub/a"))
    (dolist (name '("folder" "file" "directory" "link"))
      (ok (test-file-content root (format nil "releases/secret@~A/sub/a" name))))
    (age-credential-test-tree root)
    (initialize-cache-at root)
    (ng (uiop:subdirectories (merge-pathnames "releases/" root)))
    (ok (null (nth-value 1 (initialize-cache-at root))))))

#+(and sbcl (not win32))
(defun initialize-aged-cache-at (root)
  (age-credential-test-tree root)
  (initialize-cache-at root))

#+(and sbcl (not win32))
(deftest test-await-install-shutdown-with-bt2-threads
  (let* ((qlot/utils/cli:*install-workers-alive-predicate* nil)
         (release (bt2:make-semaphore))
         (worker (bt2:make-thread (lambda () (bt2:wait-on-semaphore release)))))
    (unwind-protect
         (progn
           (qlot/progress::await-install-shutdown (list (bt2:current-thread) worker))
           (ok (funcall qlot/utils/cli:*install-workers-alive-predicate*)))
      (bt2:signal-semaphore release)
      (bt2:join-thread worker))
    (ng (funcall qlot/utils/cli:*install-workers-alive-predicate*))))

#+(and sbcl (not win32))
(defparameter *install-subprocess-source-registry*
  `(:source-registry
    ,@(remove-duplicates
       (loop for name in (asdf:registered-systems)
             for system = (asdf:registered-system (asdf:primary-system-name name))
             for directory = (and system (asdf:system-source-directory system))
             when (and directory (uiop:directory-exists-p directory))
               collect (list :directory (namestring directory)))
       :test #'equal)
    :ignore-inherited-configuration))

#+(and sbcl (not win32))
(defun run-install-subprocess (root directory forms timeout)
  (let ((script (merge-pathnames "install.lisp" root))
        (stdout (merge-pathnames "install.out" root))
        (stderr (merge-pathnames "install.err" root)))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (format out "(require :asdf)~%")
      (format out "(asdf:initialize-source-registry '~S)~%"
              *install-subprocess-source-registry*)
      (format out "(asdf:load-system :qlot/cli)~%(asdf:load-system :qlot/progress)~%")
      (dolist (form forms)
        (let ((*package* (find-package :qlot-tests/cache)))
          (write form :stream out :readably t)
          (terpri out))))
    (let ((process (uiop:launch-program
                    (if (find-package "ROSWELL")
                        (list "ros" "run" "--" "--noinform" "--non-interactive" "--load" (namestring script))
                        (list (namestring sb-ext:*runtime-pathname*) "--noinform" "--script" (namestring script)))
                    :directory directory :output stdout :error-output stderr)))
      (unwind-protect
           (let ((status (handler-case (sb-ext:with-timeout timeout (uiop:wait-process process))
                           (sb-ext:timeout () :timeout))))
             (values status (uiop:read-file-string stdout) (uiop:read-file-string stderr)))
        (when (uiop:process-alive-p process)
          (uiop:terminate-process process :urgent t)
          (uiop:wait-process process))))))

#+(and sbcl (not win32))
(deftest test-cli-exits-with-uninterruptible-install-worker
  (with-tmp-directory (root)
    (let ((cleanup (merge-pathnames "cleanup" root))
          (failure (merge-pathnames "failure" root))
          (queued-after-failure (merge-pathnames "queued-after-failure" root)))
      (multiple-value-bind (status stdout stderr)
          (run-install-subprocess
           root root
           `((setf (symbol-function 'qlot/cli::%qlot-command)
                   (lambda (&rest args)
                     (declare (ignore args))
                     (let ((started (sb-thread:make-semaphore)))
                       (unwind-protect
                            (qlot/progress:run-in-parallel
                             (lambda (job)
                               (ecase job
                                 (:held (sb-sys:without-interrupts
                                          (sb-thread:signal-semaphore started)
                                          (sleep 120)))
                                 (:fail (sb-thread:wait-on-semaphore started)
                                        (with-open-file (out ,failure :direction :output)
                                          (write-line "failed" out))
                                        (error "Install failed"))
                                 (:queued (when (probe-file ,failure)
                                            (with-open-file (out ,queued-after-failure
                                                                 :direction :output
                                                                 :if-exists :append
                                                                 :if-does-not-exist :create)
                                              (write-line "started" out))))))
                             '(:held :queued :fail :queued) :concurrency 2)
                         (with-open-file (out ,cleanup :direction :output)
                           (write-line "cleaned" out))))))
             (qlot/cli:qlot-command "install"))
           15)
        (ok (equal status 255) (format nil "~A~%~A" stdout stderr))
        (ok (probe-file cleanup))
        (ok (probe-file failure))
        (ok (not (probe-file queued-after-failure)))))))

#+(and sbcl (not win32))
(defun serve-install-request (listener response)
  (usocket:with-connected-socket (socket (usocket:socket-accept listener :element-type '(unsigned-byte 8)))
    (let ((stream (usocket:socket-stream socket)))
      (loop with end = '(13 10 13 10)
            for byte = (read-byte stream nil nil)
            until (null byte)
            do (setf end (cond ((eql byte (first end)) (rest end))
                               ((eql byte 13) '(10 13 10))
                               (t '(13 10 13 10))))
            until (null end))
      (funcall response stream))))

#+(and sbcl (not win32))
(defun send-install-response (stream archive)
  (let* ((size (if archive (with-open-file (in archive :element-type '(unsigned-byte 8))
                             (file-length in)) 0))
         (header (with-output-to-string (out)
                   (dolist (line (list (if archive "HTTP/1.1 200 OK" "HTTP/1.1 404 Not Found")
                                       (format nil "Content-Length: ~D" size) "Connection: close" ""))
                     (format out "~A~C~C" line #\Return #\Newline)))))
    (write-sequence (map '(vector (unsigned-byte 8)) #'char-code header) stream)
    (when archive
      (with-open-file (in archive :element-type '(unsigned-byte 8))
        (uiop:copy-stream-to-stream in stream :element-type '(unsigned-byte 8))))
    (finish-output stream)))

#+(and sbcl (not win32))
(defun invoke-install-cli (root project cache &optional setup-forms)
  (multiple-value-bind (status stdout stderr)
      (run-install-subprocess
       root project
       `((asdf:load-system :qlot/install)
         (setf (uiop:getenv "TMPDIR") ,(namestring (merge-pathnames "tmp/" root))
               (uiop:getenv "no_proxy") "127.0.0.1")
         (uiop:setup-temporary-directory)
         ,@setup-forms
         (qlot/cli:qlot-command "install" "--no-deps" "--jobs" "2" "--cache" ,(namestring cache)))
       30)
    (values status (format nil "~A~%~A" stdout stderr))))

#+(and sbcl (not win32))
(defun make-retry-archives (root)
  (loop for name in '("held" "failed")
        for archive = (merge-pathnames (format nil "~A.tgz" name) root)
        do (write-test-lines (merge-pathnames (format nil "archive/~A/~A.asd" name name) root)
                             (format nil "(defsystem ~S)" name))
           (write-test-lines (merge-pathnames (format nil "archive/~A/payload.txt" name) root) "complete")
           (uiop:run-program (list "tar" "czf" (namestring archive) "-C"
                                   (namestring (merge-pathnames "archive/" root)) name))
        collect archive))

#+(and sbcl (not win32))
(deftest test-cli-failed-local-download-retry
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (project (merge-pathnames "project/" root))
           (tmp (merge-pathnames "tmp/" root))
           (listeners (loop repeat 2 collect (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
           (started (sb-thread:make-semaphore))
           (release (sb-thread:make-semaphore))
           (threads nil)
           (archives (make-retry-archives root)))
      (ensure-directories-exist tmp)
      (apply #'write-test-lines (merge-pathnames "qlfile" project)
             "dist quicklisp http://example.invalid/quicklisp.txt"
             (loop for name in '("held" "failed") for listener in listeners
                   collect (format nil "http ~A http://127.0.0.1:~D/~A.tgz" name
                                   (usocket:get-local-port listener) name)))
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "qlfile.lock" project) (list quicklisp))
      (unwind-protect
           (progn
             (push (bt2:make-thread (lambda ()
                                     (serve-install-request (first listeners)
                                      (lambda (stream)
                                        (declare (ignore stream))
                                        (sb-thread:signal-semaphore started)
                                        (sb-thread:wait-on-semaphore release))))) threads)
             (push (bt2:make-thread (lambda ()
                                     (serve-install-request (second listeners)
                                      (lambda (stream)
                                        (sb-thread:wait-on-semaphore started)
                                        (send-install-response stream nil))))) threads)
             (multiple-value-bind (status output) (invoke-install-cli root project *cache-directory*)
               (ok (equal 255 status) output))
             (ok (null (uiop:subdirectories tmp)))
             (sb-thread:signal-semaphore release)
             (dolist (thread threads)
               (sb-ext:with-timeout 5 (bt2:join-thread thread)))
             (setf threads nil)
             (loop for listener in listeners for archive in archives
                   do (let ((listener listener) (archive archive))
                        (push (bt2:make-thread (lambda ()
                                                (serve-install-request listener
                                                  (lambda (stream) (send-install-response stream archive))))) threads)))
             (multiple-value-bind (status output) (invoke-install-cli root project *cache-directory*)
               (ok (eql 0 status) output))
             (dolist (name '("held" "failed"))
               (let ((software (merge-pathnames (format nil ".qlot/dists/~A/software/" name) project)))
                 (ok (some (lambda (dir)
                             (probe-file (merge-pathnames (format nil "~A.asd" name) dir)))
                           (uiop:subdirectories software))))))
        (sb-thread:signal-semaphore release)
        (dolist (listener listeners) (usocket:socket-close listener))
        (dolist (thread threads)
          (when (bt2:thread-alive-p thread) (bt2:destroy-thread thread)))))))

#+(and sbcl (not win32))
(deftest test-aborted-release-cache-save-is-a-miss
  (with-tmp-directory (root)
    (let* ((cache (merge-pathnames "cache/" root))
           (software (merge-pathnames "software/" root))
           (asd (merge-pathnames "lib-1/lib.asd" software)))
      (write-test-lines asd "(defsystem \"lib\")")
      (multiple-value-bind (status stdout stderr)
          (run-install-subprocess
           root root
           `((asdf:load-system :qlot/local-init/cache-core)
             (setf (symbol-function 'qlot/local-init/cache-core::stage-directory)
                   (lambda (from to)
                     (declare (ignore from))
                     (with-open-file (out (ensure-directories-exist (merge-pathnames "partial" to))
                                          :direction :output)
                       (write-line "partial" out))
                     (sb-ext:exit :abort t :code 255)))
             (qlot/local-init/cache-core::save-release-to-cache ,cache t "local/dist" "lib" "md5" ,software "lib-1"))
           15)
        (ok (equal status 255) (format nil "~A~%~A" stdout stderr)))
      (ok (probe-file
           (merge-pathnames "lib-1/partial"
                            (staging-path
                             (qlot/local-init/cache-core::release-cache-path cache "local/dist" "lib" "md5")))))
      (ng (qlot/local-init/cache-core::release-cache-exists-p cache t "local/dist" "lib" "md5"))
      (qlot/local-init/cache-core::save-release-to-cache cache t "local/dist" "lib" "md5" software "lib-1")
      (ok (qlot/local-init/cache-core::release-cache-exists-p cache t "local/dist" "lib" "md5"))
      (ok (probe-file asd)))))

#+(and sbcl (not win32))
(deftest test-cli-repairs-partly-unpacked-release
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (project (merge-pathnames "project/" root))
           (tmp (merge-pathnames "tmp/" root))
           (archives (make-retry-archives root)))
      (ensure-directories-exist tmp)
      (write-test-lines (merge-pathnames "qlfile" project)
                        "dist quicklisp http://example.invalid/quicklisp.txt"
                        "http held http://127.0.0.1/held.tgz"
                        "http failed http://127.0.0.1/failed.tgz")
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "qlfile.lock" project) (list quicklisp))
      (multiple-value-bind (status output)
          (invoke-install-cli
           root project *cache-directory*
           `((let ((started (sb-thread:make-semaphore))
                   (install-releases (symbol-function 'qlot/install::install-all-releases)))
               (setf (symbol-function 'qlot/http:fetch)
                     (lambda (url target &rest args)
                       (declare (ignore args))
                       (cond ((search "/held.tgz" url) (uiop:copy-file ,(first archives) target))
                             ((search "/failed.tgz" url)
                              (sb-thread:wait-on-semaphore started)
                              (error "Download failed"))
                             (t (error "Unexpected download ~A" url)))))
               (setf (symbol-function 'qlot/install::install-all-releases)
                     (lambda (source)
                       (cond
                         ((string= "held" (qlot/source/base:source-project-name source))
                          (let* ((dist (uiop:symbol-call :ql-dist :find-dist "held"))
                                 (release (first (uiop:symbol-call :ql-dist :provided-releases dist)))
                                 (base (uiop:symbol-call :ql-dist :base-directory release)))
                            (with-open-file (out (ensure-directories-exist (merge-pathnames "held.asd" base))
                                                 :direction :output)
                              (write-line "(defsystem \"held\")" out))
                            (let ((worker-tmp (qlot/utils/tmp:tmp-directory)))
                              (unwind-protect
                                   (progn
                                     (with-open-file (out (merge-pathnames "partial" worker-tmp) :direction :output)
                                       (write-line "partial" out))
                                     (sb-sys:without-interrupts
                                       (sb-thread:signal-semaphore started)
                                       (sleep 120)))
                                (qlot/utils/tmp:delete-tmp-directory worker-tmp)))))
                         (t (funcall install-releases source))))))))
        (ok (equal 255 status) output))
      (ok (null (uiop:subdirectories tmp)))
      (let ((software (merge-pathnames ".qlot/dists/held/software/" project)))
        (ok (some (lambda (dir) (probe-file (merge-pathnames "held.asd" dir)))
                  (uiop:subdirectories software)))
        (ng (some (lambda (dir) (probe-file (merge-pathnames "payload.txt" dir)))
                  (uiop:subdirectories software))))
      (multiple-value-bind (status output)
          (invoke-install-cli
           root project *cache-directory*
           `((setf (symbol-function 'qlot/http:fetch)
                   (lambda (url target &rest args)
                     (declare (ignore args))
                     (uiop:copy-file
                      (cond ((search "/held.tgz" url) ,(first archives))
                            ((search "/failed.tgz" url) ,(second archives))
                            (t (error "Unexpected download ~A" url)))
                      target)))))
        (ok (eql 0 status) output))
      (dolist (name '("held" "failed"))
        (let ((software (merge-pathnames (format nil ".qlot/dists/~A/software/" name) project)))
          (ok (some (lambda (dir) (probe-file (merge-pathnames "payload.txt" dir)))
                    (uiop:subdirectories software))))))))

#+(and sbcl (not win32))
(deftest test-leftover-staging-must-be-removed-before-saving
  (with-git-dist (source dist-path)
    (let ((staging (staging-path (cache-sources-path source)))
           (delete-tree (symbol-function 'qlot/cache:delete-directory-tree)))
      (write-test-lines (merge-pathnames "stale/partial" staging) "partial")
      (with-stubbed-function (qlot/cache:delete-directory-tree
                              (lambda (path)
                                (if (equal path staging)
                                    (error 'file-error :pathname path)
                                    (funcall delete-tree path))))
        (ok (save-and-collect-warnings source dist-path))
        (ng (cache-exists-p source))
        (ok (project-has-library-p dist-path))))))

#+(and sbcl (not win32))
(deftest test-cli-preserves-release-after-failed-download
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (project (merge-pathnames "project/" root))
           (qlfile (merge-pathnames "qlfile" project))
           (archive (first (make-retry-archives root)))
           (dist-line "dist quicklisp http://example.invalid/quicklisp.txt")
           (old-line "http held http://127.0.0.1/held.tgz")
           (software (merge-pathnames ".qlot/dists/held/software/" project)))
      (ensure-directories-exist (merge-pathnames "tmp/" root))
      (write-test-lines qlfile dist-line)
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "qlfile.lock" project) (list quicklisp))
      (labels ((install (archive)
                 (invoke-install-cli
                  root project *cache-directory*
                  `((setf (uiop:getenv "QLOT_NO_CACHE") "1")
                    (setf (symbol-function 'qlot/http:fetch)
                          (lambda (url target &rest args)
                            (declare (ignore args))
                            (cond ((and ,archive (search "/held.tgz" url))
                                   (uiop:copy-file ,archive target))
                                  (t (error "Download unavailable: ~A" url))))))))
               (present-p ()
                 (some (lambda (dir) (probe-file (merge-pathnames "payload.txt" dir)))
                       (uiop:subdirectories software))))
        (multiple-value-bind (status output) (invoke-install-cli root project *cache-directory*)
          (ok (eql 0 status) output))
        (write-test-lines qlfile dist-line old-line)
        (multiple-value-bind (status output) (install archive)
          (ok (eql 0 status) output))
        (ok (present-p))
        (write-test-lines qlfile dist-line "http held http://127.0.0.1/unavailable.tgz")
        (multiple-value-bind (status output) (install nil)
          (ok (eql 255 status) output))
        (ok (present-p))
        (write-test-lines qlfile dist-line old-line)
        (multiple-value-bind (status output) (install nil)
          (ok (eql 0 status) output))
        (ok (present-p))))))

(deftest test-dist-cache-url-identity
  (with-tmp-directory (root)
    (let ((*cache-directory* (merge-pathnames "cache/" root))
          (*cache-enabled* t)
          (dist (merge-pathnames "dist/" root)))
      (write-cache-test-metadata dist)
      (flet ((source (url)
               (let ((source (make-source :dist "quicklisp" url)))
                 (setf (source-version source) "2024-01-01"
                       (qlot/source/dist:source-distribution source) url)
                 source)))
        (let ((a (source "http://a.example.invalid/quicklisp.txt"))
              (b (source "http://another.example.invalid/distributions/quicklisp.txt"))
              (https (source "https://a.example.invalid/quicklisp.txt"))
              (credentialed (source "http://user:token@a.example.invalid/quicklisp.txt")))
          (let ((key (cache-key a)))
            (ok (equal '("quicklisp" "2024-01-01") (cddr key)))
            (ok (plusp (length (second key))))
            (dolist (other (list b https))
              (ok (= (length (second key)) (length (second (cache-key other))))))
            (ok (equal key (cache-key credentialed))))
          (save-to-cache a dist)
          (ok (cache-exists-p a))
          (ng (cache-exists-p b))
          (ng (cache-exists-p https)))))))

(deftest test-dist-cache-key-ignores-string-type
  (flet ((key (type)
           (let ((source (make-source :dist "example"
                                      (coerce "https://example.invalid/example.txt" type))))
             (setf (source-version source) "2024-01-01")
             (cache-key source))))
    (let ((base-key (key 'simple-base-string)))
      (ok base-key)
      (ok (equal base-key (key '(simple-array character (*))))))))

(deftest test-ql-dist-cache-url-identity
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root)))
      (flet ((source (distribution distinfo)
               (let ((source (make-source :ql-dist "example" "mylib")))
                 (setf (source-version source) "ql-dist-2024-01-01"
                       (qlot/source/dist:source-distribution source) distribution
                       (qlot/source/dist:source-distinfo-url source) distinfo)
                 source)))
        (let ((a (source "https://a.example.invalid/dist.txt" "https://a.example.invalid/info.txt"))
              (b (source "https://b.example.invalid/dist.txt" "https://a.example.invalid/info.txt"))
              (c (source "https://a.example.invalid/dist.txt" "https://b.example.invalid/info.txt")))
          (loop for source in (list a b c)
                for project in '("a" "b" "c")
                for dist = (merge-pathnames (format nil "seed-~A/" project) root)
                do (ng (cache-exists-p source))
                   (write-test-lines (merge-pathnames "distinfo.txt" dist)
                                     "name: mylib" "version: ql-dist-2024-01-01")
                   (write-test-lines (merge-pathnames "releases.txt" dist)
                                     "# project url size file-md5 content-sha1 prefix system-files"
                                     "mylib http://example.invalid/mylib.tgz 1 md5 sha1 mylib-abc123 mylib.asd")
                   (write-test-lines (merge-pathnames "systems.txt" dist)
                                     "# project system-file system-name dependencies"
                                     "mylib mylib mylib")
                   (write-test-file dist "software/mylib-abc123/mylib.asd" project)
                   (save-to-cache source dist)
                   (qlot/utils/qlot:dump-qlfile-lock
                    (ensure-directories-exist (merge-pathnames (format nil "~A/qlfile.lock" project) root))
                    (list quicklisp source))
                   (call-with-offline-downloads
                    nil
                    (lambda ()
                      (ok (equal project (install-offline-project root project
                                                                   "ql-dist example mylib" quicklisp)))))))))))

(deftest test-old-cache-directories
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (source (make-source :dist "example" "https://example.invalid/example.txt"))
           (git-source (make-source :git "mylib" "https://example.invalid/user/mylib.git" :ref "abc123"))
           (old-metadata (merge-pathnames "metadata/dist/example/2024-01-01/" *cache-directory*))
           (old-git-metadata (merge-pathnames "metadata/git/mylib/example.invalid/user/mylib/abc123/" *cache-directory*))
           (old-source (merge-pathnames "sources/git/mylib/example.invalid/user/mylib/abc123/" *cache-directory*))
           (old-release (merge-pathnames "releases/example.invalid/example/mylib/md5/" *cache-directory*))
           (dist (merge-pathnames "dist/" root))
           (qlfile (merge-pathnames "project/qlfile" root))
           (home (merge-pathnames "project/.qlot/" root)))
      (setf (source-version source) "2024-01-01")
      (loop for directory in (list old-metadata dist)
            do (write-test-lines (merge-pathnames "distinfo.txt" directory)
                                 "name: example" "version: 2024-01-01"
                                 "distinfo-subscription-url: https://example.invalid/example.txt"
                                 "release-index-url: https://example.invalid/releases.txt"
                                 "system-index-url: https://example.invalid/systems.txt")
               (write-test-lines (merge-pathnames "releases.txt" directory) "#"))
      (write-test-file old-metadata "systems.txt" "# old systems")
      (write-test-file dist "systems.txt" "# new systems")
      (write-cache-test-metadata old-git-metadata)
      (write-test-file old-source "mylib-abc123/mylib.asd" "old source")
      (write-test-file old-release "mylib/mylib.asd" "old release")
      (write-test-file *cache-directory* "notes.txt" "notes")
      (write-test-file *cache-directory* "VERSION" "1")
      (initialize-cache *cache-directory*)
      (ng (cache-exists-p source))
      (ng (cache-exists-p git-source))
      (ng (qlot/cache:release-cache-exists-p "example.invalid/example" "mylib" "md5"))
      (save-to-cache source dist)
      (ok (cache-exists-p source))
      (write-test-lines qlfile "dist quicklisp http://example.invalid/quicklisp.txt"
                        "dist example https://example.invalid/example.txt")
      (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "project/qlfile.lock" root)
                                        (list (cache-empty-quicklisp-dist root) source))
      (call-with-offline-downloads
       nil
       (lambda ()
         (qlot/install:install-qlfile qlfile :quicklisp-home home :install-deps nil :concurrency 1)))
      (ok (equal "# new systems" (test-file-content home "dists/example/systems.txt")))
      (ok (equal "# old systems" (test-file-content old-metadata "systems.txt")))
      (ok (equal "old source" (test-file-content old-source "mylib-abc123/mylib.asd")))
      (ok (equal "old release" (test-file-content old-release "mylib/mylib.asd")))
      (let ((new-metadata (cache-metadata-path source))
            (new-source (cache-sources-path git-source))
            (new-release (qlot/cache:release-cache-path "example.invalid/example" "mylib" "md5")))
        (write-test-file new-source "mylib/mylib.asd" "new source")
        (write-test-file new-release "mylib/mylib.asd" "new release")
        (qlot/cache:clear-cache)
        (dolist (path (list old-metadata old-git-metadata old-source old-release
                            new-metadata new-source new-release))
          (ng (uiop:directory-exists-p path))))
      (ok (equal "notes" (test-file-content *cache-directory* "notes.txt")))
      (ok (equal "1" (test-file-content *cache-directory* "VERSION"))))))

#+(and sbcl (not win32))
(deftest test-locked-dist-install-cache-url
  (with-tmp-directory (root)
    (let ((*cache-directory* (merge-pathnames "cache/" root))
          (*cache-enabled* t)
          (scheme-functions (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
      (labels ((content (url)
                 (let ((host (cond ((search "a.example.invalid" url) "a.example.invalid")
                                   ((search "b.example.invalid" url) "b.example.invalid")
                                   (t (error "Unexpected download: ~A" url)))))
                   (cond ((uiop:string-suffix-p url "systems.txt") (format nil "# ~A~%" host))
                         ((uiop:string-suffix-p url "releases.txt") (format nil "#~%"))
                         (t (format nil "name: quicklisp~%version: 2024-01-01~%distinfo-subscription-url: http://~A/quicklisp.txt~%canonical-distinfo-url: http://~A/quicklisp/2024-01-01/distinfo.txt~%release-index-url: http://~A/releases.txt~%system-index-url: http://~A/systems.txt~%" host host host host)))))
               (fetch (url file &rest args)
                 (declare (ignore args))
                 (write-test-file (uiop:pathname-directory-pathname file) (file-namestring file) (content url))
                 (values (make-instance (uiop:find-symbol* :header :ql-http) :status 200) (probe-file file)))
               (install (name &key locked first-install)
                 (let* ((project (merge-pathnames (format nil "~A/" name) root))
                        (qlfile (merge-pathnames "qlfile" project))
                        (home (merge-pathnames ".qlot/" project)))
                   (unless locked
                     (let* ((url (format nil "http://~A.example.invalid/quicklisp.txt" name))
                            (source (make-source :dist "quicklisp" url)))
                       (setf (source-version source) "2024-01-01")
                       (write-test-lines qlfile (format nil "dist quicklisp ~A" url))
                       (unless first-install
                         (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "qlfile.lock" project) (list source)))))
                   (qlot/install:install-qlfile qlfile :quicklisp-home home :install-deps nil :concurrency 1)
                   (ok (equal (format nil "# ~A.example.invalid~%" name)
                              (test-file-content home "dists/quicklisp/systems.txt")))
                   (qlot/cache:delete-directory-tree home))))
        (with-stubbed-function (qlot/http:get (lambda (url &rest args)
                                               (declare (ignore args))
                                               (make-string-input-stream (content url))))
          (with-stubbed-function (qlot/http:fetch #'fetch)
            (progv (list scheme-functions) (list (list (cons "http" #'fetch)))
              (install "a" :first-install t)
              (install "b"))))
        (call-with-offline-downloads
         nil
         (lambda ()
           (install "a" :locked t)
           (install "b" :locked t)))))))

(deftest test-dist-cache-components
  (with-tmp-directory (root)
    (let ((*cache-directory* (merge-pathnames "cache/" root))
          (*cache-enabled* t)
          (dist (merge-pathnames "dist/" root)))
      (write-cache-test-metadata dist)
      (dolist (component '("" "." ".." "a/b" "a\\b" "a.staging"))
        (dolist (pair (list (list component "1") (list "example" component)))
          (let ((source (make-source :dist "https://example.invalid/dist.txt")))
            (setf (qlot/source/base:source-project-name source) (first pair)
                  (source-version source) (second pair))
            (ng (cache-metadata-path source))
            (ng (cache-sources-path source))
            (save-to-cache source dist)
            (ng (cache-exists-p source))
            (ng (restore-from-cache source (merge-pathnames "restored/" root))))))
      (ng (uiop:directory-exists-p *cache-directory*)))))

(deftest test-distinfo-lock-cache-key
  (with-tmp-directory (root)
    (let ((*cache-directory* (merge-pathnames "cache/" root))
          (*cache-enabled* t)
          (dist (merge-pathnames "dist/" root))
          (lock (merge-pathnames "qlfile.lock" root)))
      (write-cache-test-metadata dist)
      (dolist (source (list (make-source :dist "example" "https://example.invalid/dist.txt")
                           (make-source :ql "mylib")
                           (make-source :ultralisp "mylib")))
        (setf (source-version source) "2024-01-01")
        (let ((key (cache-key source))
              (entry (qlot/source/base:freeze-source source))
              (url-a "https://example.invalid/a.txt")
              (url-b "https://example.invalid/b.txt"))
          (setf (qlot/source/dist:source-distinfo-url source) "https://example.invalid/resolved.txt")
          (ok (equal key (cache-key source)))
          (ok (equal entry (qlot/source/base:freeze-source source)))
          (flet ((locked-source (url initarg-p)
                   (let ((entry (copy-tree entry)))
                     (if initarg-p
                         (setf (getf (cdr entry) :initargs)
                               (list* :distinfo url (getf (cdr entry) :initargs)))
                         (setf (getf (cdr entry) :distinfo) url))
                     (uiop:with-output-file (out lock :if-exists :supersede)
                       (write entry :stream out))
                     (let ((locked (first (qlot/parser:parse-qlfile-lock lock))))
                       (qlot/source/base:defrost-source locked)
                       (ok (equal url (qlot/source/dist:source-distinfo-url locked)))
                       locked))))
            (let ((a (locked-source url-a nil))
                  (same (locked-source url-a t))
                  (b (locked-source url-b nil)))
              (save-to-cache a dist)
              (ok (cache-exists-p a))
              (ok (cache-exists-p same))
              (ng (cache-exists-p source))
              (ng (cache-exists-p b)))))))))

#+(and sbcl (not win32))
(deftest test-install-dist-project-lock-properties
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (archive (merge-pathnames "mylib.tgz" root))
           (qlfile (merge-pathnames "project/qlfile" root))
           (home (merge-pathnames "project/.qlot/" root))
           (lock (merge-pathnames "project/qlfile.lock" root))
           (scheme-functions (uiop:intern* '#:*fetch-scheme-functions* '#:ql-http)))
      (write-test-lines (merge-pathnames "archive/mylib/mylib.asd" root)
                        "(defsystem \"mylib\")")
      (uiop:run-program (list "tar" "czf" (uiop:native-namestring archive)
                              "-C" (uiop:native-namestring (merge-pathnames "archive/" root))
                              "mylib"))
      (write-test-lines qlfile
                        "(:qlot \"2.0\")"
                        "(:dists (:dist \"quicklisp\" \"http://example.invalid/quicklisp.txt\")"
                        "        (:dist \"custom\" \"http://example.invalid/custom.txt\"))"
                        "(:overrides (\"ql-lib\" :ql :latest) (\"ultra-lib\" :ultralisp :latest)"
                        "            (\"custom-lib\" :ql-dist \"custom\"))")
      (let ((md5 (ironclad:byte-array-to-hex-string (ironclad:digest-file :md5 archive)))
            (size (with-open-file (in archive :element-type '(unsigned-byte 8))
                    (file-length in))))
        (labels ((content (url)
                   (cond
                     ((uiop:string-suffix-p url "systems.txt")
                      (format nil "# project system-file system-name dependencies~%~{~A mylib mylib~%~}"
                              '("ql-lib" "ultra-lib" "custom-lib")))
                     ((uiop:string-suffix-p url "releases.txt")
                      (with-output-to-string (out)
                        (write-line "# project url size file-md5 content-sha1 prefix system-files" out)
                        (dolist (name '("ql-lib" "ultra-lib" "custom-lib"))
                          (format out "~A http://example.invalid/mylib.tgz ~D ~A ~A mylib mylib.asd~%"
                                  name size md5 md5))))
                     (t
                      (let ((name (if (search "custom" url) "custom" "quicklisp")))
                        (format nil "name: ~A~%version: 2024-01-01~%distinfo-subscription-url: http://example.invalid/~A.txt~%canonical-distinfo-url: http://example.invalid/~A.txt~%release-index-url: http://example.invalid/releases.txt~%system-index-url: http://example.invalid/systems.txt~%"
                                name name name)))))
                 (fetch (url file &rest args)
                   (declare (ignore args))
                   (cond ((uiop:string-suffix-p url ".tgz")
                          (ensure-directories-exist file)
                          (uiop:copy-file archive file))
                         (t (write-test-file (uiop:pathname-directory-pathname file)
                                             (file-namestring file) (content url))))
                   (values (make-instance (uiop:find-symbol* :header :ql-http) :status 200)
                           (probe-file file)))
                 (check-lock ()
                   (let ((entries (uiop:with-safe-io-syntax () (uiop:read-file-forms lock))))
                     (ok (= 5 (length entries)))
                     (dolist (entry entries)
                       (let ((properties (loop for (key value) on (cdr entry) by #'cddr
                                               collect key)))
                         (ok (equal (sort properties #'string< :key #'symbol-name)
                                    (if (equal (car entry) "custom-lib")
                                        '(:class :dist-name :distinfo :distribution :initargs :version)
                                        '(:class :initargs :version)))))))))
          (with-stubbed-function (qlot/http:get (lambda (url &rest args)
                                                 (declare (ignore args))
                                                 (make-string-input-stream (content url))))
            (with-stubbed-function (qlot/http:fetch #'fetch)
              (progv (list scheme-functions) (list (list (cons "http" #'fetch)))
                (qlot/install:install-qlfile qlfile :quicklisp-home home :install-deps nil :concurrency 1)
                (check-lock)
                (qlot/install:update-qlfile qlfile :quicklisp-home home :install-deps nil :concurrency 1)
                (check-lock)))))))))
