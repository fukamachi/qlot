(defpackage #:qlot-tests/bundle
  (:use #:cl
        #:rove)
  (:import-from #:qlot/bundle
                #:bundle-project
                #:local-project-paths
                #:create-local-project-symlinks)
  #-win32
  (:import-from #:qlot/cache
                #:create-symlink
                #:symlink-p)
  (:import-from #:qlot-tests/cli)
  (:import-from #:qlot/install/quicklisp)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/bundle)

(defun write-qlfile (dir &rest lines)
  "Write a qlfile to DIR with the given lines."
  (let ((qlfile (merge-pathnames #P"qlfile" dir)))
    (with-open-file (out qlfile
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create)
      (dolist (line lines)
        (write-line line out)))
    qlfile))

(deftest local-project-paths-tests
  (testing "returns nil when qlfile does not exist"
    (with-tmp-directory (tmp)
      (ok (null (local-project-paths tmp)))))

  (testing "returns nil when qlfile has no local entries"
    (with-tmp-directory (tmp)
      (write-qlfile tmp "github foo/bar")
      (ok (null (local-project-paths tmp)))))

  (testing "extracts local project path"
    (with-tmp-directory (tmp)
      (let ((lib-dir (merge-pathnames #P"libs/mylib/" tmp)))
        (ensure-directories-exist lib-dir)
        (write-qlfile tmp "local mylib ./libs/mylib/")
        (let ((paths (local-project-paths tmp)))
          (ok (= 1 (length paths)))
          (ok (uiop:pathname-equal lib-dir (first paths)))))))

  (testing "extracts absolute path"
    (with-tmp-directory (tmp)
      (with-tmp-directory (lib-dir)
        (write-qlfile tmp (format nil "local mylib ~A" (namestring lib-dir)))
        (let ((paths (local-project-paths tmp)))
          (ok (= 1 (length paths)))
          (ok (uiop:pathname-equal lib-dir (first paths)))))))

  (testing "extracts multiple local entries"
    (with-tmp-directory (tmp)
      (let ((lib-a (merge-pathnames #P"libs/a/" tmp))
            (lib-b (merge-pathnames #P"libs/b/" tmp)))
        (ensure-directories-exist lib-a)
        (ensure-directories-exist lib-b)
        (write-qlfile tmp
                      "local a ./libs/a/"
                      "github foo/bar"
                      "local b ./libs/b/")
        (let ((paths (local-project-paths tmp)))
          (ok (= 2 (length paths)))))))

  (testing "returned paths are directory pathnames"
    (with-tmp-directory (tmp)
      (let ((lib-dir (merge-pathnames #P"libs/mylib/" tmp)))
        (ensure-directories-exist lib-dir)
        (write-qlfile tmp "local mylib ./libs/mylib/")
        (let ((paths (local-project-paths tmp)))
          (ok (= 1 (length paths)))
          (ok (uiop:directory-pathname-p (first paths))))))))

(deftest create-local-project-symlinks-tests
  (testing "no-op with empty local project list"
    (with-tmp-directory (bundle-dir)
      (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
      (ok (null (create-local-project-symlinks '() bundle-dir)))))

  (testing "creates symlink named after local project directory"
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj)
        (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
        (create-local-project-symlinks (list proj) bundle-dir)
        (let* ((proj-name (car (last (pathname-directory proj))))
               (link (merge-pathnames (format nil "local-projects/~A" proj-name)
                                      bundle-dir)))
          #+win32 (declare (ignore link))
          #-win32
          (ok (symlink-p link))))))

  (testing "symlink target resolves to the actual project directory"
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj)
        (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
        (create-local-project-symlinks (list proj) bundle-dir)
        (let* ((proj-name (car (last (pathname-directory proj))))
               (link (merge-pathnames (format nil "local-projects/~A" proj-name)
                                      bundle-dir)))
          #+win32 (declare (ignore link))
          ;; truename through the symlink should resolve to the actual dir
          #-win32
          (ok (uiop:pathname-equal (uiop:ensure-directory-pathname (truename link))
                                   proj))))))

  (testing "creates symlinks for multiple local projects"
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj-a)
        (with-tmp-directory (proj-b)
          (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
          (create-local-project-symlinks (list proj-a proj-b) bundle-dir)
          (let* ((name-a (car (last (pathname-directory proj-a))))
                 (name-b (car (last (pathname-directory proj-b))))
                 (link-a (merge-pathnames (format nil "local-projects/~A" name-a) bundle-dir))
                 (link-b (merge-pathnames (format nil "local-projects/~A" name-b) bundle-dir)))
            #+win32 (declare (ignore link-a link-b))
            #-win32
            (ok (symlink-p link-a))
            #-win32
            (ok (symlink-p link-b)))))))

  (testing "is idempotent when called twice"
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj)
        (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
        (create-local-project-symlinks (list proj) bundle-dir)
        ;; Second call should not signal an error
        (let ((errored nil))
          (handler-case
              (create-local-project-symlinks (list proj) bundle-dir)
            (error (c)
              (declare (ignore c))
              (setf errored t)))
          (ok (not errored) "second call does not error"))
        (let* ((proj-name (car (last (pathname-directory proj))))
               (link (merge-pathnames (format nil "local-projects/~A" proj-name)
                                      bundle-dir)))
          #+win32 (declare (ignore link))
          #-win32
          (ok (symlink-p link))))))

  (testing "skips non-existent local project paths"
    (with-tmp-directory (bundle-dir)
      (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
      (let ((nonexistent #P"/tmp/does-not-exist-qlot-test/"))
        (ok (null (create-local-project-symlinks (list nonexistent) bundle-dir)))
        ;; No symlink should have been created
        (ok (null (uiop:directory-files (merge-pathnames #P"local-projects/" bundle-dir)))))))

  (testing "creates local-projects/ subdirectory when it does not exist"
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj)
        ;; Intentionally do NOT create local-projects/ beforehand
        (create-local-project-symlinks (list proj) bundle-dir)
        (let* ((proj-name (car (last (pathname-directory proj))))
               (link (merge-pathnames (format nil "local-projects/~A" proj-name)
                                      bundle-dir)))
          #+win32 (declare (ignore link))
          (ok (uiop:directory-exists-p (merge-pathnames #P"local-projects/" bundle-dir))
              "local-projects/ directory was created")
          #-win32
          (ok (symlink-p link))))))

  (testing "overwrites existing non-symlink file at symlink location"
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj)
        (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
        (let* ((proj-name (car (last (pathname-directory proj))))
               (link-path (merge-pathnames (format nil "local-projects/~A" proj-name)
                                           bundle-dir)))
          ;; Place a regular file where the symlink should go
          (with-open-file (out link-path
                               :direction :output
                               :if-does-not-exist :create)
            (write-string "placeholder" out))
          (ok (uiop:file-exists-p link-path) "precondition: regular file exists")
          (with-open-file (out (merge-pathnames "marker" proj) :direction :output))
          ;; Should replace the file with a symlink
          (create-local-project-symlinks (list proj) bundle-dir)
          ;; On Windows the project is copied there instead of linked
          (ok (uiop:file-exists-p (merge-pathnames "marker" (uiop:ensure-directory-pathname link-path)))
              "the project is found where the file was")
          #-win32
          (ok (symlink-p link-path)
              "regular file replaced by symlink")
          #-win32
          (ok (uiop:pathname-equal (uiop:ensure-directory-pathname (truename link-path))
                                   proj)
              "symlink points to correct target")))))

  (testing "stub returning nil would fail — symlink must actually exist"
    ;; This test guards against a trivial stub implementation.
    ;; It verifies the symlink is a real filesystem entry, not just a return value check.
    (with-tmp-directory (bundle-dir)
      (with-tmp-directory (proj)
        (ensure-directories-exist (merge-pathnames #P"local-projects/" bundle-dir))
        (create-local-project-symlinks (list proj) bundle-dir)
        (let* ((proj-name (car (last (pathname-directory proj))))
               (link (merge-pathnames (format nil "local-projects/~A" proj-name)
                                      bundle-dir)))
          ;; Verify the symlink exists as an actual filesystem entry
          #-win32
          (ok (symlink-p link) "symlink exists on disk")
          ;; Verify we can list it in the directory
          (let ((entries (uiop:subdirectories (merge-pathnames #P"local-projects/" bundle-dir))))
            (ok (<= 1 (length entries))
                "at least one entry in local-projects/"))
          ;; Verify reading through the symlink works
          (ok (uiop:directory-exists-p link)
              "symlink target is accessible as directory"))))))

(deftest bundles-local-project-files
  (with-tmp-directory (tmp)
    (let* ((project (merge-pathnames #P"example/" tmp))
           (bundle (merge-pathnames #P"bundle/" tmp))
           (local-projects (merge-pathnames #P"local-projects/" bundle))
           (bundled-project (merge-pathnames #P"example/" local-projects)))
      (dolist (file '("x.txt" "sub/y.txt"))
        (let ((path (merge-pathnames file project)))
          (ensure-directories-exist path)
          (with-open-file (out path :direction :output)
            (write-string file out))))
      (create-local-project-symlinks (list project) bundle)
      (dolist (file '("x.txt" "sub/y.txt"))
        (let ((path (merge-pathnames file bundled-project)))
          (ok (and (uiop:file-exists-p path)
                   (string= file (uiop:read-file-string path))))))
      (ok (equal (list bundled-project)
                 (uiop:directory* (merge-pathnames #P"*.*" local-projects)))))))

#-win32
(deftest bundle-replaces-linked-software-directory
  (with-tmp-directory (tmp)
    (let* ((project (merge-pathnames #P"project/" tmp))
           (software (merge-pathnames #P"bundle/software/" project))
           (outside (merge-pathnames #P"outside/" tmp))
           (files '("a.lisp" "lib-1/lib.asd")))
      (flet ((put (directory name &optional (content ""))
               (let ((file (merge-pathnames name directory)))
                 (with-open-file (out (ensure-directories-exist file) :direction :output)
                   (write-string content out)))))
        (put project ".qlot/setup.lisp")
        (put project "qlfile")
        (put project "example.asd" "(defsystem \"example\")")
        (put project "bundle/setup.lisp")
        (put project "bundle/system-index.txt" "software/lib-1/lib.asd")
        (dolist (file files)
          (put outside file file))
        (create-symlink outside software)
        (ok (handler-case
                (let ((qlot/logger:*logger-message-stream* (make-broadcast-stream)))
                  (bundle-project project :output "bundle/")
                  t)
              (error (e)
                (princ e)
                nil))
            "bundles")
        (ng (symlink-p software))
        (dolist (file files)
          (let ((path (merge-pathnames file outside)))
            (ok (and (uiop:file-exists-p path)
                     (string= file (uiop:read-file-string path)))
                file)))))))

#+sbcl
(deftest bundle-retries-after-abrupt-exit
  (with-tmp-directory (root)
    (let ((out (merge-pathnames "out/" root)))
      (qlot/install/quicklisp:install-quicklisp (merge-pathnames ".qlot/" root))
      (write-qlfile root)
      (with-open-file (stream (ensure-directories-exist (merge-pathnames "README" out))
                              :direction :output)
        (write-line "mine" stream))
      (with-open-file (stream (merge-pathnames "app.asd" root) :direction :output)
        (write-line "(defsystem \"app\")" stream))
      (dotimes (attempt 2)
        (let* ((directory-forms
                 (format nil "~{(:directory ~S)~^ ~}"
                         (qlot-tests/cli::known-system-source-directories)))
               (src-reg
                 (format nil
                   "(asdf:initialize-source-registry '(:source-registry ~A :ignore-inherited-configuration))"
                   directory-forms))
               (lisp-args
                 (list "--noinform" "--non-interactive"
                       "--eval" "(require :asdf)"
                       "--eval" src-reg
                       "--eval" "(asdf:load-system :qlot/cli)"
                       "--eval" "(asdf:load-system :qlot/bundle)"
                       "--load" (namestring (merge-pathnames ".qlot/setup.lisp" root))
                       "--eval"
                       (prin1-to-string
                        `(setf (symbol-function (find-symbol "BUNDLE-SYSTEMS" "QL"))
                               (lambda (&rest cl-user::args)
                                 (declare (ignore cl-user::args))
                                 (ensure-directories-exist ,(merge-pathnames "software/partial/" out))
                                 (sb-ext:exit :abort t :code 42))))
                       "--eval" (prin1-to-string `(setf *default-pathname-defaults* ,root))
                       "--eval" "(qlot/cli:qlot-command \"bundle\" \"--output\" \"out/\")")))
          (multiple-value-bind (output error-output status)
              (uiop:run-program (qlot-tests/cli::child-lisp-command lisp-args)
                                :output :string
                                :error-output :string
                                :ignore-error-status t)
            (ok (eql status 42) (format nil "~A~A" output error-output))))
        (ok (uiop:directory-exists-p (merge-pathnames "software/partial/" out)))
        (dotimes (i 2)
          (multiple-value-bind (status output)
              (qlot-tests/cli::run-cli root "bundle" "--output" "out/")
            (ok (null status) output))
          (ok (probe-file (merge-pathnames "setup.lisp" out)))
          (ng (uiop:directory-exists-p (merge-pathnames "software/partial/" out)))
          (ng (probe-file (merge-pathnames ".qlot-bundling" out)))
          (ok (equal '("mine") (uiop:read-file-lines (merge-pathnames "README" out))))))
      (let ((marker (merge-pathnames ".qlot-bundling" out)))
        (with-open-file (stream marker :direction :output)
          (write-line "mine" stream))
        (ok (eql -1 (qlot-tests/cli::run-cli root "bundle" "--output" "out/")))
        (ok (equal '("mine") (uiop:read-file-lines marker)))))))
