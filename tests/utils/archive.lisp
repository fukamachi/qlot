(defpackage #:qlot-tests/utils/archive
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/archive
                #:extract-tarball)
  (:import-from #:qlot/distify/git
                #:distify-git)
  (:import-from #:qlot/distify/github
                #:distify-github)
  (:import-from #:qlot/distify/http
                #:distify-http)
  (:import-from #:qlot/source
                #:make-source)
  (:import-from #:qlot/errors
                #:qlot-error)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/http)
  (:import-from #:ironclad))
(in-package #:qlot-tests/utils/archive)

(defun octets (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun tar-entry (type name &key (prefix "") (content ""))
  "The octets of a ustar entry. TYPE is :file, :directory or :symlink."
  (assert (<= (length name) 100))
  (assert (<= (length prefix) 155))
  (let ((entry (make-array (+ 512 (* 512 (ceiling (length content) 512)))
                           :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((field (offset string)
             (replace entry (octets string) :start1 offset)))
      (field 0 name)
      (field 100 "0000644")
      (field 124 (format nil "~11,'0O" (length content)))
      (field 148 "        ")
      (field 156 (ecase type (:file "0") (:directory "5") (:symlink "2")))
      (field 257 "ustar")
      (field 263 "00")
      (field 345 prefix)
      (field 148 (format nil "~6,'0O" (reduce #'+ entry :end 512)))
      (setf (aref entry 154) 0)
      (field 512 content))
    entry))

(defun write-tarball (file entries)
  "Write the tar ENTRIES to FILE as a gzip of a single stored block."
  (let* ((tar (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
                     (append entries
                             (list (make-array 1024 :initial-element 0)))))
         (size (length tar)))
    (assert (< size 65536))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (flet ((little-endian (value bytes)
               (dotimes (i bytes)
                 (write-byte (ldb (byte 8 (* 8 i)) value) out))))
        (write-sequence #(#x1f #x8b 8 0 0 0 0 0 0 255) out)
        (write-byte 1 out)
        (little-endian size 2)
        (little-endian (logxor size #xffff) 2)
        (write-sequence tar out)
        (write-sequence (reverse (ironclad:digest-sequence :crc32 tar)) out)
        (little-endian size 4)))
    file))

(defun native-path (directory name)
  (concatenate 'string (uiop:native-namestring directory) name))

(defun call-with-home (home function)
  (let ((original (uiop:getenv "HOME")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "HOME") (uiop:native-namestring home))
           (funcall function))
      (setf (uiop:getenv "HOME") (or original "")))))

(defun outside-names (root)
  "Entry names, as (name prefix), which must be refused.
All of them aim inside ROOT, also when HOME is ROOT."
  (let ((root (substitute #\/ #\\ (uiop:native-namestring root))))
    `(("../outside" "")
      ("pkg/../../outside" "")
      ("pkg/../inside" "")
      ("outside" "..")
      ("../../outside" "pkg")
      ("outside" ,(string-right-trim "/" root))
      ("outside" ,root)
      ,@(let ((name (concatenate 'string root "outside")))
          (when (<= (length name) 99)
            `((,name ""))))
      ("~/outside" "")
      ("outside" "~")
      ("~outside" "")
      ("..\\outside" "")
      ("pkg\\outside" "")
      ("outside" "pkg\\..")
      ,@(unless (uiop:os-windows-p)
          '(("C:/outside" "")
            ("c:outside" "")
            ("outside" "C:"))))))

(defun full-name (name prefix)
  (cond
    ((string= prefix "") name)
    ((uiop:string-suffix-p prefix "/") (concatenate 'string prefix name))
    (t (concatenate 'string prefix "/" name))))

(defun extraction-error (root entries)
  "Extract ENTRIES to dest/ of ROOT, and return the qlot-error or NIL."
  (let ((tarball (write-tarball (merge-pathnames "test.tar.gz" root) entries)))
    (call-with-home root
                    (lambda ()
                      (handler-case
                          (progn
                            (extract-tarball tarball (merge-pathnames "dest/" root))
                            nil)
                        (qlot-error (e) e))))))

(defun root-contents (root)
  (sort (mapcar (lambda (path)
                  (uiop:native-namestring (uiop:enough-pathname path root)))
                (append (uiop:directory-files root)
                        (uiop:subdirectories root)))
        #'string<))

(defun file-content (directory name)
  (let ((path (uiop:parse-native-namestring (native-path directory name))))
    (and (uiop:file-exists-p path)
         (uiop:read-file-string path))))

(deftest refused-entry-tests
  (dolist (type '(:file :directory))
    (with-tmp-directory (names-root)
      (dotimes (i (length (outside-names names-root)))
        (with-tmp-directory (root)
          (destructuring-bind (name prefix) (nth i (outside-names root))
            (let* ((name (if (eq type :directory)
                             (concatenate 'string name "/")
                             name))
                   (full-name (full-name name prefix)))
              (testing (format nil "~(~A~) ~A" type full-name)
                (let ((e (extraction-error
                          root
                          (list (tar-entry :file "before" :content "before")
                                (tar-entry type name :prefix prefix)
                                (tar-entry :file "after" :content "after")))))
                  (ok (typep e 'qlot-error))
                  (ok (search full-name (princ-to-string e))))
                (ok (equal (root-contents root) '("dest/" "test.tar.gz")))
                (ok (equal (root-contents (merge-pathnames "dest/" root))
                           '("before"))))))))))
  (testing "file entries without a file name"
    (dolist (name '("" "." "./" "pkg/" "pkg/."))
      (with-tmp-directory (root)
        (let ((e (extraction-error root (list (tar-entry :file name)))))
          (ok (typep e 'qlot-error) (format nil "~S" name)))))))

(deftest accepted-entry-tests
  (with-tmp-directory (root)
    (let* ((dest (merge-pathnames "dest/" root))
           (long (make-string 90 :initial-element #\d))
           (files `(("./x" "" "x")
                    ("pkg/./y.lisp" "" "pkg/y.lisp")
                    ("pkg//z.tar.gz" "" "pkg/z.tar.gz")
                    ("pkg/[a].lisp" "" "pkg/[a].lisp")
                    ("pkg/*.lisp" "" "pkg/*.lisp")
                    ("pkg/*" "" "pkg/*")
                    ("pkg/b?" "" "pkg/b?")
                    ("[dir]/a" "" "[dir]/a")
                    ("*/a" "" "*/a")
                    ("**/a" "" "**/a")
                    ("pkg/~/a" "" "pkg/~/a")
                    ("pkg/..a" "" "pkg/..a")
                    ("pkg/.hidden" "" "pkg/.hidden")
                    ("[name]*" "pre/[fix]" "pre/[fix]/[name]*")
                    ("name" "slash/" "slash/name")
                    (,(format nil "~A/file" long) ,(format nil "pkg/~A" long)
                     ,(format nil "pkg/~A/~:*~A/file" long)))))
      ;; Windows has no such file names
      (when (uiop:os-windows-p)
        (setf files (remove-if (lambda (file) (find-if (lambda (c) (find c "*?")) (third file)))
                               files)))
      (let ((e (extraction-error
                root
                (append (list (tar-entry :directory "./")
                              (tar-entry :directory ".")
                              (tar-entry :directory "./[empty]/")
                              (tar-entry :directory "sub" :prefix "[pre]")
                              (tar-entry :symlink "../link"))
                        (loop for (name prefix path) in files
                              collect (tar-entry :file name :prefix prefix :content path))))))
        (ok (null e)))
      (loop for (nil nil path) in files
            do (ok (equal (file-content dest path) path) path))
      (dolist (path '("[empty]/" "[pre]/sub/"))
        (ok (uiop:directory-exists-p
             (uiop:parse-native-namestring (native-path dest path) :ensure-directory t))
            path)))))

(deftest extracted-path-tests
  (loop for (entries expected)
          in `(((,(tar-entry :directory "pkg/") ,(tar-entry :file "pkg/a")) "pkg/")
               ((,(tar-entry :directory "./pkg/")) "pkg/")
               ((,(tar-entry :directory "./") ,(tar-entry :file "./a")) ""))
        do (with-tmp-directory (root)
             (let* ((dest (merge-pathnames "dest/" root))
                    (path (extract-tarball
                           (write-tarball (merge-pathnames "test.tar.gz" root) entries)
                           dest))
                    (name (uiop:native-namestring (uiop:enough-pathname path dest))))
               (ok (equal name expected))))))

(defun call-with-fetch (function thunk)
  (let ((original (symbol-function 'qlot/http:fetch)))
    (unwind-protect
         (progn
           (setf (symbol-function 'qlot/http:fetch) function)
           (funcall thunk))
      (setf (symbol-function 'qlot/http:fetch) original))))

(defun write-refused-tarball (file)
  (write-tarball file (list (tar-entry :directory "pkg/")
                            (tar-entry :file "pkg/../../outside"))))

(defun distify-error (function source destination)
  "The message of the qlot-error from distifying SOURCE, or an empty string."
  (with-tmp-directory (tmp-root)
    ;; The archive is extracted below TMP-ROOT, so that a wrong entry stays in it.
    (let ((uiop:*temporary-directory* tmp-root))
      (call-with-fetch (lambda (url file &rest args)
                         (declare (ignore url args))
                         (write-refused-tarball file))
                       (lambda ()
                         (handler-case (progn (funcall function source destination) "")
                           (qlot-error (e) (princ-to-string e))))))))

(defun git (directory &rest args)
  (string-right-trim '(#\Newline #\Return)
                     (uiop:run-program
                      (list* "git" "-C" (uiop:native-namestring directory)
                             "-c" "user.name=test" "-c" "user.email=test@example.com"
                             "-c" "commit.gpgsign=false"
                             args)
                      :output :string :error-output :output)))

(deftest refused-entry-of-source-tests
  (flet ((ok-message (message source-name)
           (ok (search source-name message))
           (ok (search "pkg/../../outside" message))))
    (testing "http"
      (with-tmp-directory (destination)
        (ok-message (distify-error #'distify-http
                                   (make-source :http "http-project" "https://example.com/a.tar.gz")
                                   destination)
                    "http-project")))
    (testing "github"
      (with-tmp-directory (destination)
        (ok-message (distify-error #'distify-github
                                   (make-source :github "test-owner/github-project" :ref "test-ref")
                                   destination)
                    "github-project")))
    (testing "git"
      (with-tmp-directory (root)
        (let ((repository (merge-pathnames "repository/" root))
              (destination (merge-pathnames "dist/" root)))
          (ensure-directories-exist repository)
          (ensure-directories-exist destination)
          (git repository "init" "--quiet")
          (git repository "commit" "--quiet" "--allow-empty" "-m" "test")
          (let ((ref (git repository "rev-parse" "HEAD")))
            ;; The archive of an earlier run, whose metadata files are missing
            (write-refused-tarball
             (merge-pathnames (format nil "git-project/git-~A/archive.tar.gz" ref) destination))
            (ok-message (distify-error #'distify-git
                                       (make-source :git "git-project"
                                                    (uiop:native-namestring repository)
                                                    :ref ref)
                                       destination)
                        "git-project")))))))
