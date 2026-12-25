(defpackage #:qlot-tests/delete-links
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/cache
                #:*cache-directory*
                #:*cache-enabled*)
  (:import-from #:qlot/install)
  (:import-from #:qlot/utils/qlot)
  ;; The helpers of the cache tests.
  (:import-from #:qlot-tests/cache
                #-win32 #:make-symlink
                #:write-test-file
                #:write-test-lines
                #:test-file-content
                #:cache-empty-quicklisp-dist
                #:call-with-offline-downloads))
(in-package #:qlot-tests/delete-links)

;;; ==========================================================================
;;; Tests for delete-directory-tree
;;; ==========================================================================

#-win32
(deftest test-delete-directory-tree-keeps-link-targets
  (dolist (delete '(qlot/local-init/cache-core::delete-directory-tree qlot/cache:remove-path))
    (testing (string-downcase delete)
      ;; Lisp escapes the special characters of the second name in a namestring.
      (dolist (name '("plain" "we[i]rd*?"))
        (with-tmp-directory (tmp)
          (flet ((in-tmp (path &key as-directory)
                   (uiop:parse-native-namestring
                    (format nil "~A~A~:[~;/~]" (uiop:native-namestring tmp) path as-directory)))
                 (link (target link)
                   (uiop:run-program (list "ln" "-s"
                                           (uiop:native-namestring target)
                                           (uiop:native-namestring link)))))
            (let ((outside (write-test-file tmp "outside/sub/keep.txt" "keep"))
                   (outside-directory (merge-pathnames "outside/" tmp))
                   (gone (merge-pathnames "gone/" tmp))
                   (inside (concatenate 'string name "/sub/")))
              (testing (format nil "a tree named ~A with links in it" name)
                (ensure-directories-exist (in-tmp inside))
                (dolist (directory (list (concatenate 'string name "/") inside))
                  (loop for (target link) in `((,outside-directory "directory")
                                               (,outside "file")
                                               (,gone "broken")
                                               (,outside-directory "we[i]rd*?"))
                        do (link target (in-tmp (concatenate 'string directory link)))))
                (funcall delete (in-tmp name :as-directory t))
                (ng (uiop:directory-exists-p (in-tmp name :as-directory t)))
                (ok (equal "keep" (uiop:read-file-string outside))))
              (loop for (description target) in `(("a directory" ,outside-directory)
                                                  ("nothing" ,gone))
                    do (dolist (as-directory '(t nil))
                         (testing (format nil "a link named ~A to ~A, ~:[without~;with~] a trailing slash"
                                          name description as-directory)
                           (link target (in-tmp name))
                           (funcall delete (in-tmp name :as-directory as-directory))
                           (ng (qlot/cache:symlink-p (in-tmp name)))
                           (ok (equal "keep" (uiop:read-file-string outside)))))))))))))

(deftest test-delete-directory-tree-without-links
  (with-tmp-directory (tmp)
    (let ((tree (merge-pathnames "tree/" tmp)))
      (dolist (file '("a.txt" ".hidden" "sub/b.txt" "sub/sub/c.txt"))
        (write-test-file tree file "x"))
      (dotimes (i 2)
        (qlot/local-init/cache-core::delete-directory-tree tree)
        (ng (uiop:directory-exists-p tree) (if (zerop i) "deleted" "nothing to delete")))
      (ok (uiop:directory-exists-p tmp)))))

(defun install-empty-project (root quicklisp)
  "Install a qlfile in ROOT with only the dist QUICKLISP, offline. Return the error, if any."
  (let ((qlfile (merge-pathnames "qlfile" root)))
    (write-test-lines qlfile
                      "(:qlot-version \"2.0\")"
                      "(:dists"
                      "  (:dist \"quicklisp\" \"http://example.invalid/quicklisp.txt\"))")
    (qlot/utils/qlot:dump-qlfile-lock (merge-pathnames "qlfile.lock" root) (list quicklisp))
    (call-with-offline-downloads
     nil
     (lambda ()
       (handler-case
           (progn
             (qlot/install:install-project qlfile :install-deps nil :concurrency 1)
             nil)
         (error (e) (princ-to-string e)))))))

#-win32
(deftest test-install-removes-links-without-their-targets
  (with-tmp-directory (root)
    (let* ((*cache-directory* (merge-pathnames "cache/" root))
           (*cache-enabled* t)
           (quicklisp (cache-empty-quicklisp-dist root))
           (outside (merge-pathnames "outside/" root)))
      (ng (install-empty-project root quicklisp))
      (testing "local-projects/asdf with no asdf line in the qlfile"
        (let ((link (merge-pathnames ".qlot/local-projects/asdf" root)))
          (write-test-file outside "asdf.asd" "mine")
          (write-test-file outside "uiop/uiop.asd" "mine")
          (make-symlink outside link)
          (ng (install-empty-project root quicklisp))
          (ng (qlot/cache:symlink-p link))
          (ok (equal "mine" (test-file-content outside "asdf.asd")))
          (ok (equal "mine" (test-file-content outside "uiop/uiop.asd")))))
      (testing "a dist that is not in the qlfile"
        (let ((dist (merge-pathnames "dist/" root)))
          (flet ((prepare ()
                   (write-test-lines (merge-pathnames "distinfo.txt" dist)
                                     "name: gone"
                                     "version: 1"
                                     "canonical-distinfo-url: http://example.invalid/gone.txt")
                   (write-test-lines (merge-pathnames "enabled.txt" dist))
                   (write-test-lines (merge-pathnames "releases.txt" dist) "#")
                   (write-test-lines (merge-pathnames "systems.txt" dist) "#")
                   (ensure-directories-exist (merge-pathnames "software/lib-1/" dist)))
                 (gone-p ()
                   (let ((path (merge-pathnames ".qlot/dists/gone/" root)))
                     (not (or (qlot/cache:symlink-p path)
                              (uiop:directory-exists-p path))))))
            (testing "is a link itself"
              (prepare)
              (make-symlink outside (merge-pathnames "software/lib-1/link" dist))
              (make-symlink outside (merge-pathnames "software/link" dist))
              (make-symlink dist (merge-pathnames ".qlot/dists/gone" root))
              (ng (install-empty-project root quicklisp))
              (ok (gone-p))
              (ok (test-file-content dist "distinfo.txt"))
              (ok (qlot/cache:symlink-p (merge-pathnames "software/link" dist)))
              (ok (equal "mine" (test-file-content outside "asdf.asd"))))
            (testing "has links in it"
              (setf dist (merge-pathnames ".qlot/dists/gone/" root))
              (prepare)
              (make-symlink outside (merge-pathnames "software/lib-1/link" dist))
              (make-symlink outside (merge-pathnames "software/link" dist))
              (make-symlink outside (merge-pathnames "archives" dist))
              (ng (install-empty-project root quicklisp))
              (ok (gone-p))
              (ok (equal "mine" (test-file-content outside "asdf.asd")))
              (ok (equal "mine" (test-file-content outside "uiop/uiop.asd"))))))))))
