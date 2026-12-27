(defpackage #:qlot/utils/dependencies
  (:use #:cl)
  (:import-from #:qlot/utils/project
                #:project-dependencies)
  (:import-from #:qlot/utils/shell
                #:run-lisp
                #:*qlot-source-directory*)
  (:import-from #:qlot/logger
                #:*terminal*)
  (:import-from #:qlot/color
                #:*enable-color*)
  (:import-from #:qlot/errors
                #:archive-md5-mismatch)
  (:export #:project-dependencies-in-child-process))
(in-package #:qlot/utils/dependencies)

(defun project-dependencies-in-child-process (project-root quicklisp-home
                                              &key exclude ignore-directories local-project-paths local-system-names)
  (uiop:with-temporary-file (:pathname tmp)
    (run-lisp `((load ,(merge-pathnames #P"setup.lisp" quicklisp-home))
                ;; Not there if .qlot/ was made by an earlier Qlot
                (let ((cl-user::class (uiop:find-symbol* '#:*archive-error-class*
                                                         '#:qlot/local-init/cache nil)))
                  (when cl-user::class
                    (setf (symbol-value cl-user::class) 'archive-md5-mismatch)))
                (setf *enable-color* ,*enable-color*)
                (setf *terminal* ,*terminal*)
                (with-open-file (cl-user::out ,tmp
                                              :direction :output
                                              :if-exists :supersede)
                  (prin1
                   (handler-case
                       (delete-duplicates
                        (mapcar
                         (lambda (cl-user::dep)
                           (uiop:symbol-call '#:ql-dist '#:name cl-user::dep))
                         (nconc
                          (project-dependencies ,project-root :exclude (list ,@exclude)
                                                :ignore-directories (list ,@ignore-directories)
                                                :local-system-names (list ,@local-system-names))
                          ,@(mapcar (lambda (path)
                                      `(project-dependencies ,path
                                                             :ignore-directories (list ,@ignore-directories)
                                                             :local-system-names (list ,@local-system-names)))
                                    local-project-paths)))
                        :test 'equal
                        :from-end t)
                     (archive-md5-mismatch (cl-user::e) (princ-to-string cl-user::e)))
                   cl-user::out)))
              :systems '("qlot/utils/project" "qlot/color")
              :source-registry *qlot-source-directory*)
    (let ((result (uiop:read-file-form tmp)))
      (when (stringp result)
        (error 'archive-md5-mismatch :format-control "~A" :format-arguments (list result)))
      result)))
