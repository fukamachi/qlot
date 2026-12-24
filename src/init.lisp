(defpackage #:qlot/init
  (:use #:cl)
  (:import-from #:qlot/add
                #:add-project)
  (:import-from #:qlot/utils/project
                #:*default-qlfile*)
  (:import-from #:qlot/utils
                #:starts-with)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/errors
                #:qlot-simple-error)
  (:export #:init-project))
(in-package #:qlot/init)

(defun dist-url (dist)
  (check-type dist string)
  (cond
    ((equal dist "ultralisp")
     "https://dist.ultralisp.org/")
    (t
     (unless (or (starts-with "http://" dist)
                 (starts-with "https://" dist))
       (error 'qlot-simple-error
              :format-control "Invalid dist URL: ~A"
              :format-arguments (list dist)))
     dist)))

(defun init-project (object &key dist)
  (etypecase object
    ((or symbol string)
     (init-project (asdf:find-system object) :dist dist))
    (asdf:system
     (init-project
      (asdf:component-pathname object)
      :dist dist))
    (pathname
     (unless (uiop:directory-exists-p object)
       (error 'qlot-simple-error
              :format-control "Directory does not exist: ~A"
              :format-arguments (list object)))
     (let* ((qlfile (merge-pathnames *default-qlfile* object))
            (qlfile-exists (uiop:file-exists-p qlfile)))
       ;; Create 'qlfile'
       (unless qlfile-exists
         (message "Creating ~A" qlfile))
       ;; ADD-PROJECT creates it only after fetching, so a failure leaves none.
       (cond
         (dist
          (add-project `("dist" ,(dist-url dist)) qlfile))
         ((not qlfile-exists)
          (with-open-file (out qlfile
                               :if-does-not-exist :create
                               :direction :output))))
       ;; Add .qlot/ to .gitignore (if .git/ directory exists)
       (let ((git-dir (merge-pathnames #P".git/" object)))
         (when (uiop:directory-exists-p git-dir)
           (let* ((gitignore (merge-pathnames #P".gitignore" object))
                  (content
                    (if (uiop:file-exists-p gitignore)
                        (uiop:read-file-string gitignore)
                        "")))
             (unless (with-input-from-string (in content)
                       (loop for line = (read-line in nil)
                             while line
                             ;; git ignores trailing spaces, and CR before LF
                             thereis (member (string-right-trim '(#\Space #\Return) line)
                                             '(".qlot/" "/.qlot/")
                                             :test 'equal)))
               (message "Adding /.qlot/ to .gitignore")
               (with-open-file (out gitignore
                                    :direction :output
                                    :if-does-not-exist :create
                                    :if-exists :append)
                 (unless (or (string= content "")
                             (uiop:string-suffix-p content #.(string #\Newline)))
                   (terpri out))
                 (write-line "/.qlot/" out))))))
       (values qlfile (not qlfile-exists))))))
