(defpackage #:qlot/install/version-bounds
  (:use #:cl)
  (:import-from #:qlot/logger
                #:*debug*
                #:warn-message
                #:debug-log)
  (:import-from #:qlot/utils
                #:with-package-functions)
  (:import-from #:qlot/utils/asdf
                #:directory-system-files
                #:with-traversal-context
                #:read-asd-file
                #:*registry*
                #:system-version
                #:system-version-bounds
                #:sbcl-contrib-p)
  (:export #:warn-unmet-version-bounds))
(in-package #:qlot/install/version-bounds)

(defun read-systems (asd-file)
  "Return (name version bounds) of each system in ASD-FILE, or NIL if it can't be read."
  (handler-case
      (with-traversal-context
        (handler-bind ((warning #'muffle-warning))
          (let ((*standard-output* (make-broadcast-stream))
                (*error-output* (make-broadcast-stream)))
            (read-asd-file asd-file)))
        (loop for (name) in (gethash asd-file *registry*)
              collect (list name (system-version name) (system-version-bounds name))))
    (error (e)
      (when *debug*
        (debug-log "Can't read '~A': ~A" asd-file e))
      nil)))

(defun directory-systems (directory &key ignore-directories)
  "Return the systems defined under DIRECTORY, and their names including the .asd file names."
  (let ((systems '())
        (names '()))
    (dolist (file (directory-system-files directory :ignore-directories ignore-directories))
      (push (pathname-name file) names)
      (dolist (system (read-systems file))
        (push system systems)
        (push (first system) names)))
    (values systems names)))

(defun installed-system-file (name)
  (with-package-functions #:ql-dist (find-system installed-asdf-system-file)
    (let ((system (find-system name)))
      (when system
        (installed-asdf-system-file system)))))

(defun installed-system (name)
  (let ((file (installed-system-file name)))
    (when file
      (assoc name (read-systems file) :test #'equal))))

(defun older-p (version required)
  (and (stringp version)
       (uiop:parse-version version)
       (uiop:parse-version required)
       (not (uiop:version<= required version))))

(defun unmet-bounds (project-root dependency-names local-directories)
  "Return a list of (asker dependency required-version installed-version)."
  (multiple-value-bind (project-systems project-names)
      (directory-systems project-root :ignore-directories local-directories)
    (let ((provided (append project-names
                            (loop for directory in local-directories
                                  append (nth-value 1 (directory-systems directory))))))
      (labels ((provided-p (name)
                 (or (member name provided :test #'equal)
                     (member (asdf:primary-system-name name) provided :test #'equal)))
               (skip-p (name)
                 (or (member (asdf:primary-system-name name) '("asdf" "uiop") :test #'equal)
                     (sbcl-contrib-p name)
                     (provided-p name)))
               (check (asker bounds)
                 (loop for (name . required) in bounds
                       for version = (and (not (skip-p name))
                                          (second (ignore-errors (installed-system name))))
                       when (older-p version required)
                       collect (list asker name required version))))
        (remove-duplicates
         (nconc
          (loop for (asker nil bounds) in (reverse project-systems)
                append (check asker bounds))
          (loop for asker in dependency-names
                unless (provided-p asker)
                append (check asker (third (ignore-errors (installed-system asker))))))
         :test #'equal
         :from-end t)))))

(defun warn-unmet-version-bounds (project-root dependency-names local-directories)
  "Warn about installed dependencies older than what the project or DEPENDENCY-NAMES require.
This never signals an error."
  (handler-case
      (loop for (asker name required version)
              in (unmet-bounds project-root dependency-names local-directories)
            do (warn-message "Warning: ~S requires version ~A of ~S or later, but ~A is installed."
                             asker required name version))
    (error (e)
      (debug-log "Can't check version bounds: ~A" e))))
