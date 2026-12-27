(defpackage #:qlot/install/no-dev
  (:use #:cl)
  (:import-from #:qlot/source
                #:source-local
                #:source-asdf
                #:source-dist
                #:source-dist-name
                #:source-project-name
                #:source-local-absolute-path
                #:source-version
                #:source-install-url
                #:prepare-source)
  (:import-from #:qlot/sectioned
                #:read-sectioned-qlfile)
  (:import-from #:qlot/parser
                #:read-qlfile-for-install)
  (:import-from #:qlot/errors
                #:qlot-simple-error)
  (:import-from #:qlot/utils/asdf
                #:*strict-asd-reading*)
  (:import-from #:qlot/utils/distify
                #:directory-system-entries)
  (:import-from #:qlot/utils/ql
                #:with-quicklisp-home
                #:parse-space-delimited-file)
  (:import-from #:qlot/utils
                #:with-package-functions)
  (:import-from #:qlot/server
                #:with-qlot-server)
  (:export #:select-development-entries))
(in-package #:qlot/install/no-dev)

(defun directory-systems (directory)
  (handler-case
      (directory-system-entries directory)
    (file-error (condition)
      (error 'qlot-simple-error
             :format-control "Could not read ~A, which must be read because of --no-dev: ~A"
             :format-arguments (list (file-error-pathname condition) condition)))))

(defun source-systems (source root qlhome staging)
  (cond
    ((typep source 'source-local)
     (directory-systems (source-local-absolute-path source root)))
    ((typep source 'source-asdf)
     (list (list "asdf" "asdf" "asdf")))
    (t
     (let ((index (merge-pathnames
                   (make-pathname :directory (list :relative "dists" (source-dist-name source))
                                  :name "systems" :type "txt")
                   qlhome)))
       (with-package-functions #:ql-dist (find-dist version install-dist)
         (when (and (slot-boundp source 'qlot/source/base::version)
                    (uiop:file-exists-p index)
                    (with-quicklisp-home qlhome
                      (let ((dist (find-dist (source-dist-name source))))
                        (and dist (equal (version dist) (source-version source))))))
           (return-from source-systems (parse-space-delimited-file index)))
         (with-quicklisp-home staging
           (with-qlot-server (source :silent t)
             (let ((dist (install-dist (source-install-url source) :prompt nil :replace nil)))
               (setf (source-version source) (version dist))
               (parse-space-delimited-file
                (uiop:symbol-call '#:ql-dist '#:relative-to dist "systems.txt"))))))))))

(defun select-development-entries (qlfile qlhome staging)
  (let* ((*strict-asd-reading* t)
         (root (uiop:pathname-directory-pathname qlfile))
         (project-systems (directory-systems root))
         (dev-names (mapcar #'source-project-name
                            (nth-value 1 (read-sectioned-qlfile qlfile))))
         (sources (read-qlfile-for-install qlfile))
         (development (remove-if-not
                       (lambda (source)
                         (and (not (typep source 'source-dist))
                              (member (source-project-name source) dev-names :test #'equal)))
                       sources))
         (systems (make-hash-table :test 'equal))
         (provided (make-hash-table))
         (seen (make-hash-table :test 'equal))
         (needed nil)
         (dist-systems nil)
         (empty-local-sources nil)
         (missing-systems nil))
    (mapc #'prepare-source sources)
    (dolist (source sources)
      (let ((rows (source-systems source root qlhome staging)))
        (when (and (typep source 'source-local) (null rows))
          (push (source-project-name source) empty-local-sources))
        (dolist (row rows)
          (destructuring-bind (project file name &rest dependencies) row
            (declare (ignore project file))
            (when (or (typep source 'source-local)
                      (not (typep (car (gethash name systems)) 'source-local)))
              (setf (gethash name systems) (cons source dependencies)))
            (setf (gethash source provided)
                  (append dependencies (gethash source provided)))))))
    (dolist (row project-systems)
      (let* ((name (third row))
             (source (car (gethash name systems))))
        (setf (gethash name systems)
              (cons (when (typep source 'source-local) source) (cdddr row)))))
    (labels ((visit-source (source)
               (unless (member source needed)
                 (push source needed)
                 (mapc #'visit-system (gethash source provided))))
             (visit-system (name)
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (let* ((exact-entry (gethash name systems))
                        (system-name (if exact-entry name (asdf:primary-system-name name)))
                        (entry (or exact-entry (gethash system-name systems))))
                   (when (and (null exact-entry)
                              (not (member system-name '("asdf" "uiop") :test #'equal)))
                     (pushnew name missing-systems :test #'equal)
                     (setf missing-systems
                           (union empty-local-sources missing-systems :test #'equal)))
                   (when entry
                     (when (typep (car entry) 'source-dist)
                       (pushnew (cons (car entry) system-name) dist-systems :test #'equal))
                     (when (member (car entry) development)
                       (visit-source (car entry)))
                     (mapc #'visit-system (cdr entry)))))))
      (dolist (row project-systems)
        (mapc #'visit-system (cdddr row)))
      (dolist (source sources)
        (unless (or (typep source 'source-dist) (member source development))
          (visit-source source))))
    (values sources (set-difference development needed) dist-systems missing-systems)))
