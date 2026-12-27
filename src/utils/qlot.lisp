(defpackage #:qlot/utils/qlot
  (:use #:cl)
  (:import-from #:qlot/source
                #:source-local
                #:source-project-name
                #:source-local-path
                #:source-local-registry-directive
                #:freeze-source)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p)
  (:import-from #:qlot/utils/file
                #:replace-file-content)
  (:import-from #:qlot/logger
                #:message
                #:warn-message)
  (:export #:dump-source-registry-conf
           #:dump-qlfile-lock
           #:write-qlfile-lock
           #:omitted-development-entries
           #:write-omitted-development-entries))
(in-package #:qlot/utils/qlot)

(defvar *source-registry-exclusions*
  '(".qlot" ".bundle-libs"))

(defun dump-source-registry-conf (stream sources)
  (let ((*print-pretty* nil)
        (*print-case* :downcase))
    (format stream
            "~&(~{~S~^~% ~})~%"
            `(:source-registry
              :ignore-inherited-configuration
              ,@(loop for exclude in *source-registry-exclusions*
                      collect `(:also-exclude ,exclude))
              (:directory ,(asdf:system-source-directory :qlot))
              ,@(loop for source in sources
                      when (typep source 'source-local)
                      collect (progn
                                (message "Adding ~S located at '~A'."
                                         (source-project-name source)
                                         (source-local-path source))
                                (unless (uiop:directory-exists-p (source-local-path source))
                                  (warn-message "Directory '~A' does not exist."
                                                (source-local-path source)))
                                `(:tree ,(source-local-registry-directive source))))))))

(defun dump-qlfile-lock (file sources)
  (replace-file-content
   file
   (with-output-to-string (out)
     (let ((*print-pretty* nil)
           (*print-case* :downcase))
       (loop for source in sources
             for (project-name . contents) = (freeze-source source)
             do (format out "~&(~S .~% (~{~S ~S~^~%  ~}))~%" project-name contents))))))

(defun locked-entries (file)
  "Return the name and the class of each entry in the lock FILE, or NIL if it can't be read."
  ;; `qlot update` writes over a lock it can't read.
  ;; Any error from reading a broken lock counts, so don't narrow this.
  #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
  (ignore-errors
    (loop for (name . args) in (uiop:with-safe-io-syntax ()
                                 (uiop:read-file-forms file))
          collect (cons name (getf args :class)))))

(defun in-locked-order (sources entries)
  "Sort SOURCES as their ENTRIES stand in the lock. Those with no entry follow in their order."
  (let ((places (make-hash-table))
        (taken (make-hash-table)))
    ;; A dist and a library can share a name, so match the class first.
    ;; The name alone matches a library which now comes from another place.
    (dolist (same-class-p '(t nil))
      (loop for (name . class) in entries
            for place from 0
            unless (gethash place taken)
            do (let ((source (find-if (lambda (source)
                                        (and (not (gethash source places))
                                             (equal (source-project-name source) name)
                                             (or (not same-class-p)
                                                 (eq (type-of source) class))))
                                      sources)))
                 (when source
                   (setf (gethash source places) place
                         (gethash place taken) t)))))
    (stable-sort (copy-list sources) #'<
                 :key (lambda (source)
                        (gethash source places (length entries))))))

(defun write-qlfile-lock (qlfile sources)
  "Write SOURCES into the lock file of QLFILE.
If QLFILE is in sections, the entries already in the lock keep their order."
  (let ((file (make-pathname :name (file-namestring qlfile)
                             :type "lock"
                             :defaults qlfile)))
    (dump-qlfile-lock file
                      (if (and (uiop:file-exists-p file)
                               (sectioned-qlfile-p qlfile))
                          (in-locked-order sources (locked-entries file))
                          sources))))

(defun omitted-development-entries (qlhome)
  (let ((file (merge-pathnames "no-dev.sexp" qlhome)))
    (when (uiop:file-exists-p file)
      (uiop:with-safe-io-syntax ()
        (uiop:read-file-form file)))))

(defun write-omitted-development-entries (qlhome names)
  (let ((file (merge-pathnames "no-dev.sexp" qlhome)))
    (cond
      (names
       (replace-file-content file (format nil "~S~%" names)))
      (t (uiop:delete-file-if-exists file)))))
