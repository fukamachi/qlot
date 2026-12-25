(defpackage #:qlot/parser
  (:use #:cl)
  (:import-from #:qlot/source
                #:make-source
                #:source-dist
                #:source-project-name
                #:source-identifier
                #:source-dist-name
                #:source-initargs
                #:source-defrost-args
                #:defrost-source
                #:source=)
  (:import-from #:qlot/line
                #:trim-comment
                #:parse-qlfile-line)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p
                #:blank-qlfile-p
                #:read-sectioned-qlfile
                #:*header-line*)
  (:import-from #:qlot/source/ql-dist
                #:source-ql-dist
                #:source-ql-dist-dist-name
                #:resolve-ql-dist-sources)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:qlot-simple-error
                #:duplicate-project)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:export #:parse-qlfile
           #:parse-qlfile-lines
           #:parse-qlfile-lock
           #:parse-qlfile-line
           #:trim-comment
           #:find-lock
           #:read-qlfile-for-install
           #:read-qlfile-for-outdated))
(in-package #:qlot/parser)

(defun same-project-p (source1 source2)
  (or (string= (source-identifier source1) (source-identifier source2))
      ;; Libraries from different places can share a project name.
      ;; A dist can share its name with a library.
      (and (not (typep source1 'source-dist))
           (not (typep source2 'source-dist))
           (string= (source-project-name source1)
                    (source-project-name source2)))))

(defun parse-qlfile (file)
  "Return the sources of FILE, written in lines or in sections."
  (cond
    ((sectioned-qlfile-p file)
     (read-sectioned-qlfile file))
    ((parse-qlfile-lines file))
    ((not (blank-qlfile-p file))
     (refuse-only-comments file))))

(defun refuse-only-comments (file)
  "Refuse FILE, written in lines, which holds nothing but comments."
  (multiple-value-bind (line lineno)
      (with-open-file (in file)
        (loop for lineno from 1
              for line = (read-line in)
              ;; A BOM isn't a text.
              unless (string= "" (string-trim (list #\Space #\Tab #\Return (code-char #xFEFF)) line))
              return (values (string-right-trim '(#\Return) line) lineno)))
    (error 'qlfile-parse-failed
           :file file
           :lineno lineno
           :line line
           :error (make-condition
                   'qlot-simple-error
                   :format-control "This qlfile holds only comments. Write `~A` as a new line above this one, or run `qlot2 migrate`."
                   :format-arguments (list *header-line*)))))

(defun drop-bom (line)
  "Return LINE without its BOM if nothing but a comment follows it."
  (if (and (plusp (length line))
           (char= (char line 0) (code-char #xFEFF))
           (string= "" (string-trim '(#\Space #\Tab #\Return)
                                    (trim-comment (subseq line 1)))))
      ""
      line))

(defun parse-qlfile-lines (file)
  "Return the sources of FILE, written in lines."
  (with-open-file (in file)
    (loop with seen = '()
          for lineno from 1
          for line = (read-line in nil nil)
          while line
          for source = (handler-bind ((error
                                        (lambda (e)
                                          (error 'qlfile-parse-failed
                                                 :file file
                                                 :lineno lineno
                                                 :line line
                                                 :error e))))
                         (parse-qlfile-line (if (= lineno 1) (drop-bom line) line)))
          when source
          collect
             (let ((previous (find source seen :key #'first :test #'same-project-p)))
               (when previous
                 (destructuring-bind (previous-source previous-lineno previous-line)
                     previous
                   (error 'qlfile-parse-failed
                          :file file
                          :error
                          (make-condition 'duplicate-project
                                          :name (if (string= (source-identifier source)
                                                             (source-identifier previous-source))
                                                    (source-identifier source)
                                                    (source-project-name source))
                                          :lines (list (cons previous-lineno previous-line)
                                                       (cons lineno line))))))
               (push (list source lineno line) seen)
               source))))

(defmacro with-handling-parse-error ((file lineno) &body body)
  `(handler-bind ((error
                    (lambda (e)
                      (error 'qlfile-parse-failed
                             :lineno ,lineno
                             :file ,file
                             :error e))))
     ,@body))

(defun read-qlfile-lock (file)
  (with-handling-parse-error (file nil)   ;; Can't tell the right lineno
    (uiop:with-safe-io-syntax ()
      (uiop:read-file-forms file))))

(defun parse-qlfile-lock (file &key (test #'identity))
  (loop with lineno = 1
        for entry in (read-qlfile-lock file)
        for source = (with-handling-parse-error (file lineno)
                       (destructuring-bind (project-name . args) entry
                         (prog1
                             (when (funcall test project-name)
                               (let ((source (apply #'make-instance (getf args :class)
                                                    :project-name project-name
                                                    (getf args :initargs))))
                                 (setf (source-defrost-args source)
                                       (loop for (k v) on args by #'cddr
                                             unless (member k '(:class :initargs))
                                             append (list k v)))
                                 source))
                           ;; XXX: It could be wrong if the lock file is modified manually
                           (incf lineno (1+ (ceiling (length args) 2))))))
        when source
        collect source))

(defun rename-ql-dist (source dist-name)
  "Return the locked ql-dist SOURCE as one of the dist DIST-NAME."
  (flet ((renamed (plist)
           (list* :dist-name dist-name (uiop:remove-plist-key :dist-name plist))))
    (let ((new (apply #'make-instance (class-of source)
                      :project-name (source-project-name source)
                      (renamed (source-initargs source)))))
      (setf (source-defrost-args new) (renamed (source-defrost-args source)))
      new)))

(defun rename-locked-dists (sources lock-sources)
  "Return LOCK-SOURCES with the names SOURCES give the dists now."
  (dolist (source sources lock-sources)
    (when (and (typep source 'source-dist)
               (source-project-name source))
      (let ((name (source-project-name source)))
        (dolist (dist lock-sources)
          (let ((old-name (and (typep dist 'source-dist)
                               (string= (source-identifier source) (source-identifier dist))
                               (source-project-name dist))))
            (when (and old-name (string/= old-name name))
              (setf (source-project-name dist) name)
              (setf lock-sources
                    (mapcar (lambda (other)
                              (if (and (typep other 'source-ql-dist)
                                       (equal (source-ql-dist-dist-name other) old-name))
                                  (rename-ql-dist other name)
                                  other))
                            lock-sources)))))))))

(defun merging-lock-sources (sources lock-sources)
  (flet ((make-sources-map (sources)
           (let ((hash (make-hash-table :test 'equal)))
             (dolist (source sources)
               (setf (gethash (source-identifier source) hash) source))
             hash)))
    (let ((lock-sources-map (make-sources-map (rename-locked-dists sources lock-sources))))
      (loop for source in sources
            for lock-source = (gethash (source-identifier source)
                                       lock-sources-map)
            collect
            (cond
              ((source= source lock-source)
               (defrost-source lock-source)
               lock-source)
              (t
               source))))))

(defun find-lock (qlfile)
  (make-pathname :defaults qlfile
                 :name (file-namestring qlfile)
                 :type "lock"))

(defun read-qlfile-for-install (qlfile &key ignore-lock projects silent)
  "Read 'qlfile' (or 'qlfile.lock' if exists) and return sources.
  This adds the latest 'quicklisp' dist implicitly if no 'quicklisp' project exists in the file.
  If :ignore-lock is T, read 'qlfile' even when 'qlfile.lock' exists.
  If :projects is specified, read only those projects from qlfile.lock."
  (unless silent
    (message "Reading '~A'..." qlfile))
  (let ((default-ql-source (make-source :dist "quicklisp" (quicklisp-distinfo-url)))
        (sources (parse-qlfile qlfile))
        (qlfile-lock (and (or (not ignore-lock) projects)
                          (find-lock qlfile))))
    (unless (find "quicklisp" sources
                  :key #'source-dist-name
                  :test #'string=)
      (push default-ql-source sources))
    (resolve-ql-dist-sources
     (if (uiop:file-exists-p qlfile-lock)
         (merging-lock-sources sources
                               (parse-qlfile-lock qlfile-lock
                                                  :test (lambda (name)
                                                          (not (find name projects :test 'equal)))))
         sources)
     :sectioned (sectioned-qlfile-p qlfile))))

(defun read-qlfile-for-outdated (qlfile)
  (let ((default-ql-source (make-source :dist "quicklisp" (quicklisp-distinfo-url)))
        (sources (parse-qlfile qlfile)))
    (unless (find "quicklisp" sources
                  :key #'source-dist-name
                  :test #'string=)
      (push default-ql-source sources))
    (resolve-ql-dist-sources sources :sectioned (sectioned-qlfile-p qlfile))))
