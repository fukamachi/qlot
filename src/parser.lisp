(defpackage #:qlot/parser
  (:use #:cl)
  (:import-from #:qlot/source
                #:make-source
                #:source-dist
                #:source-project-name
                #:source-identifier
                #:source-dist-name
                #:source-defrost-args
                #:defrost-source
                #:source=)
  (:import-from #:qlot/source/ql-dist
                #:resolve-ql-dist-sources)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:newer-qlot-required
                #:duplicate-project)
  (:import-from #:qlot/utils
                #:make-keyword
                #:split-with)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:export #:check-qlfile-format
           #:parse-qlfile
           #:parse-qlfile-lock
           #:parse-qlfile-line
           #:find-lock
           #:read-qlfile-for-install
           #:read-qlfile-for-outdated))
(in-package #:qlot/parser)

(defun trim-comment (value)
  (check-type value string)
  (do ((i 0 (1+ i)))
      ((= i (length value)) value)
    (let ((char (aref value i)))
      (cond
        ((char= char #\\)
         ;; Skip the next char
         (incf i))
        ((or (char= char #\#)
             (char= char #\;))
         (return (subseq value 0 i)))))))

(defun parse-qlfile-line (line)
  (flet ((canonical-line (line)
           (string-trim '(#\Space #\Tab #\Newline #\Return)
                        (trim-comment line))))
    (setf line (canonical-line line))
    (when (string= line "")
      (return-from parse-qlfile-line))

    (destructuring-bind (source-type &rest args)
        (split-with #\Space line)
      (apply #'make-source
             (make-keyword source-type)
             (mapcar (lambda (arg)
                       (if (char= (aref arg 0) #\:)
                           (make-keyword (subseq arg 1))
                           arg))
                     args)))))

(defun same-project-p (source1 source2)
  (or (string= (source-identifier source1) (source-identifier source2))
      ;; Libraries from different places can share a project name.
      ;; A dist can share its name with a library.
      (and (not (typep source1 'source-dist))
           (not (typep source2 'source-dist))
           (string= (source-project-name source1)
                    (source-project-name source2)))))

(defun skip-block-comment (in)
  "Skip the rest of a '#|' comment, whose '#' is already read from IN."
  (read-char in)
  (loop with depth = 1
        for char = (read-char in nil)
        while (and char (plusp depth))
        do (cond
             ((and (char= char #\|) (eql (peek-char nil in nil) #\#))
              (read-char in)
              (decf depth))
             ((and (char= char #\#) (eql (peek-char nil in nil) #\|))
              (read-char in)
              (incf depth)))
           (when (zerop depth)
             (return))))

(defun skip-blank (in)
  "Skip whitespace and comments from the stream IN."
  (loop while (member (peek-char t in nil) '(#\; #\#))
        do (if (and (char= (read-char in) #\#)
                    (eql (peek-char nil in nil) #\|))
               (skip-block-comment in)
               (read-line in nil))))

(defun delimiter-char-p (char)
  "Whether CHAR, or NIL for the end of a file, ends a symbol."
  (or (null char)
      (not (null (member char '(#\Space #\Tab #\Newline #\Return #\Page
                                #\" #\; #\( #\) #\' #\` #\,))))))

(defun read-declared-version (in)
  "Return the version string of a '(:qlot \"...\"' form, whose '(' is already read from IN.
The characters are compared without READ, so nothing in the file is evaluated."
  (skip-blank in)
  (when (and (loop for expected across ":qlot"
                   always (let ((char (read-char in nil)))
                            (and char (char-equal char expected))))
             (delimiter-char-p (peek-char nil in nil)))
    (skip-blank in)
    (when (eql (read-char in nil) #\")
      (let* ((rest (read-line in nil ""))
             (end (position #\" rest)))
        (and end
             (plusp end)
             (subseq rest 0 end))))))

(defun check-qlfile-format (file)
  "Signal NEWER-QLOT-REQUIRED if FILE is in the format of a newer Qlot, which starts with a list."
  (when (uiop:file-exists-p file)
    (with-open-file (in file)
      (skip-blank in)
      (when (eql (read-char in nil) #\()
        (error 'newer-qlot-required
               :file file
               :version (read-declared-version in))))))

(defun parse-qlfile (file)
  (check-qlfile-format file)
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
                         (parse-qlfile-line line))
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

(defun merging-lock-sources (sources lock-sources)
  (flet ((make-sources-map (sources)
           (let ((hash (make-hash-table :test 'equal)))
             (dolist (source sources)
               (setf (gethash (source-identifier source) hash) source))
             hash)))
    (let ((lock-sources-map (make-sources-map lock-sources)))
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
         sources))))

(defun read-qlfile-for-outdated (qlfile)
  (let ((default-ql-source (make-source :dist "quicklisp" (quicklisp-distinfo-url)))
        (sources (parse-qlfile qlfile)))
    (unless (find "quicklisp" sources
                  :key #'source-dist-name
                  :test #'string=)
      (push default-ql-source sources))
    (resolve-ql-dist-sources sources)))
