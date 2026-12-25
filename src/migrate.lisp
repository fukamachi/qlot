(defpackage #:qlot/migrate
  (:use #:cl)
  (:import-from #:qlot/add
                #:definition-entry)
  (:import-from #:qlot/line
                #:trim-comment
                #:comment-text)
  (:import-from #:qlot/parser
                #:parse-qlfile-lines)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p
                #:read-file-content
                #:check-content
                #:*header-line*
                #:entry-string)
  (:import-from #:qlot/source
                #:source-identifier
                #:source-project-name
                #:source-initargs
                #:source-dist
                #:source-distribution
                #:source-asdf
                #:source-local
                #:prepare-source)
  (:import-from #:qlot/utils
                #:https-of)
  (:import-from #:qlot/utils/file
                #:replace-file-content)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:qlfile-not-found
                #:qlot-simple-error
                #:ros-command-warn)
  (:export #:migrate-qlfile))
(in-package #:qlot/migrate)

(defstruct item
  section
  entry
  source
  lineno
  line      ; the old line
  text      ; the old line without its comment
  comments  ; of the lines above
  comment)  ; of the line itself

(defun convert-line (text qlfile)
  "Return the section, the entry and the source of the old line TEXT."
  (multiple-value-bind (section entry source)
      (definition-entry (list text) qlfile)
    (unless section
      (error 'qlot-simple-error
             :format-control "This line can't be written in sections."))
    (when (typep source 'source-dist)
      (cond
        ((equal (source-identifier source) (https-of (quicklisp-distinfo-url)))
         (setf entry (list :quicklisp (getf (source-initargs source) :%version))))
        (t
         (let ((named (source-project-name source)))
           ;; A dist given only by its URL gets its name from there.
           (prepare-source source)
           (when (equal (source-project-name source) "quicklisp")
             (cond
               ;; The old form reads the default Quicklisp too, and can't install two of the name.
               ((not named)
                (let ((version (getf (source-initargs source) :%version)))
                  (error 'qlot-simple-error
                         :format-control "This dist names itself quicklisp, so it has to take the place of the default Quicklisp. Write `dist quicklisp ~A~@[ ~A~]` instead."
                         :format-arguments (list (source-identifier source)
                                                 (and (stringp version) version)))))
               ;; 'ql :all' keeps an http URL, while sections read it as https.
               ((string/= (source-distribution source) (source-identifier source))
                (error 'qlot-simple-error
                       :format-control "Sections can't fetch a dist over http. Write an https URL."))))))))
    ;; Never write what can't be read back.
    (check-content qlfile (format nil "~A~%(~(~S~) ~A)"
                                  *header-line* section (entry-string entry)))
    (values section entry source)))

(defun read-definitions (content qlfile)
  "Return the definitions of the old CONTENT, the comments at its head and those at its end."
  (let ((definitions '())
        (head '())
        (pending '()))
    (with-input-from-string (in content)
      (loop for lineno from 1
            for line = (read-line in nil)
            while line
            do (let* ((line (string-right-trim '(#\Return) line))
                      (code (trim-comment line))
                      (text (string-trim '(#\Space #\Tab) code))
                      (comment (and (< (length code) (length line))
                                    (comment-text (subseq line (length code))))))
                 (cond
                   ((string/= text "")
                    (multiple-value-bind (section entry source)
                        (handler-bind ((error
                                         (lambda (e)
                                           (error 'qlfile-parse-failed
                                                  :file qlfile
                                                  :lineno lineno
                                                  :line line
                                                  :error e))))
                          (convert-line text qlfile))
                      (push (make-item :section section
                                             :entry entry
                                             :source source
                                             :lineno lineno
                                             :line line
                                             :text text
                                             :comments (nreverse pending)
                                             :comment comment)
                            definitions))
                    (setf pending '()))
                   (comment
                    (push comment pending))
                   ;; Comments set apart from the first definition belong to the file.
                   ((not definitions)
                    (setf head (append head (nreverse pending))
                          pending '()))))))
    (if definitions
        (values (nreverse definitions) head (nreverse pending))
        (values '() (append head (nreverse pending)) '()))))

(defun quicklisp-p (definition)
  "Whether DEFINITION is the Quicklisp dist, from its own URL or from another."
  (destructuring-bind (type &optional name &rest more) (item-entry definition)
    (declare (ignore more))
    (or (eq type :quicklisp)
        (and (eq type :dist)
             (equal name "quicklisp")))))

(defun library-p (definition)
  "Whether DEFINITION is a library that dists compete with."
  (not (typep (item-source definition)
              '(or source-dist source-asdf source-local))))

;; The sections' reader would take two Quicklisps from different URLs.
(defun refuse-second-quicklisp (definitions qlfile)
  (let ((second (second (remove-if-not #'quicklisp-p definitions))))
    (when second
      (error 'qlfile-parse-failed
             :file qlfile
             :lineno (item-lineno second)
             :line (item-line second)
             :error (make-condition
                     'qlot-simple-error
                     :format-control "Quicklisp is named twice. Keep one of the two.")))))

;; Sections give Quicklisp no other name, and qlfile.lock is read by the names in it.
(defun refuse-renamed-quicklisp (definitions qlfile)
  "Refuse a ql-dist line which refers to Quicklisp by another name, telling what to write."
  (let ((names (loop for definition in definitions
                     for name = (and (quicklisp-p definition)
                                     (source-project-name (item-source definition)))
                     ;; A dist given only by the official URL has no name.
                     when (and name (string/= name "quicklisp"))
                     collect name)))
    (dolist (definition definitions)
      (destructuring-bind (project &key ql-dist version &allow-other-keys)
          (if (eq (item-section definition) :overrides)
              (item-entry definition)
              '(nil))
        (when (member ql-dist names :test #'equal)
          (error 'qlfile-parse-failed
                 :file qlfile
                 :lineno (item-lineno definition)
                 :line (item-line definition)
                 :error (make-condition
                         'qlot-simple-error
                         :format-control "Sections give the Quicklisp dist no other name than 'quicklisp'. Write `ql-dist quicklisp ~A~@[ ~A~]` instead."
                         :format-arguments (list project version))))))))

(defun warn-priorities (definitions)
  "Warn about the priorities of the old form which sections can't express."
  (loop for (definition . rest) on (reverse definitions)
        when (typep (item-source definition) 'source-dist)
        do (let* ((above (reverse rest))
                  (libraries (remove-if-not #'library-p above))
                  (dists (and (quicklisp-p definition)
                              (remove-if-not (lambda (other)
                                               (typep (item-source other) 'source-dist))
                                             above))))
             (when libraries
               (ros-command-warn "'~A' had priority over the libraries above it, but in sections they win over it:~{~%  ~A~}"
                                 (item-text definition)
                                 (mapcar #'item-text libraries)))
             (when dists
               (ros-command-warn "'~A' had priority over the dists above it, but in sections Quicklisp comes before them:~{~%  ~A~}"
                                 (item-text definition)
                                 (mapcar #'item-text dists))))))

(defun section-lines (section definitions)
  (when definitions
    (let ((lines (list (format nil "(~(~S~)" section))))
      (dolist (definition definitions)
        (dolist (comment (item-comments definition))
          (push (format nil "  ~A" comment) lines))
        (push (format nil "  ~A~@[ ~A~]"
                      (entry-string (item-entry definition))
                      (item-comment definition))
              lines))
      ;; The parenthesis never goes into a comment.
      (if (item-comment (first (last definitions)))
          (push "  )" lines)
          (setf (first lines) (format nil "~A)" (first lines))))
      (nreverse lines))))

(defun sectioned-lines (definitions head tail)
  (flet ((in-section (section)
           (remove section definitions :key #'item-section :test-not #'eq)))
    (let ((dists (in-section :dists)))
      (unless (some #'quicklisp-p dists)
        (push (make-item :section :dists
                               :entry '(:quicklisp :latest))
              dists))
      (append head
              (list *header-line*)
              (section-lines :overrides (in-section :overrides))
              (section-lines :dists dists)
              tail))))

(defun migrate-qlfile (qlfile)
  "Rewrite QLFILE, written in lines, into sections. qlfile.lock isn't touched."
  (unless (uiop:file-exists-p qlfile)
    (error 'qlfile-not-found :path qlfile))
  (when (sectioned-qlfile-p qlfile)
    ;; A file which can't be read is refused for what's wrong in it.
    (check-content qlfile (read-file-content qlfile))
    (error 'qlot-simple-error
           :format-control "'~A' is already written in sections."
           :format-arguments (list qlfile)))
  ;; Refuse what the old form itself refuses.
  (parse-qlfile-lines qlfile)
  ;; Only a file of comments gets here with a BOM.
  (let ((content (string-left-trim (list (code-char #xFEFF))
                                   (uiop:read-file-string qlfile :external-format :utf-8))))
    (multiple-value-bind (definitions head tail)
        (read-definitions content qlfile)
      (refuse-second-quicklisp definitions qlfile)
      (refuse-renamed-quicklisp definitions qlfile)
      (let ((new-content
              (format nil (if (find #\Return content)
                              "~{~A~C~%~}"
                              "~{~A~*~%~}")
                      (loop for line in (sectioned-lines definitions head tail)
                            append (list line #\Return)))))
        (check-content qlfile new-content)
        (warn-priorities definitions)
        (replace-file-content qlfile new-content)
        (message "Rewrote '~A' in sections." qlfile)))))
