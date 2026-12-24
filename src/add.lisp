(defpackage #:qlot/add
  (:use #:cl)
  (:import-from #:qlot/parser
                #:parse-qlfile-line)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p
                #:put-library-entry)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-identifier
                #:source=
                #:prepare-source
                #:source-initargs
                #:source-ql
                #:source-ql-upstream
                #:source-ultralisp
                #:source-ql-dist
                #:source-ql-dist-dist-name
                #:source-git
                #:source-git-remote-url
                #:source-git-ref
                #:source-git-branch
                #:source-git-tag
                #:source-github
                #:source-github-repos
                #:source-github-ref
                #:source-github-branch
                #:source-github-tag
                #:source-http
                #:source-http-url
                #:source-http-archive-md5
                #:source-local
                #:source-local-path)
  (:import-from #:qlot/utils/file
                #:replace-file-content)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:qlot-simple-error
                #:missing-projects)
  (:export #:add-project
           #:definition-entry
           #:remove-project))
(in-package #:qlot/add)

(defun check-editable (qlfile)
  "Signal an error if QLFILE is written in sections, whose entries can't be removed yet."
  (when (and (uiop:file-exists-p qlfile)
             (sectioned-qlfile-p qlfile))
    (error 'qlot-simple-error
           :format-control "'~A' is written in sections, which this command can't edit yet. Edit the file by hand and run `qlot install`."
           :format-arguments (list qlfile))))

(defun parse-definition (line qlfile)
  (handler-bind ((error
                   (lambda (e)
                     (error 'qlfile-parse-failed
                            :file qlfile
                            :lineno nil
                            :line line
                            :error e))))
    (parse-qlfile-line line)))

(defun source-entry (source)
  "Return the entry of a library SOURCE in a sectioned qlfile, or NIL if it's not a library."
  (flet ((entry (&rest plist)
           (cons (source-project-name source)
                 ;; Keys with no value are left out.
                 (loop for (key value) on plist by #'cddr
                       when value
                       append (list key value))))
         (version ()
           (getf (source-initargs source) :%version)))
    ;; Subclasses come before their superclasses.
    (typecase source
      (source-ultralisp (entry :ultralisp (version)))
      (source-ql-dist (entry :ql-dist (source-ql-dist-dist-name source)
                             :version (and (not (eq (version) :latest)) (version))))
      (source-ql (entry :ql (and (not (eq (version) :latest)) (version))))
      (source-ql-upstream (entry :ql :upstream))
      (source-git (entry :git (source-git-remote-url source)
                         :ref (source-git-ref source)
                         :branch (source-git-branch source)
                         :tag (source-git-tag source)))
      (source-github (entry :github (source-github-repos source)
                            :ref (source-github-ref source)
                            :branch (source-github-branch source)
                            :tag (source-github-tag source)))
      (source-http (entry :http (source-http-url source)
                          :md5 (source-http-archive-md5 source)))
      (source-local (entry :path (source-local-path source))))))

(defun definition-entry (words &optional qlfile)
  "Convert the WORDS of a definition, as in a line of qlfile, to a sectioned qlfile.
Return the section and the entry, or NIL for a definition that isn't of a library."
  (let ((entry (source-entry
                (parse-definition (format nil "~{~A~^ ~}" words) qlfile))))
    (when entry
      (values :overrides entry))))

(defun add-to-sections (words qlfile)
  (multiple-value-bind (section entry)
      (definition-entry words qlfile)
    (unless section
      (error 'qlot-simple-error
             :format-control "'~A' is written in sections, where this command can't add a dist yet. Edit the file by hand and run `qlot install`."
             :format-arguments (list qlfile)))
    (multiple-value-bind (content replaced)
        (put-library-entry qlfile entry)
      (if replaced
          (message "Update '~A' in '~A'." (first entry) qlfile)
          (message "Add '~A' to '~A'." (first entry) qlfile))
      (replace-file-content qlfile content))))

(defun add-to-lines (new-definition qlfile)
  (let* ((new-line (format nil "~{~A~^ ~}" new-definition))
         (new-source (parse-definition new-line qlfile))
         (lines (and (uiop:file-exists-p qlfile)
                     (uiop:read-file-lines qlfile)))
         (content
           (with-output-to-string (out)
             (let ((replaced nil))
               (prepare-source new-source)
               (loop for line in lines
                     for source = (ignore-errors (parse-qlfile-line line))
                     do (format out "~A~%"
                                (if (and source
                                         (progn
                                           (prepare-source source)
                                           (equal (source-project-name new-source)
                                                  (source-project-name source))))
                                    (progn
                                      (setf replaced t)
                                      (message "Update '~A' to '~A' in '~A'."
                                               (source-identifier new-source)
                                               new-line
                                               qlfile)
                                      new-line)
                                    line)))
               (unless replaced
                 (message "Add '~A' to '~A'." new-line qlfile)
                 (format out "~A~%" new-line))))))
    (replace-file-content qlfile content)))

(defun add-project (new-definition qlfile)
  (check-type new-definition cons)
  (if (and (uiop:file-exists-p qlfile)
           (sectioned-qlfile-p qlfile))
      (add-to-sections new-definition qlfile)
      (add-to-lines new-definition qlfile)))

(defun remove-project (targets qlfile)
  (check-type targets cons)
  (assert (every #'stringp targets))
  (check-editable qlfile)
  (let* ((lines (uiop:read-file-lines qlfile))
         (removed-projects '())
         (content
           (with-output-to-string (out)
             (dolist (line lines)
               (let ((source (ignore-errors (parse-qlfile-line line))))
                 (if (and source
                          (progn
                            (prepare-source source)
                            (find (source-project-name source) targets
                                  :test 'equal)))
                     (progn
                       (message "Remove '~A'." (source-project-name source))
                       (push (source-project-name source) removed-projects))
                     (format out "~A~%" line)))))))
    (let ((not-found (set-difference targets removed-projects
                                     :test 'string=)))
      (when not-found
        (error 'missing-projects
               :projects not-found)))
    (replace-file-content qlfile content)
    (nreverse removed-projects)))
