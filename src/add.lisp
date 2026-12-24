(defpackage #:qlot/add
  (:use #:cl)
  (:import-from #:qlot/parser
                #:parse-qlfile-line)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p
                #:put-entry)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-identifier
                #:source=
                #:source-dist
                #:source-distribution
                #:source-asdf
                #:source-version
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
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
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
  "Return the section and the entry of SOURCE in a sectioned qlfile."
  (labels ((entry (&rest plist)
             (values :overrides
                     (cons (source-project-name source)
                           ;; Keys with no value are left out.
                           (loop for (key value) on plist by #'cddr
                                 when value
                                 append (list key value)))))
           (version ()
             (getf (source-initargs source) :%version))
           (given-version ()
             (and (not (eq (version) :latest)) (version))))
    ;; Subclasses come before their superclasses.
    (typecase source
      (source-ultralisp (entry :ultralisp (version)))
      (source-ql-dist (entry :ql-dist (source-ql-dist-dist-name source)
                             :version (given-version)))
      (source-ql (entry :ql (given-version)))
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
      (source-local (entry :path (source-local-path source)))
      (source-asdf (values :dists (list :asdf (source-version source))))
      (source-dist
       (let ((name (source-project-name source))
             (url (source-distribution source)))
         (values :dists
                 (if (and (equal name "quicklisp")
                          (equal url (quicklisp-distinfo-url)))
                     (list :quicklisp (version))
                     (append (list :dist)
                             (and name (list name))
                             (list url)
                             (and (given-version) (list (version)))))))))))

(defun definition-entry (words &optional qlfile)
  "Convert the WORDS of a definition, as in a line of qlfile, to a sectioned qlfile.
Return the section, the entry and the source, or NIL if there's no definition."
  (let ((source (parse-definition (format nil "~{~A~^ ~}" words) qlfile)))
    (when source
      (multiple-value-bind (section entry)
          (source-entry source)
        (when section
          (values section entry source))))))

(defun add-to-sections (words qlfile dev)
  (multiple-value-bind (section entry source)
      (definition-entry words qlfile)
    (unless section
      (error 'qlot-simple-error
             :format-control "'~{~A~^ ~}' isn't a definition that can be added."
             :format-arguments (list words)))
    (when (and dev (eq section :dists))
      (error 'qlot-simple-error
             :format-control "--dev is for libraries, not for '~{~A~^ ~}'."
             :format-arguments (list words)))
    (multiple-value-bind (content replaced)
        (put-entry qlfile section entry source :dev dev)
      (let ((name (or (source-project-name source)
                      (source-identifier source))))
        (if replaced
            (message "Update '~A' in '~A'." name qlfile)
            (message "Add '~A' to '~A'." name qlfile)))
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

(defun add-project (new-definition qlfile &key dev)
  (check-type new-definition cons)
  (cond
    ((and (uiop:file-exists-p qlfile)
          (sectioned-qlfile-p qlfile))
     (add-to-sections new-definition qlfile dev))
    (dev
     (error 'qlot-simple-error
            :format-control "--dev needs a qlfile written in sections, which '~A' isn't."
            :format-arguments (list qlfile)))
    (t
     (add-to-lines new-definition qlfile))))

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
