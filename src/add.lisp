(defpackage #:qlot/add
  (:use #:cl)
  (:import-from #:qlot/line
                #:parse-qlfile-line)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p
                #:source-entry
                #:put-entry
                #:remove-entries)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-identifier
                #:prepare-source)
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

(defun parse-definition (line qlfile)
  (handler-bind ((error
                   (lambda (e)
                     (error 'qlfile-parse-failed
                            :file qlfile
                            :lineno nil
                            :line line
                            :error e))))
    (parse-qlfile-line line)))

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

(defun remove-from-lines (targets qlfile)
  "Return the content of QLFILE without the lines of TARGETS, and the names of those removed."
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
                     (push (source-project-name source) removed-projects)
                     (format out "~A~%" line)))))))
    (values content (nreverse removed-projects))))

(defun remove-project (targets qlfile)
  (check-type targets cons)
  (assert (every #'stringp targets))
  (multiple-value-bind (content removed-projects)
      (if (sectioned-qlfile-p qlfile)
          (remove-entries qlfile targets)
          (remove-from-lines targets qlfile))
    (dolist (name removed-projects)
      (message "Remove '~A'." name))
    (let ((not-found (set-difference targets removed-projects
                                     :test 'string=)))
      (when not-found
        (error 'missing-projects
               :projects not-found)))
    (replace-file-content qlfile content)
    removed-projects))
