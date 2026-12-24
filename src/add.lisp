(defpackage #:qlot/add
  (:use #:cl)
  (:import-from #:qlot/line
                #:parse-qlfile-line)
  (:import-from #:qlot/sectioned
                #:blank-qlfile-p
                #:check-not-old-qlfile
                #:new-qlfile-content
                #:source-entry
                #:put-entry
                #:remove-entries)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-identifier
                #:source-initargs
                #:source-dist
                #:prepare-source)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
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

(defun add-project (new-definition qlfile &key dev)
  "Add NEW-DEFINITION, the words of a line, to QLFILE. A missing or empty QLFILE is created."
  (check-type new-definition cons)
  (check-not-old-qlfile qlfile)
  (multiple-value-bind (section entry source)
      (definition-entry new-definition qlfile)
    (unless section
      (error 'qlot-simple-error
             :format-control "'~{~A~^ ~}' isn't a definition that can be added."
             :format-arguments (list new-definition)))
    (when (and dev (eq section :dists))
      (error 'qlot-simple-error
             :format-control "--dev is for libraries, not for '~{~A~^ ~}'."
             :format-arguments (list new-definition)))
    (multiple-value-bind (content replaced)
        (let ((new (and (blank-qlfile-p qlfile)
                        (new-qlfile-content))))
          ;; A new qlfile keeps its (:quicklisp ...) also when Quicklisp is given by its URL.
          (when (and new
                     (typep source 'source-dist)
                     (equal (source-identifier source) (quicklisp-distinfo-url)))
            (setf entry (list :quicklisp (getf (source-initargs source) :%version))))
          (put-entry qlfile section entry source :dev dev :content new))
      (let ((name (or (source-project-name source)
                      (source-identifier source))))
        (if replaced
            (message "Update '~A' in '~A'." name qlfile)
            (message "Add '~A' to '~A'." name qlfile)))
      (replace-file-content qlfile content))))

(defun remove-project (targets qlfile)
  (check-type targets cons)
  (assert (every #'stringp targets))
  (check-not-old-qlfile qlfile)
  (multiple-value-bind (content removed-projects)
      ;; An empty file has nothing to remove.
      (if (blank-qlfile-p qlfile)
          (values nil '())
          (remove-entries qlfile targets))
    (dolist (name removed-projects)
      (message "Remove '~A'." name))
    (let ((not-found (set-difference targets removed-projects
                                     :test 'string=)))
      (when not-found
        (error 'missing-projects
               :projects not-found)))
    (replace-file-content qlfile content)
    removed-projects))
