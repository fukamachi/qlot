(defpackage #:qlot/add
  (:use #:cl)
  (:import-from #:qlot/parser
                #:parse-qlfile-line
                #:check-qlfile-format)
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
                #:missing-projects)
  (:export #:add-project
           #:remove-project))
(in-package #:qlot/add)

(defun add-project (new-definition qlfile)
  (check-type new-definition cons)
  (check-qlfile-format qlfile)
  (let* ((new-line (format nil "~{~A~^ ~}" new-definition))
         (new-source (handler-bind ((error
                                      (lambda (e)
                                        (error 'qlfile-parse-failed
                                               :file qlfile
                                               :lineno nil
                                               :line new-line
                                               :error e))))
                       (parse-qlfile-line new-line)))
         (lines (and (uiop:file-exists-p qlfile)
                     (uiop:read-file-lines qlfile)))
         (content
           (with-output-to-string (out)
             (let ((replaced nil))
               (prepare-source new-source)
               (loop for line in lines
                     for source =
                       ;; A line that doesn't parse, such as a comment, is kept as it is.
                       ;; This also hides the error of a mistyped source line.
                       #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
                       (ignore-errors (parse-qlfile-line line))
                     do (format out "~A~%"
                                (cond
                                  ((when source
                                     (prepare-source source)
                                     (equal (source-project-name new-source)
                                            (source-project-name source)))
                                   (setf replaced t)
                                   (message "Update '~A' to '~A' in '~A'."
                                            (source-identifier new-source)
                                            new-line
                                            qlfile)
                                   new-line)
                                  (t
                                   line))))
               (unless replaced
                 (message "Add '~A' to '~A'." new-line qlfile)
                 (format out "~A~%" new-line))))))
    (replace-file-content qlfile content)))

(defun remove-project (targets qlfile)
  (check-type targets cons)
  (assert (every #'stringp targets))
  (check-qlfile-format qlfile)
  (let* ((lines (uiop:read-file-lines qlfile))
         (removed-projects '())
         (content
           (with-output-to-string (out)
             (dolist (line lines)
               (let ((source (ignore-errors (parse-qlfile-line line))))
                 ;; A line that doesn't parse, such as a comment, is kept as it is.
                 ;; This also hides the error of a mistyped source line.
                 #+mallet (declare (mallet:suppress :no-ignore-errors))
                 (cond
                   ((when source
                      (prepare-source source)
                      (find (source-project-name source) targets
                            :test 'equal))
                    (message "Remove '~A'." (source-project-name source))
                    (push (source-project-name source) removed-projects))
                   (t
                    (format out "~A~%" line))))))))
    (let ((not-found (set-difference targets removed-projects
                                     :test 'string=)))
      (when not-found
        (error 'missing-projects
               :projects not-found)))
    (replace-file-content qlfile content)
    (nreverse removed-projects)))
