(defpackage #:qlot/utils/file
  (:use #:cl)
  (:import-from #:qlot/utils
                #:generate-random-string)
  (:export #:copy-directory
           #:replace-file-content))
(in-package #:qlot/utils/file)

#+(and sbcl (not win32))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defun copy-directory (dir destination &key exclude)
  (let ((files
          (remove-if (or exclude (constantly nil)) (uiop:directory-files dir))))
    (when files
      (ensure-directories-exist destination)
      (dolist (file files)
        (uiop:copy-file file
                        (merge-pathnames (file-namestring file) destination)))))
  (dolist (subdir (uiop:subdirectories dir))
    (copy-directory subdir
                    (merge-pathnames (enough-namestring subdir dir) destination)
                    :exclude exclude)))

(defun link-target (file)
  "Return the file that writing to FILE would change, following symbolic links."
  (let ((path (merge-pathnames file)))
    ;; PROBE-FILE doesn't follow a link whose target doesn't exist yet.
    #+(and sbcl (not win32))
    (loop repeat 40
          for target = (ignore-errors
                        (sb-posix:readlink (uiop:native-namestring path)))
          while target
          do (setf path (merge-pathnames (uiop:parse-native-namestring target)
                                         (uiop:pathname-directory-pathname path))))
    (or (probe-file path) path)))

(defun replace-file-content (file content)
  "Replace the content of FILE with the string CONTENT.
FILE is left untouched if the writing fails."
  (let* ((target (link-target file))
         ;; The name must not have a type, or RENAME-FILE gives it to TARGET.
         (tmp-file (merge-pathnames (format nil "qlfile-~A" (generate-random-string))
                                    (uiop:pathname-directory-pathname target))))
    (unwind-protect
         (progn
           (uiop:with-output-file (out tmp-file :if-exists :error)
             (write-string content out))
           (uiop:rename-file-overwriting-target tmp-file target))
      (uiop:delete-file-if-exists tmp-file))))
