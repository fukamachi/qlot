(defpackage #:qlot/utils/file
  (:use #:cl)
  (:import-from #:qlot/local-init/cache-core
                #:copy-directory)
  (:import-from #:qlot/utils
                #:generate-random-string)
  (:export #:copy-directory
           #:replace-file-content
           #:replace-file-from-file))
(in-package #:qlot/utils/file)

#+(and sbcl (not win32))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defun link-target (file)
  "Return the file that writing to FILE would change, following symbolic links."
  (let ((path (merge-pathnames file)))
    ;; PROBE-FILE doesn't follow a link whose target doesn't exist yet.
    #+(and sbcl (not win32))
    (loop repeat 40
          for target =
            ;; READLINK fails on a file that isn't a symbolic link, which ends the loop.
            ;; Any other failure of it ends the loop too.
            #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
            (ignore-errors
              (sb-posix:readlink (uiop:native-namestring path)))
          while target
          do (setf path (merge-pathnames (uiop:parse-native-namestring target)
                                         (uiop:pathname-directory-pathname path))))
    (or (probe-file path) path)))

(defun file-mode (file)
  "Return the permission bits of FILE, or NIL if there is no file or they can't be kept."
  #-(and sbcl (not win32))
  (declare (ignore file))
  #+(and sbcl (not win32))
  (when (uiop:file-exists-p file)
    (logand (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring file)))
            #o7777)))

(defun change-file-mode (file mode)
  #-(and sbcl (not win32))
  (declare (ignore file mode))
  #+(and sbcl (not win32))
  (sb-posix:chmod (uiop:native-namestring file) mode))

(defun create-private-file (file)
  "Create FILE, which must not exist, as an empty file that only its owner can read."
  #-(and sbcl (not win32))
  (declare (ignore file))
  #+(and sbcl (not win32))
  (sb-posix:close
   (sb-posix:open (uiop:native-namestring file)
                  (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl)
                  #o600))
  ;; The umask may have taken away the owner's permission to write.
  (change-file-mode file #o600))

(defun replace-file-using (file write-content)
  (let* ((target (link-target file))
         (mode (file-mode target))
         ;; The name must not have a type, or RENAME-FILE gives it to TARGET.
         (tmp-file (merge-pathnames (format nil "qlfile-~A" (generate-random-string))
                                    (uiop:pathname-directory-pathname target))))
    (unwind-protect
         (progn
           (when mode
             (create-private-file tmp-file))
           (funcall write-content tmp-file mode)
           (when mode
             (change-file-mode tmp-file mode))
           (uiop:rename-file-overwriting-target tmp-file target))
      (uiop:delete-file-if-exists tmp-file))))

(defun replace-file-content (file content)
  "Replace the content of FILE with the string CONTENT.
FILE is left untouched if the writing fails.
On SBCL except Windows, an existing FILE keeps its permission bits."
  (replace-file-using file
                      (lambda (tmp-file mode)
                        (uiop:with-output-file (out tmp-file :if-exists (if mode :overwrite :error))
                          (write-string content out)))))

(defun replace-file-from-file (file source)
  (replace-file-using file
                      (lambda (tmp-file mode)
                        (with-open-file (in source :element-type '(unsigned-byte 8))
                          (with-open-file (out tmp-file :direction :output
                                                        :element-type '(unsigned-byte 8)
                                                        :if-exists (if mode :overwrite :error))
                            (uiop:copy-stream-to-stream in out :element-type '(unsigned-byte 8)))))))
