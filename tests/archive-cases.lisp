(defpackage #:qlot-tests/archive-cases
  (:use #:cl)
  (:export #:tar-entry #:write-tarball #:read-cases #:write-case #:case-name))
(in-package #:qlot-tests/archive-cases)

(defun octets (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun tar-entry (type name &key (prefix "") (content ""))
  (assert (<= (length name) 100))
  (assert (<= (length prefix) 155))
  (let ((entry (make-array (+ 512 (* 512 (ceiling (length content) 512)))
                           :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((field (offset string)
             (replace entry (octets string) :start1 offset)))
      (field 0 name)
      (field 100 "0000644")
      (field 124 (format nil "~11,'0O" (length content)))
      (field 148 "        ")
      (field 156 (ecase type
                   (:file "0") (:directory "5") (:symlink "2")
                   (:long-name "L") (:pax "x")))
      (when (eq type :symlink)
        (field 157 "dest/before"))
      (field 257 "ustar")
      (field 263 "00")
      (field 345 prefix)
      (field 148 (format nil "~6,'0O" (reduce #'+ entry :end 512)))
      (setf (aref entry 154) 0)
      (field 512 content))
    entry))

(defun crc32 (bytes)
  (let ((crc #xffffffff))
    (loop for byte across bytes
          do (setf crc (logxor crc byte))
             (dotimes (i 8)
               (setf crc (logxor (ash crc -1) (if (oddp crc) #xedb88320 0)))))
    (logxor crc #xffffffff)))

(defun write-tarball (file entries)
  (let* ((tar (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
                     (append entries
                             (list (make-array 1024 :initial-element 0)))))
         (size (length tar)))
    (assert (< size 65536))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (flet ((little-endian (value bytes)
               (dotimes (i bytes)
                 (write-byte (ldb (byte 8 (* 8 i)) value) out))))
        (write-sequence #(#x1f #x8b 8 0 0 0 0 0 0 255) out)
        (write-byte 1 out)
        (little-endian size 2)
        (little-endian (logxor size #xffff) 2)
        (write-sequence tar out)
        (little-endian (crc32 tar) 4)
        (little-endian size 4)))
    file))

(defun read-cases (file)
  (with-open-file (in file)
    (let ((*read-eval* nil))
      (read in))))

(defun expand-root (name root)
  (let ((root (substitute #\/ #\\ (namestring root))))
    (cond
      ((string= name "{root-no-slash}") (string-right-trim "/" root))
      ((search "{root}" name)
       (let ((offset (search "{root}" name)))
         (concatenate 'string (subseq name 0 offset) root
                      (subseq name (+ offset 6)))))
      (t name))))

(defun case-name (entry root client)
  (destructuring-bind (id name carrier type qlot minitar &optional prefix) entry
    (declare (ignore id type qlot minitar))
    (let ((name (expand-root name root)))
      (if (eq carrier :prefix)
          (let ((prefix (expand-root prefix root)))
            (concatenate 'string prefix
                         (if (and (not client) (char= (char prefix (1- (length prefix))) #\/))
                             "" "/") name))
          name))))

(defun pax-record (name)
  (let* ((body (format nil " path=~A~%" name))
         (size (1+ (length body))))
    (loop for actual = (+ (length body) (length (write-to-string size)))
          until (= size actual) do (setf size actual))
    (format nil "~D~A" size body)))

(defun write-case (file entry root)
  (destructuring-bind (id name carrier type qlot minitar &optional prefix) entry
    (declare (ignore id qlot minitar))
    (let* ((name (expand-root name root))
           (content (if (eq type :file) "payload" ""))
           (entries
             (ecase carrier
               (:header (list (tar-entry type name :content content)))
               (:link (list (tar-entry :symlink name)))
               (:prefix (list (tar-entry type name :prefix (expand-root prefix root) :content content)))
               (:gnu (list (tar-entry :long-name "extension" :content (concatenate 'string name (string (code-char 0))))
                           (tar-entry type "fallback" :content content)))
               (:pax (list (tar-entry :pax "extension" :content (pax-record name))
                           (tar-entry type "fallback" :content content))))))
      (write-tarball file (append (list (tar-entry :file "before" :content "before"))
                                  entries
                                  (list (tar-entry :file "after" :content "after")))))))
