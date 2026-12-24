(defpackage #:qlot/line
  (:use #:cl)
  (:import-from #:qlot/source
                #:make-source)
  (:import-from #:qlot/utils
                #:make-keyword
                #:split-with)
  (:export #:trim-comment
           #:comment-text
           #:parse-qlfile-line))
(in-package #:qlot/line)

;;; A line of a qlfile written in lines.

(defun trim-comment (value)
  (check-type value string)
  (do ((i 0 (1+ i)))
      ((<= (length value) i) value)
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

(defun comment-text (comment)
  "Return the old COMMENT, which starts with its '#' or ';', as a ';;' comment."
  (format nil ";;~@[ ~A~]"
          (let ((text (string-trim '(#\Space #\Tab)
                                   (string-left-trim '(#\# #\;) comment))))
            (and (string/= text "") text))))
