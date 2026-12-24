(defpackage #:qlot/color
  (:use #:cl)
  (:export #:*enable-color*
           #:color-text))
(in-package #:qlot/color)

(defvar *enable-color* nil)

(defun color-code (color)
  (ecase color
    (:gray "38;5;8")
    (:red 31)
    (:green 32)
    (:yellow 33)))

(defun color-text (color-name control &rest arguments)
  (check-type color-name keyword)
  ;; Without arguments, CONTROL is finished text which may contain "~".
  (let ((text (if arguments
                  (apply #'format nil control arguments)
                  control)))
    (if *enable-color*
        (format nil "~C[~Am~A~C[0m"
                #\Esc
                (color-code color-name)
                text
                #\Esc)
        text)))
