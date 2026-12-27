(defpackage #:qlot/utils/shell
  (:use #:cl)
  (:import-from #:qlot/logger
                #:*debug*
                #:debug-log)
  #-sbcl
  (:import-from #:babel)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:export #:safety-shell-command
           #:shell-command-error
           #:shell-command-error-output
           #:run-lisp
           #:launch-lisp
           #:*qlot-source-directory*
           #:with-env-vars))
(in-package #:qlot/utils/shell)

(defparameter *qlot-source-directory*
  (asdf:system-source-directory :qlot))

(define-condition shell-command-error (simple-error)
  ((command :type cons
            :initarg :command)
   (code :type integer
         :initarg :code)
   (stderr :type string
           :initarg :stderr
           :reader shell-command-error-output))
  (:report
   (lambda (condition stream)
     (write-string
      (mask-credentials
       (format nil "Error while executing a shell command: ~{~S~^ ~} (Code=~D)~2%  ~A"
               (slot-value condition 'command)
               (slot-value condition 'code)
               (slot-value condition 'stderr)))
      stream))))

(defun safety-shell-command (program args &key (output :string))
  (setf args (mapcar #'princ-to-string args))
  (let ((display-args (mapcar #'mask-credentials args)))
    (debug-log "Running shell command: ~A~{ ~S~}" program display-args)
    (uiop:with-temporary-file (:pathname stderr-file
                                         :stream stderr
                                         :direction :io
                                         :element-type '(unsigned-byte 8))
      (flet ((read-stderr ()
               (let* ((octets (make-array (file-length stderr) :element-type '(unsigned-byte 8)))
                      (count (read-sequence octets stderr))
                      (text (mask-credentials
                             #+sbcl (sb-ext:octets-to-string octets :end count
                                                           :external-format '(:utf-8 :replacement #\?))
                             #-sbcl (babel:octets-to-string octets :end count :encoding :utf-8 :errorp nil))))
                 (when *debug*
                   (write-string text *error-output*)
                   (finish-output *error-output*))
                 text)))
        (handler-case
            (multiple-value-prog1
                (uiop:run-program (cons program args)
                                  :input :interactive
                                  :output output
                                  :error-output stderr-file)
              (when *debug*
                (read-stderr)))
          (uiop/run-program:subprocess-error (e)
            (error 'shell-command-error
                   :command (cons program display-args)
                   :code (uiop/run-program:subprocess-error-code e)
                   :stderr (read-stderr))))))))

(defun safety-background-command (program args &key input output)
  (setf args (mapcar #'princ-to-string args))
  (debug-log "Running a background command: ~A~{ ~S~}"
             program
             (mapcar #'mask-credentials args))
  (uiop:launch-program (cons program args)
                       :input input
                       :output output
                       :error-output :stream))

(defvar *current-lisp-path*
  (or #+ccl (car ccl:*command-line-argument-list*)
      #+sbcl (car sb-ext:*posix-argv*)
      #+allegro (car (system:command-line-arguments))
      #+clisp "clisp"
      #+cmu (car ext:*command-line-strings*)
      #+(or ecl clasp) (si:argv 0)
      #+abcl "java"))

(defvar *eval-option*
  (or
    #+ros.init "-e"
    #+ccl "--eval"
    #+sbcl "--eval"
    #+allegro "-e"
    #+clisp "-x"
    #+cmu "-eval"
    #+ecl "-eval"
    #+clasp "-e"
    #+abcl "--eval"))

(defun str (form)
  #+sbcl (declare (sb-ext:muffle-conditions sb-ext:code-deletion-note))
  (let ((*package* (find-package :cl-user)))
    (if (stringp form)
        form
        (let ((*print-case* :downcase) (*print-pretty* nil))
          (prin1-to-string form)))))

(defun -e (form)
  (list *eval-option* (str form)))

(defun default-args ()
  (append
    (-e "(require 'asdf)")
    (-e
      `(setf *debugger-hook*
             (lambda (cl-user::c cl-user::parent)
               (declare (ignore cl-user::parent))
               (write-string
                (let ((cl-user::text
                        (with-output-to-string (cl-user::out)
                          (princ cl-user::c cl-user::out)
                          (fresh-line cl-user::out)
                          ,@(and *debug*
                                 '((uiop:print-backtrace :stream cl-user::out
                                                         :condition cl-user::c))))))
                  (handler-case
                      (progn
                        ;; The error can come before Qlot is loaded, or without it
                        (unless (uiop:find-symbol* '#:mask-credentials '#:qlot/credentials nil)
                          (let ((*standard-output* (make-broadcast-stream))
                                (*error-output* (make-broadcast-stream)))
                            (load ,(merge-pathnames #P"src/credentials.lisp"
                                                    *qlot-source-directory*))))
                        (uiop:symbol-call '#:qlot/credentials '#:mask-credentials cl-user::text))
                    ;; Not the text, which can have credentials
                    (error ()
                      (format nil "Error of type ~S~%" (type-of cl-user::c)))))
                *error-output*)
               (finish-output *error-output*)
               (uiop:quit -1))))))

(defun build-command-args (forms &key systems source-registry)
  (append
   (default-args)

   (when source-registry
     (-e `(push ,source-registry asdf:*central-registry*)))

   (-e '(setf asdf::*default-source-registries*
         (quote (asdf::environment-source-registry
                 asdf::system-source-registry
                 asdf::system-source-registry-directory))))

   (loop for system in systems
         append (-e
                 `(if (find :quicklisp *features*)
                      (uiop:symbol-call :ql :quickload ,system :silent t)
                      (let ((*standard-output* (make-broadcast-stream))
                            (*error-output* (make-broadcast-stream))
                            (*trace-output* (make-broadcast-stream)))
                        (asdf:load-system ,system)))))

   (loop for form in forms
         append (-e
                 (if (pathnamep form)
                     `(load ,form)
                     form)))))

#+ros.init
(defun precommand-options ()
  '("+Q"))

#-ros.init
(defun precommand-options ()
  #+abcl `("-jar" ,(uiop:native-namestring
                    (first (pathname-device ext:*lisp-home*))))

  #+ccl '("--no-init" "--quiet" "--batch")
  #+sbcl '("--noinform" "--no-sysinit" "--no-userinit" "--non-interactive")
  #+allegro '("--qq")
  #+clisp '("-norc" "--quiet" "--silent" "-on-error" "exit")
  #+cmu '("-noinit")
  #+ecl '("-norc")
  #+clasp '("--noinform" "--norc" "--non-interactive")
  #+abcl '("--noinform" "--noinit"))

#+ros.init
(defun postcommand-options () nil)

#-ros.init
(defun postcommand-options ()
  (-e
   (quote
    #+ccl (ccl:quit)
    #+sbcl (sb-ext:exit)
    #+allegro (excl:exit :quiet t)
    #+clisp (ext:quit)
    #+cmucl (unix:unix-exit)
    #+ecl (ext:quit)
    #+abcl (ext:quit)
    #-(or ccl sbcl allegro clisp cmucl ecl abcl) (cl-user::quit))))

(defun command-options (forms args)
  (append
   (precommand-options)
   (apply #'build-command-args forms args)
   (postcommand-options)))

(defun launch-lisp (forms &rest args &key systems source-registry)
  (declare (ignore systems source-registry))
  (safety-background-command
   #-ros.init *current-lisp-path*
   #+ros.init (or (ros:opt "wargv0")
                  (ros:opt "argv0"))
   (command-options forms args)
   :input :stream
   :output :stream))

(defun run-lisp (forms &rest args &key systems source-registry (output :interactive))
  (declare (ignore systems source-registry))
  (remf args :output)
  (safety-shell-command #-ros.init *current-lisp-path*
                        #+ros.init (or (ros:opt "wargv0")
                                       (ros:opt "argv0"))
                        (command-options forms args)
                        :output output))

(defun call-with-env-var (name value fn)
  (let ((current-value (uiop:getenv name)))
    (unwind-protect
         (progn
           (setf (uiop:getenv name) value)
           (funcall fn))
      (setf (uiop:getenv name) (or current-value "")))))

(defun call-with-env-vars (bindings fn)
  (funcall
   (reduce (lambda (fn binding)
             (destructuring-bind (name value) binding
               (lambda () (call-with-env-var name value fn))))
           bindings
           :initial-value fn)))

(defmacro with-env-vars (bindings &body body)
  `(call-with-env-vars (list ,@(loop for (name value) in bindings
                                     collect `(list ,name ,value)))
                       (lambda () ,@body)))
