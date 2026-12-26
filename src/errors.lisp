(defpackage #:qlot/errors
  (:use #:cl)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:export #:qlot-error
           #:qlot-simple-error
           #:archive-md5-mismatch
           #:unsafe-archive-entry
           #:unsafe-archive-entry-name
           #:unsafe-archive-entry-reason
           #:unknown-source
           #:invalid-definition
           #:invalid-project-name
           #:duplicate-project
           #:qlfile-parse-failed
           #:newer-qlot-required
           #:newer-qlot-required-version
           #:missing-projects
           #:unnecessary-projects
           #:outdated-projects
           #:qlfile-not-found
           #:qlfile-lock-not-found
           #:qlot-directory-not-found
           #:qlot-directory-invalid
           #:github-ratelimit-error
           #:github-ratelimit-retry-after
           #:ros-command-error
           #:command-not-found
           #:qlot-warning
           #:qlot-simple-warning
           #:ros-command-warn))
(in-package #:qlot/errors)

(define-condition qlot-error (error) ())

(define-condition qlot-simple-error (qlot-error simple-error) ())

;; Signaled by local-init/qlot-30-cache.lisp
(define-condition archive-md5-mismatch (qlot-simple-error) ())

(define-condition unsafe-archive-entry (qlot-error)
  ((name :initarg :name
         :reader unsafe-archive-entry-name)
   (reason :initarg :reason
           :initform nil
           :reader unsafe-archive-entry-reason)
   (source-name :initarg :source-name
                :initform nil))
  (:report (lambda (condition stream)
             (with-slots (name source-name reason) condition
               (format stream "The archive~@[ of '~A'~] has an entry with an unsafe name: '~A'~@[ (~A)~]"
                       source-name name reason)))))

(define-condition qlot-syntax-error (qlot-error) ())

(define-condition unknown-source (qlot-syntax-error)
  ((name :initarg :name))
  (:report (lambda (condition stream)
             (format stream "Unknown source: ~A"
                     (slot-value condition 'name)))))

(define-condition invalid-definition (qlot-syntax-error)
  ((source :initarg :source)
   (usage :initarg :usage
          :initform nil)
   (reason :initarg :reason
           :initform nil))
  (:report (lambda (condition stream)
             (format stream "Invalid definition of '~(~A~)'.~@[~%[usage] ~A~]"
                     (slot-value condition 'source)
                     (slot-value condition 'usage)))))

(define-condition invalid-project-name (qlot-syntax-error)
  ((name :initarg :name)
   (reason :initarg :reason
           :initform nil))
  (:report (lambda (condition stream)
             (with-slots (name reason) condition
               (format stream "~A: ~A" reason name)))))

(define-condition duplicate-project (qlot-syntax-error)
  ((name :initarg :name)
   (lines :initarg :lines
          :documentation "A list of (line number . line) of the qlfile"))
  (:report (lambda (condition stream)
             (with-slots (name lines) condition
               (format stream "Duplicate project: ~A~%~:{  line ~A: ~A~%~}Remove one of them from the qlfile."
                       name
                       (loop for (lineno . line) in lines
                             collect (list lineno (string-right-trim '(#\Return) line))))))))

(define-condition qlfile-parse-failed (qlot-error)
  ((file :initarg :file)
   (lineno :initarg :lineno
           :initform nil)
   (line :initarg :line
         :initform nil)
   (error :initarg :error))
  (:report (lambda (condition stream)
             (with-slots (file lineno line error) condition
               (format stream "Error raised while parsing '~A'~@[ at line ~A~]:~2%~@[  ~A~2%~]~A"
                       file lineno line error)))))

(define-condition newer-qlot-required (qlot-error)
  ((file :initarg :file)
   (version :initarg :version
            :initform nil
            :reader newer-qlot-required-version))
  (:report (lambda (condition stream)
             (with-slots (file version) condition
               (format stream "'~A' is for a newer Qlot. This project needs ~:[a newer Qlot.~;~:*Qlot ~A or newer. Its command is qlot2.~]"
                       file version)))))

(define-condition missing-projects (qlot-error)
  ((projects :initarg :projects))
  (:report (lambda (condition stream)
             (with-slots (projects) condition
               (format stream "The following libraries are missing:~%~{ * ~A~^~%~}"
                       projects)))))

(define-condition unnecessary-projects (qlot-error)
  ((projects :initarg :projects))
  (:report (lambda (condition stream)
             (with-slots (projects) condition
               (format stream "The following libraries need to be removed:~%~{ * ~A~^~%~}"
                       projects)))))

(define-condition outdated-projects (qlot-error)
  ((projects :initarg :projects))
  (:report (lambda (condition stream)
             (with-slots (projects) condition
               (format stream "New updates found for the following libraries:~%~{ * ~A~^~%~}"
                       projects)))))

(define-condition file-not-found (qlot-error)
  ((path :initarg :path))
  (:report (lambda (condition stream)
             (with-slots (path) condition
               (format stream "File not found: ~A" path)))))

(define-condition qlfile-not-found (file-not-found)
  ()
  (:report (lambda (condition stream)
             (with-slots (path) condition
               (format stream "qlfile not found: ~A" path)))))

(define-condition qlfile-lock-not-found (file-not-found)
  ()
  (:report (lambda (condition stream)
             (with-slots (path) condition
               (format stream "qlfile.lock not found: ~A" path)))))

(define-condition qlot-directory-not-found (file-not-found)
  ()
  (:report (lambda (condition stream)
             (with-slots (path) condition
               (format stream "Directory '~A' does not exist." path)))))

(define-condition qlot-directory-invalid (file-not-found)
  ()
  (:report (lambda (condition stream)
             (with-slots (path) condition
               (format stream "Directory '~A' is not valid." path)))))

(define-condition github-ratelimit-error (qlot-error)
  ((repos :type string
          :initarg :repos
          :documentation "Repository identifier (ex. fukamachi/dexador)")
   (retry-after :type integer
                :initarg :retry-after
                :reader github-ratelimit-retry-after
                :documentation "Time that has to wait in seconds.")
   (token-used :type boolean
               :initarg :token-used
               :initform nil
               :documentation "GITHUB_TOKEN is set or not")
   (http-error :initarg :http-error
               :documentation "A raw error object returned from Dexador"))
  (:report (lambda (condition stream)
             (with-slots (repos token-used)
                 condition
               (format stream "Exceeded the rate limit of GitHub API during access to '~A'. Retry after ~D seconds.~@[~%TIPS: Using a personal access token will increase the limit. Set it to an environment variable 'GITHUB_TOKEN'.~]"
                       repos
                       (github-ratelimit-retry-after condition)
                       (not token-used))))))

(define-condition ros-command-error (qlot-error)
  ((message :initarg :message))
  (:report (lambda (condition stream)
             (princ (slot-value condition 'message) stream))))

(defun ros-command-error (format-control &rest format-arguments)
  (error 'ros-command-error
         :message (apply #'format nil format-control format-arguments)))

(define-condition command-not-found (ros-command-error)
  ((command :initarg :command))
  (:report (lambda (condition stream)
             (format stream "Command not found: ~A" (slot-value condition 'command)))))

(define-condition qlot-warning (warning) ())

(define-condition qlot-simple-warning (qlot-warning simple-warning) ())

;; A message can have a URL or a line of the qlfile.
(defmethod print-object :around ((condition qlot-error) stream)
  (write-string (mask-credentials
                 (with-output-to-string (out) (call-next-method condition out)))
                stream))

(defmethod print-object :around ((condition qlot-warning) stream)
  (write-string (mask-credentials
                 (with-output-to-string (out) (call-next-method condition out)))
                stream))

(defun ros-command-warn (format-control &rest format-arguments)
  (restart-case
      (error 'qlot-simple-warning
             :format-control format-control
             :format-arguments format-arguments)
    (continue ())))
