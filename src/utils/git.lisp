(defpackage #:qlot/utils/git
  (:use #:cl)
  (:import-from #:qlot/utils/shell
                #:safety-shell-command
                #:shell-command-error
                #:shell-command-error-output)
  (:import-from #:qlot/utils/tmp
                #:tmp-directory
                #:delete-tmp-directory)
  (:import-from #:qlot/credentials
                #:string-octets
                #:*url-secrets*
                #:url-secrets-table
                #:mask-credentials)
  (:import-from #:qlot/local-init/cache-core
                #:delete-directory-tree)
  (:import-from #:qlot/utils
                #:split-with
                #:starts-with)
  (:export #:git-switch-tag
           #:git-clone
           #:create-git-tarball
           #:git-ref
           #:git-committed-date))
(in-package #:qlot/utils/git)

(defparameter *git-http-user* "qlot-access")
(defvar *windows-input-p* #+(or win32 mswindows) t #-(or win32 mswindows) nil)

(defun http-url-parts (url)
  (let ((scheme-end (cond ((eql 0 (search "http://" url :test #'char-equal)) 7)
                          ((eql 0 (search "https://" url :test #'char-equal)) 8))))
    (when scheme-end
      (let* ((authority-end (or (position-if (lambda (char) (find char "/?#"))
                                              url :start scheme-end)
                                (length url)))
             (at (position #\@ url :start scheme-end :end authority-end :from-end t)))
        (values scheme-end authority-end at)))))

(defun git-http-url (url)
  (multiple-value-bind (start end at) (http-url-parts url)
    (declare (ignore end))
    (cond (at
           (let ((colon (position #\: url :start start :end at)))
             (values (concatenate 'string (subseq url 0 start) *git-http-user* (subseq url at))
                     (subseq url start (or colon at))
                     (and colon (subseq url (1+ colon) at)))))
          (t (values url nil nil)))))

(defun git-http-key (url &optional submodule)
  (multiple-value-bind (start end at) (http-url-parts url)
    (when start
      (concatenate 'string (subseq url 0 start)
                   (if submodule (concatenate 'string *git-http-user* "@") "")
                   (subseq url (if at (1+ at) start) end)))))

(defun git-access-directory ()
  (if *windows-input-p*
      (tmp-directory "qlot-git-")
      (let* ((template (uiop:native-namestring
                        (merge-pathnames "qlot-git-XXXXXX" (uiop:temporary-directory))))
             (name #+(and sbcl (not (or win32 mswindows))) (sb-posix:mkdtemp template)
                   #-(and sbcl (not (or win32 mswindows)))
                   (string-right-trim '(#\Newline #\Return)
                                      (uiop:run-program (list "mktemp" "-d" template) :output :string))))
        (uiop:parse-native-namestring (concatenate 'string name "/")))))

(defun write-git-access-file (file user value)
  (let ((name (string-octets user :decode t))
        (data (and value (string-octets value :decode t))))
    (when (or (find 10 name) (find 10 data) (find 0 name) (find 0 data))
      (error "Invalid HTTP URL userinfo."))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :error)
      (unless *windows-input-p*
        (uiop:run-program (list "chmod" "600" (uiop:native-namestring file))))
      (write-sequence (string-octets "username=") out)
      (write-sequence name out)
      (write-byte 10 out)
      (when value
        (write-sequence (string-octets "password=") out)
        (write-sequence data out)
        (write-byte 10 out)))))

(defun git-sh-path (file)
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for char across (uiop:native-namestring file)
          do (cond ((char= char #\') (write-string "'\\''" out))
                   ((and *windows-input-p* (char= char #\\)) (write-char #\/ out))
                   (t (write-char char out))))
    (write-char #\' out)))

(defun git-access-helper (file single)
  (let ((path (git-sh-path file)))
    (if single
        (format nil "!f() { test \"$1\" = get || return 0;
IFS= read -r original < ~A || return 1;
reply=$({ while IFS= read -r line && test -n \"$line\"; do
case \"$line\" in (username=*|password=*) ;; (*) printf '%s\\n' \"$line\";; esac; done;
printf '%s\\n\\n' \"$original\"; } |
(unset GIT_CONFIG_PARAMETERS; GIT_ASKPASS= SSH_ASKPASS= GIT_TERMINAL_PROMPT=0 git -c core.askPass= credential fill) 2>/dev/null);
name=; value=;
while IFS= read -r line; do case \"$line\" in
(username=*) name=$line;; (password=*) value=$line;; esac; done <<EOF
$reply
EOF
if test \"$name\" = \"$original\" && test -n \"${value#password=}\"; then
printf '%s\\n%s\\n' \"$original\" \"$value\";
else printf '%s\\npassword=\\n' \"$original\"; fi; }; f" path)
        (format nil "!f() { if test \"$1\" = get; then cat ~A; fi; }; f" path))))

(defun git-redirect-options (url key directory-args)
  (multiple-value-bind (output stderr status)
      (uiop:run-program (append (list "git") directory-args
                                (list "config" "--get-urlmatch" "http.followRedirects" url))
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore output))
    (case status
      (0 nil)
      (1 (list "-c" (format nil "http.~A.followRedirects=true" key)))
      (otherwise (error "Unable to read git configuration: ~A" (mask-credentials stderr))))))

(defun call-with-git-access (remote-url function &key directory submodule)
  (let ((*url-secrets* (url-secrets-table remote-url)))
    (call-with-git-access-options remote-url function directory submodule)))

(defun call-with-git-access-options (remote-url function directory submodule)
  (multiple-value-bind (url user value) (git-http-url remote-url)
    (unless user
      (return-from call-with-git-access-options (funcall function url nil)))
    (let* ((directory-args (when directory (list "-C" (uiop:native-namestring directory))))
           (effective-url (string-right-trim '(#\Newline #\Return)
                                           (safety-shell-command "git"
                                                                 (append directory-args
                                                                         (list "ls-remote" "--get-url" url)))))
           (key (git-http-key effective-url submodule)))
      (unless key
        (return-from call-with-git-access-options (funcall function url nil)))
      (#+(and sbcl (not (or win32 mswindows))) sb-sys:without-interrupts
       #-(and sbcl (not (or win32 mswindows))) progn
        (let ((tmp (git-access-directory)))
          (unwind-protect
               (#+(and sbcl (not (or win32 mswindows))) sb-sys:with-local-interrupts
                #-(and sbcl (not (or win32 mswindows))) progn
                 (unless *windows-input-p*
                   (uiop:run-program (list "chmod" "700" (uiop:native-namestring tmp))))
                 (let ((file (merge-pathnames "input" tmp))
                       (option (format nil "credential.~A.helper=" key)))
                   (write-git-access-file file user value)
                   (funcall function url
                            (append (list "-c" option
                                          "-c" (concatenate 'string option (git-access-helper file (null value))))
                                    (git-redirect-options effective-url (git-http-key effective-url) directory-args)))))
            (delete-tmp-directory tmp)))))))

(defun git-fetch (directory ref &optional options)
  (safety-shell-command "git" `(,@options "-C" ,(uiop:native-namestring directory)
                                "fetch" "--depth" "1" "origin" ,ref "--quiet"))
  (values))

(defun git-checkout (directory ref)
  (safety-shell-command "git" `("-C" ,(uiop:native-namestring directory)
                                "checkout" ,ref "--quiet"))
  (values))

(defun git-switch-tag (directory tag)
  (safety-shell-command "git" `("-C" ,(uiop:native-namestring directory)
                                "fetch" "--depth" "1" "origin" "tag" ,tag "--quiet"))
  (git-checkout directory tag)
  (values))

(defun git-update-submodules (remote-url destination)
  (call-with-git-access remote-url
                        (lambda (url options)
                          (declare (ignore url))
                          (safety-shell-command "git" `(,@options "-C" ,(uiop:native-namestring destination)
                                                        "submodule" "update" "--init" "--recursive" "--quiet")))
                        :directory destination :submodule t))

(defun git-clone (remote-url destination &key checkout-to ref no-checkout (recursive t))
  (let ((shallow (not ref))
        (separate-submodules (nth-value 1 (git-http-url remote-url))))
    (tagbody git-cloning
      (when (uiop:directory-exists-p destination)
        #+(or mswindows win32)
        (uiop:run-program (list "attrib"
                                "-r" "-h"
                                (format nil "~A*.*" (uiop:native-namestring destination))
                                "/s" "/d")
                          :error-output *error-output*
                          :ignore-error-status t)
        (delete-directory-tree destination))
      (restart-case
          (handler-bind ((shell-command-error
                           (lambda (e)
                             (when (and shallow
                                        (starts-with "fatal: dumb http transport does not support shallow capabilities"
                                                     (shell-command-error-output e)))
                               (setf shallow nil)
                               (go git-cloning)))))
            (call-with-git-access
             remote-url
             (lambda (url options)
               (safety-shell-command "git"
                                  `(,@options "clone"
                                    ,@(if (or ref no-checkout)
                                          '("--no-checkout")
                                          (and recursive (not separate-submodules) '("--recursive")))
                                    ,@(and checkout-to
                                           `("--branch" ,checkout-to))
                                    ,@(and shallow
                                           '("--depth" "1"))
                                    "--quiet"
                                    "--config" "core.eol=lf"
                                    "--config" "core.autocrlf=input"
                                    ,url
                                    ,(uiop:native-namestring destination)))))
            (when (and separate-submodules recursive (not ref) (not no-checkout))
              (git-update-submodules remote-url destination)))
        (retry-git-clone ()
          :report "Retry to git clone the repository."
          (delete-directory-tree destination)
          (go git-cloning))))
    (when ref
      (call-with-git-access remote-url
                            (lambda (url options)
                              (declare (ignore url))
                              (git-fetch destination ref options))
                            :directory destination)
      (git-checkout destination ref)
      (when recursive
        (git-update-submodules remote-url destination))))
  (values))

(defun create-git-tarball (project-directory destination ref)
  (check-type project-directory pathname)
  (check-type destination pathname)
  (check-type ref string)
  (let ((prefix (car (last (pathname-directory project-directory)))))
    (safety-shell-command "git"
                          `("-C" ,(uiop:native-namestring project-directory)
                            "archive" "--format=tar.gz" ,(format nil "--prefix=~A/" prefix)
                            ,ref
                            "-o" ,(uiop:native-namestring destination)))
    destination))

(defun git-ref (remote-url &optional (ref-identifier "HEAD") tag-p)
  "Return the object name of REF-IDENTIFIER in REMOTE-URL.
A branch is preferred to a tag of the same name, unless TAG-P is true."
  (let ((output
          (handler-case
              (let ((*standard-output* (make-broadcast-stream)))
                (call-with-git-access remote-url
                                      (lambda (url options)
                                        (safety-shell-command "git"
                                                              (append options (list "ls-remote" url ref-identifier))))))
            (shell-command-error (e)
              (warn (princ-to-string e))
              (error "No git references named '~A'." ref-identifier)))))
    ;; `git ls-remote` also lists refs which only end with the name,
    ;; such as refs/heads/backup/main for "main".
    (let ((refs (with-input-from-string (in output)
                  (loop for line = (read-line in nil)
                        while line
                        collect (split-with #\Tab (string-right-trim '(#\Return) line))))))
      (or (loop for prefix in (if tag-p
                                  '("refs/tags/" "refs/heads/" "")
                                  '("refs/heads/" "refs/tags/" ""))
                for name = (concatenate 'string prefix ref-identifier)
                for ref = (find name refs :key #'second :test #'equal)
                when ref
                  return (first ref))
          (error "No git references named '~A'." ref-identifier)))))

(defun git-committed-date (repository-dir)
  (parse-integer
   (string-right-trim '(#\Newline #\Return)
                      (safety-shell-command "git" `("-C" ,(uiop:native-namestring repository-dir)
                                                    "log" "-1" "--format=%ct" "HEAD")))))
