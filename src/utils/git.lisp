(defpackage #:qlot/utils/git
  (:use #:cl)
  (:import-from #:qlot/utils/shell
                #:safety-shell-command
                #:shell-command-error
                #:shell-command-error-output)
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

(defun git-fetch (directory ref &rest args)
  (safety-shell-command "git" `("-C" ,(uiop:native-namestring directory)
                                "fetch" "--depth" "1" "origin" ,ref "--quiet" ,@args))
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

(defun git-clone (remote-url destination &key checkout-to ref no-checkout (recursive t))
  (let ((shallow (not ref)))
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
            (safety-shell-command "git"
                                  `("clone"
                                    ,@(if (or ref no-checkout)
                                          '("--no-checkout")
                                          (and recursive '("--recursive")))
                                    ,@(and checkout-to
                                           `("--branch" ,checkout-to))
                                    ,@(and shallow
                                           '("--depth" "1"))
                                    "--quiet"
                                    "--config" "core.eol=lf"
                                    "--config" "core.autocrlf=input"
                                    ,remote-url
                                    ,(uiop:native-namestring destination))))
        (retry-git-clone ()
          :report "Retry to git clone the repository."
          (delete-directory-tree destination)
          (go git-cloning)))))

  (when ref
    (git-fetch destination ref)
    (git-checkout destination ref)
    (when recursive
      (safety-shell-command "git" `("-C" ,(uiop:native-namestring destination)
                                    "submodule" "update" "--init" "--recursive" "--quiet"))))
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
                (safety-shell-command "git"
                                      (list "ls-remote"
                                            remote-url
                                            ref-identifier)))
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
