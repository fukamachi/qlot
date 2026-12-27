(defpackage #:qlot/cli
  (:use #:cl)
  (:import-from #:qlot/logger
                #:message
                #:debug-log
                #:print-condition-backtrace
                #:*logger-message-stream*
                #:*terminal*
                #:clear-whisper
                #:enable-linewrap)
  (:import-from #:qlot/errors
                #:missing-projects
                #:unnecessary-projects
                #:outdated-projects
                #:qlfile-not-found
                #:qlfile-lock-not-found
                #:qlot-directory-not-found
                #:qlot-directory-invalid)
  (:import-from #:qlot/color
                #:*enable-color*
                #:color-text)
  (:import-from #:qlot/credentials
                #:mask-credentials)
  (:import-from #:qlot/utils/cli
                #:exec
                #:command-line-arguments
                #+(and sbcl (not win32)) #:*install-workers-alive-predicate*
                #:no-such-program)
  (:import-from #:qlot/utils/file
                #:replace-file-from-file)
  (:import-from #:qlot/utils/project
                #:*default-qlfile*
                #:find-project-root
                #:check-local-quicklisp
                #:local-quicklisp-home)
  (:import-from #:qlot/utils
                #:split-with
                #:ensure-cons
                #:ensure-package-loaded
                #:starts-with
                #:generate-random-string)
  #+sbcl
  (:import-from #:sb-posix)
  (:export #:qlot-command
           #:main))
(in-package #:qlot/cli)

(defun print-colored-message (color control args)
  ;; Without arguments, CONTROL is finished text which may contain "~".
  (let ((text (if args
                  (apply #'format nil control args)
                  control)))
    (princ (color-text color (mask-credentials text))
           *error-output*)
    (fresh-line *error-output*)))

(defun error-message (control &rest args)
  (print-colored-message :red control args))

(defun warn-message (control &rest args)
  (print-colored-message :yellow control args))

(defun open-new-private-file (path)
  "Open PATH for output, readable by its owner only. Return NIL if anything, a broken link
included, has the name already."
  #+(and sbcl (not win32))
  (handler-case
      (sb-sys:make-fd-stream
       (sb-posix:open (uiop:native-namestring path)
                      (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly)
                      #o600)
       :output t :buffering :full :external-format '(:utf-8 :replacement #\?) :file (uiop:native-namestring path)
       :auto-close t)
    (sb-posix:syscall-error (e)
      (unless (eql (sb-posix:syscall-errno e) sb-posix:eexist)
        (error e))))
  ;; There is no portable way to set the mode
  #-(and sbcl (not win32))
  (open path :direction :output :if-exists nil :if-does-not-exist :create
             :external-format :utf-8))

(defun write-error-log (condition)
  "Write the backtrace of CONDITION to a new file and return its path."
  (loop repeat 100
        for path = (merge-pathnames (format nil "qlot-error-~A.log" (generate-random-string))
                                    (uiop:temporary-directory))
        for out = (open-new-private-file path)
        when out
          do (with-open-stream (out out)
               (print-condition-backtrace condition :stream out))
             (return path)
        finally (error "Can't create an error log in '~A'." (uiop:temporary-directory))))

(defun extend-source-registry (current-value dir-to-add)
  "According to ASDF documentation:
https://common-lisp.net/project/asdf/asdf/Shell_002dfriendly-syntax-for-configuration.html
environment variable can contain a string with directories to search systems in,
or a s-exp in DSL, describing sources of systems.

This function modifies such string by adding `dir-to-add' in such
way, so it will have a preference over other system sources specified
in CL_SOURCE_REGISTRY environment variable."
  (if current-value
      (cond ((and (> (length current-value)
                     0)
                  (char= (elt current-value 0)
                         #\())
             ;; If current-value is a lisp form
             (let ((data (read-from-string current-value)))
               (unless (eql (first data)
                            :source-registry)
                 (error "Source registry definition should start with :source-registry keyword"))

               (setf data
                     (append
                      (list :source-registry
                            (list :directory (list dir-to-add)))
                      (rest data)))

               ;; Now serialize it back to a string and return as result
               (write-to-string data
                                ;; We need this flag to keep the form as a one line
                                :pretty nil)))
            ;; When current-value is a string, then just
            ;; add qlot's path to the front
            (t (format nil "~A~C~A"
                       dir-to-add
                       (uiop/filesystem:inter-directory-separator)
                       current-value)))
      dir-to-add))

(defmacro case-equal (keyform &body cases)
  (let ((g-keyform (gensym "KEYFORM")))
    `(let ((,g-keyform ,keyform))
       (cond
         ,@(loop for (case . body) in cases
                 if (eq case 'otherwise)
                   collect `(t ,@body)
                 else
                   collect `((find ,g-keyform ',(if (listp case)
                                                    case
                                                    (list case))
                                   :test #'equal)
                             ,@body))))))

(defun print-usage ()
  (format *error-output*
          "~&Usage: ~A COMMAND [ARGS..]

COMMANDS:
    init      Initialize a project to start using Qlot.
    install   Install libraries to './.qlot'.
    update    Update specific libraries and rewrite their versions in 'qlfile.lock'.
    add       Add a new library to qlfile and trigger 'qlot2 install'.
    remove    Remove specific projects from 'qlfile' and trigger 'qlot2 install'.
    migrate   Rewrite 'qlfile' written in lines into sections.
    check     Verify if dependencies are satisfied.
    outdated  Check available updates of libraries.
    exec      Invoke the following shell-command with the project local Quicklisp.
    bundle    Bundle project dependencies to './.bundle-libs'.

GLOBAL OPTIONS:
    --dir <directory>
        Directory to run the Qlot command
    --no-color
        Don't colorize the output
    --quiet
        Don't output except errors and warnings

TOPLEVEL OPTIONS:
    --version
        Show the Qlot version
    --help
        Show help

Run 'qlot2 COMMAND --help' for more information on a subcommand.
"
          "qlot2"))

(defun print-version ()
  (format t "~&Qlot ~A (in development)~%"
          (asdf:component-version (asdf:find-system :qlot))))

(defun append-load-setup-to-sbcl-argv (argv)
  (flet ((runtime-option-p (option)
           (and (member option
                        '("--noinform" "--help" "--version" "--core" "--dynamic-space-size" "--control-stack-size" "--tls-limit")
                        :test 'equal)
                t))
         (option-string-p (option)
           (starts-with "--" option)))
    (let ((start-pos
            (position-if (lambda (option)
                           (and (option-string-p option)
                                (not (runtime-option-p option))))
                         argv)))
      (append (subseq argv 0 start-pos)
              (list "--load" ".qlot/setup.lisp")
              (if start-pos
                  (subseq argv start-pos)
                  nil)))))

(defun append-load-setup-to-allegro-argv (argv)
  (flet ((runtime-option-p (option)
           (and (or (member option '("-Q" "-:" "-I") :test 'equal)
                    (starts-with "+" option))
                t))
         (option-string-p (option)
           (starts-with "-" option)))
    (let ((start-pos
            (position-if (lambda (option)
                           (and (option-string-p option)
                                (not (runtime-option-p option))))
                         argv)))
      (append (subseq argv 0 start-pos)
              (list "-L" ".qlot/setup.lisp")
              (if start-pos
                  (subseq argv start-pos)
                  nil)))))

(defun use-local-quicklisp ()
  ;; Set QUICKLISP_HOME ./.qlot/
  (unless (uiop:getenvp "QUICKLISP_HOME")
    (setf (uiop:getenv "QUICKLISP_HOME")
          (uiop:native-namestring
            (or (uiop:directory-exists-p ".qlot/")
                (merge-pathnames #P".qlot/")))))
  (let ((path (uiop:ensure-directory-pathname
                (uiop:getenv-pathname "QUICKLISP_HOME"))))
    (unless (uiop:directory-exists-p path)
      (error 'qlot-directory-not-found :path path))
    (unless (uiop:file-exists-p (merge-pathnames "setup.lisp" path))
      (error 'qlot-directory-invalid :path path)))

  ;; Overwrite CL_SOURCE_REGISTRY to the current directory
  (setf (uiop:getenv "CL_SOURCE_REGISTRY")
        (extend-source-registry
         (uiop:getenvp "CL_SOURCE_REGISTRY")
         ;; Allow to find Qlot even in the subcommand with recursive 'qlot2 exec'.
         (uiop:native-namestring (asdf:system-source-directory :qlot)))))

(defun change-directory (dir)
  (let ((dir (uiop:ensure-directory-pathname dir)))
    (unless (uiop:directory-exists-p dir)
      (qlot/errors:ros-command-error "Directory '~A' does not exist." dir))
    (setf *default-pathname-defaults*
          (probe-file dir))))

(defmacro with-project-root (() &body body)
  (let ((project-root (gensym "PROJECT-ROOT")))
    `(let ((,project-root (or (find-project-root)
                              *default-pathname-defaults*)))
       (debug-log "Project root: ~A" ,project-root)
       (uiop:with-current-directory (,project-root)
         ,@body))))

(defmacro do-options ((option argv) &rest clauses)
  (check-type argv symbol)
  `(loop for ,option = (pop ,argv)
         while ,option
         do (case-equal
             ,option
             ("--no-color" (setf *enable-color* nil))
             ("--quiet" (setf *logger-message-stream* (make-broadcast-stream)))
             ("--dir"
              (unless ,argv
                (qlot/errors:ros-command-error "~A requires a value" ,option))
              (change-directory (pop ,argv)))
             ,@(mapcar (lambda (clause)
                         (destructuring-bind (case-expr &rest body)
                             clause
                           (destructuring-bind (option &optional var)
                               (ensure-cons case-expr)
                             (assert (or (stringp option)
                                         (eq option 'otherwise)))
                             `(,option
                               ,@(if var
                                     `((unless ,argv
                                         (qlot/errors:ros-command-error "~A requires a value" ,option))
                                       (let ((,var (pop ,argv)))
                                         ,@body))
                                     `((progn ,@body)))))))
                       clauses)
             ,@(unless (find 'otherwise clauses
                             :key #'first
                             :test 'eq)
                 `((otherwise (qlot-unknown-option ,option)))))))

(defun qlot-option-debug ()
  (setf qlot/logger:*debug* t))

(defun qlot-unknown-option (option)
  (if (starts-with "--" option)
      (qlot/errors:ros-command-error "'~A' is an unknown option" option)
      (qlot/errors:ros-command-error "'~A' is an extra argument" option)))

(defun qlot-command-install (argv)
  (let ((install-deps t)
        (no-dev nil)
        (cache nil)
        concurrency)
    (do-options (option argv)
      ("--no-deps"
       (setf install-deps nil))
      ("--no-dev"
       (setf no-dev t))
      (("--cache" cache-dir)
       (setf cache cache-dir))
      (("--jobs" jobs)
       (unless (every (lambda (char)
                        (char<= #\0 char #\9))
                      jobs)
         (qlot/errors:ros-command-error "Invalid option value for --jobs: ~A" jobs))
       (setf concurrency (parse-integer jobs)))
      ("--debug"
       (qlot-option-debug))
      ("--no-cache"
       (setf (uiop:getenv "QLOT_NO_CACHE") "1"))
      ("--help"
       (format *error-output*
               "~&qlot2 install - Install libraries to './.qlot'.

SYNOPSIS:
    qlot2 install [--no-dev] [--no-deps] [--cache DIRECTORY] [--no-cache]

OPTIONS:
    --no-dev
        Skip development entries that the project (including tests), overrides
        and their dependencies do not require. Keep needed entries at their declared
        versions. Remove omitted dists, local registry entries and scripts from a
        full install. Local source folders and previously fetched Quicklisp libraries
        stay. Bundle skips omitted local entries too. The lock retains all entries.
        Read system definitions even with --no-deps.
    --no-deps
        Don't install dependencies of all systems from the current directory.
    --cache [directory]
        Keep intermediate files for fast reinstallation.
    --no-cache
        Disable shared cache usage for this invocation.
    --jobs [concurrency]
        The number of threads to install simultaneously. (Default: 4)
    --debug
        A flag to enable debug logging.
")
       (uiop:quit -1))
      (otherwise
       (error-message "qlot2: '~A' is an unknown argument" option)
       (unless (starts-with "--" option)
         (message "~A" (color-text :yellow "Did you mean:~%    qlot2 add ~A" option)))
       (uiop:quit -1)))
    (ensure-package-loaded :qlot/install)
    (when cache
      (setf (uiop:getenv "QLOT_CACHE_DIRECTORY")
            (uiop:native-namestring
             (uiop:ensure-absolute-pathname
              (uiop:ensure-directory-pathname cache)
              *default-pathname-defaults*))))
    (uiop:symbol-call '#:qlot/cache '#:initialize-cache)
    (uiop:symbol-call '#:qlot/install '#:install-project
                      *default-pathname-defaults*
                      :install-deps install-deps
                      :no-dev no-dev
                      :concurrency concurrency)))

(defun qlot-command-update (argv)
  (let ((install-deps t)
        (cache nil)
        (projects nil)
        concurrency)
    (do-options (option argv)
      (("--project" name)
       (qlot/errors:ros-command-warn "'--project' option is deprecated. Please use 'qlot2 update <name>' instead.")
       (setf projects
             (append projects
                     (cl:remove ""
                                (split-with #\, name)
                                :test 'equal))))
      ("--no-deps"
       (setf install-deps nil))
      (("--cache" cache-dir)
       (setf cache cache-dir))
      (("--jobs" jobs)
       (unless (every (lambda (char)
                        (char<= #\0 char #\9))
                      jobs)
         (qlot/errors:ros-command-error "Invalid option value for --jobs: ~A" jobs))
       (setf concurrency (parse-integer jobs)))
      ("--debug"
       (qlot-option-debug))
      ("--no-cache"
       (setf (uiop:getenv "QLOT_NO_CACHE") "1"))
      ("--help"
       (format *error-output*
               "~&qlot2 update - Update specific libraries.

SYNOPSIS:
    qlot2 update [name...] [--no-deps] [--cache DIRECTORY] [--no-cache]

OPTIONS:
    --no-deps
        Don't install dependencies of all systems from the current directory.
    --cache [directory]
        Keep intermediate files for fast reinstallation.
    --no-cache
        Disable shared cache usage for this invocation.
    --jobs [concurrency]
        The number of threads to install simultaneously. (Default: 4)
    --debug
        A flag to enable debug logging.
")
       (uiop:quit -1))
      (otherwise
       (if (starts-with "--" option)
           (qlot-unknown-option option)
           (setf projects
                 (append projects (list option))))))
    (ensure-package-loaded :qlot/install)
    (when cache
      (setf (uiop:getenv "QLOT_CACHE_DIRECTORY")
            (uiop:native-namestring
             (uiop:ensure-absolute-pathname
              (uiop:ensure-directory-pathname cache)
              *default-pathname-defaults*))))
    (uiop:symbol-call '#:qlot/cache '#:initialize-cache)
    (uiop:symbol-call '#:qlot/install '#:update-project
                      *default-pathname-defaults*
                      :projects projects
                      :install-deps install-deps
                      :concurrency concurrency)))

(defun qlot-command-init (argv)
  (flet ((print-init-usage ()
           (format *error-output* "~&qlot2 init - Initialize a project for Qlot

SYNOPSIS:
    qlot2 init [--dist NAME-OR-URL]

OPTIONS:
    --dist [<name>|<url>]
        Add a dist to the initial qlfile.
")
           (uiop:quit -1)))

    (let (primary-dist)
      (do-options (option argv)
        ("--help"
         (print-init-usage))
        ("--dist"
         (when primary-dist
           (error-message "qlot2: Can't specify multiple --dist")
           (uiop:quit -1))
         (setf primary-dist (pop argv)))
        (otherwise
         (error-message "qlot2: extra arguments for 'qlot2 init'")
         (warn-message "Run 'qlot2 init --help' to see the usage.")
         (uiop:quit -1)))

      (ensure-package-loaded :qlot/init)
      (multiple-value-bind (qlfile created)
          (uiop:symbol-call '#:qlot/init '#:init-project *default-pathname-defaults*
                            :dist primary-dist)
        (let ((qlfile.lock (make-pathname :type "lock"
                                          :defaults qlfile)))
          (when created
            (message (color-text :green "Successfully initialized!")))
          (unless (uiop:file-exists-p qlfile.lock)
            (message "Run 'qlot2 install' to set up the project-local Quicklisp.")))))))

(defun repair-install-command ()
  (ensure-package-loaded :qlot/utils/qlot)
  (if (uiop:symbol-call :qlot/utils/qlot :omitted-development-entries
                        (local-quicklisp-home (or (find-project-root)
                                                  *default-pathname-defaults*)))
      "qlot2 install --no-dev"
      "qlot2 install"))

(defun qlot-command-exec (argv)
  (flet ((print-exec-usage ()
           (format *error-output* "~&qlot2 exec - Invoke the following shell-command with the project-local Quicklisp

SYNOPSYS:
    qlot2 exec [shell-args..]

EXAMPLES:
    qlot2 exec sbcl
    qlot2 exec ros run

NOTE:
    `qlot2 exec` only affects `ros`, `sbcl` or Roswell scripts.
    Since it's the same as loading `.qlot/setup.lisp`, you can still use the project-local Quicklisp by loading it, like: `ccl --load .qlot/setup.lisp`.
")
           (uiop:quit -1)))

    ;; Parse options
    (when (and (first argv)
               (starts-with "--" (first argv)))
      (block nil
        (do-options (option argv)
          ("--help"
           (print-exec-usage))
          (otherwise
           (when (and (starts-with "--" option)
                      (not (equal "--" option)))
             (qlot-unknown-option option))
           (unless (equal "--" option)
             (push option argv))
           (return)))))

    (unless argv
      (error-message "qlot2: no command given to exec")
      (warn-message "Run 'qlot2 exec --help' to see the usage.")
      (uiop:quit -1)))

  (check-local-quicklisp *default-pathname-defaults*)

  (flet ((exec-warn (control &rest args)
           (handler-bind ((qlot/errors:qlot-warning
                           (lambda (c)
                             (warn-message "WARNING: ~A" c)
                             (invoke-restart (find-restart 'continue c)))))
             (apply #'qlot/errors:ros-command-warn control args))))
    (ensure-package-loaded :qlot/check)
    (handler-case
        (uiop:symbol-call '#:qlot/check '#:check-project *default-pathname-defaults*
                          :quiet t :trust-omissions t)
      ((or missing-projects unnecessary-projects qlfile-not-found qlfile-lock-not-found) ()
        (exec-warn "Some installed libraries are different from specified versions.~%Run '~A' to fix this problem."
                   (repair-install-command))))

    (use-local-quicklisp)

    (let ((command (first argv)))
      (when (starts-with ".qlot/bin/" command)
        (exec-warn "No need to exec scripts in .qlot/bin/."))
      #+ros.init (setf (uiop:getenv "SBCL_HOME") "")

      (setf (rest argv)
            (case-equal (pathname-name command)
                        ("sbcl"
                         (append-load-setup-to-sbcl-argv (rest argv)))
                        (("ccl" "ecl" "abcl" "clasp")
                         (append (list "--load" ".qlot/setup.lisp")
                                 (rest argv)))
                        ("clisp"
                         (append (list "-i" ".qlot/setup.lisp")
                                 (rest argv)))
                        (("allegro" "alisp")
                         (append-load-setup-to-allegro-argv (rest argv)))
                        (otherwise (rest argv))))

      (handler-case
          (exec argv)
        (no-such-program (e)
          (error-message (princ-to-string e))
          (uiop:quit -1))))))

(defun edit-qlfile-and-install (qlfile edit)
  "Call EDIT, which changes QLFILE, and install if it returns true.
QLFILE is restored if the installation fails."
  (let ((qlfile.bak (and (uiop:file-exists-p qlfile)
                         (merge-pathnames (format nil "qlfile-~A.bak" (generate-random-string))
                                          (uiop:temporary-directory))))
        ;; True while the backup is the only copy of the original qlfile
        (keep-backup nil))
    (unwind-protect
         (progn
           (when qlfile.bak
             (uiop:copy-file qlfile qlfile.bak))
           (when (funcall edit)
             (setf keep-backup t)
             (handler-bind ((error
                              (lambda (e)
                                (declare (ignore e))
                                (if qlfile.bak
                                    (replace-file-from-file qlfile qlfile.bak)
                                    (uiop:delete-file-if-exists qlfile))
                                (setf keep-backup nil))))
               (uiop:symbol-call '#:qlot/cache '#:initialize-cache)
               (uiop:symbol-call '#:qlot/install '#:install-project *default-pathname-defaults*
                                 :install-deps nil))
             (setf keep-backup nil)))
      (when qlfile.bak
        (cond
          (keep-backup
           (warn-message "The original qlfile is backed up at '~A'." qlfile.bak)
           (finish-output *error-output*))
          (t (uiop:delete-file-if-exists qlfile.bak)))))))

(defun qlot-command-add (argv)
  (flet ((print-add-usage ()
           (format *error-output* "~&qlot2 add - Add a new library to qlfile and trigger 'qlot2 install'.

SYNOPSIS:
    qlot2 add [name] [arg1, arg2..]
    qlot2 add [username/repository] [arg1, arg2..]
    qlot2 add [source] [name] [arg1, arg2..]

DESCRIPTION:
    `qlot2 add` takes a definition as a line in qlfile syntax with the following extensions:

     * If source type is omitted, Qlot assumes that it's `ql` or `github` source.
       * `qlot2 add mito` = `qlot2 add ql mito`
       * `qlot2 add fukamachi/mito` = `qlot2 add github fukamachi/mito`
     * Shell options (ex. `--upstream`) is treated as a keyword.
       * `qlot2 add mito --upstream` = `qlot2 add mito :upstream`

EXAMPLES:
    qlot2 add mito
    qlot2 add mito --upstream
    qlot2 add fukamachi/mito
    qlot2 add fukamachi/mito --ref 8c795b
    qlot2 add ultralisp egao1980-cl-idna
    qlot2 add git datafly https://github.com/fukamachi/datafly

OPTIONS:
    --dev
        Add the library to :dev-dependencies of a qlfile written in sections.
        It can stand before or after the definition.
    --no-install
        Don't invoke an installation after adding
")
           (uiop:quit -1)))

    (let (no-install dev)
      ;; Parse options
      (when (and (first argv)
                 (starts-with "--" (first argv)))
        (block nil
          (do-options (option argv)
            ("--help"
             (print-add-usage))
            ("--debug"
             (qlot-option-debug))
            ("--no-install"
             (setf no-install t))
            ("--dev"
             (setf dev t))
            (otherwise
             (when (and (starts-with "--" option)
                        (not (equal "--" option)))
               (qlot-unknown-option option))
             (unless (equal "--" option)
               (push option argv))
             (return)))))

      ;; --dev may also follow the definition
      (when (member "--dev" argv :test 'equal)
        (setf dev t
              argv (remove "--dev" argv :test 'equal)))

      (unless argv
        (error-message "qlot2: requires a new library information")
        (warn-message "Run 'qlot2 add --help' to see the usage.")
        (uiop:quit -1))

      ;; Complete the source type
      (unless (member (first argv)
                      '("dist" "git" "github" "http" "local" "ql" "ql-dist" "ultralisp" "asdf")
                      :test 'string-equal)
        (setf argv
              (if (find #\/ (first argv) :test 'char=)
                  (cons "github" argv)
                  (cons "ql" argv))))

      (setf argv
            (mapcar (lambda (arg)
                      (if (starts-with "--" arg)
                          (format nil ":~A" (subseq arg 2))
                          arg))
                    argv))

      (ensure-package-loaded '(:qlot/add :qlot/install))
      (let ((qlfile *default-qlfile*))
        (edit-qlfile-and-install
         qlfile
         (lambda ()
           (unless (uiop:file-exists-p qlfile)
             (message "Creating ~A" qlfile))
           (uiop:symbol-call '#:qlot/add '#:add-project argv qlfile :dev dev)
           (not no-install)))))))

(defun qlot-command-remove (argv)
  (flet ((print-remove-usage ()
           (format *error-output* "~&qlot2 remove - Remove specific libraries.

SYNOPSIS:
    qlot2 remove [name...]

OPTIONS:
    --no-install
        Don't invoke an installation after removal
")
           (uiop:quit -1)))

    (let (names no-install)
      ;; Parse options
      (block nil
        (do-options (option argv)
          ("--help"
           (print-remove-usage))
          ("--debug"
           (qlot-option-debug))
          ("--no-install"
           (setf no-install t))
          (otherwise
           (when (equal "--" option)
             (setf names
                   (append names argv))
             (return))
           (when (starts-with "--" option)
             (qlot-unknown-option option))
           (setf names
                 (append names (list option))))))

      (unless names
        (error-message "qlot2: requires library names to remove")
        (warn-message "Run 'qlot2 remove --help' to see the usage.")
        (uiop:quit -1))

      (ensure-package-loaded '(:qlot/add :qlot/install))
      (let ((qlfile *default-qlfile*))
        (when (uiop:file-exists-p qlfile)
          (edit-qlfile-and-install
           qlfile
           (lambda ()
             (cond
               ((uiop:symbol-call '#:qlot/add '#:remove-project names qlfile)
                (not no-install))
               (t
                (message "Nothing to remove in '~A'." qlfile)
                nil)))))))))

(defun qlot-command-migrate (argv)
  (flet ((print-migrate-usage ()
           (format *error-output* "~&qlot2 migrate - Rewrite 'qlfile' written in lines into sections.

SYNOPSIS:
    qlot2 migrate

DESCRIPTION:
    Comments are kept, and 'qlfile.lock' isn't changed.
")
           (uiop:quit -1)))
    (do-options (option argv)
      ("--help"
       (print-migrate-usage))
      ("--debug"
       (qlot-option-debug))
      (otherwise
       (error-message "qlot2: extra arguments for 'qlot2 migrate'")
       (warn-message "Run 'qlot2 migrate --help' to see the usage.")
       (uiop:quit -1))))

  (ensure-package-loaded :qlot/migrate)
  (uiop:symbol-call '#:qlot/migrate '#:migrate-qlfile *default-qlfile*))

(defun qlot-command-check (argv)
  (flet ((print-check-usage ()
           (format *error-output* "~&qlot2 check - Verify if dependencies are installed.

SYNOPSIS:
    qlot2 check [--no-dev]

    --no-dev
        Read the project's .asd files again and check needed libraries.
        After install --no-dev, check without this option reports omitted tools.
        exec uses the recorded omissions without reading the .asd files.
")
           (uiop:quit -1)))
    (let (no-dev)
      (do-options (option argv)
        ("--help"
         (print-check-usage))
        ("--debug"
         (qlot-option-debug))
        ("--no-dev"
         (setf no-dev t))
        (otherwise
         (error-message "qlot2: extra arguments for 'qlot2 check'")
         (warn-message "Run 'qlot2 check --help' to see the usage.")
         (uiop:quit -1)))

      (ensure-package-loaded :qlot/check)
      (uiop:symbol-call '#:qlot/check '#:check-project *default-pathname-defaults*
                        :no-dev no-dev))))

(defun qlot-command-outdated (argv)
  (flet ((print-outdated-usage ()
           (format *error-output* "~&qlot2 outdated - Check available updates of libraries.

SYNOPSIS:
    qlot2 outdated [name...]
")
           (uiop:quit -1)))
    (let (projects)
      (do-options (option argv)
        ("--help"
         (print-outdated-usage))
        ("--debug"
         (qlot-option-debug))
        (otherwise
         (when (and (starts-with "--" option)
                    (not (equal "--" option)))
           (qlot-unknown-option option))
         (unless (equal "--" option)
           (push option projects))))

      (ensure-package-loaded :qlot/check)
      (uiop:symbol-call '#:qlot/check '#:available-update-project *default-pathname-defaults*
                        :projects projects))))

(defun qlot-command-bundle (argv)
  (flet ((print-bundle-usage ()
           (format *error-output* "~&qlot2 bundle - Bundle project dependencies.

SYNOPSIS:
    qlot2 bundle [--output DIRECTORY] [[--exclude SYSTEM-NAME]..]

DESCRIPTION:
    This command bundles project dependencies to a specific directory.
    The default is '.bundle-libs/'.
    Load './.bundle-libs/setup.lisp' to make them available.
    Read https://www.quicklisp.org/beta/bundles.html for the detail.

OPTIONS:
    --output <directory>
        Specify the directory to install.
    --exclude <system name>
        Exclude specific system names and those dependencies.
        This option can be specified multiple times.
")
           (uiop:quit -1)))
    (let (exclude output)
      (do-options (option argv)
        ("--debug"
         (qlot-option-debug))
        (("--output" output-path)
         (setf output output-path))
        (("--exclude" name)
         (setf exclude
               (append exclude
                       (list name))))
        ("--help"
         (print-bundle-usage))
        (otherwise
         (error-message "qlot2: '~A' is unknown option" option)
         (warn-message "Run 'qlot2 bundle --help' to see the usage.")
         (uiop:quit -1)))

      (ensure-package-loaded :qlot/bundle)
      (when (or (uiop:getenv "QLOT_NO_CACHE")
                (uiop:getenv "QLOT_CACHE_DIRECTORY"))
        (uiop:symbol-call '#:qlot/cache '#:initialize-cache))
      (uiop:symbol-call '#:qlot/bundle '#:bundle-project
                        *default-pathname-defaults*
                        :output output
                        :exclude exclude))))

(defun qlot-command-toplevel (argv)
  ;; Read every option before quitting, so that a wrong one still fails
  (let (shown)
    (do-options (option argv)
      ("--version"
       (print-version)
       (setf shown t))
      ("--help"
       (print-usage)
       (setf shown t))
      (otherwise
       (error 'qlot/errors:command-not-found :command option)))
    (unless shown
      (print-usage))
    (uiop:quit (if shown 0 -1))))

(defun %qlot-command (command &rest argv)
  (if (equal "init" command)
      (qlot-command-init argv)
      (with-project-root ()
        (cond ((equal "install" command)
               (qlot-command-install argv))
              ((equal "update" command)
               (qlot-command-update argv))
              ((equal "exec" command)
               (qlot-command-exec argv))
              ((equal "add" command)
               (qlot-command-add argv))
              ((equal "remove" command)
               (qlot-command-remove argv))
              ((equal "migrate" command)
               (qlot-command-migrate argv))
              ((equal "check" command)
               (qlot-command-check argv))
              ((equal "outdated" command)
               (qlot-command-outdated argv))
              ((equal "bundle" command)
               (qlot-command-bundle argv))
              ((and command (starts-with "--" command))
               (qlot-command-toplevel (cons command argv)))
              ((null command)
               (qlot-command-toplevel nil))
              (t
               (do-options (option argv)
                 ("--no-color" (setf *enable-color* nil))
                 (otherwise))
               (error 'qlot/errors:command-not-found :command command))))))

(defun quit-command (code &optional (flush t flush-p))
  #+(and sbcl (not win32))
  (throw 'quit-command (list code flush flush-p))
  #-(and sbcl (not win32))
  (if flush-p (uiop:quit code flush) (uiop:quit code)))

#+(and sbcl (not win32))
(defun exit-after-install (code flush flush-p)
  (when (and *install-workers-alive-predicate*
             (funcall *install-workers-alive-predicate*))
    (uiop:finish-outputs *logger-message-stream*)
    (sb-ext:exit :code code :abort t))
  (if flush-p (uiop:quit code flush) (uiop:quit code)))

(defun call-command ($1 argv)
  (let* ((no-terminal-env (uiop:getenvp "QLOT_NO_TERMINAL"))
         (*terminal* (or (not no-terminal-env)
                         (uiop:getenvp "CI")))
         (*enable-color* *terminal*))
    (handler-bind ((qlot/errors:qlot-warning
                     (lambda (c)
                       (warn-message "WARNING: ~A" c)
                       (invoke-restart (find-restart 'continue c))))
                   (error
                     (lambda (c)
                       (let ((error.log
                               ;; A failure here would print the backtrace to the terminal
                               (handler-case (write-error-log c)
                                 (error (e)
                                   (warn-message "Failed to write the stack trace: ~A" e)
                                   nil))))
                         (enable-linewrap)
                         (fresh-line)
                         (error-message "Unexpected error: ~A" c)
                         (message "This could be a bug in Qlot.~%Report it at https://github.com/fukamachi/qlot/issues/new/choose.")
                         (when error.log
                           (message "The stack trace was dumped to '~A'.~%Please look through it for passwords and other private data, and then attach it."
                                    error.log)))
                       (quit-command -1))))
      (handler-case
          (apply #'%qlot-command $1 argv)
        #+(or sbcl ecl clasp)
        (#+sbcl sb-sys:interactive-interrupt
         #+(or ecl clasp) ext:interactive-interrupt
          ()
          (clear-whisper)
          (quit-command -1 nil))
        (qlot/errors:command-not-found (e)
          (error-message (princ-to-string e))
          (print-usage)
          (quit-command -1))
        (qlot/errors:qlfile-not-found (e)
          (error-message (princ-to-string e))
          (warn-message "Run 'qlot2 init' to start using Qlot.")
          (quit-command -1))
        ((or qlot/errors:qlfile-lock-not-found
             qlot/errors:qlot-directory-not-found
             qlot/errors:qlot-directory-invalid) (e)
          (error-message (princ-to-string e))
          (warn-message "Run '~A' to set up the project-local Quicklisp."
                        (repair-install-command))
          (quit-command -1))
        ((or qlot/errors:missing-projects
             qlot/errors:unnecessary-projects) (e)
          (message "~A" (color-text :red (princ-to-string e)))
          (message (color-text :yellow (format nil "Make it up-to-date with `~A`."
                                             (repair-install-command))))
          (quit-command 1))
        (qlot/errors:outdated-projects ()
          (quit-command 1))
        (qlot/errors:qlot-error (e)
          (error-message "qlot2: ~A" e)
          (quit-command -1))))))

(defun qlot-command (&optional $1 &rest argv)
  #+(and sbcl (not win32))
  (let ((*install-workers-alive-predicate* nil))
    (apply #'exit-after-install
           (catch 'quit-command
             (return-from qlot-command (call-command $1 argv)))))
  #-(and sbcl (not win32))
  (call-command $1 argv))

(defun main ()
  (let ((argv (command-line-arguments)))
    (apply #'qlot-command
           (if (equal (first argv) "--") ;; Ignore the first '--'
               (rest argv)
               argv)))
  (uiop:quit))
