(defpackage #:qlot-tests/shell
  (:use #:cl
        #:rove)
  (:import-from #:qlot/utils/shell
                #:safety-shell-command
                #:shell-command-error)
  (:import-from #:qlot/logger
                #:*debug*
                #:*logger-debug-stream*)
  (:import-from #:qlot/utils/git)
  (:import-from #:qlot/source/git)
  (:import-from #:qlot/distify/git)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:bordeaux-threads)
  (:import-from #:usocket))
(in-package #:qlot-tests/shell)

(defun restore-env (name value)
  (cond
    (value (setf (uiop:getenv name) value))
    (t
     #+(and sbcl (not win32)) (sb-posix:unsetenv name)
     #-(and sbcl (not win32)) (setf (uiop:getenv name) ""))))

(defun call-with-test-env-vars (bindings function)
  (let* ((names (mapcar #'first bindings))
         (saved (mapcar #'uiop:getenv names)))
    (unwind-protect
         (progn
           (loop for (name value) in bindings
                 do (setf (uiop:getenv name) value))
           (funcall function))
      (mapc #'restore-env names saved))))

(defmacro with-test-env-vars (bindings &body body)
  `(call-with-test-env-vars (list ,@(loop for (name value) in bindings
                                         collect `(list ,name ,value)))
                           (lambda () ,@body)))

(deftest safety-shell-command-scrubs-token-from-error
  (let ((err (handler-case
                 (safety-shell-command "git" '("ls-remote"
                                               "https://x-access-token:SECRETTOKEN@nonexistent.invalid/foo/bar"))
               (shell-command-error (e) e))))
    (ok (typep err 'shell-command-error)
        "shell-command-error is signaled")
    (ng (search "SECRETTOKEN" (princ-to-string err))
        "token must not appear in error message")
    (ok (search "nonexistent.invalid" (princ-to-string err))
        "host must appear in error message")))

(deftest safety-shell-command-scrubs-token-from-debug-log
  (let ((log-stream (make-string-output-stream)))
    (let ((*debug* t)
          (*logger-debug-stream* log-stream))
      (handler-case
          (safety-shell-command "git" '("ls-remote"
                                        "https://x-access-token:SECRETTOKEN@nonexistent.invalid/foo/bar"))
        (shell-command-error () nil)))
    (ng (search "SECRETTOKEN" (get-output-stream-string log-stream))
        "token must not appear in debug log")))

#-win32
(deftest stderr-that-is-not-utf-8-is-shown
  (flet ((run (status)
           "Run a command that writes a byte that isn't UTF-8 to stderr, and exits with STATUS."
           (safety-shell-command
            "sh" (list "-c" (format nil "echo done; printf 'caf\\351 %s\\n' \"$1\" >&2; exit ~D" status)
                       "sh" "https://alice:s3cr3t-word@example.invalid/foo.git"))))
    (dolist (debug '(t nil))
      (testing (if debug "with --debug" "without --debug")
        (let* ((*debug* debug)
               (*logger-debug-stream* (make-broadcast-stream))
               (shown (make-string-output-stream))
               (*error-output* shown))
          (ok (equal (string-right-trim '(#\Newline) (run 0)) "done")
              "a command that succeeds returns its output")
          (let* ((err (handler-case (run 1)
                        (shell-command-error (e) e)))
                 (message (princ-to-string err))
                 (output (get-output-stream-string shown)))
            (ok (typep err 'shell-command-error))
            (dolist (text (if debug (list message output) (list message)))
              (ok (search "caf" text))
              (ok (search "@example.invalid/foo.git" text))
              (ng (search "s3cr3t-word" text) text))
            (unless debug
              (ok (equal output "")))))))))

#-win32
(deftest stderr-with-invalid-multibyte-sequences
  (dolist (bytes '("\\365\\265\\251\\245" "\\366\\200\\200\\200" "\\343\\201" ""))
    (dolist (debug '(nil t))
      (let* ((*debug* debug)
             (*logger-debug-stream* (make-broadcast-stream))
             (*error-output* (make-string-output-stream))
             (condition (handler-case
                            (safety-shell-command
                             "sh" (list "-c" (format nil "printf 'before ~A after' >&2; exit 7" bytes)))
                          (error (e) e))))
        (ok (typep condition 'shell-command-error))
        (when (typep condition 'shell-command-error)
          (ok (search "before" (qlot/utils/shell:shell-command-error-output condition)))
          (ok (search "after" (qlot/utils/shell:shell-command-error-output condition)))
          (ok (= 7 (slot-value condition 'qlot/utils/shell::code))))))))

#-win32
(deftest git-clone-with-legacy-stderr
  (with-tmp-directory (directory)
    (with-test-env-vars (("GIT_SSH_COMMAND" "sh -c 'printf \"legacy \\\\365\\\\265\\\\251\\\\245 diagnostic\\n\" >&2; exit 7'"))
      (let ((condition (handler-case
                           (qlot/utils/git:git-clone "ssh://example.invalid/repo.git"
                                                     (merge-pathnames "clone/" directory) :recursive nil)
                         (error (e) e))))
        (ok (typep condition 'shell-command-error))
        (when (typep condition 'shell-command-error)
          (ok (search "legacy" (qlot/utils/shell:shell-command-error-output condition)))
          (ok (search "diagnostic" (qlot/utils/shell:shell-command-error-output condition))))))))

(defun call-with-fetch-server (function &optional (status "404 Not Found"))
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (thread
           (bordeaux-threads:make-thread
            (lambda ()
              (loop
                (let* ((socket (usocket:socket-accept server))
                       (stream (usocket:socket-stream socket)))
                  (loop for line = (read-line stream nil)
                        until (or (null line)
                                  (string= "" (string-right-trim '(#\Return) line))))
                  (format stream "~{~A~C~C~}"
                          (loop for line in (list (format nil "HTTP/1.1 ~A" status)
                                               "Content-Length: 9"
                                               "Connection: close"
                                               "")
                                append (list line #\Return #\Newline)))
                  (write-string "Not Found" stream)
                  (finish-output stream)
                  (usocket:socket-close socket)))))))
    (unwind-protect
         (funcall function
                  ;; In capitals, as curl-fetch turns "http://" into "https://"
                  (format nil "HTTP://127.0.0.1:~D" (usocket:get-local-port server)))
      (bordeaux-threads:destroy-thread thread)
      (usocket:socket-close server))))

#-win32
(deftest curl-fetch-fails-on-http-error
  (let ((functions ql-http:*fetch-scheme-functions*))
    (unwind-protect
         (with-test-env-vars (("no_proxy" "127.0.0.1"))
           (load (asdf:system-relative-pathname :qlot "local-init/qlot-10-https.lisp"))
           (with-tmp-directory (tmp)
             (call-with-fetch-server
              (lambda (url)
                (let* ((file (merge-pathnames "archive.tar.gz" tmp))
                       (condition
                         (handler-case
                             (progn
                               (uiop:symbol-call '#:qlot/local-init/https '#:curl-fetch
                                                 (format nil "~A/archive.tar.gz" url)
                                                 file
                                                 :quietly t)
                               nil)
                           (error (e) e))))
                  (ok condition "an error is signaled")
                  (ok (search "Failed to download" (princ-to-string condition))
                      "the message says the download failed")
                  (ng (uiop:file-exists-p file) "no file is left"))))))
      (setf ql-http:*fetch-scheme-functions* functions))))

#-win32
(deftest installer-fails-on-http-error
  (dolist (downloader '("curl" "wget"))
    (testing downloader
      (with-tmp-directory (tmp)
        (let ((bin (uiop:native-namestring (merge-pathnames "bin/" tmp))))
          (ensure-directories-exist bin)
          ;; A PATH that holds only one of the download commands
          (uiop:run-program
           (list "sh" "-c" "for c in sh tar gzip mkdir rm dirname mktemp find mv \"$2\"; do ln -s \"$(command -v $c)\" \"$1$c\"; done
printf '#!/bin/sh\\n' > \"$1sbcl\"
printf '#!/bin/sh\\necho 1000\\n' > \"$1id\"
chmod +x \"$1sbcl\" \"$1id\""
                 "sh" bin downloader))
          (call-with-fetch-server
           (lambda (url)
             (multiple-value-bind (output error-output status)
                 (uiop:run-program
                  (list "env" "-i"
                        (format nil "HOME=~A" (uiop:native-namestring tmp))
                        (format nil "PATH=~A" bin)
                        (format nil "QLOT2_ARCHIVE=~A/qlot.tar.gz" url)
                        (format nil "~Ash" bin)
                        (uiop:native-namestring
                         (asdf:system-relative-pathname :qlot "scripts/qlot-installer.sh")))
                  :output :string
                  :error-output :output
                  :ignore-error-status t)
               (declare (ignore error-output))
               (ok (/= status 0))
               (ok (search "Failed to download" output))
               (ng (uiop:file-exists-p (merge-pathnames ".qlot2/tmp/qlot.tar.gz" tmp))
                   "no archive is left")))))))))

#-win32
(defun fetch-script-for-test (tmp)
  (let ((root (asdf:system-source-directory :qlot))
        (script (merge-pathnames "scripts/fetch.sh" tmp))
        (setup (merge-pathnames ".qlot/setup.lisp" tmp)))
    (ensure-directories-exist script)
    (ensure-directories-exist setup)
    (with-open-file (out setup :direction :output)
      (format out "(load ~S)~%"
              (namestring (merge-pathnames "setup.lisp" ql:*quicklisp-home*))))
    (dolist (path '("src" "qlot.asd" "scripts/fetch.sh"))
      (uiop:run-program
       (list "ln" "-s" (namestring (merge-pathnames path root))
             (namestring (merge-pathnames path tmp)))))
    (namestring script)))

#-win32
(deftest fetch-message-format
  (let ((functions ql-http:*fetch-scheme-functions*))
    (unwind-protect
         (with-test-env-vars (("no_proxy" "127.0.0.1"))
           (load (asdf:system-relative-pathname :qlot "local-init/qlot-10-https.lisp"))
           (with-tmp-directory (tmp)
             (progv (list (find-symbol "*FETCH-SCRIPT*" "QLOT/LOCAL-INIT/HTTPS"))
                 (list (fetch-script-for-test tmp))
               (dolist (status '("200 OK" "404 Not Found"))
                 (call-with-fetch-server
                  (lambda (base)
                    (dolist (method '(#:curl-fetch #:wget-fetch #:run-fetch))
                      (dolist (prefix '("" "sample-name:sample-value@" "sample-value@"
                                        "sample%2Dvalue@" "sample'value@"))
                        (let* ((url (format nil "HTTP://~A~A/archive@v1" prefix (subseq base 7)))
                               (shown-url (format nil "HTTP://~A~A/archive@v1"
                                                  (if (equal prefix "") "" "***@")
                                                  (subseq base 7)))
                               (file (merge-pathnames "archive" tmp))
                               (stream (make-string-output-stream))
                               (condition
                                 (let ((*standard-output* stream)
                                       (*error-output* stream))
                                   (handler-case
                                       (progn
                                         (uiop:symbol-call '#:qlot/local-init/https method url file)
                                         nil)
                                     (error (e) e))))
                               (output (get-output-stream-string stream)))
                          (ok (eq (null condition) (equal status "200 OK")))
                          (ok (search shown-url output))
                          (dolist (text (list output (princ-to-string condition)))
                            (ng (search "sample-value" text))
                            (ng (search "sample%2Dvalue" text))
                            (ng (search "sample'value" text))
                            (ng (search "sample%27value" text)))
                          (when condition
                            (ok (search shown-url (princ-to-string condition))))
                          (when (string= method "WGET-FETCH")
                            (ok (search status output)))))))
                  status))
               (call-with-fetch-server
                (lambda (base)
                  (let ((file (merge-pathnames "older-loader-archive" tmp))
                        (url (format nil "HTTP://sample-value@~A/archive" (subseq base 7))))
                    (uiop:run-program
                     (list (symbol-value (find-symbol "*FETCH-SCRIPT*" "QLOT/LOCAL-INIT/HTTPS"))
                           url (namestring file) "--quiet"))
                    (ok (equal "Not Found" (uiop:read-file-string file)))))
                "200 OK"))))
      (setf ql-http:*fetch-scheme-functions* functions))))

#+(and sbcl (not win32))
(deftest fetch-interrupted-message
  (let ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
    (unwind-protect
         (with-test-env-vars (("no_proxy" "127.0.0.1"))
           (with-tmp-directory (tmp)
             (let* ((url (format nil "HTTP://sample-name:sample-value@127.0.0.1:~D/archive"
                                 (usocket:get-local-port server)))
                    (log (merge-pathnames "output" tmp))
                    (process
                      (uiop:launch-program
                       (list (fetch-script-for-test tmp) url
                             (namestring (merge-pathnames "archive" tmp)))
                       :output log :error-output :output)))
               (unwind-protect
                    (sb-ext:with-timeout 120
                      (let ((socket (usocket:socket-accept server)))
                        (unwind-protect
                             (progn
                               (uiop:run-program
                                (list "kill" "-INT" (princ-to-string (uiop:process-info-pid process))))
                               (ok (/= 0 (uiop:wait-process process)))
                               (let ((text (uiop:read-file-string log)))
                                 (ok (search "HTTP://***@" text))
                                 (ng (search "sample-value" text))
                                 (ng (search "Backtrace" text))))
                          (usocket:socket-close socket))))
                 (when (uiop:process-alive-p process)
                   (uiop:terminate-process process :urgent t)
                   (uiop:wait-process process))))))
      (usocket:socket-close server))))

(defun run-test-git (directory &rest args)
  (string-right-trim '(#\Newline #\Return)
                     (uiop:run-program
                      (list* "git" "-C" (uiop:native-namestring directory)
                             "-c" "user.name=Sample" "-c" "user.email=sample@example.invalid"
                             "-c" "commit.gpgsign=false" args)
                      :output :string :error-output :string)))

#-win32
(defun call-with-git-server (tmp function)
  (let ((script (merge-pathnames "server.py" tmp)))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (write-string "import base64, os, subprocess, sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlsplit

class Handler(BaseHTTPRequestHandler):
    def do_GET(self):
        self.serve()

    def do_POST(self):
        self.serve()

    def serve(self):
        url = urlsplit(self.path)
        path = url.path
        if path.startswith('/before/'):
            self.send_response(302)
            self.send_header('Location', self.path[7:])
            self.end_headers()
            return
        expected = 'alice:sample/value'
        if path.startswith('/single/'):
            expected = 'sample-word:'
        elif path.startswith('/account/'):
            expected = 'alice:other-value'
        if self.headers.get('Authorization') != 'Basic ' + base64.b64encode(expected.encode()).decode():
            self.send_response(401)
            self.send_header('WWW-Authenticate', 'Basic realm=sample')
            self.end_headers()
            return
        if path.startswith('/after/'):
            self.send_response(302)
            self.send_header('Location', self.path[6:])
            self.end_headers()
            return
        if path.startswith('/broken/') and 'module.git' in path:
            self.send_error(404)
            return
        if path.startswith(('/single/', '/account/', '/broken/')):
            path = path[path.index('/', 1):]
        env = dict(os.environ, GIT_PROJECT_ROOT=sys.argv[1], GIT_HTTP_EXPORT_ALL='1',
                   PATH_INFO=path, QUERY_STRING=url.query, REQUEST_METHOD=self.command,
                   CONTENT_TYPE=self.headers.get('Content-Type', ''),
                   CONTENT_LENGTH=self.headers.get('Content-Length', '0'),
                   HTTP_GIT_PROTOCOL=self.headers.get('Git-Protocol', ''))
        body = self.rfile.read(int(env['CONTENT_LENGTH']))
        result = subprocess.run(['git', 'http-backend'], input=body, env=env, stdout=subprocess.PIPE, check=True)
        headers, body = result.stdout.split(b'\\r\\n\\r\\n', 1)
        fields = [line.decode().split(': ', 1) for line in headers.split(b'\\r\\n')]
        self.send_response(next((int(value.split()[0]) for key, value in fields if key == 'Status'), 200))
        for key, value in fields:
            if key != 'Status':
                self.send_header(key, value)
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *args):
        pass

server = ThreadingHTTPServer(('127.0.0.1', 0), Handler)
print(server.server_port, flush=True)
server.serve_forever()
" out))
    (let ((process (uiop:launch-program (list "python3" (namestring script) (namestring tmp))
                                        :output :stream :error-output *error-output*)))
      (unwind-protect
           (funcall function (parse-integer (read-line (uiop:process-info-output process))))
        (uiop:terminate-process process)
        (uiop:wait-process process)))))

#-win32
(deftest git-http-source-forms
  (with-tmp-directory (tmp)
    (let ((repo (merge-pathnames "repo.git/" tmp))
           (module (merge-pathnames "module.git/" tmp))
           (config (merge-pathnames "gitconfig" tmp))
           (trace (merge-pathnames "trace" tmp))
           (store (merge-pathnames "store" tmp))
           (ask (merge-pathnames "ask" tmp))
           (asked (merge-pathnames "asked" tmp)))
      (with-open-file (out ask :direction :output)
        (format out "#!/bin/sh~%touch ~S~%" (namestring asked)))
      (uiop:run-program (list "chmod" "+x" (namestring ask)))
      (with-test-env-vars (("GIT_CONFIG_GLOBAL" (namestring config))
                           ("GIT_CONFIG_NOSYSTEM" "1")
                           ("GIT_CONFIG_COUNT" "0")
                           ("no_proxy" "127.0.0.1")
                           ("GIT_TERMINAL_PROMPT" "0")
                           ("http_proxy" "")
                           ("HTTP_PROXY" "")
                           ("https_proxy" "")
                           ("HTTPS_PROXY" "")
                           ("all_proxy" "")
                           ("ALL_PROXY" "")
                           ("GIT_ASKPASS" (namestring ask))
                           ("SSH_ASKPASS" (namestring ask)))
        (run-test-git tmp "config" "--global" "core.askPass" (namestring ask))
        (run-test-git tmp "config" "--global" "credential.helper"
                      (format nil "store --file ~S" (namestring store)))
        (dolist (directory (list module repo))
          (ensure-directories-exist directory)
          (run-test-git directory "init" "--quiet")
          (run-test-git directory "commit" "--quiet" "--allow-empty" "-m" "initial"))
        (let ((module-ref (run-test-git module "rev-parse" "HEAD")))
          (with-open-file (out (merge-pathnames "sample.asd" repo) :direction :output)
            (write-line "(asdf:defsystem \"sample\")" out))
          (with-open-file (out (merge-pathnames ".gitmodules" repo) :direction :output)
            (format out "[submodule ~S]~% path = lib~% url = ../module.git~%" "lib"))
          (run-test-git repo "add" "-f" ".gitmodules" "sample.asd")
          (run-test-git repo "update-index" "--add" "--cacheinfo"
                        (format nil "160000,~A,lib" module-ref))
          (run-test-git repo "commit" "--quiet" "-m" "add module"))
        (call-with-git-server
         tmp
         (lambda (port)
           (let ((ref (run-test-git repo "rev-parse" "HEAD"))
                  (url (format nil "http://alice:sample%2Fvalue@127.0.0.1:~D/repo.git" port))
                  (destination (merge-pathnames "checkout/" tmp)))
             (with-test-env-vars (("GIT_TRACE" (namestring trace)))
               (ok (equal (qlot/utils/git:git-ref url) ref))
               (ng (uiop:file-exists-p store))
               (qlot/utils/git:git-clone url destination :recursive nil)
               (ng (uiop:file-exists-p store))
               (qlot/utils/git:git-clone url destination :ref ref)
               (ok (equal (run-test-git (merge-pathnames "lib/" destination) "rev-parse" "HEAD")
                          (run-test-git module "rev-parse" "HEAD")))
               (ng (search "sample%2Fvalue" (uiop:read-file-string trace)))
               (ng (search "sample/value" (uiop:read-file-string trace)))
               (dolist (file '(".git/config" ".git/modules/lib/config"))
                 (ng (search "sample%2Fvalue" (uiop:read-file-string
                                              (merge-pathnames file destination)))))
               (ng (uiop:file-exists-p store))
               (let* ((source (make-instance 'qlot/source/git:source-git
                                             :project-name "sample" :remote-url url :ref ref))
                      (dist (qlot/distify/git:distify-git source (merge-pathnames "dist/" tmp))))
                 (ok (uiop:file-exists-p (merge-pathnames "archive.tar.gz" dist)))
                 (ng (search "sample%2Fvalue" (uiop:read-file-string trace)))
                 (ng (search "sample/value" (uiop:read-file-string trace)))
                 (ng (uiop:file-exists-p store)))
               (dolist (prefix '("before/" "after/"))
                 (let ((redirect (format nil "http://alice:sample%2Fvalue@127.0.0.1:~D/~Arepo.git"
                                         port prefix)))
                   (ok (equal (qlot/utils/git:git-ref redirect) ref))
                   (qlot/utils/git:git-clone redirect destination :recursive nil)
                   (ok (equal (run-test-git destination "rev-parse" "HEAD") ref))))
               (run-test-git tmp "config" "--global" "url.http://.insteadOf" "https://")
               (ok (equal (qlot/utils/git:git-ref
                           (format nil "https://alice:sample%2Fvalue@127.0.0.1:~D/repo.git" port))
                          ref))
               (run-test-git tmp "config" "--global" "--unset" "url.http://.insteadOf")
               (run-test-git tmp "config" "--global" "credential.helper"
                             "!f() { if test \"$1\" = get; then printf 'username=other-account\\npassword=other-value\\n'; fi; }; f")
               (let ((single (format nil "http://sample-word@127.0.0.1:~D/single/repo.git" port)))
                 (ok (equal (qlot/utils/git:git-ref single) ref))
                 (qlot/utils/git:git-clone single destination :recursive nil)
                 (ok (equal (run-test-git destination "rev-parse" "HEAD") ref)))
               (run-test-git tmp "config" "--global" "credential.helper"
                             "!f() { if test \"$1\" = get; then printf 'username=alice\\npassword=other-value\\n'; fi; }; f")
               (let ((account (format nil "http://alice@127.0.0.1:~D/account/repo.git" port)))
                 (ok (equal (qlot/utils/git:git-ref account) ref))
                 (qlot/utils/git:git-clone account destination :recursive nil)
                 (ok (equal (run-test-git destination "rev-parse" "HEAD") ref)))
               (ng (search "sample-word" (uiop:read-file-string trace)))
               (dolist (wrong (list (format nil "http://alice:wrong-value@127.0.0.1:~D/repo.git" port)
                                    (format nil "http://alice:@127.0.0.1:~D/repo.git" port)))
                 (ok (handler-case (progn (qlot/utils/git:git-clone wrong destination :recursive nil) nil)
                       (shell-command-error (e) (search "Authentication failed" (princ-to-string e))))))
               (dolist (args '((:checkout-to "missing-branch")
                               (:ref "refs/heads/missing-branch")))
                 (ok (handler-case (progn (apply #'qlot/utils/git:git-clone url destination args) nil)
                       (shell-command-error (e) (search "missing-branch" (princ-to-string e))))))
               (let ((broken (format nil "http://alice:sample%2Fvalue@127.0.0.1:~D/broken/repo.git" port)))
                 (ok (handler-case (progn (qlot/utils/git:git-clone broken destination :ref ref) nil)
                       (shell-command-error (e) (search "module.git" (princ-to-string e))))))
               (let* ((other (format nil "http://alice:other-value@127.0.0.1:~D/account/repo.git" port))
                      (threads (loop for remote in (list url other)
                                     for index from 1
                                     collect (let ((remote remote)
                                                   (checkout (merge-pathnames (format nil "parallel-~D/" index) tmp)))
                                               (bordeaux-threads:make-thread
                                                (lambda ()
                                                  (qlot/utils/git:git-clone remote checkout :recursive nil)
                                                  (run-test-git checkout "rev-parse" "HEAD")))))))
                 (dolist (thread threads)
                   (ok (equal (bordeaux-threads:join-thread thread) ref))))
               (ng (uiop:file-exists-p asked))))))))))

#-win32
(deftest git-http-command-form
  (with-tmp-directory (tmp)
    (let ((trace (merge-pathnames "trace" tmp))
          (uiop:*temporary-directory* tmp))
      (with-test-env-vars (("GIT_TRACE" (namestring trace))
                           ("GIT_ALLOW_PROTOCOL" "")
                           ("GIT_CONFIG_GLOBAL" (namestring (merge-pathnames "config" tmp)))
                           ("GIT_CONFIG_NOSYSTEM" "1")
                           ("GIT_CONFIG_COUNT" "0"))
        (dolist (url '("http://alice:sample-value@127.0.0.1/repo.git"
                       "https://sample-word@127.0.0.1/repo.git"
                       "http://alice:sample%0Avalue@127.0.0.1/repo.git"))
          (ok (handler-case (qlot/utils/git:git-ref url)
                (error () t))))
        (with-test-env-vars (("GITHUB_TOKEN" "sample-github-value"))
          (let ((source (make-instance 'qlot/source/git:source-git
                                       :project-name "sample" :remote-url "https://github.com/sample/repo")))
            (ok (handler-case (qlot/utils/git:git-ref (qlot/source/git:source-git-remote-access-url source))
                  (error () t)))))
        (let ((commands (uiop:read-file-string trace)))
          (ok (search "ls-remote" commands))
          (ng (search "sample-value" commands))
          (ng (search "sample-word" commands))
          (ng (search "sample-github-value" commands)))
        (ng (uiop:subdirectories tmp))
        (with-tmp-directory (repo)
          (run-test-git repo "init" "--quiet")
          (run-test-git repo "commit" "--quiet" "--allow-empty" "-m" "initial")
          (let ((ref (run-test-git repo "rev-parse" "HEAD"))
                (urls '("http://127.0.0.1/repo.git" "ssh://sample@127.0.0.1/repo.git")))
            (dolist (url urls)
              (run-test-git repo "config" "--global" "--add"
                            (format nil "url.~A.insteadOf" (namestring repo)) url))
            (delete-file trace)
            (with-test-env-vars (("GIT_ALLOW_PROTOCOL" "file"))
              (dolist (url urls)
                (ok (equal ref (qlot/utils/git:git-ref url)))
                (ng (search "--get-url" (uiop:read-file-string trace)))
                (ok (equal (list repo) (uiop:subdirectories tmp)))))))
        (ng (uiop:subdirectories tmp))))))

#+(and sbcl (not win32))
(deftest git-http-input-lifetime
  (with-tmp-directory (tmp)
    (let ((request (merge-pathnames "request" tmp))
          (config (merge-pathnames "config" tmp))
          (uiop:*temporary-directory* tmp)
          (previous-mode (sb-posix:umask 0)))
      (unwind-protect
           (with-test-env-vars (("GIT_CONFIG_GLOBAL" (namestring config))
                                ("GIT_CONFIG_NOSYSTEM" "1")
                                ("GIT_CONFIG_COUNT" "0")
                                ("GIT_TERMINAL_PROMPT" "0"))
             (with-open-file (out request :direction :output)
               (format out "protocol=http~%host=127.0.0.1~%~%"))
             (flet ((check (url expected)
                      (qlot/utils/git::call-with-git-access
                       url (lambda (sanitized options)
                             (declare (ignore sanitized))
                             (let* ((output (uiop:run-program (append (list "git") options '("credential" "fill"))
                                                              :input request :output :string :error-output :string))
                                    (directory (first (uiop:subdirectories tmp)))
                                    (file (first (uiop:directory-files directory))))
                               (ok (search expected output))
                               (ok (= #o700 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring directory))))))
                               (ok (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring file)))))))))
                      (ng (uiop:subdirectories tmp))))
               (check "http://alice:sample%2Fvalue@127.0.0.1/repo.git"
                      (format nil "username=alice~%password=sample/value~%"))
               (check "http://sample-word@127.0.0.1/repo.git"
                      (format nil "username=sample-word~%password=~%"))
               (run-test-git tmp "config" "--global" "credential.helper"
                             "!f() { printf 'username=other-account\\npassword=other-value\\n'; }; f")
               (check "http://sample-word@127.0.0.1/repo.git"
                      (format nil "username=sample-word~%password=~%"))
               (run-test-git tmp "config" "--global" "credential.helper"
                             "!f() { printf 'username=alice\\npassword=other-value\\n'; }; f")
               (check "http://alice@127.0.0.1/repo.git"
                      (format nil "username=alice~%password=other-value~%"))
               (check "http://alice:@127.0.0.1/repo.git"
                      (format nil "username=alice~%password=~%")))
             (qlot/utils/git::call-with-git-access
              "http://alice:sample%E9@127.0.0.1/repo.git"
              (lambda (url options)
                (declare (ignore url))
                (let ((output (merge-pathnames "output" tmp)))
                  (uiop:run-program (append (list "git") options '("credential" "fill"))
                                    :input request :output output)
                  (with-open-file (in output :element-type '(unsigned-byte 8))
                    (let ((octets (loop for octet = (read-byte in nil) while octet collect octet)))
                      (ok (equal (last octets 2) '(233 10))))))))
             (ok (handler-case
                     (qlot/utils/git::call-with-git-access
                      "http://alice:sample-value@127.0.0.1/repo.git"
                      (lambda (url options)
                        (declare (ignore url options))
                        (ok (uiop:subdirectories tmp))
                        (sb-posix:kill (sb-posix:getpid) sb-posix:sigint)
                        (sb-thread:wait-on-semaphore (sb-thread:make-semaphore) :timeout 5)
                        nil))
                   (sb-sys:interactive-interrupt () t)))
             (ng (uiop:subdirectories tmp)))
        (sb-posix:umask previous-mode)))))

#-win32
(deftest fetch-input-form
  (let ((functions ql-http:*fetch-scheme-functions*))
    (unwind-protect
         (progn
           (load (asdf:system-relative-pathname :qlot "local-init/qlot-10-https.lisp"))
           (with-tmp-directory (tmp)
             (let ((bin (merge-pathnames "bin/" tmp))
                   (uiop:*temporary-directory* tmp))
               (ensure-directories-exist bin)
               (dolist (tool '("curl" "wget" "fetch.sh"))
                 (let ((path (merge-pathnames tool bin)))
                   (with-open-file (out path :direction :output)
                     (write-string "#!/bin/sh
case \"$1\" in
  --version) [ \"$WGET_KIND\" = GNU ] && echo 'GNU Wget'; exit ;;
  --supports-url-input) [ \"$FETCH_KIND\" = new ] && echo url-input; exit ;;
esac
case \"${0##*/}\" in
  curl)
    [ \"$1\" = -fsSL ] || exit 1
    shift
    if [ \"$1\" = -K ]; then
      [ \"$2\" = - ] || exit 2
      IFS= read -r line
      [ \"$line\" = \"url = \\\"$EXPECTED_URL\\\"\" ] || exit 3
      shift 2
    else
      [ \"$1\" = \"$EXPECTED_URL\" ] && [ \"$PLAIN\" = yes ] || exit 4
      shift
    fi
    [ \"$1\" = -o ] && [ $# = 2 ] || exit 5
    ;;
  wget)
    if [ \"$1\" = -i ]; then
      [ \"$2\" = - ] && [ \"$WGET_KIND\" = GNU ] || exit 6
      IFS= read -r line
      [ \"$line\" = \"$EXPECTED_URL\" ] || exit 7
      shift 2
    else
      [ \"$1\" = \"$EXPECTED_URL\" ] && [ \"$PLAIN\" = yes ] || exit 8
      shift
    fi
    [ \"$1\" = -O ] && [ $# = 2 ] || exit 9
    ;;
  fetch.sh)
    if [ \"$1\" = - ]; then
      [ \"$FETCH_KIND\" = new ] || exit 10
      IFS= read -r line
      [ \"$line\" = \"$EXPECTED_URL\" ] || exit 11
    else
      [ \"$1\" = \"$EXPECTED_URL\" ] && [ \"$PLAIN\" = yes ] || exit 12
    fi
    [ $# = 3 ] && [ \"$3\" = --quiet ] || exit 13
    ;;
esac
printf '%s' \"${0##*/}\" > \"$2\"
" out))
                   (uiop:run-program (list "chmod" "+x" (namestring path)))))
               (progv (list (find-symbol "*FETCH-SCRIPT*" "QLOT/LOCAL-INIT/HTTPS"))
                   (list (namestring (merge-pathnames "fetch.sh" bin)))
                 (dolist (case '((#:curl-fetch "sample-name:sample-value@" "GNU" "new" "curl")
                                 (#:wget-fetch "sample-name:sample-value@" "GNU" "new" "wget")
                                 (#:run-fetch "sample-name:sample-value@" "GNU" "new" "fetch.sh")
                                 (#:wget-fetch "sample%2Fvalue@" "GNU" "new" "curl")
                                 (#:wget-fetch "sample%3Fvalue@" "GNU" "new" "curl")
                                 (#:wget-fetch "sample%23value@" "GNU" "new" "curl")
                                 (#:wget-fetch "sample-value@" "busybox" "new" "curl")
                                 (#:run-fetch "sample-value@" "GNU" "old" "curl")
                                 (#:curl-fetch "" "GNU" "new" "curl")
                                 (#:wget-fetch "" "GNU" "new" "wget")
                                 (#:run-fetch "" "GNU" "old" "fetch.sh")))
                   (destructuring-bind (method prefix wget-kind fetch-kind expected-tool) case
                     (let ((url (format nil "HTTP://~A127.0.0.1/archive" prefix))
                           (file (merge-pathnames "archive" tmp)))
                       (with-test-env-vars
                           (("PATH" (concatenate 'string (namestring bin) ":" (uiop:getenv "PATH")))
                            ("EXPECTED_URL" url)
                            ("WGET_KIND" wget-kind)
                            ("FETCH_KIND" fetch-kind)
                            ("PLAIN" (if (equal prefix "") "yes" "no")))
                         (ok (handler-case
                                 (progn
                                   (uiop:symbol-call '#:qlot/local-init/https method url file :quietly t)
                                   (equal expected-tool (uiop:read-file-string file)))
                               (error () nil)))
                         (when (probe-file file) (delete-file file))))))
                 (let ((url "https://127.0.0.1/archive")
                       (file (merge-pathnames "archive" tmp)))
                   (with-test-env-vars
                       (("PATH" (concatenate 'string (namestring bin) ":" (uiop:getenv "PATH")))
                        ("QLOT_FETCH" "wget")
                        ("EXPECTED_URL" url)
                        ("PLAIN" "yes"))
                     (uiop:symbol-call '#:qlot/local-init/https '#:add-to-fetch-scheme-functions)
                     (ql-http:fetch url file :quietly t)
                     (ok (equal "wget" (uiop:read-file-string file)))
                     (delete-file file)))
                 (delete-file (merge-pathnames "curl" bin))
                 (uiop:run-program
                  (list "sh" "-c"
                        "for c in sh chmod mktemp; do ln -s \"$(command -v $c)\" \"$1$c\"; done"
                        "sh" (namestring bin)))
                 (let ((url "HTTP://sample-value@127.0.0.1/archive")
                       (file (merge-pathnames "archive" tmp)))
                   (with-test-env-vars
                       (("PATH" (namestring bin))
                        ("EXPECTED_URL" url)
                        ("WGET_KIND" "busybox")
                        ("FETCH_KIND" "new")
                        ("PLAIN" "no"))
                     (uiop:symbol-call '#:qlot/local-init/https '#:wget-fetch url file :quietly t)
                     (ok (equal "fetch.sh" (uiop:read-file-string file)))
                     (delete-file file)
                     (with-test-env-vars (("FETCH_KIND" "old"))
                       (ok (handler-case
                               (progn
                                 (uiop:symbol-call '#:qlot/local-init/https '#:wget-fetch url file :quietly t)
                                 nil)
                             (error (condition) (search "curl" (princ-to-string condition)))))
                       (ng (probe-file file)))))))))
      (setf ql-http:*fetch-scheme-functions* functions))))

#+(and sbcl (not win32))
(deftest fetch-input-lifetime
  (let ((functions ql-http:*fetch-scheme-functions*))
    (unwind-protect
         (progn
           (load (asdf:system-relative-pathname :qlot "local-init/qlot-10-https.lisp"))
           (with-tmp-directory (tmp)
             (let ((uiop:*temporary-directory* tmp)
                   (mode (sb-posix:umask 0)))
               (unwind-protect
                    (dolist (outcome '(:success :failure :interrupt))
                      (flet ((consume (file)
                               (let ((directory (uiop:pathname-directory-pathname file)))
                                 (ok (= #o600 (logand #o777 (sb-posix:stat-mode
                                                           (sb-posix:stat (namestring file))))))
                                 (ok (= #o700 (logand #o777 (sb-posix:stat-mode
                                                           (sb-posix:stat (namestring directory))))))
                                 (ok (equal (list "sample") (uiop:read-file-lines file))))
                               (ecase outcome
                                 (:success t)
                                 (:failure (error "Sample failure."))
                                 (:interrupt
                                  (sb-posix:kill (sb-posix:getpid) sb-posix:sigint)
                                  (sb-thread:wait-on-semaphore (sb-thread:make-semaphore) :timeout 5)))))
                        (ok (eq outcome
                                (handler-case
                                    (progn
                                      (uiop:symbol-call '#:qlot/local-init/https
                                                        '#:call-with-download-input "sample" #'consume)
                                      :success)
                                  (sb-sys:interactive-interrupt () :interrupt)
                                  (simple-error () :failure))))
                        (ng (uiop:subdirectories tmp))))
                 (sb-posix:umask mode)))))
      (setf ql-http:*fetch-scheme-functions* functions))))

(defun http-test-octets (text)
  (map '(vector (unsigned-byte 8)) #'char-code text))

(defun read-http-test-line (stream)
  (with-output-to-string (out)
    (loop for byte = (read-byte stream nil)
          when (null byte) do (return-from read-http-test-line nil)
          until (= byte 10)
          unless (= byte 13)
            do (write-char (code-char byte) out))))

(defun write-http-test-response (stream status body &rest headers)
  (write-sequence
   (http-test-octets
    (format nil "~{~A~C~C~}"
            (loop for line in (append (list (format nil "HTTP/1.1 ~A" status)
                                             (format nil "Content-Length: ~D" (length body))
                                             "Connection: close")
                                       headers (list ""))
                  append (list line #\Return #\Newline))))
   stream)
  (write-sequence body stream)
  (finish-output stream))

(defun serve-test-request (stream handler)
  (let ((request (read-http-test-line stream)))
    (when (and request (not (equal request "")))
      (let ((headers (loop for line = (read-http-test-line stream)
                           unless line do (return-from serve-test-request)
                           until (equal line "")
                           collect (let ((colon (position #\: line)))
                                     (cons (subseq line 0 colon)
                                           (string-trim " " (subseq line (1+ colon))))))))
        (destructuring-bind (method path version) (uiop:split-string request :separator " ")
          (declare (ignore version))
          (let* ((length (parse-integer (or (cdr (assoc "Content-Length" headers :test #'string-equal)) "0")))
                 (body (make-array length :element-type '(unsigned-byte 8))))
            (when (= (read-sequence body stream) length)
              (funcall handler stream method path body headers))))))))

(defun test-http-access-p (stream path headers)
  (cond ((or (not (eql 0 (search "/restricted/" path)))
             (equal (cdr (assoc "Authorization" headers :test #'string-equal))
                    "Basic YWxpY2U6c2FtcGxlLXZhbHVl"))
         t)
        (t (write-http-test-response stream "401 Unauthorized" #()
                                     "WWW-Authenticate: Basic realm=sample")
           nil)))

(defun call-with-http-test-server (handler function)
  (let ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                       :element-type '(unsigned-byte 8)))
        (stopping nil))
    (unwind-protect
         (let ((port (usocket:get-local-port server))
               (thread (bordeaux-threads:make-thread
                         (lambda ()
                           (loop until stopping
                                 do (let ((socket (usocket:socket-accept
                                                   server :element-type '(unsigned-byte 8))))
                                      (unwind-protect
                                           (unless stopping
                                             (handler-case
                                                 (serve-test-request (usocket:socket-stream socket) handler)
                                               (stream-error () nil)
                                               (usocket:socket-error () nil)))
                                        (handler-case (usocket:socket-close socket)
                                          (stream-error () nil)
                                          (usocket:socket-error () nil)))))))))
           (flet ((connect-and-close ()
                    (usocket:socket-close
                     (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))))
             (unwind-protect
                  (progn
                    (connect-and-close)
                    (funcall function port))
               (setf stopping t)
               (connect-and-close)
               (bordeaux-threads:join-thread thread))))
      (usocket:socket-close server))))

(defmacro with-local-http (&body body)
  `(with-test-env-vars (("no_proxy" "127.0.0.1")
                        ("NO_PROXY" "127.0.0.1")
                        ("http_proxy" "") ("HTTP_PROXY" "")
                        ("https_proxy" "") ("HTTPS_PROXY" "")
                        ("all_proxy" "") ("ALL_PROXY" ""))
     ,@body))

(defun test-upload-pack (tmp repo advertise body)
  (let ((input (merge-pathnames "rpc-input" tmp))
        (output (merge-pathnames "rpc-output" tmp)))
    (with-open-file (out input :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (write-sequence body out))
    (uiop:run-program (append (list "git" "upload-pack" "--stateless-rpc")
                              (when advertise (list "--advertise-refs"))
                              (list (uiop:native-namestring repo)))
                      :input input :output output :if-output-file-exists :supersede
                      :error-output :string)
    (with-open-file (in output :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence bytes in)
        bytes))))

(defun serve-test-git (tmp stream method path body headers)
  (loop for prefix in '("/public/" "/restricted/")
        do (loop for name in '("repo.git" "module.git")
                 for base = (concatenate 'string prefix name)
                 for repo = (merge-pathnames (concatenate 'string name "/.git/") tmp)
                 do (cond
                      ((and (equal method "GET")
                            (equal path (concatenate 'string base "/info/refs?service=git-upload-pack")))
                       (when (test-http-access-p stream path headers)
                         (write-http-test-response
                          stream "200 OK"
                          (concatenate '(vector (unsigned-byte 8))
                                       (http-test-octets (format nil "001e# service=git-upload-pack~%0000"))
                                       (test-upload-pack tmp repo t body))
                          "Content-Type: application/x-git-upload-pack-advertisement"))
                       (return-from serve-test-git))
                      ((and (equal method "POST")
                            (equal path (concatenate 'string base "/git-upload-pack")))
                       (when (test-http-access-p stream path headers)
                         (write-http-test-response stream "200 OK"
                                                   (test-upload-pack tmp repo nil body)
                                                   "Content-Type: application/x-git-upload-pack-result"))
                       (return-from serve-test-git)))))
  (write-http-test-response stream "404 Not Found" #()))

(defun make-test-git-repositories (tmp)
  (let ((repo (merge-pathnames "repo.git/" tmp))
        (module (merge-pathnames "module.git/" tmp)))
    (dolist (directory (list repo module))
      (ensure-directories-exist directory)
      (run-test-git directory "init" "--quiet")
      (run-test-git directory "config" "uploadpack.allowAnySHA1InWant" "true")
      (run-test-git directory "commit" "--quiet" "--allow-empty" "-m" "initial"))
    (with-open-file (out (merge-pathnames ".gitmodules" repo) :direction :output)
      (format out "[submodule ~S]~% path = lib~% url = ../module.git~%" "lib"))
    (run-test-git repo "add" "-f" ".gitmodules")
    (run-test-git repo "update-index" "--add" "--cacheinfo"
                  (format nil "160000,~A,lib" (run-test-git module "rev-parse" "HEAD")))
    (run-test-git repo "commit" "--quiet" "-m" "add module")
    (let ((ref (run-test-git repo "rev-parse" "HEAD")))
      (run-test-git repo "commit" "--quiet" "--allow-empty" "-m" "next")
      (values (run-test-git repo "rev-parse" "HEAD") ref
              (run-test-git module "rev-parse" "HEAD")))))

(defun call-with-test-platforms (variable function)
  #+(or win32 mswindows) (declare (ignore variable))
  (funcall function)
  #-(or win32 mswindows)
  (progv (list variable) '(t)
    (funcall function)))

(defun check-test-git-source (url destination head ref module-ref store)
  (ok (equal head (qlot/utils/git:git-ref url)))
  (ng (uiop:file-exists-p store))
  (dolist (pin (list nil ref))
    (if pin
        (qlot/utils/git:git-clone url destination :ref pin)
        (qlot/utils/git:git-clone url destination))
    (ok (equal (or pin head) (run-test-git destination "rev-parse" "HEAD")))
    (ok (equal module-ref
               (run-test-git (merge-pathnames "lib/" destination) "rev-parse" "HEAD")))
    (ng (uiop:file-exists-p store))))

(deftest git-smart-http-platforms
  (with-tmp-directory (tmp :prefix "qlot platform ")
    (let ((uiop:*temporary-directory* tmp)
          (store (merge-pathnames "store" tmp))
          (switch 'qlot/utils/git::*windows-input-p*))
      (progv (list switch) '(t)
        (ok (equal "'C:/Users/a b/input'"
                   (qlot/utils/git::git-sh-path
                    (uiop:parse-native-namestring "C:\\Users\\a b\\input")))))
      (with-local-http
        (with-test-env-vars
            (("GIT_CONFIG_GLOBAL" (uiop:native-namestring (merge-pathnames "config" tmp)))
             ("GIT_CONFIG_NOSYSTEM" "1") ("GIT_CONFIG_COUNT" "0")
             ("GIT_ALLOW_PROTOCOL" "http")
             ("GIT_TERMINAL_PROMPT" "0") ("GIT_ASKPASS" "") ("SSH_ASKPASS" ""))
          ;; An empty argument is lost on Windows, so write the empty value directly.
          (with-open-file (out (merge-pathnames "config" tmp) :direction :output)
            (format out "[core]~%~CaskPass =~%" #\Tab))
          (run-test-git tmp "config" "--global" "protocol.version" "0")
          (run-test-git tmp "config" "--global" "credential.helper"
                        (format nil "store --file \"~A\""
                                (substitute #\/ #\\ (uiop:native-namestring store))))
          (multiple-value-bind (head ref module-ref) (make-test-git-repositories tmp)
            (call-with-http-test-server
             (lambda (stream method path body headers)
               (serve-test-git tmp stream method path body headers))
             (lambda (port)
               (call-with-test-platforms
                switch
                (lambda ()
                  (dolist (case '(("" "public") ("alice:sample-value@" "restricted")))
                    (destructuring-bind (userinfo prefix) case
                      (let ((url (format nil "http://~A127.0.0.1:~D/~A/repo.git" userinfo port prefix))
                            (destination (merge-pathnames "checkout/" tmp)))
                        (check-test-git-source url destination head ref module-ref store))))))))))))))

(deftest curl-http-platforms
  (let ((functions ql-http:*fetch-scheme-functions*))
    (unwind-protect
         (progn
           (load (asdf:system-relative-pathname :qlot "local-init/qlot-10-https.lisp"))
           (with-tmp-directory (tmp)
             (let ((switch (find-symbol "*WINDOWS-INPUT-P*" :qlot/local-init/https))
                   (uiop:*temporary-directory* tmp))
               (progv (list switch) '(t)
                 (uiop:symbol-call :qlot/local-init/https :call-with-download-input "sample"
                                   (lambda (file)
                                     (ok (equal (truename tmp)
                                                (truename (uiop:pathname-directory-pathname file)))))))
               (with-local-http
                 (call-with-http-test-server
                  (lambda (stream method path body headers)
                    (declare (ignore body))
                    (cond ((and (equal method "GET")
                                (member path '("/public/archive" "/restricted/archive") :test #'equal))
                           (when (test-http-access-p stream path headers)
                             (write-http-test-response stream "200 OK" (http-test-octets "sample"))))
                          (t (write-http-test-response stream "404 Not Found" #()))))
                  (lambda (port)
                    (call-with-test-platforms
                     switch
                     (lambda ()
                       (dolist (case '(("" "public") ("alice:sample-value@" "restricted")))
                         (destructuring-bind (userinfo prefix) case
                           (let ((url (format nil "HTTP://~A127.0.0.1:~D/~A/archive" userinfo port prefix))
                                 (file (merge-pathnames "archive" tmp)))
                             (uiop:symbol-call :qlot/local-init/https :curl-fetch url file :quietly t)
                             (ok (equal "sample" (uiop:read-file-string file)))
                             (delete-file file))))))))))))
      (setf ql-http:*fetch-scheme-functions* functions))))
