(defpackage #:qlot-tests/proxy
  (:use #:cl
        #:rove)
  (:import-from #:qlot/proxy
                #:*proxy*
                #:proxy-for)
  (:import-from #:qlot/http)
  (:import-from #:dexador)
  (:import-from #:quri)
  (:import-from #:flexi-streams))
(in-package #:qlot-tests/proxy)

(defun restore-env (name value)
  (cond
    (value (setf (uiop:getenv name) value))
    ;; UIOP cannot remove a variable on every implementation
    (t
     #+(and sbcl (not win32)) (sb-posix:unsetenv name)
     #-(and sbcl (not win32)) (setf (uiop:getenv name) ""))))

(defun call-with-env (variables function)
  "Call FUNCTION with only VARIABLES among the proxy variables."
  (let* ((names '("https_proxy" "HTTPS_PROXY" "no_proxy" "NO_PROXY"))
         (saved (mapcar #'uiop:getenv names)))
    (unwind-protect
         (progn
           ;; Clear all before setting any: names differing only in case
           ;; are one variable on Windows.
           (dolist (name names)
             (setf (uiop:getenv name) ""))
           (loop for (name . value) in variables
                 do (setf (uiop:getenv name) value))
           (funcall function))
      (mapc #'restore-env names saved))))

(defmacro with-env ((&rest variables) &body body)
  `(call-with-env ',variables (lambda () ,@body)))

(deftest proxy-without-scheme-tests
  (dolist (value '("127.0.0.1:3128" "user:password@proxy.test:3128"))
    (let ((expected (format nil "http://~A" value)))
      (dolist (name '("https_proxy" "HTTPS_PROXY"))
        (let ((*proxy* nil))
          (call-with-env `((,name . ,value))
                         (lambda ()
                           (ok (equal (proxy-for "https://example.com/") expected)
                               name)))))
      ;; *proxy* holds http_proxy, HTTP_PROXY or what a caller set
      (let ((*proxy* value))
        (with-env ()
          (ok (equal (proxy-for "http://example.com/") expected))
          (ok (equal (proxy-for "https://example.com/") expected)))))))

(deftest proxy-with-scheme-tests
  (dolist (value '("http://proxy.test:3128"
                   "HTTPS://user:password@proxy.test:3128"
                   "socks5://127.0.0.1:1080"))
    (let ((*proxy* value))
      (with-env ()
        (ok (equal (proxy-for "http://example.com/") value))
        (ok (equal (proxy-for "https://example.com/") value)))))
  ;; "://" in a password is no scheme
  (let ((*proxy* "user:a://b@proxy.test:3128"))
    (with-env ()
      (ok (equal (proxy-for "http://example.com/")
                 "http://user:a://b@proxy.test:3128")))))

(deftest no-proxy-value-tests
  (let ((*proxy* nil))
    (with-env ()
      (ok (null (proxy-for "http://example.com/")))
      (ok (null (proxy-for "https://example.com/"))))
    (with-env (("https_proxy" . "127.0.0.1:3128")
               ("no_proxy" . "example.com"))
      (ok (null (proxy-for "https://example.com/"))))))

(deftest no-proxy-space-separated
  (let ((*proxy* "http://proxy.test:3128"))
    (dolist (entries (list "other.test example.com" " other.test, example.com  "
                          (format nil "other.test~Cexample.com" #\Tab)))
      (call-with-env `(("no_proxy" . ,entries))
                     (lambda ()
                       (ok (null (proxy-for "http://example.com/")))
                       (ok (null (proxy-for "https://other.test/")))
                       (ok (equal (proxy-for "http://unmatched.test/") *proxy*)))))))

(deftest redirect-reselects-proxy
  (let ((*proxy* "http://proxy.test:3128")
        (original (symbol-function 'dex:get))
        (auth '("user" . "password")))
    (with-env (("no_proxy" . "direct.test")
               ("https_proxy" . "https://secure-proxy.test:3128"))
      (unwind-protect
           (dolist (example '(("http://proxied.test/start" "http://direct.test/final" nil)
                              ("http://direct.test/start" "http://proxied.test/final" nil)
                              ("http://proxied.test/start" "https://proxied.test/final" nil)
                              ("http://proxied.test/start" "/final" t)))
             (destructuring-bind (start location same-origin) example
               (let ((requests nil)
                     (destination (quri:render-uri (quri:merge-uris location start))))
                 (setf (symbol-function 'dex:get)
                       (lambda (url &key proxy basic-auth (max-redirects 5) &allow-other-keys)
                         (let ((url (quri:render-uri (quri:uri url)))
                               (headers (make-hash-table :test 'equal)))
                           (push (list url proxy basic-auth) requests)
                           (cond
                             ((and (equal url start) (zerop max-redirects))
                              (setf (gethash "location" headers) location)
                              (setf (gethash "content-length" headers) "0")
                              (values (flexi-streams:make-in-memory-input-stream
                                       (make-array 0 :element-type '(unsigned-byte 8)))
                                      302 headers (quri:uri url)))
                             (t
                              (values (flexi-streams:make-in-memory-input-stream
                                       (make-array 2 :element-type '(unsigned-byte 8)
                                                     :initial-contents '(111 107)))
                                      200 headers (quri:uri destination)))))))
                 (ok (equalp (qlot/http:get start :force-binary t :basic-auth auth) #(111 107)))
                 (ok (equal (reverse requests)
                            (list (list start (proxy-for start) auth)
                                  (list destination (proxy-for destination)
                                        (when same-origin auth))))))))
        (setf (symbol-function 'dex:get) original)))))
