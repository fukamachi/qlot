(defpackage #:qlot/proxy
  (:use #:cl)
  (:import-from #:quri
                #:uri
                #:uri-host
                #:uri-scheme)
  (:export #:*proxy*
           #:proxy-for))
(in-package #:qlot/proxy)

(defvar *proxy*
  (or (uiop:getenvp "http_proxy")
      (uiop:getenvp "HTTP_PROXY")))

(defun strip-trailing-dot (name)
  (if (uiop:string-suffix-p name ".")
      (subseq name 0 (1- (length name)))
      name))

(defun ip-address-p (host)
  (or (find #\: host)
      (every (lambda (char) (or (digit-char-p char) (char= char #\.))) host)))

(defun no-proxy-p (host)
  "Whether no_proxy covers HOST, read as curl does."
  (let ((no-proxy (#+sbcl sb-sys:without-interrupts #-sbcl progn
                   (or (uiop:getenvp "no_proxy")
                       (uiop:getenvp "NO_PROXY"))))
        ;; no_proxy lists IPv6 addresses without brackets
        (host (strip-trailing-dot (string-trim "[]" host))))
    (and no-proxy
         (or (string= no-proxy "*")
             (some (lambda (entry)
                     (let* ((entry (strip-trailing-dot (string-trim '(#\Space #\Tab) entry)))
                            (entry (if (uiop:string-prefix-p "." entry)
                                       (subseq entry 1)
                                       entry)))
                       (and (string/= entry "")
                            (or (string-equal host entry)
                                ;; An IP address has no subdomains
                                (and (not (ip-address-p host))
                                     (uiop:string-suffix-p (string-downcase host)
                                                           (format nil ".~(~A~)" entry)))))))
                   (uiop:split-string no-proxy :separator '(#\, #\Space #\Tab)))))))

(defun add-default-scheme (proxy)
  "Put http:// in front of PROXY when it has no scheme, as curl does."
  (let ((end (and proxy (search "://" proxy))))
    (if (or (member proxy '(nil "") :test #'equal)
            (and end
                 (every (lambda (char) (or (alphanumericp char) (find char "+-.")))
                        (subseq proxy 0 end))))
        proxy
        (concatenate 'string "http://" proxy))))

(defun proxy-for (url)
  "Return the proxy to use for a request to URL, or NIL to connect directly."
  (let* ((uri (uri url))
         (host (uri-host uri)))
    (add-default-scheme
     (cond
       ((and host (no-proxy-p host)) nil)
       ((equalp (uri-scheme uri) "https")
        (#+sbcl sb-sys:without-interrupts #-sbcl progn
         (or (uiop:getenvp "https_proxy")
             (uiop:getenvp "HTTPS_PROXY")
             *proxy*)))
       (t *proxy*)))))

#+quicklisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Previously, this wrapper was defined in the next
  ;; eval-when block as a lambda form.
  ;;
  ;; But this caused issue when loading cached
  ;; files:
  ;; https://github.com/fukamachi/qlot/issues/104
  ;;
  ;; For some reason, a separate function definition
  ;; works as expected.
  (defun qlot-http-fetch (url &rest rest)
    (if (find :quicklisp *features*)
        (progv (list (intern (string '#:*proxy-url*) '#:ql))
            (list
             ;; do not use proxy if connect localhost
             (if (eql (search #1="qlot://localhost/" url
                              :end2 (length #1#))
                      0)
                 nil
                 (symbol-value (intern (string '#:*proxy-url*) '#:ql))))
          (apply #'orig-http-fetch url rest))
        (apply #'orig-http-fetch url rest))))

#+quicklisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (fboundp 'orig-http-fetch)
    ;; dummy for suppress style warning
    (defun orig-http-fetch (&rest args)
      (declare (ignore args))
      (error "A dummy function is called"))
    (when (find-package '#:ql-http)
      (setf (symbol-function 'orig-http-fetch)
            (fdefinition
             (find-symbol (string '#:http-fetch) '#:ql-http)))
      (setf (fdefinition (find-symbol (string '#:http-fetch) '#:ql-http))
            #'qlot-http-fetch))))
