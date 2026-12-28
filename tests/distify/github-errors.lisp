(defpackage #:qlot-tests/distify/github-errors
  (:use #:cl
        #:rove)
  (:import-from #:qlot/distify/github
                #:distify-github)
  (:import-from #:qlot/source
                #:make-source
                #:source-github-ref
                #:source-published-at)
  (:import-from #:qlot/errors
                #:github-ratelimit-error
                #:github-ratelimit-retry-after
                #:qlot-simple-error)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/http)
  (:import-from #:dexador)
  (:import-from #:quri)
  (:import-from #:local-time)
  (:import-from #:flexi-streams))
(in-package #:qlot-tests/distify/github-errors)

(defparameter *repository* "test-owner/test-repo")

(defmacro with-http-stubs ((get-stub &optional fetch-stub) &body body)
  (let ((original-get (gensym "GET"))
        (original-fetch (gensym "FETCH")))
    `(let ((,original-get (symbol-function 'qlot/http:get))
           (,original-fetch (symbol-function 'qlot/http:fetch)))
       (unwind-protect
            (let ((unexpected-request
                    (lambda (url &rest args)
                      (declare (ignore args))
                      (error "Unexpected HTTP request to ~A" url))))
              (setf (symbol-function 'qlot/http:get) (or ,get-stub unexpected-request)
                    (symbol-function 'qlot/http:fetch) (or ,fetch-stub unexpected-request))
              ,@body)
         (setf (symbol-function 'qlot/http:get) ,original-get
               (symbol-function 'qlot/http:fetch) ,original-fetch)))))

(defun failing-request (status &key headers (body "{}") (stream-body-p t))
  (lambda (url &rest args)
    (declare (ignore args))
    (let ((response-headers (make-hash-table :test 'equal)))
      (loop for (name . value) in headers
            do (setf (gethash name response-headers) value))
      (flet ((fail (response-body)
               (dex:http-request-failed status
                                        :headers response-headers
                                        :body response-body
                                        :uri (quri:uri url))))
        (if stream-body-p
            (with-open-stream (stream (make-string-input-stream body))
              (fail stream))
            (fail body))))))

(defun api-error (get-stub &rest source-options)
  (with-tmp-directory (destination)
    (with-http-stubs (get-stub)
      (handler-case
          (distify-github (apply #'make-source :github *repository* source-options)
                          destination :distinfo-only t)
        (error (condition) condition)))))

(defun archive-error (fetch-stub)
  (with-tmp-directory (destination)
    (with-http-stubs (nil fetch-stub)
      (handler-case
          (distify-github (make-source :github *repository* :ref "test-ref") destination)
        (error (condition) condition)))))

(defun check-simple-error (condition &rest report-values)
  (ok (typep condition 'qlot-simple-error))
  (when (typep condition 'qlot-simple-error)
    (dolist (value report-values)
      (ok (search value (princ-to-string condition) :test #'char-equal)))))

(deftest api-rate-limits
  (let ((reset (+ (local-time:timestamp-to-unix (local-time:now)) 120)))
    (dolist (example
             `(("429 without headers" 429 nil "{}" 60)
               ("retry-after takes precedence" 403
                (("retry-after" . "17") ("x-ratelimit-remaining" . "0")
                 ("x-ratelimit-reset" . ,(write-to-string reset)))
                "{}" 17)
               ("retry-after identifies a rate limit" 403
                (("retry-after" . "23")) "{}" 23)
               ("reset is a Unix timestamp" 403
                (("x-ratelimit-remaining" . "0")
                 ("x-ratelimit-reset" . ,(write-to-string reset)))
                "{}" nil)
               ("past reset is clamped" 403
                (("x-ratelimit-remaining" . "0") ("x-ratelimit-reset" . "1"))
                "{}" 0)
               ("secondary limit in the response stream" 403
                (("x-ratelimit-remaining" . "42"))
                "{\"message\":\"You have exceeded a secondary rate limit.\"}" 60)))
      (destructuring-bind (description status headers body expected-seconds) example
        (testing description
          (let* ((request (failing-request status :headers headers :body body))
                 (before (local-time:timestamp-to-unix (local-time:now)))
                 (condition (api-error request))
                 (after (local-time:timestamp-to-unix (local-time:now))))
            (ok (typep condition 'github-ratelimit-error))
            (when (typep condition 'github-ratelimit-error)
              (let ((seconds (github-ratelimit-retry-after condition)))
                (ok (and (integerp seconds)
                         (if expected-seconds
                             (= expected-seconds seconds)
                             (<= (max 0 (- reset after))
                                 seconds
                                 (max 0 (- reset before))))))))))))))

(deftest api-forbidden
  (check-simple-error
   (api-error (failing-request 403 :headers '(("x-ratelimit-remaining" . "42"))
                                   :body "{\"message\":\"Resource not accessible\"}"))
   *repository*))

(deftest api-forbidden-with-buffered-body
  (dolist (representation '(string (vector (unsigned-byte 8))))
    (testing (format nil "403 with a ~S body" representation)
      (flet ((request (message)
               (failing-request 403 :stream-body-p nil
                                    :body (if (eq representation 'string)
                                              message
                                              (map representation #'char-code message)))))
        (testing "Secondary rate limit"
          (let ((condition
                  (api-error (request "{\"message\":\"Secondary rate limit exceeded\"}"))))
            (ok (typep condition 'github-ratelimit-error))
            (when (typep condition 'github-ratelimit-error)
              (ok (eql (github-ratelimit-retry-after condition) 60)))))
        (testing "Permission denied"
          (check-simple-error
           (api-error (request "{\"message\":\"Resource not accessible\"}"))
           *repository*))
        (testing "Empty response"
          (check-simple-error (api-error (request "")) *repository*))))))

(deftest missing-branch-or-tag
  (dolist (kind '(:branch :tag))
    (check-simple-error (api-error (failing-request 404) kind "no-such-ref")
                        (string kind) "'no-such-ref'" *repository*))
  (check-simple-error
   (api-error (lambda (url &rest args)
                (declare (ignore url args))
                (make-string-input-stream
                 "[{\"ref\":\"refs/tags/v10\",\"object\":{\"sha\":\"wrong-sha\"}}]"))
              :tag "v1")
   "tag" "'v1'" *repository*))

(deftest tag-ref
  (with-tmp-directory (destination)
    (let ((source (make-source :github *repository* :tag "v1")))
      (with-http-stubs
          ((lambda (url &rest args)
             (declare (ignore url args))
             (make-string-input-stream "{\"object\":{\"sha\":\"tag-sha\"}}")))
        (distify-github source destination :distinfo-only t))
      (ok (equal (source-github-ref source) "tag-sha"))
      (ok (null (source-published-at source))))))

(deftest ref-name-is-percent-encoded
  (let ((o-acute (string (code-char #xF3))))
    (dolist (example
             `((:tag ,(format nil "agnes/asunci~An" o-acute) "/git/refs/tags/agnes/asunci%C3%B3n")
               (:tag "q&a" "/git/refs/tags/q%26a")
               (:tag "release#1" "/git/refs/tags/release%231")
               (:tag "50%" "/git/refs/tags/50%25")
               (:tag "v1" "/git/refs/tags/v1")
               (:branch ,(format nil "feature/~A" o-acute) "/branches/feature/%C3%B3")
               (:branch "main" "/branches/main")))
      (destructuring-bind (kind name expected-action) example
        (testing (format nil "~(~A~) ~S" kind name)
          (with-tmp-directory (destination)
            (let ((source (apply #'make-source :github *repository* (list kind name)))
                  (urls nil))
              (with-http-stubs
                  ((lambda (url &rest args)
                     (declare (ignore args))
                     (push url urls)
                     (make-string-input-stream
                      (ecase kind
                        (:tag "{\"object\":{\"sha\":\"tag-sha\"}}")
                        (:branch "{\"commit\":{\"sha\":\"branch-sha\",\"commit\":{\"committer\":{\"date\":\"2025-01-01T03:04:05Z\"}}}}")))))
                (distify-github source destination :distinfo-only t))
              (ok (equal urls
                         (list (format nil "https://api.github.com/repos/~A~A"
                                       *repository* expected-action)))))))))))

(deftest unauthorized
  (let* ((token "test-secret-token")
         (stub (failing-request 401 :body (format nil "{\"message\":\"~A\"}" token)))
         (original-getenvp (symbol-function 'uiop:getenvp)))
    (flet ((request (url &key basic-auth &allow-other-keys)
             (ok (equal basic-auth (cons "x-access-token" token)))
             (funcall stub url)))
      (unwind-protect
           (progn
             (setf (symbol-function 'uiop:getenvp)
                   (lambda (name)
                     (if (string= name "GITHUB_TOKEN")
                         token
                         (funcall original-getenvp name))))
             (dolist (condition
                      (list (api-error #'request)
                            (archive-error (lambda (url file &rest args)
                                             (declare (ignore file))
                                             (apply #'request url args)))))
               (check-simple-error condition "GITHUB_TOKEN")
               (when (typep condition 'qlot-simple-error)
                 (ok (null (search token (princ-to-string condition)))))))
        (setf (symbol-function 'uiop:getenvp) original-getenvp)))))

(deftest archive-client-error
  (check-simple-error (archive-error (failing-request 404)) *repository* "test-ref"))

(deftest default-head
  (with-tmp-directory (destination)
    (let ((source (make-source :github *repository*))
          (head-url (format nil "https://api.github.com/repos/~A/commits/HEAD" *repository*))
          (urls nil))
      (with-http-stubs
          ((lambda (url &rest args)
             (declare (ignore args))
             (push url urls)
             (make-string-input-stream
              (cond
                ((string= url head-url)
                 "{\"sha\":\"head-sha\",\"commit\":{\"committer\":{\"date\":\"2025-01-02T03:04:05Z\"}}}")
                ((search "/branches/" url)
                 "{\"commit\":{\"sha\":\"branch-sha\",\"commit\":{\"committer\":{\"date\":\"2025-01-01T03:04:05Z\"}}}}")
                (t "{\"default_branch\":\"main\"}")))))
        (distify-github source destination :distinfo-only t))
      (ok (equal urls (list head-url)))
      (ok (equal (source-github-ref source) "head-sha"))
      (ok (eql (source-published-at source) (encode-universal-time 5 4 3 2 1 2025 0))))))

(deftest missing-or-empty-default-head
  (dolist (status '(404 409))
    (check-simple-error (api-error (failing-request status)) *repository*)))

(deftest api-forbidden-with-headerless-binary-stream
  (let ((original (symbol-function 'dex:get)))
    (unwind-protect
         (dolist (message '("" "Forbidden" "Secondary rate limit exceeded"))
           (setf (symbol-function 'dex:get)
                 (lambda (url &rest args)
                   (declare (ignore args))
                   (dex:http-request-failed
                    403 :headers (make-hash-table :test 'equal)
                    :body (flexi-streams:make-in-memory-input-stream
                           (map '(vector (unsigned-byte 8)) #'char-code message))
                    :uri (quri:uri url))))
           (with-tmp-directory (destination)
             (let ((condition (handler-case
                                  (distify-github (make-source :github *repository*)
                                                  destination :distinfo-only t)
                                (error (e) e))))
               (if (search "Secondary rate limit" message)
                   (ok (typep condition 'github-ratelimit-error))
                   (check-simple-error condition *repository*)))))
      (setf (symbol-function 'dex:get) original))))
