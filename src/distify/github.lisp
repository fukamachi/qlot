(defpackage #:qlot/distify/github
  (:use #:cl)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-version
                #:source-version-prefix
                #:source-published-at
                #:source-github-repos
                #:source-github-ref
                #:source-github-branch
                #:source-github-tag
                #:source-github-url)
  (:import-from #:qlot/progress
                #:progress)
  (:import-from #:qlot/utils/distify
                #:releases.txt
                #:systems.txt
                #:write-source-distinfo
                #:extract-source-tarball)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/utils
                #:split-with)
  (:import-from #:qlot/http)
  (:import-from #:qlot/errors
                #:qlot-simple-error
                #:github-ratelimit-error)
  (:import-from #:yason)
  (:import-from #:local-time)
  (:import-from #:quri)
  (:export #:distify-github))
(in-package #:qlot/distify/github)

(defun github-credentials ()
  (let ((github-token (uiop:getenvp "GITHUB_TOKEN")))
    (when github-token
      (cons "x-access-token" github-token))))

(defun github-token-error ()
  (error 'qlot-simple-error
         :format-control "GitHub authentication failed. Check your GITHUB_TOKEN."))

(defun github-ref-not-found (repos kind name)
  (error 'qlot-simple-error
         :format-control "GitHub ~A '~A' was not found in '~A', or the repository is missing or not accessible."
         :format-arguments (list kind name repos)))

(defun github-retry-after (retry-after exhausted-p headers)
  (or (and retry-after (parse-integer retry-after :junk-allowed t))
      (when exhausted-p
        (let* ((reset (gethash "x-ratelimit-reset" headers))
               (reset-time (and reset (parse-integer reset :junk-allowed t))))
          (when reset-time
            (max 0 (- reset-time (local-time:timestamp-to-unix (local-time:now)))))))
      60))

(defun github-secondary-rate-limit-p (body)
  (let ((message "secondary rate limit"))
    (typecase body
      (stream (search message (uiop:slurp-stream-string body) :test #'char-equal))
      (string (search message body :test #'char-equal))
      ((vector (unsigned-byte 8))
       (search message body
               :test (lambda (character octet)
                       (and (< octet 128)
                            (char-equal character (code-char octet))))))
      (otherwise nil))))

(defun handle-github-api-error (condition repos action cred ref-kind ref-name)
  (let* ((status (dex:response-status condition))
         (headers (dex:response-headers condition))
         (retry-after (gethash "retry-after" headers))
         (exhausted-p (equal (gethash "x-ratelimit-remaining" headers) "0")))
    (cond
      ((or (= status 429)
           (and (= status 403)
                (or exhausted-p retry-after
                    (github-secondary-rate-limit-p (dex:response-body condition)))))
       (error 'github-ratelimit-error
              :repos repos
              :retry-after (github-retry-after retry-after exhausted-p headers)
              :token-used (not (null cred))
              :http-error condition))
      ((= status 403)
       (error 'qlot-simple-error
              :format-control "GitHub denied access to '~A'."
              :format-arguments (list repos)))
      ((= status 401)
       (github-token-error))
      ((= status 404)
       (when ref-kind
         (github-ref-not-found repos ref-kind ref-name))
       (error 'qlot-simple-error
              :format-control "GitHub repository '~A' is missing or not accessible."
              :format-arguments (list repos)))
      ((and (= status 409) (string= action "/commits/HEAD"))
       (error 'qlot-simple-error
              :format-control "GitHub repository '~A' has no commits."
              :format-arguments (list repos))))))

(defun retrieve-from-github (repos action &key ref-kind ref-name)
  (let ((cred (github-credentials)))
    (handler-bind ((dex:http-request-failed
                     (lambda (condition)
                       (handle-github-api-error condition repos action cred ref-kind ref-name))))
      (yason:parse
       (apply #'qlot/http:get
              (format nil "https://api.github.com/repos/~A~A" repos action)
              :want-stream t
              (when cred
                `(:basic-auth ,cred)))))))

(defun encode-ref-name (name)
  "Percent-encode each part of a tag or branch NAME for a GitHub API URL, keeping the slashes."
  (format nil "~{~A~^/~}"
          (mapcar #'quri:url-encode (split-with #\/ name))))

(defun retrieve-source-git-ref-from-github (source)
  (let ((repos (source-github-repos source)))
    (labels ((get-tag-ref (name)
               (let ((tag-info (retrieve-from-github repos
                                                     (format nil "/git/refs/tags/~A"
                                                             (encode-ref-name name))
                                                     :ref-kind "tag" :ref-name name)))
                 (when (listp tag-info)
                   (github-ref-not-found repos "tag" name))
                 (values (gethash "sha" (gethash "object" tag-info)))))
             (get-branch-ref (name)
               (let ((branch-info
                       (retrieve-from-github repos
                                             (format nil "/branches/~A" (encode-ref-name name))
                                             :ref-kind "branch" :ref-name name)))
                 (values
                  (reduce #'gethash '("sha" "commit")
                          :initial-value branch-info
                          :from-end t)
                  (reduce #'gethash '("date" "committer" "commit" "commit")
                          :initial-value branch-info
                          :from-end t)))))
      (cond
        ((source-github-ref source))
        ((source-github-branch source)
         (get-branch-ref (source-github-branch source)))
        ((source-github-tag source)
         (get-tag-ref (source-github-tag source)))
        (t
         (let ((head (retrieve-from-github repos "/commits/HEAD")))
           (values
            (gethash "sha" head)
            (reduce #'gethash '("date" "committer" "commit")
                    :initial-value head
                    :from-end t))))))))

(defun load-source-github-version (source)
  (unless
          ;; The slot is unbound until the ref is retrieved.
          #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
          (ignore-errors (source-github-ref source))
    (progress "Retrieving the git ref from GitHub.")
    (multiple-value-bind (ref date)
        (retrieve-source-git-ref-from-github source)
      (setf (source-github-ref source) ref)
      (when date
        (setf (source-published-at source)
              (local-time:timestamp-to-universal (local-time:parse-rfc3339-timestring date))))))
  (unless
          ;; The slot is unbound until the version is set.
          #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
          (ignore-errors (source-version source))
    (setf (source-version source)
          (format nil "~A~A"
                  (source-version-prefix source)
                  (source-github-ref source)))))

(defun distify-github (source destination &key distinfo-only)
  (load-source-github-version source)

  (let ((*default-pathname-defaults*
          (uiop:ensure-absolute-pathname
           (merge-pathnames
            (make-pathname :directory
                           `(:relative ,@(append (split-with #\/ (source-project-name source))
                                                 (list (source-version source)))))
            destination))))
    (ensure-directories-exist *default-pathname-defaults*)

    (progress "Writing the distinfo to ~S." destination)
    ;; TODO: Stop making an extra API request just for getting the published time.
    ;;   It is used only when using `qlot outdated`. Maybe it can be deferred until then?
    #+todo
    (when (and (not distinfo-only)
               (not (source-published-at source)))
      (setf (source-published-at source)
            (local-time:timestamp-to-universal
             (local-time:parse-rfc3339-timestring
              (cond
                ((source-github-tag source)
                 (reduce #'gethash
                         '("date" "tagger")
                         :initial-value
                         (retrieve-from-github (source-github-repos source)
                                               (format nil "/git/tags/~A" (source-github-ref source)))
                         :from-end t))
                (t
                 (reduce #'gethash
                         '("date" "committer" "commit")
                         :initial-value
                         (retrieve-from-github (source-github-repos source)
                                               (format nil "/commits/~A" (source-github-ref source)))
                         :from-end t)))))))
    (write-source-distinfo source destination
                           (and (source-published-at source)
                                (list :qlot.published-at (source-published-at source))))
    (progress "Wrote the distinfo to ~S." destination)

    (when distinfo-only
      (return-from distify-github))

    (with-tmp-directory (softwares-dir)
      (let ((archive-file (merge-pathnames "archive.tar.gz")))
        (unless (uiop:file-exists-p archive-file)
          (progress "Downloading ~S." (source-github-url source))
          (let ((cred (github-credentials)))
            (handler-bind ((dex:http-request-failed
                             (lambda (condition)
                               (let ((status (dex:response-status condition)))
                                 (cond
                                   ((= status 401)
                                    (github-token-error))
                                   ((<= 400 status 499)
                                    (error 'qlot-simple-error
                                           :format-control "Could not download the GitHub archive for '~A' at ref '~A' (HTTP ~D)."
                                           :format-arguments (list (source-github-repos source)
                                                                   (source-github-ref source)
                                                                   status))))))))
              (apply #'qlot/http:fetch (source-github-url source) archive-file
                     (when cred
                       `(:basic-auth ,cred)))))
          (progress "Downloaded ~S." (source-github-url source)))

        (unless (and (uiop:file-exists-p "systems.txt")
                     (uiop:file-exists-p "releases.txt"))
          (progress "Extracting a tarball.")
          (let ((source-directory (extract-source-tarball source archive-file softwares-dir)))
            (progress "Writing systems.txt.")
            (uiop:with-output-file (out "systems.txt" :if-exists :supersede)
              (princ (systems.txt (source-project-name source)
                                  source-directory)
                     out))
            (progress "Writing releases.txt.")
            (uiop:with-output-file (out "releases.txt" :if-exists :supersede)
              (princ (releases.txt (source-project-name source)
                                   (source-version source)
                                   source-directory
                                   archive-file)
                     out))))))

    *default-pathname-defaults*))
