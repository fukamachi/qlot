(defpackage #:qlot-tests/prefetch
  (:use #:cl #:rove)
  (:import-from #:qlot/install)
  (:import-from #:qlot/http)
  (:import-from #:qlot/cache)
  (:import-from #:qlot/logger)
  (:import-from #:qlot/proxy)
  (:import-from #:qlot/secure-downloader #:with-secure-installer)
  (:import-from #:qlot/utils/tmp #:with-tmp-directory)
  (:import-from #:bordeaux-threads))
(in-package #:qlot-tests/prefetch)

(defun call-with-stubs (bindings function)
  (let ((originals (mapcar (lambda (binding)
                            (cons (car binding) (symbol-function (car binding))))
                          bindings)))
    (unwind-protect
         (progn
           (loop for (name . stub) in bindings
                 do (setf (symbol-function name) stub))
           (funcall function))
      (loop for (name . original) in originals
            do (setf (symbol-function name) original)))))

;; The MD5 of what WRITE-ARCHIVE writes by default
(defparameter *archive-md5* "b95f67f61ebb03619622d798f45fc2d3")

(defun write-archive (path &optional (size 3))
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
    (dotimes (index size)
      (write-byte index stream))))

(defun archive-path (home name)
  (merge-pathnames (format nil "archives/~A.tar.gz" name) home))

(defun exercise-install (home names fetch ensure &key (jobs nil jobs-p) (cache t))
  (let ((qlot/cache:*cache-enabled* cache)
        (qlot/proxy:*proxy* "test-proxy")
        (qlot/logger:*debug* t)
        (main-thread (bt2:current-thread))
        (worker-lookups nil))
    (flet ((dist-stub (name function)
             (cons (intern (string name) '#:ql-dist)
                   (lambda (&rest args)
                     (unless (eq (bt2:current-thread) main-thread)
                       (setf worker-lookups t))
                     (apply function args)))))
      (call-with-stubs
       (list
        (cons 'qlot/install::project-dependencies-in-child-process
              (lambda (root qlhome)
                (declare (ignore root qlhome))
                names))
        (dist-stub '#:find-system #'identity)
        (dist-stub '#:release #'identity)
        (dist-stub '#:name #'identity)
        (dist-stub '#:dist #'identity)
        (dist-stub '#:canonical-distinfo-url (constantly "https://example.org/dist.txt"))
        (dist-stub '#:archive-md5 (constantly *archive-md5*))
        (dist-stub '#:archive-size (constantly 3))
        (dist-stub '#:archive-url
                   (lambda (name)
                     (format nil "~A://example.org/~A.tar.gz"
                             (cond ((equal name "local") "qlot")
                                   ((equal name "secure") "https")
                                   (t "http"))
                             name)))
        (dist-stub '#:installedp (lambda (name) (equal name "installed")))
        (dist-stub '#:local-archive-file (lambda (name) (archive-path home name)))
        (dist-stub '#:ensure-installed ensure)
        (cons 'qlot/cache:release-cache-exists-p
              (lambda (url name md5)
                (and (equal url (qlot/cache:canonicalize-dist-url "https://example.org/dist.txt"))
                     (equal md5 *archive-md5*)
                     (equal name "cached"))))
        (cons 'qlot/http:fetch fetch))
       (lambda ()
         (if jobs-p
             (qlot/install::install-dependencies home home :concurrency jobs)
             (qlot/install::install-dependencies home home)))))
    (ng worker-lookups "Quicklisp lookups run on the calling thread")))

(deftest prefetch-eligible-archives
  (dolist (cache '(t nil))
    (with-tmp-directory (home)
      (let ((names '("missing" "installed" "cached" "on-disk" "local" "secure"))
             (expected (if cache '("missing" "secure") '("missing" "secure" "cached")))
             (fetched nil)
             (installed nil)
             (lock (bt2:make-lock)))
        (write-archive (archive-path home "on-disk"))
        (exercise-install
         home names
         (lambda (url target)
           (bt2:with-lock-held (lock)
             (push (list url qlot/proxy:*proxy* qlot/logger:*debug*)
                   fetched))
           (write-archive target))
         (lambda (name)
           (unless installed
             (ok (every (lambda (entry) (probe-file (archive-path home entry))) expected)
                 "All eligible archives exist before the first ensure-installed"))
           (push name installed))
         :cache cache)
        (ok (equal installed (reverse names)))
        (ok (equal (sort (mapcar #'first fetched) #'string<)
                   (sort (mapcar (lambda (name)
                                   (format nil "https://example.org/~A.tar.gz" name))
                                 expected)
                         #'string<)))
        (ok (every (lambda (entry) (equal (cdr entry) '("test-proxy" t))) fetched))))))

(defun check-fetch-concurrency (limit &rest options)
  (with-tmp-directory (home)
    (let ((minimum (min limit 2))
          (active 0)
          (peak 0)
          (gate-open (= limit 1))
          (deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second)))
          (completed 0)
          (lock (bt2:make-lock))
          (ready (bt2:make-condition-variable))
          (names '("one" "two" "three" "four" "five" "six" "seven" "eight")))
      (apply #'exercise-install home names
             (lambda (url target)
               (declare (ignore url))
               (bt2:with-lock-held (lock)
                 (incf active)
                 (setf peak (max active peak))
                 (loop for remaining = (- deadline (get-internal-real-time))
                       until (or gate-open (<= limit peak))
                       while (plusp remaining)
                       do (bt2:condition-wait ready lock
                                              :timeout (/ remaining internal-time-units-per-second)))
                 (unless gate-open
                   (setf gate-open t)
                   (bt2:condition-broadcast ready)))
               (unwind-protect
                    (write-archive target)
                 (bt2:with-lock-held (lock)
                   (decf active)
                   (incf completed))))
             (lambda (name) (declare (ignore name)))
             options)
      (ok (= completed (length names)))
      (ok (<= minimum peak limit)))))

(deftest prefetch-concurrency
  (check-fetch-concurrency 1 :jobs 1)
  (check-fetch-concurrency 1 :jobs 0)
  (check-fetch-concurrency #+(or ecl clasp win32) 1 #-(or ecl clasp win32) 2 :jobs 2)
  (check-fetch-concurrency #+(or ecl clasp win32) 1 #-(or ecl clasp win32) 4 :jobs 8)
  (check-fetch-concurrency #+(or ecl clasp win32) 1 #-(or ecl clasp win32) 4))

(define-condition archive-fetch-error (error) ())

(defun check-prefetch-failure (jobs)
  (with-tmp-directory (home)
    (let ((names '("failed" "short" "complete"))
          (condition (make-condition 'archive-fetch-error))
          (attempts nil)
          (lock (bt2:make-lock))
          #+(and sbcl (not win32)) (complete-inode nil)
          (installed nil)
          (retried nil))
      (flet ((fetch (url target)
               (let* ((name (subseq url (1+ (position #\/ url :from-end t)) (search ".tar.gz" url)))
                      (final (archive-path home name)))
                 (when (and installed (equal name "failed"))
                   (setf retried (uiop:pathname-equal target final))
                   (error condition))
                 (write-archive target (if (equal name "short") 2 3))
                 #+(and sbcl (not win32))
                 (when (equal name "complete")
                   (setf complete-inode (sb-posix:stat-ino (sb-posix:stat target))))
                 (bt2:with-lock-held (lock)
                   (push (list target (probe-file final)) attempts))
                 (when (equal name "failed") (error condition)))))
        (let ((failure
                (handler-case
                    (with-secure-installer ()
                      (exercise-install
                       home names #'fetch
                       (lambda (name)
                         (push name installed)
                         (ok (equal (mapcar #'file-namestring
                                           (uiop:directory-files (merge-pathnames "archives/" home)))
                                    '("complete.tar.gz")))
                         #+(and sbcl (not win32))
                         (ok (= complete-inode
                                (sb-posix:stat-ino (sb-posix:stat (archive-path home "complete"))))
                             "The final archive is the downloaded file")
                         (uiop:symbol-call '#:ql-http '#:fetch
                                           "http://example.org/failed.tar.gz"
                                           (archive-path home name)))
                       :jobs jobs))
                  (archive-fetch-error (error) error))))
          (ok (= (length attempts) 3))
          (dolist (attempt attempts)
            (destructuring-bind (target final-existed) attempt
              (ng (probe-file target))
              (ok (uiop:pathname-equal (uiop:pathname-directory-pathname target)
                                       (merge-pathnames "archives/" home)))
              (ng final-existed)))
          (ok (equal installed '("failed")))
          (ok retried)
          (ok (eq failure condition)))))))

(deftest prefetch-publishes-only-complete-archives
  (check-prefetch-failure 1)
  #-(or ecl clasp win32)
  (check-prefetch-failure 2))

(defun check-prefetch-interrupt (jobs)
  (with-tmp-directory (home)
    (let ((caller (bt2:current-thread))
          (lock (bt2:make-lock))
          (blocked (bt2:make-semaphore))
          (started 0)
          (ended 0)
          (installed nil))
      (ok (eq :interrupted
              (catch 'interrupted
                (exercise-install
                 home '("one" "two" "three" "four")
                 (lambda (url target)
                   (declare (ignore url))
                   (write-archive target)
                   (unwind-protect
                        (let ((count (bt2:with-lock-held (lock) (incf started))))
                          (cond ((= jobs 1) (throw 'interrupted :interrupted))
                                ((= count jobs)
                                 (bt2:interrupt-thread
                                  caller (lambda () (throw 'interrupted :interrupted)))))
                          (bt2:wait-on-semaphore blocked :timeout 30))
                     (bt2:with-lock-held (lock) (incf ended))))
                 (lambda (name) (push name installed))
                 :jobs jobs)
                :completed))
          "The interrupt reaches the calling thread")
      (ok (= started jobs) "Queued downloads do not start")
      (ok (= ended started) "All started downloads finish unwinding")
      (ng installed)
      (ng (uiop:directory-files (merge-pathnames "archives/" home))))))

(deftest prefetch-stops-on-interrupt
  (check-prefetch-interrupt 1)
  #-(or ecl clasp win32)
  (check-prefetch-interrupt 2))
