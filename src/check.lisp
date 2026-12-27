(defpackage #:qlot/check
  (:use #:cl)
  (:import-from #:qlot/source
                #:source=
                #:source-project-name
                #:source-dist-name
                #:source-version
                #:source-local
                #:source-asdf
                #:source-dist
                #:defrost-source)
  (:import-from #:qlot/parser
                #:find-lock
                #:parse-qlfile-lock
                #:read-qlfile-for-install
                #:read-qlfile-for-outdated)
  (:import-from #:qlot/install/no-dev
                #:select-development-entries)
  (:import-from #:qlot/sectioned
                #:sectioned-qlfile-p)
  (:import-from #:qlot/secure-downloader
                #:with-secure-installer)
  (:import-from #:qlot/server
                #:with-qlot-server)
  (:import-from #:qlot/logger
                #:message)
  (:import-from #:qlot/logger
                #:whisper
                #:clear-whisper)
  (:import-from #:qlot/utils
                #:with-package-functions)
  (:import-from #:qlot/utils/ql
                #:with-quicklisp-home)
  (:import-from #:qlot/utils/qlot
                #:dump-source-registry-conf
                #:omitted-development-entries)
  (:import-from #:qlot/utils/project
                #:check-local-quicklisp
                #:*qlot-directory*
                #:*default-qlfile*
                #:ensure-qlfile-pathname
                #:local-quicklisp-home)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/errors
                #:qlfile-not-found
                #:qlfile-lock-not-found
                #:missing-projects
                #:unnecessary-projects
                #:outdated-projects)
  (:export #:check-qlfile
           #:check-project
           #:available-update-project))
(in-package #:qlot/check)

(defun registry-subsequence-p (entries registry)
  (dolist (entry registry (null entries))
    (when (equal entry (first entries))
      (pop entries))))

(defun source-registry-matches-p (qlhome required-sources allowed-sources)
  (let ((file (merge-pathnames #P"source-registry.conf" qlhome)))
    (when (uiop:file-exists-p file)
      (let ((required (with-output-to-string (out)
                        (dump-source-registry-conf out required-sources))))
        (if (equal required-sources allowed-sources)
            (equal required (uiop:read-file-string file))
            (uiop:with-safe-io-syntax ()
              (handler-case
                  (let ((actual (uiop:read-file-forms file))
                        (allowed (with-output-to-string (out)
                                   (dump-source-registry-conf out allowed-sources))))
                    (and (null (rest actual))
                         (list-length (first actual))
                         (registry-subsequence-p (read-from-string required) (first actual))
                         (registry-subsequence-p (first actual) (read-from-string allowed))))
                (reader-error () nil)
                (end-of-file () nil)
                (type-error () nil))))))))

(defun locked-dist (source)
  (with-package-functions #:ql-dist (find-dist version)
    (let ((dist (find-dist (source-dist-name source))))
      (when (and dist
                 (slot-boundp source 'qlot/source/base::version)
                 (equal (version dist) (source-version source)))
        dist))))

(defun installed-dist-systems (source)
  (with-package-functions #:ql-dist (enabledp relative-to provided-systems)
    (let ((dist (locked-dist source)))
      (when (and dist (enabledp dist)
                 (uiop:file-exists-p (relative-to dist "systems.txt"))
                 (uiop:file-exists-p (relative-to dist "releases.txt")))
        (provided-systems dist)))))

(defun missing-dist-systems (qlhome dist-systems)
  (with-quicklisp-home qlhome
    (with-package-functions #:ql-dist (name release installedp)
      (let ((indexes (make-hash-table)))
        (loop for (source . system-name) in dist-systems
              for systems = (multiple-value-bind (systems present-p) (gethash source indexes)
                              (if present-p
                                  systems
                                  (setf (gethash source indexes) (installed-dist-systems source))))
              for system = (find system-name systems :key #'name :test #'equal)
              unless (and system (installedp (release system)))
                collect system-name)))))

(defun check-qlfile (qlfile &key quiet no-dev trust-omissions)
  (unless (uiop:file-exists-p qlfile)
    (error 'qlfile-not-found :path qlfile))

  (let* ((sources (read-qlfile-for-install qlfile :silent t))
         (qlfile.lock (find-lock qlfile))
         (project-root (uiop:pathname-directory-pathname qlfile))
         (qlhome (merge-pathnames *qlot-directory* project-root)))

    (unless (uiop:file-exists-p qlfile.lock)
      (error 'qlfile-lock-not-found :path qlfile.lock))

    (check-local-quicklisp project-root)

    ;; Check if qlfile.lock is up-to-date
    (let* ((lock-sources (parse-qlfile-lock qlfile.lock))
           (lock-sources (mapcar #'defrost-source lock-sources))
           (old-sources
             (remove-if (lambda (source)
                          (let ((lock-source
                                  (find (source-project-name source) lock-sources
                                        :key #'source-project-name
                                        :test #'string=)))
                            (and lock-source
                                 (source= source lock-source))))
                        sources)))
      (when old-sources
        (error 'missing-projects
               :projects (mapcar #'source-project-name old-sources))))

    (unless (find-package '#:ql)
      (load (merge-pathnames #P"setup.lisp" qlhome)))

    (let* ((recorded (omitted-development-entries qlhome))
           (optional
             (cond
               (trust-omissions recorded)
               ((and no-dev (sectioned-qlfile-p qlfile))
                (with-quicklisp-home qlhome
                  (let ((missing (loop for source in sources
                                       when (and (typep source 'source-dist) (not (locked-dist source)))
                                         collect (source-project-name source))))
                    (when missing
                      (error 'missing-projects :projects missing))))
                (with-tmp-directory (staging)
                  (with-secure-installer ()
                    (multiple-value-bind (selected omitted dist-systems missing-systems)
                        (select-development-entries qlfile qlhome staging)
                      (declare (ignore selected))
                      (let ((missing (append missing-systems (missing-dist-systems qlhome dist-systems))))
                        (when missing
                          (error 'missing-projects :projects missing)))
                      (mapcar #'source-project-name omitted)))))
               (t
                (when recorded
                  (error 'missing-projects :projects recorded :installed-no-dev t)))))
           (required-sources
             (remove-if (lambda (source)
                          (member (source-project-name source) optional :test #'equal))
                        sources))
           (allowed-sources (if trust-omissions required-sources sources))
           (required-local-sources
             (remove-if-not (lambda (source) (typep source 'source-local))
                            required-sources))
           (local-sources
             (remove-if-not (lambda (source) (typep source 'source-local))
                            sources))
           (source-registry-up-to-date
             (or (null (if (and trust-omissions recorded)
                           local-sources
                           required-local-sources))
                 (source-registry-matches-p qlhome required-sources allowed-sources)))
           (missing-local-sources
             (unless source-registry-up-to-date
               (or (when no-dev
                     (remove-if (lambda (source)
                                  (source-registry-matches-p qlhome (list source) allowed-sources))
                                required-local-sources))
                   required-local-sources))))
      (when (and (null required-local-sources) (not source-registry-up-to-date))
        (error 'unnecessary-projects :projects (mapcar #'source-project-name local-sources)))
      (with-quicklisp-home qlhome
        (let ((old-sources
                (remove-if (lambda (source)
                             (typecase source
                               (source-local
                                (not (member source missing-local-sources)))
                               (source-asdf
                                (let ((asdf-dir (merge-pathnames #P"local-projects/asdf/" qlhome)))
                                  (and (uiop:directory-exists-p asdf-dir)
                                       (let ((version-file (merge-pathnames #P"version.lisp-expr" asdf-dir)))
                                         ;; XXX: Skip if the version file doesn't exist.
                                         (or (not (uiop:file-exists-p version-file))
                                             ;; A version file that can't be read counts as out of date.
                                             #+mallet (declaim (mallet:suppress-next :no-ignore-errors))
                                             (ignore-errors
                                               (equal (uiop:read-file-form version-file)
                                                      (source-version source))))))))
                               (otherwise (locked-dist source))))
                           required-sources)))
          (when old-sources
            (error 'missing-projects
                   :projects (mapcar #'source-project-name old-sources))))
        (with-package-functions #:ql-dist (all-dists name)
          (let ((extra-dists
                  (append
                   (remove-if (lambda (dist-name)
                                (find dist-name allowed-sources :test #'string= :key #'source-dist-name))
                              (mapcar #'name (all-dists)))
                   (and (not (find-if (lambda (source)
                                        (typep source 'source-asdf))
                                      allowed-sources))
                        (let ((asdf-dir (merge-pathnames #P"local-projects/asdf/" qlhome)))
                          (and (uiop:directory-exists-p asdf-dir)
                               (list "asdf")))))))
            (when extra-dists
              (error 'unnecessary-projects
                     :projects extra-dists)))))))
  (unless quiet
    (message "Lock file is up-to-date.")))

(defun check-project (object &key quiet no-dev trust-omissions)
  (etypecase object
    ((or symbol string)
     (check-project (asdf:find-system object) :quiet quiet :no-dev no-dev :trust-omissions trust-omissions))
    (asdf:system
     (check-qlfile (asdf:system-relative-pathname object *default-qlfile*) :quiet quiet :no-dev no-dev :trust-omissions trust-omissions))
    (pathname
     (check-qlfile (ensure-qlfile-pathname object) :quiet quiet :no-dev no-dev :trust-omissions trust-omissions))))

(defun available-update-project (object &key projects)
  (etypecase object
    ((or symbol string)
     (available-update-project (asdf:find-system object) :projects projects))
    (asdf:system
     (available-update-project (asdf:system-relative-pathname object *default-qlfile*) :projects projects))
    (pathname
     (check-local-quicklisp object)
     (let* ((qlfile (ensure-qlfile-pathname object))
            (sources (read-qlfile-for-outdated qlfile))
            (sources
              (if (null projects)
                  sources
                  (remove-if-not (lambda (source)
                                   (find (source-project-name source) projects
                                         :test 'equal))
                                 sources)))
            (quicklisp-home (local-quicklisp-home object))
            (new-update-projects '()))
       (when projects
         (let ((missing (set-difference projects (mapcar #'source-project-name sources)
                                        :test 'equal)))
           (when missing
             (error 'missing-projects :projects missing))))
       (let ((omitted (omitted-development-entries quicklisp-home)))
         (setf sources (remove-if (lambda (source)
                                    (member (source-project-name source) omitted :test #'equal))
                                  sources)))
       (unless (find-package '#:ql)
         (load (merge-pathnames #P"setup.lisp" quicklisp-home)))
       (with-quicklisp-home quicklisp-home
         (with-tmp-directory (tmp-dir)
           (dolist (source sources)
             ;; A local source has no dist and nothing to update
             (unless (typep source 'source-local)
               (with-package-functions #:ql-dist (find-dist version available-update)
                (let ((dist (find-dist (source-dist-name source))))
                  (cond
                    (dist
                     (whisper "Checking update of ~S..." (source-project-name source))
                     (with-qlot-server (source :destination tmp-dir
                                               :distinfo-only t
                                               :silent t)
                       (let ((new-dist (with-quicklisp-home tmp-dir
                                         (available-update dist))))
                         (cond
                           (new-dist
                            (push (source-project-name source) new-update-projects)
                            (message "New version of ~S is available.~%  Current: ~A~%  Latest:  ~A"
                                     (source-project-name source)
                                     (version dist)
                                     (version new-dist)))
                           (t
                            (clear-whisper))))))
                    (t
                     (message "~S is not installed yet. Skipped."
                              (source-project-name source))))))))
           (when new-update-projects
             (error 'outdated-projects
                    :projects (reverse new-update-projects)))))))))
