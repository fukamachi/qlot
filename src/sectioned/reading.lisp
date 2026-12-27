(defpackage #:qlot/sectioned/reading
  (:use #:cl
        #:qlot/source
        #:qlot/sectioned/refusals)
  (:import-from #:qlot/utils
                #:starts-with)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:export #:*format-version*
           #:*header-line*
           #:sectioned-qlfile-p
           #:blank-qlfile-p
           #:read-file-content
           #:read-items
           #:check-content
           #:read-sectioned-qlfile
           #:quicklisp-source-p))
(in-package #:qlot/sectioned/reading)

;;; A qlfile written as sections:
;;;
;;;   (:qlot "2.0")
;;;   (:overrides ("name" :github "owner/repo") ...)
;;;   (:dev-dependencies ("name") ...)
;;;   (:dists (:quicklisp) (:dist "name" "url") (:asdf "tag"))

(defparameter *format-version* "2.0")

;; The header replacing a part of a line, and the line written as a new one.  An old Qlot prints
;; the line as it is written, so its comment tells what to do.
(defparameter *header* (format nil "(:qlot ~S)" *format-version*))
(defparameter *header-line*
  (format nil "~A ; this file needs Qlot ~A or newer" *header* *format-version*))

(defparameter *section-names* '(:overrides :dev-dependencies :dists))
(defparameter *source-keys* '(:github :git :path :http :ql :ultralisp :ql-dist))

(defun read-file-content (file &optional (external-format :utf-8))
  "Return the text of FILE without its byte order mark, and the mark."
  (let* ((content (uiop:read-file-string file :external-format external-format))
         (start (if (eq external-format :utf-8)
                    (- (length content)
                       (length (string-left-trim (list (code-char #xFEFF)) content)))
                    ;; The bytes of a mark, read one by one
                    (if (starts-with (map 'string #'code-char '(#xEF #xBB #xBF)) content) 3 0))))
    (values (subseq content start) (subseq content 0 start))))

(defun sectioned-qlfile-p (file)
  "Whether FILE is written in sections."
  ;; Latin-1 never fails to decode, and all the characters looked at are ASCII.
  (let* ((content (read-file-content file :iso-8859-1))
         (pos (skip-blank content 0 :line-comments '(#\; #\#))))
    (and (< pos (length content))
         (char= (char content pos) #\()
         (or (indentation content pos)
             (starts-with "(:qlot"
                          (string-downcase (subseq content pos (min (+ pos 6) (length content)))))
             (let ((old-pos (skip-blank content 0 :line-comments '(#\; #\#) :block-comments nil)))
               (not (and (< old-pos (length content))
                         (alpha-char-p (char content old-pos)))))))))

(defun blank-qlfile-p (file)
  "Whether there's no FILE, or nothing but blanks in it."
  (or (not (uiop:file-exists-p file))
      (every #'whitespacep (read-file-content file :iso-8859-1))))

;;
;; Entries

(defun allowed-options (source-key)
  (case source-key
    ((:github :git) '(:ref :tag :branch))
    (:http '(:md5))
    (:ql-dist '(:version))
    (otherwise nil)))

(defun text-p (value)
  "Whether VALUE is a non-empty string on one line."
  (and (stringp value)
       (string/= value "")
       (not (find #\Newline value))))

(defun valid-value-p (key value)
  (or (text-p value)
      (case key
        (:ql (member value '(:latest :upstream)))
        ((:ultralisp :version) (eq value :latest))
        (otherwise nil))))

(defun proper-list-p* (value)
  (and (listp value)
       (null (cdr (last value)))))

(defun known-keys ()
  (append *source-keys* '(:ref :tag :branch :md5 :version)))

(defun value-template (key)
  (ecase key
    (:github "OWNER/REPO")
    ((:git :http) "URL")
    (:path "DIRECTORY")
    ((:ql :ultralisp :version) :latest)
    (:ql-dist "DIST")
    (:ref "COMMIT")
    (:tag "TAG")
    (:branch "BRANCH")
    (:md5 "MD5")))

(defun entry-pairs (plist)
  (loop for (key . rest) on plist by #'cddr
        collect (cons key (if rest (first rest) :missing))))

(defun source-key (pairs)
  (car (find-if (lambda (pair) (member (car pair) *source-keys*)) pairs)))

(defun one-edit-p (a b)
  "Whether one character added, removed or changed makes A into B."
  (let ((m (mismatch a b)))
    (and m
         (let ((rest-a (- (length a) m))
               (rest-b (- (length b) m)))
           (or (and (= rest-a (1+ rest-b)) (string= a b :start1 (1+ m) :start2 m))
               (and (= rest-b (1+ rest-a)) (string= a b :start1 m :start2 (1+ m)))
               (and (= rest-a rest-b) (string= a b :start1 (1+ m) :start2 (1+ m))))))))

(defun key-string (key)
  "Return KEY as it's written in a qlfile."
  (let ((*package* (find-package '#:qlot/sectioned/symbols)))
    (write-to-string key :case :downcase)))

(defun correct-keys (pairs keys)
  "Name after one of KEYS each unknown key of PAIRS which is one edit away from it.
A key written right wins over a mistyped one."
  (loop for (key . value) in pairs
        for meant = (and (not (member key (known-keys)))
                         (find-if (lambda (candidate)
                                    (and (not (assoc candidate pairs))
                                         (one-edit-p (key-string key) (key-string candidate))))
                                  keys))
        collect (cons (or meant key) value)))

(defun entry-suggestion (entry)
  "Return the library ENTRY without what's wrong in it."
  (let* ((name (and (consp entry) (first entry)))
         (written (and (proper-list-p* entry)
                       (entry-pairs (if (keywordp name) entry (rest entry)))))
         ;; The source key first: which other keys the entry takes depends on it.
         (sourced (if (source-key written)
                      written
                      (correct-keys written *source-keys*)))
         (source-key (source-key sourced))
         (pairs (correct-keys sourced (allowed-options source-key))))
    (entry-string
     (cons (cond
             ((text-p name) name)
             ((and name (symbolp name) (not (keywordp name)))
              (string-downcase name))
             (t "NAME"))
           (loop for key in (cons source-key (allowed-options source-key))
                 for pair = (and key (assoc key pairs))
                 when pair
                 append (list key (if (valid-value-p key (cdr pair))
                                      (cdr pair)
                                      (value-template key))))))))

(defun version-p (value)
  (or (eq value :latest)
      (text-p value)))

(defun url-p (value)
  (and (text-p value)
       (or (starts-with "http://" value)
           (starts-with "https://" value))))

(defun dist-suggestion (type args)
  "Return an entry of TYPE for :dists, made of what can be used in ARGS."
  (entry-string
   (case type
     (:quicklisp
      (cons type (let ((version (find-if #'version-p args)))
                   (and version (list version)))))
     (:asdf
      (list type (or (find-if #'text-p args) "TAG")))
     (otherwise
      (let* ((url (find-if #'url-p args))
             (name (find-if #'text-p args :end (position url args)))
             (version (find-if #'version-p
                               (cond (url (rest (member url args)))
                                     (name (rest (member name args)))
                                     (t args)))))
        (append (list :dist)
                (and name (list name))
                (list (or url "https://URL"))
                (and version (list version))))))))

(defun entry-source (reader start end entry)
  "Return the source of a library ENTRY written between START and END."
  (flet ((refuse-entry (suggestion control &rest args)
           (apply #'refuse-span reader start end suggestion control args)))
    (unless (and (proper-list-p* entry)
                 (text-p (first entry)))
      (refuse-entry (entry-suggestion entry) "An entry starts with the library name."))
    (destructuring-bind (name &rest plist) entry
      (let* ((pairs (entry-pairs plist))
             (source-key (source-key pairs))
             (options (allowed-options source-key)))
        (loop for (key) in pairs
              unless (member key (known-keys))
              do (refuse-entry (entry-suggestion entry)
                               "Unknown key ~A; a newer Qlot may be needed."
                               (key-string key)))
        (unless (and (every (lambda (pair)
                              (and (or (eq (car pair) source-key)
                                       (member (car pair) options))
                                   (valid-value-p (car pair) (cdr pair))))
                            pairs)
                     (= (length pairs)
                        (length (remove-duplicates (mapcar #'car pairs)))))
          (refuse-entry (entry-suggestion entry) "Invalid keys or values in the entry."))
        (flet ((value (key)
                 (cdr (assoc key pairs))))
          (handler-case
              (case source-key
                ((nil) (make-source :ql name))
                (:ql (make-source :ql name (value :ql)))
                (:ultralisp (make-source :ultralisp name (value :ultralisp)))
                ((:github :git)
                 (apply #'make-source source-key name (value source-key)
                        (loop for (key . value) in pairs
                              unless (eq key source-key)
                              append (list key value))))
                (:path (make-source :local name (value :path)))
                (:http (apply #'make-source :http name (value :http)
                              (and (value :md5) (list (value :md5)))))
                (:ql-dist (apply #'make-source :ql-dist (value :ql-dist) name
                                 (and (value :version) (list (value :version)))))
                (otherwise nil))
            (error (e)
              (refuse-entry (entry-suggestion (cons "NAME" plist)) "~A" e))))))))

(defun dist-source (reader start end entry)
  "Return the source of an ENTRY in :dists written between START and END."
  (let ((type (and (proper-list-p* entry) (first entry)))
        (args (and (proper-list-p* entry) (rest entry))))
    (flet ((refuse-entry (control &rest format-args)
             (apply #'refuse-span reader start end (dist-suggestion type args)
                    control format-args)))
      (case type
        (:quicklisp
         (unless (and (<= (length args) 1) (every #'version-p args))
           (refuse-entry "Invalid Quicklisp version."))
         (make-source :ql :all (if args (first args) :latest)))
        (:dist
         (unless (if (url-p (first args))
                     (and (<= (length args) 2) (every #'version-p (rest args)))
                     (and (<= 2 (length args) 3)
                          (text-p (first args))
                          (text-p (second args))
                          (every #'version-p (cddr args))))
           (refuse-entry "Invalid dist."))
         (handler-case (apply #'make-source :dist args)
           (error (e)
             (refuse-span reader start end
                          (dist-suggestion type (cons "NAME" (rest args)))
                          "~A" e))))
        (:asdf
         (unless (and (= (length args) 1) (text-p (first args)))
           (refuse-entry "Invalid ASDF tag."))
         (make-source :asdf (first args)))
        (otherwise
         (refuse-entry "Unknown entry in :dists (it takes :quicklisp, :dist and :asdf); a newer Qlot may be needed."))))))

;;
;; Reading

(defun read-datum (reader pos &key (start pos) (template "(\"NAME\")"))
  "Read a datum at POS. Return it and the position after it.
START is where the list holding it opens. TEMPLATE is what to write if it can't be read."
  (let ((stream (reader-stream reader)))
    (file-position stream pos)
    (handler-case
        (let ((datum (with-qlfile-syntax (read-preserving-whitespace stream))))
          (values datum (file-position stream)))
      (end-of-file ()
        (refuse-unclosed reader start))
      (error (e)
        (refuse-unreadable reader pos (file-position stream) template e)))))

(defun check-closed (reader pos list)
  "Refuse LIST, read at POS, if a nested entry needs a ')' before it."
  (when (and (proper-list-p* list)
             (some #'consp list))
    (let ((content (reader-content reader))
          (end (1+ pos)))
      (loop for element in list
            for start = (skip-blank content end)
            when (and (consp element)
                      (char= (char content start) #\()
                      (or (indentation content start)
                          (not (member (first list) '(:qlot :qlot-version)))))
            do (unless (indentation content start)
                 (refuse-span reader end end ")" "A list is not closed."))
               (let ((written (string-left-trim
                               *whitespaces*
                               (subseq content (max pos (line-start content end)) end))))
                 (refuse reader (line-number reader end)
                         "A list is not closed. Write `~A)` instead of `~:*~A`."
                         written))
            do (setf end (nth-value 1 (read-datum reader start)))))))

(defun inside-block-comment-p (content pos)
  "Whether the line of POS starts inside of a '#| ... |#' comment."
  (let ((start (line-start content pos))
        (i 0))
    (loop while (< i start)
          do (multiple-value-bind (kind end) (scan content i)
               (when (and (eq kind :block) (< start end))
                 (return t))
               (setf i end)))))

(defun nested-list-start (content pos)
  "Return the position of the first list inside of the one at POS."
  (loop with i = (1+ pos)
        do (multiple-value-bind (kind end) (scan content i)
             (when (and (eq kind :char) (char= (char content i) #\())
               (return i))
             (setf i end))))

(defun refuse-header (reader pos end form control &rest args)
  "Refuse the header FORM read from POS to END, telling to write the header in its place.
A section which the header holds, as its ')' is missing, is kept."
  (let ((content (reader-content reader))
        (nested (and (proper-list-p* form)
                     (find-if #'consp (rest form)))))
    (if (and nested (keywordp (first nested)))
        (let ((start (nested-list-start content pos)))
          (if (find #\Newline content :start start :end end)
              (apply #'refuse-span reader pos start (format nil "~A " *header*) control args)
              ;; The ')' of the header is at the end.
              (apply #'refuse-span reader pos end
                     (format nil "~A ~A" *header* (subseq content start (1- end)))
                     control args)))
        (apply #'refuse-span reader pos end *header* control args))))

(defun refuse-unopened-section (reader pos form replacement control)
  (when (and (proper-list-p* form)
             (some (lambda (item) (member item *section-names*)) (rest form)))
    (let ((content (reader-content reader))
          (start (1+ pos)))
      (loop
        (setf start (skip-blank content start))
        (multiple-value-bind (item next) (read-datum reader start)
          (when (member item *section-names*)
            (refuse-span reader pos start replacement control))
          (setf start next))))))

(defun check-header (reader pos end form)
  (unless (and (consp form)
               (member (first form) '(:qlot :qlot-version)))
    (refuse-at reader pos "The header is missing. Write `~A` ~A."
               *header-line*
               ;; A line written above this one would be a part of the comment.
               (if (inside-block-comment-p (reader-content reader) pos)
                   "as a new line at the top of the file"
                   "as a new line above this one")))
  (refuse-unopened-section reader pos form (format nil "~A (" *header*)
                           "The header is not closed and the section is missing its opening parenthesis.")
  (check-closed reader pos form)
  (when (eq (first form) :qlot-version)
    (refuse-header reader pos end form "The header is ~A, not (:qlot-version ...)." *header*))
  (let* ((version (and (proper-list-p* form)
                       (= (length form) 2)
                       (stringp (second form))
                       (second form)))
         (written (and (consp (rest form))
                       (stringp (second form))
                       (second form)))
         (running (asdf:component-version (asdf:find-system :qlot)))
         (numbers (and written (uiop:parse-version written nil))))
    (cond
      ((and numbers (uiop:version< running written))
       (refuse-header reader pos end form
                      "This qlfile is of version ~A, but this Qlot reads version ~A. Upgrade Qlot, or go back to version ~:*~A."
                      written running))
      ((not (and version numbers (not (uiop:version< version *format-version*))))
       (refuse-header reader pos end form "Invalid header.")))))

(defun read-section (reader name start pos)
  "Read the entries of the section NAME from POS.
Return (name position entry position-after-it) lists and the position after the section.
START is where the section opens."
  (let ((content (reader-content reader))
        (entries '()))
    (loop
      (setf pos (skip-blank content pos))
      (when (<= (length content) pos)
        (refuse-unclosed reader start))
      (case (char content pos)
        (#\) (return (values (nreverse entries) (1+ pos))))
        (#\(
         (multiple-value-bind (entry end)
             (read-datum reader pos :template (entry-template name))
           (when (and (consp entry)
                      (member (first entry) (list* :qlot :qlot-version *section-names*)))
             (refuse-at reader pos
                        "The ~(~S~) section is not closed. Write `)` as a new line above this one."
                        name))
           (check-closed reader pos entry)
           (push (list name pos entry end) entries)
           (setf pos end)))
        (otherwise
         (refuse-old-line reader pos name (list* :qlot :qlot-version *section-names*)))))))

(defun refuse-outside (reader pos head head-end)
  "Refuse the list at POS, whose first element HEAD ends at HEAD-END and isn't a section."
  (if (not (or (member head '(:qlot :qlot-version))
               (stringp head)
               (member head '(:quicklisp :dist :asdf))))
      (refuse-span reader pos head-end "(:overrides"
                   "Unknown section (the sections are :overrides, :dev-dependencies and :dists); a newer Qlot may be needed.")
      (multiple-value-bind (form end)
          (read-datum reader pos)
        (when (member head '(:qlot :qlot-version))
          (refuse-unopened-section reader pos form "("
                                   "The header is written twice and the section is missing its opening parenthesis."))
        (check-closed reader pos form)
        (let ((written (if (proper-list-p* form)
                           (entry-string form)
                           (entry-string (list head)))))
          (cond
            ((member head '(:qlot :qlot-version))
             (if (and (proper-list-p* form)
                      (find-if #'consp (rest form)))
                 (let ((start (nested-list-start (reader-content reader) pos)))
                   (refuse-span reader pos end
                                (subseq (reader-content reader) start (1- end))
                                "The header is written twice."))
                 (refuse-extra reader pos written "The header is written twice.")))
            ((stringp head)
             (refuse-span reader pos end (format nil "(:overrides ~A)" written)
                          "This entry is outside of any section."))
            (t
             (refuse-span reader pos end (format nil "(:dists ~A)" written)
                          "This entry is outside of :dists.")))))))

(defun read-sections (reader)
  "Return the (section position entry end) lists of the file, and keep where the sections are in READER."
  (let ((content (reader-content reader))
        (pos 0)
        (header nil)
        (entries '()))
    (loop
      (setf pos (skip-blank content pos))
      (when (<= (length content) pos)
        (return entries))
      (case (char content pos)
        (#\(
         (if (not header)
             (multiple-value-bind (form end)
                 (read-datum reader pos)
               (check-header reader pos end form)
               (setf header t
                     pos end))
             (let ((head-pos (skip-blank content (1+ pos))))
               (multiple-value-bind (head head-end)
                   (if (and (< head-pos (length content))
                            (char= (char content head-pos) #\)))
                       (values nil head-pos)
                       (read-datum reader head-pos :start pos))
                 (if (member head *section-names*)
                     (multiple-value-bind (section-entries end)
                         (read-section reader head pos head-end)
                       (push (list head head-end (1- end) pos) (reader-sections reader))
                       (setf entries (append entries section-entries)
                             pos end))
                     (refuse-outside reader pos head head-end))))))
        (#\)
         (refuse-extra reader pos ")" "There's an extra ')'."))
        (otherwise
         (when (and header (char= (char content pos) #\:)
                    (member (read-datum reader pos) *section-names*))
           (refuse-span reader pos pos "(" "The section is missing its opening parenthesis."))
         (refuse-old-line reader pos nil))))))

(defun check-duplicates (reader items)
  "Refuse a source listed twice. ITEMS are (section position source end) lists."
  (loop with seen = '()
        for item in items
        do (destructuring-bind (section pos source end) item
             (declare (ignore end))
             (let ((same (find-if
                          (lambda (other)
                            (destructuring-bind (other-section other-pos other-source other-end) other
                              (declare (ignore other-pos other-end))
                              (or (string= (source-identifier source)
                                           (source-identifier other-source))
                                  (and (not (eq section :dists))
                                       (not (eq other-section :dists))
                                       (string= (source-project-name source)
                                                (source-project-name other-source)))
                                  (and (eq section :dists)
                                       (eq other-section :dists)
                                       (source-project-name source)
                                       (equal (source-project-name source)
                                              (source-project-name other-source))))))
                          seen)))
               (when same
                 (refuse-extra reader pos
                                 (entry-string (read-datum reader pos))
                                 "'~A' is already listed at line ~A. Keep one of the two."
                                 (source-identifier source)
                                 (line-number reader (second same))))
               (push item seen)))))

(defun quicklisp-source-p (source)
  ;; A dist given only by its URL has no name yet.
  (or (equal (source-project-name source) "quicklisp")
      (equal (source-identifier source) (quicklisp-distinfo-url))))

(defun read-items (file content)
  "Read and check CONTENT, the text of FILE without a BOM.
Return the reader and the (section position source end) lists of the entries."
  (with-input-from-string (stream content)
    (let* ((reader (make-reader :file file
                                :content content
                                :stream stream))
           (items (loop for (section pos entry end) in (read-sections reader)
                        collect (list section pos
                                      (if (eq section :dists)
                                          (dist-source reader pos end entry)
                                          (entry-source reader pos end entry))
                                      end))))
      (check-duplicates reader items)
      (values reader items))))

(defun check-content (file content)
  "Signal an error if CONTENT, to be written to FILE, can't be read as sections."
  (read-items file content))

(defun read-sectioned-qlfile (file)
  "Return the sources of FILE: the dists (Quicklisp first), the development dependencies, then the overrides.
The later source wins on install. Return the development dependencies separately as a second value."
  (let ((items (nth-value 1 (read-items file (read-file-content file)))))
    (flet ((sources-of (section)
             (loop for (item-section nil source) in items
                   when (eq item-section section)
                   collect source)))
      (values (append (stable-sort (sources-of :dists)
                                   (lambda (a b)
                                     (and (quicklisp-source-p a)
                                          (not (quicklisp-source-p b)))))
                      (sources-of :dev-dependencies)
                      (sources-of :overrides))
              (sources-of :dev-dependencies)))))
