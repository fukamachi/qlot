(defpackage #:qlot/sectioned
  (:use #:cl)
  (:import-from #:qlot/source
                #:make-source
                #:prepare-source
                #:source-project-name
                #:source-identifier
                #:source-version
                #:source-initargs
                #:source-dist
                #:source-distribution
                #:source-asdf
                #:source-ql
                #:source-ql-upstream
                #:source-ultralisp
                #:source-ql-dist
                #:source-ql-dist-dist-name
                #:source-git
                #:source-git-remote-url
                #:source-git-ref
                #:source-git-branch
                #:source-git-tag
                #:source-github
                #:source-github-repos
                #:source-github-ref
                #:source-github-branch
                #:source-github-tag
                #:source-http
                #:source-http-url
                #:source-http-archive-md5
                #:source-local
                #:source-local-path)
  (:import-from #:qlot/line
                #:trim-comment
                #:comment-text
                #:parse-qlfile-line)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:qlot-simple-error)
  (:import-from #:qlot/utils
                #:split-with
                #:starts-with)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:export #:sectioned-qlfile-p
           #:blank-qlfile-p
           #:check-not-old-qlfile
           #:new-qlfile-content
           #:write-new-qlfile
           #:read-sectioned-qlfile
           #:check-content
           #:entry-string
           #:source-entry
           #:put-entry
           #:remove-entries))
(defpackage #:qlot/sectioned/symbols
  (:documentation "Where symbols written in a qlfile are read.")
  (:use))
(in-package #:qlot/sectioned)

;;; A qlfile written as sections:
;;;
;;;   (:qlot-version "2.0")
;;;   (:overrides ("name" :github "owner/repo") ...)
;;;   (:dev-dependencies ("name") ...)
;;;   (:dists (:quicklisp) (:dist "name" "url") (:asdf "tag"))

(defparameter *format-version* "2.0")

(defparameter *section-names* '(:overrides :dev-dependencies :dists))
(defparameter *source-keys* '(:github :git :path :http :ql :ultralisp :ql-dist))

(defparameter *whitespaces* '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed))

(defun whitespacep (char)
  (member char *whitespaces*))

(defun block-comment-end (content start)
  "Return the position after the '#| ... |#' comment at START, or NIL if there's none."
  (when (and (< (1+ start) (length content))
             (string= "#|" content :start2 start :end2 (+ start 2)))
    (loop with depth = 0
          for i from start below (1- (length content))
          do (cond
               ((string= "#|" content :start2 i :end2 (+ i 2))
                (incf depth)
                (incf i))
               ((string= "|#" content :start2 i :end2 (+ i 2))
                (decf depth)
                (incf i)
                (when (= depth 0)
                  (return (1+ i))))))))

(defun skip-blank (content pos &key (line-comments '(#\;)))
  "Return the position of the first character at or after POS outside blanks and comments."
  (loop
    (when (<= (length content) pos)
      (return pos))
    (let ((char (char content pos))
          (comment-end (block-comment-end content pos)))
      (cond
        ((whitespacep char) (incf pos))
        (comment-end (setf pos comment-end))
        ((member char line-comments)
         (setf pos (or (position #\Newline content :start pos)
                       (length content))))
        (t (return pos))))))

(defun sectioned-qlfile-p (file)
  "Whether the first character of FILE outside blank lines and comments is '('."
  ;; Latin-1 never fails to decode, and all the characters looked at are ASCII.
  (let* ((content (uiop:read-file-string file :external-format :iso-8859-1))
         (bom (map 'string #'code-char '(#xEF #xBB #xBF)))
         (start (if (starts-with bom content) (length bom) 0))
         (pos (skip-blank content start :line-comments '(#\; #\#))))
    (and (< pos (length content))
         (char= (char content pos) #\())))

;;
;; New files, and old ones

(defun new-qlfile-content ()
  "Return the text of a qlfile with nothing added yet."
  (format nil "(:qlot-version ~S)~%(:dists~%  (:quicklisp :latest))~%" *format-version*))

(defun write-new-qlfile (file)
  (with-open-file (out file :direction :output)
    (write-string (new-qlfile-content) out)))

(defun blank-qlfile-p (file)
  "Whether there's no FILE, or nothing but blanks in it."
  (or (not (uiop:file-exists-p file))
      ;; Latin-1 never fails to decode. The bytes of a BOM are dropped first.
      (let* ((content (uiop:read-file-string file :external-format :iso-8859-1))
             (bom (map 'string #'code-char '(#xEF #xBB #xBF)))
             (start (if (starts-with bom content) (length bom) 0)))
        (every #'whitespacep (subseq content start)))))

(defun check-not-old-qlfile (file)
  "Signal an error if FILE is written in lines, so that it's not edited."
  (unless (or (blank-qlfile-p file)
              (sectioned-qlfile-p file))
    (error 'qlot-simple-error
           :format-control "'~A' is written in lines. Run `qlot migrate` to rewrite it into sections, and try again."
           :format-arguments (list file))))

;;
;; Text which may be broken

(defun string-end (content pos)
  "Return the position after the string starting at POS, or NIL if its line ends first."
  (loop for i from (1+ pos) below (length content)
        do (case (char content i)
             (#\\ (incf i))
             (#\Newline (return nil))
             (#\" (return (1+ i))))))

(defun comment-sharp-p (content pos)
  "Whether the '#' at POS looks like the start of an old comment."
  (and (char= (char content pos) #\#)
       (or (= (1+ pos) (length content))
           (let ((next (char content (1+ pos))))
             (or (whitespacep next) (alphanumericp next) (char= next #\#))))))

(defun broken-quote (content)
  "Return the position of the first quote whose string isn't closed on its line, or NIL."
  (let ((pos 0))
    (loop while (< pos (length content))
          do (let ((char (char content pos)))
               (cond
                 ((block-comment-end content pos)
                  (setf pos (block-comment-end content pos)))
                 ;; An unclosed block comment holds the rest.
                 ((and (char= char #\#)
                       (< (1+ pos) (length content))
                       (char= (char content (1+ pos)) #\|))
                  (return nil))
                 ((or (char= char #\;) (comment-sharp-p content pos))
                  (setf pos (or (position #\Newline content :start pos)
                                (length content))))
                 ((char= char #\\) (incf pos 2))
                 ((char= char #\")
                  (let ((end (string-end content pos)))
                    (if end
                        (setf pos end)
                        (return pos))))
                 (t (incf pos)))))))

(defun missing-quote (line)
  "Return the position in LINE, which has a quote too few, to put one at."
  (flet ((opening-like-p (i)
           (or (= i 0) (find (char line (1- i)) '(#\Space #\Tab #\())))
         (closing-like-p (i)
           (or (= (1+ i) (length line))
               (find (char line (1+ i)) '(#\Space #\Tab #\) #\;))))
         (token-end (i)
           ;; A value can hold spaces: it ends where the next key, string or ')' is.
           (let ((end (loop for j from (1+ i) below (length line)
                            when (or (find (char line j) '(#\) #\;))
                                     (and (whitespacep (char line j))
                                          (< (1+ j) (length line))
                                          (find (char line (1+ j)) '(#\: #\"))))
                            return j)))
             (or end (length line))))
         (token-start (i)
           (let* ((before (position-if (lambda (char) (find char '(#\( #\")))
                                       line :end i :from-end t))
                  (start (if before (1+ before) 0))
                  ;; A URL has a ':' too: a key has a blank or START before it.
                  (key (loop for j from (1- i) downto start
                             when (and (char= (char line j) #\:)
                                       (or (= j start) (whitespacep (char line (1- j)))))
                             return j))
                  (space (and key (position-if #'whitespacep line :start key :end i))))
             (or (position-if-not #'whitespacep line :start (if space space start))
                 i))))
    (let ((open nil))
      (loop for i from 0 below (length line)
            do (case (char line i)
                 (#\\ (incf i))
                 (#\; (unless open (loop-finish)))
                 (#\" (cond
                        (open
                         (when (and (not (closing-like-p i)) (opening-like-p i))
                           (return-from missing-quote (token-end open)))
                         (setf open nil))
                        ((and (not (opening-like-p i)) (closing-like-p i))
                         (return-from missing-quote (token-start i)))
                        (t (setf open i))))))
      (if open
          (token-end open)
          (length line)))))

(defun list-end (content start)
  "Return the position after the ')' closing the list at START, or NIL if there's none."
  (loop with depth = 0
        with i = start
        while (< i (length content))
        do (let ((comment-end (block-comment-end content i)))
             (if comment-end
                 (setf i comment-end)
                 (case (char content i)
                   (#\\ (incf i 2))
                   (#\" (setf i (or (string-end content i) (length content))))
                   (#\; (setf i (or (position #\Newline content :start i) (length content))))
                   (#\( (incf depth) (incf i))
                   (#\) (incf i)
                        (when (= (decf depth) 0)
                          (return i)))
                   (t (incf i)))))))

(defun comment-start (line)
  "Return the position of the old comment in LINE, outside of strings, or NIL."
  (loop for i from 0 below (length line)
        do (let ((comment-end (block-comment-end line i)))
             (if comment-end
                 (setf i (1- comment-end))
                 (case (char line i)
                   (#\\ (incf i))
                   (#\" (setf i (1- (or (string-end line i) (length line)))))
                   (#\; (return nil))
                   ;; The '#' of '|#' ends a block comment opened on a line above.
                   (#\# (when (and (comment-sharp-p line i)
                                   (not (and (< 0 i) (char= (char line (1- i)) #\|))))
                          (return i))))))))

(defun line-to-write (line)
  "Return LINE to be written as it is: without the indentation, and with an old comment made a ';;' one."
  (let ((sharp (comment-start line)))
    (string-trim *whitespaces*
                 (if sharp
                     (concatenate 'string (subseq line 0 sharp) (comment-text (subseq line sharp)))
                     line))))

;;
;; Refusals

(defstruct (reader (:constructor %make-reader))
  file
  content
  stream
  ;; (name position-after-the-name position-of-the-close-paren) lists
  (sections '()))

(defun line-start (content pos)
  (let ((newline (position #\Newline content :end pos :from-end t)))
    (if newline (1+ newline) 0)))

(defun line-number (reader pos)
  (1+ (count #\Newline (reader-content reader)
             :end (min pos (length (reader-content reader))))))

(defun line-at (reader lineno)
  (with-input-from-string (in (reader-content reader))
    (let ((line (loop repeat lineno
                      for line = (read-line in nil "")
                      finally (return line))))
      (string-right-trim '(#\Return) (or line "")))))

(defun signal-refusal (reader lineno control args)
  (error 'qlfile-parse-failed
         :file (reader-file reader)
         :lineno lineno
         :line (line-at reader lineno)
         :error (make-condition 'qlot-simple-error
                                :format-control control
                                :format-arguments args)))

(defun refuse (reader lineno control &rest args)
  ;; A missing quote makes what's read after it wrong, so it's what gets refused.
  (let ((quote-pos (broken-quote (reader-content reader))))
    (when quote-pos
      (let* ((lineno (line-number reader quote-pos))
             (line (line-at reader lineno))
             (pos (missing-quote line)))
        (signal-refusal reader lineno "A string is not closed. Write `~A` instead."
                        (list (line-to-write (concatenate 'string
                                                          (subseq line 0 pos)
                                                          "\""
                                                          (subseq line pos))))))))
  (signal-refusal reader lineno control args))

(defun refuse-at (reader pos control &rest args)
  (apply #'refuse reader (line-number reader pos) control args))

;; Each refusal tells what to write. The user's text is in it, so it's never a format control.

(defun lines-replaced (reader start end)
  (let ((first-line (line-number reader start))
        (last-line (line-number reader end)))
    (if (= first-line last-line)
        "instead"
        (format nil "instead of the entry on lines ~A to ~A" first-line last-line))))

(defun lines-with (reader start end text)
  "Return TEXT with what's before START and after END on their lines, so that it can replace those lines.
The ')'s which closed the section there are kept."
  (let ((content (reader-content reader)))
    (line-to-write
     (concatenate 'string
                  (subseq content (line-start content start) start)
                  text
                  (subseq content end (position #\Newline content :start end))))))

(defun refuse-span (reader start end text control &rest args)
  "Refuse what's between START and END, telling to write TEXT in its place."
  (refuse reader (line-number reader start)
          "~? Write `~A` ~A."
          control args
          (lines-with reader start end text)
          (lines-replaced reader start end)))

(defun refuse-extra (reader start written control &rest args)
  "Refuse what's at START, which only has to go. WRITTEN shows it."
  (refuse reader (line-number reader start)
          "~? Delete `~A`."
          control args
          written))

;;
;; Entries

(defun entry-string (entry)
  "Return ENTRY written on one line."
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*print-case* :downcase))
      (format nil "(~{~S~^ ~})" entry))))

(defun source-entry (source)
  "Return the section and the entry, as a list, in which SOURCE is written."
  (labels ((entry (&rest plist)
             (values :overrides
                     (cons (source-project-name source)
                           ;; Keys with no value are left out.
                           (loop for (key value) on plist by #'cddr
                                 when value
                                 append (list key value)))))
           (version ()
             (getf (source-initargs source) :%version))
           (given-version ()
             (and (not (eq (version) :latest)) (version))))
    ;; Subclasses come before their superclasses.
    (typecase source
      (source-ultralisp (entry :ultralisp (version)))
      (source-ql-dist (entry :ql-dist (source-ql-dist-dist-name source)
                             :version (given-version)))
      (source-ql (entry :ql (given-version)))
      (source-ql-upstream (entry :ql :upstream))
      (source-git (entry :git (source-git-remote-url source)
                         :ref (source-git-ref source)
                         :branch (source-git-branch source)
                         :tag (source-git-tag source)))
      (source-github (entry :github (source-github-repos source)
                            :ref (source-github-ref source)
                            :branch (source-github-branch source)
                            :tag (source-github-tag source)))
      (source-http (entry :http (source-http-url source)
                          :md5 (source-http-archive-md5 source)))
      (source-local (entry :path (source-local-path source)))
      (source-asdf (values :dists (list :asdf (source-version source))))
      (source-dist
       (let ((name (source-project-name source))
             (url (source-distribution source)))
         (values :dists
                 (if (and (equal name "quicklisp")
                          (equal url (quicklisp-distinfo-url)))
                     (list :quicklisp (version))
                     (append (list :dist)
                             (and name (list name))
                             (list url)
                             (and (given-version) (list (version)))))))))))


(defun allowed-options (source-key)
  (case source-key
    ((:github :git) '(:ref :tag :branch))
    (:http '(:md5))
    (:ql-dist '(:version))))

(defun text-p (value)
  "Whether VALUE is a non-empty string on one line."
  (and (stringp value)
       (string/= value "")
       (not (find #\Newline value))))

(defun valid-value-p (key value)
  (or (text-p value)
      (case key
        (:ql (member value '(:latest :upstream)))
        ((:ultralisp :version) (eq value :latest)))))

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
                       (entry-pairs (rest entry))))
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
                                 (and (value :version) (list (value :version))))))
            (error (e)
              (refuse-entry (entry-suggestion (cons "NAME" plist)) "~A" e))))))))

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
     (t
      (let* ((url (find-if #'url-p args))
             (name (find-if #'text-p args :end (position url args)))
             (version (and url (find-if #'version-p (rest (member url args))))))
        (append (list :dist)
                (and name (list name))
                (list (or url "https://URL"))
                (and version (list version))))))))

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

(defun closes-p (text opened)
  "Whether TEXT can be read with OPENED and some ')' added."
  (loop for depth from 0 to 4
        thereis (ignore-errors
                  (with-standard-io-syntax
                    (let ((*read-eval* nil)
                          (*package* (find-package '#:qlot/sectioned/symbols)))
                      (read-from-string
                       (format nil "~A~%~A~v,,,')A" text opened depth ""))
                      t)))))

(defun refuse-unclosed (reader pos)
  "Refuse the list or comment left open from POS."
  (let* ((content (reader-content reader))
         (rest (subseq content pos))
         (closer (cond
                   ((starts-with "#|" rest) "|#")
                   ((closes-p rest "") ")")
                   ((closes-p rest "|#") "|#")
                   (t ")"))))
    (refuse reader (line-number reader pos)
            "A list or comment starting here is not closed. Write `~A` as a new line at the end of the file."
            closer)))

(defun read-datum (reader pos &key (start pos) (template "(\"NAME\")"))
  "Read a datum at POS. Return it and the position after it.
START is where the list holding it opens. TEMPLATE is what to write if it can't be read."
  (let ((stream (reader-stream reader)))
    (file-position stream pos)
    (handler-case
        (let ((datum (with-standard-io-syntax
                       (let ((*read-eval* nil)
                             (*package* (find-package '#:qlot/sectioned/symbols)))
                         (read-preserving-whitespace stream)))))
          (values datum (file-position stream)))
      (end-of-file ()
        (refuse-unclosed reader start))
      (error (e)
        (let* ((lineno (line-number reader (file-position stream)))
               (line (line-at reader lineno))
               (sharp (comment-start line)))
          (if sharp
              (refuse reader lineno "Comments start with ';', not '#'. Write `~A` instead of `~A`."
                      (comment-text (subseq line sharp))
                      (subseq line sharp))
              (refuse reader lineno "~A~%Write `~A` in place of the entry." e
                      (let* ((content (reader-content reader))
                             (end (and (char= (char content pos) #\()
                                       (list-end content pos))))
                        (if end
                            (lines-with reader pos end template)
                            template)))))))))

(defun check-closed (reader pos list)
  "Refuse LIST, read at POS, if a list in it starts a line: a ')' is missing before that one.
A list written in place of the whole of LIST would delete what follows the missing ')'."
  (when (and (proper-list-p* list)
             (some #'consp list))
    (let ((content (reader-content reader))
          (end (1+ pos)))
      (loop for element in list
            for start = (skip-blank content end)
            when (and (consp element)
                      (char= (char content start) #\()
                      (indentation content start))
            do (let ((written (string-left-trim
                               *whitespaces*
                               (subseq content (max pos (line-start content end)) end))))
                 (refuse reader (line-number reader end)
                         "A list is not closed. Write `~A)` instead of `~:*~A`."
                         written))
            do (setf end (nth-value 1 (read-datum reader start)))))))

(defparameter *header* "(:qlot-version \"2.0\")")

(defun check-header (reader pos end form)
  (unless (and (consp form)
               (eq (first form) :qlot-version))
    (refuse-at reader pos "The header is missing. Write `~A` as a new line above this one."
               *header*))
  (check-closed reader pos form)
  (let* ((version (and (proper-list-p* form)
                       (= (length form) 2)
                       (stringp (second form))
                       (second form)))
         (numbers (and version
                       (ignore-errors
                         (mapcar #'parse-integer (split-with #\. version))))))
    (unless (equal version *format-version*)
      (if (and numbers
               (destructuring-bind (major &optional (minor 0) &rest more) numbers
                 (or (< 2 major)
                     (and (= 2 major)
                          (or (< 0 minor)
                              (some #'plusp more))))))
          (refuse-span reader pos end *header*
                       "This qlfile is of version ~A, but this Qlot reads version ~A. Upgrade Qlot, or go back to version ~:*~A."
                       version *format-version*)
          (refuse-span reader pos end *header* "Invalid header.")))))

(defun entry-template (section)
  (if (eq section :dists)
      "(:dist \"https://URL\")"
      "(\"NAME\")"))

(defun refuse-old-line (reader pos section)
  "Refuse the text at POS which isn't a list, telling what to write in SECTION (NIL outside of any)."
  (let* ((content (reader-content reader))
         (end (or (position #\Newline content :start pos) (length content)))
         (line (string-trim *whitespaces* (subseq content pos end)))
         (definition (string-right-trim *whitespaces* (trim-comment line)))
         ;; A ')' closing the section is not a part of the entry.
         (body (string-right-trim (cons #\) *whitespaces*) definition)))
    (flet ((refuse-line (text control &optional (end end))
             (refuse-span reader pos end text control))
           ;; Outside of any section, a ')' closes nothing.
           (entry-end ()
             (+ pos (length (if section body definition)))))
      (cond
        ((starts-with "#|" line)
         (refuse-unclosed reader pos))
        ((starts-with "#" line)
         (refuse-line (comment-text line) "Comments start with ';', not '#'."))
        ;; A library name by itself
        ((and (member section '(:overrides :dev-dependencies))
              (< 2 (length body))
              (= 2 (count #\" body))
              (char= #\" (char body 0) (char body (1- (length body)))))
         (refuse-line (format nil "(~A)" body) "An entry is a list." (entry-end))))
      (multiple-value-bind (target entry)
          (let ((source (ignore-errors
                          (parse-qlfile-line (substitute #\Space #\Tab body)))))
            (and source (source-entry source)))
        (unless entry
          (refuse-line (entry-template section)
                       "Not an entry, and a line of the old syntax can't be made into one."
                       (entry-end)))
        (let* ((entry (entry-string entry))
               (inside (if (eq section :dists)
                           (eq target :dists)
                           (and section (eq target :overrides))))
               (tail (subseq line (length (trim-comment line))))
               (text (if inside
                         entry
                         (format nil "(~(~S~) ~A)" target entry))))
          (if (or inside (not section))
              (refuse-line text "This is a line of the old syntax." (entry-end))
              (refuse reader (line-number reader pos)
                      "This is a line of the old syntax, which doesn't belong to ~(~S~). Write `~A` outside of ~(~S~) and delete the old line's text."
                      section
                      ;; A comment after a ')' stays where it is.
                      (format nil "~A~@[ ~A~]"
                              text
                              (and (not (find #\) definition :start (length body)))
                                   (string/= tail "")
                                   (comment-text tail)))
                      section)))))))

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
                      (member (first entry) (cons :qlot-version *section-names*)))
             (refuse-at reader pos
                        "The ~(~S~) section is not closed. Write `)` as a new line above this one."
                        name))
           (check-closed reader pos entry)
           (push (list name pos entry end) entries)
           (setf pos end)))
        (otherwise
         (refuse-old-line reader pos name))))))

(defun refuse-outside (reader pos head head-end)
  "Refuse the list at POS, whose first element HEAD ends at HEAD-END and isn't a section."
  (if (not (or (eq head :qlot-version)
               (stringp head)
               (member head '(:quicklisp :dist :asdf))))
      (refuse-span reader pos head-end "(:overrides"
                   "Unknown section (the sections are :overrides, :dev-dependencies and :dists); a newer Qlot may be needed.")
      (multiple-value-bind (form end)
          (read-datum reader pos)
        (check-closed reader pos form)
        (let ((written (if (proper-list-p* form)
                           (entry-string form)
                           (entry-string (list head)))))
          (cond
            ((eq head :qlot-version)
             (refuse-extra reader pos written "The header is written twice."))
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
                       (push (list head head-end (1- end)) (reader-sections reader))
                       (setf entries (append entries section-entries)
                             pos end))
                     (refuse-outside reader pos head head-end))))))
        (#\)
         (refuse-extra reader pos ")" "There's an extra ')'."))
        (otherwise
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
                                       (not (eq section other-section))
                                       (string= (source-project-name source)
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

;; The byte order mark is not a part of the text.
(defun strip-bom (content)
  (string-left-trim (list (code-char #xFEFF)) content))

(defun read-file-content (file)
  (uiop:read-file-string file :external-format :utf-8))

(defun read-items (file content)
  "Read and check CONTENT, the text of FILE without a BOM.
Return the reader and the (section position source end) lists of the entries."
  (with-input-from-string (stream content)
    (let* ((reader (%make-reader :file file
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
The later source wins on install."
  (let ((items (nth-value 1 (read-items file (strip-bom (read-file-content file))))))
    (flet ((sources-of (section)
             (loop for (item-section nil source) in items
                   when (eq item-section section)
                   collect source)))
      (append (stable-sort (sources-of :dists)
                           (lambda (a b)
                             (and (quicklisp-source-p a)
                                  (not (quicklisp-source-p b)))))
              (sources-of :dev-dependencies)
              (sources-of :overrides)))))

;;
;; Editing
;;
;; Only the text of the entry concerned changes, so that comments and layout stay.

(defun comments-in (content start end)
  "Return the comments between START and END."
  (let ((comments '())
        (pos start))
    (loop while (< pos end)
          do (let ((comment-end (block-comment-end content pos)))
               (cond
                 (comment-end
                  (push (subseq content pos comment-end) comments)
                  (setf pos comment-end))
                 ((char= (char content pos) #\;)
                  (let ((newline (position #\Newline content :start pos :end end)))
                    (push (string-right-trim '(#\Return) (subseq content pos newline))
                          comments)
                    (setf pos (or newline end))))
                 ((char= (char content pos) #\")
                  (loop do (incf pos)
                        while (and (< pos end) (char/= (char content pos) #\"))
                        when (char= (char content pos) #\\)
                        do (incf pos))
                  (incf pos))
                 ((char= (char content pos) #\\)
                  (incf pos 2))
                 (t
                  (incf pos)))))
    (nreverse comments)))

(defun indentation (content pos)
  "Return the blanks before POS on its line, or NIL if something else is there."
  (let ((indent (subseq content (line-start content pos) pos)))
    (and (every (lambda (char) (member char '(#\Space #\Tab))) indent)
         indent)))

(defun insertion-point (content pos)
  "Return where to start a new line after POS: at the end of its line, after any comments,
or at POS itself if something else follows on the line."
  (let ((end pos))
    (loop
      (when (<= (length content) end)
        (return end))
      (let ((char (char content end))
            (comment-end (block-comment-end content end)))
        (cond
          (comment-end (setf end comment-end))
          ((member char '(#\Space #\Tab #\Return)) (incf end))
          ((member char '(#\; #\Newline))
           (let ((newline (or (position #\Newline content :start end)
                              (length content))))
             (return (if (char= (char content (1- newline)) #\Return)
                         (1- newline)
                         newline))))
          (t (return pos)))))))

(defun splice (content start end text)
  (concatenate 'string (subseq content 0 start) text (subseq content end)))

(defun replace-entry (content start end text eol)
  "Replace the entry between START and END with TEXT, or delete it if TEXT is NIL.
The comments inside of it are kept, above TEXT."
  (let* ((indent (or (indentation content start) "  "))
         (lines (append (comments-in content start end)
                        (and text (list text))))
         (new (format nil (concatenate 'string "~{~A~^" eol indent "~}") lines)))
    ;; A ';' comment must not swallow what follows.
    (when (and (not text) lines (char= (char (first (last lines)) 0) #\;))
      (setf new (concatenate 'string new eol indent)))
    (if (and (not lines)
             (indentation content start))
        (let ((newline (position #\Newline content :start end)))
          (if (and newline
                   (every (lambda (char) (member char '(#\Space #\Tab #\Return)))
                          (subseq content end newline)))
              (splice content (line-start content start) (1+ newline) "")
              (splice content start end new)))
        (splice content start end new))))

(defun insert-entry (content reader items section text eol)
  "Add TEXT as the last entry of SECTION, appending the section if there's none."
  (let ((place (assoc section (reverse (reader-sections reader)))))
    (if place
        (destructuring-bind (head-end close) (rest place)
          (let* ((last-item (find-if (lambda (item)
                                       (<= head-end (second item) close))
                                     items
                                     :from-end t))
                 (pos (insertion-point content (if last-item
                                                   (fourth last-item)
                                                   head-end)))
                 (indent (or (and last-item
                                  (indentation content (second last-item)))
                             "  ")))
            (splice content pos pos (concatenate 'string eol indent text))))
        (format nil (concatenate 'string "~A~:[" eol "~;~](~(~S~)" eol "  ~A)" eol)
                content
                (or (string= content "")
                    (char= (char content (1- (length content))) #\Newline))
                section
                text))))

(defun same-definition-p (section source other-section other)
  "Whether SOURCE, going into SECTION, is another definition of what OTHER in OTHER-SECTION defines."
  (or (and (eq section :dists)
           (eq other-section :dists)
           (string= (source-identifier source) (source-identifier other)))
      ;; asdf is one thing, whether it's a library or a version of ASDF.
      (and (or (typep source 'source-asdf)
               (typep other 'source-asdf))
           (equal (source-project-name source)
                  (source-project-name other)))
      (and (eq (eq section :dists) (eq other-section :dists))
           (progn
             ;; A dist given only by its URL gets its name from there.
             (when (and (eq section :dists)
                        (typep source 'source-dist))
               (prepare-source source)
               (prepare-source other))
             (or (equal (source-project-name source)
                        (source-project-name other))
                 ;; There's only one Quicklisp.
                 (and (eq section :dists)
                      (quicklisp-source-p source)
                      (quicklisp-source-p other)))))))

(defun cut (content start end)
  "Delete the text between START and END, without gluing a '#|' comment to the word before."
  (splice content start end
          (if (and (< 0 start)
                   (< end (length content))
                   (char= (char content end) #\#)
                   (not (find (char content (1- start)) *whitespaces*))
                   (not (find (char content (1- start)) "()")))
              " "
              "")))

(defun after-block-comments (content pos)
  "Return the end of the '#| ... |#' comments following POS on its line, or POS if there's none."
  (let ((next pos))
    (loop
      (let ((comment-end (block-comment-end content next)))
        (cond
          (comment-end (setf pos comment-end
                             next comment-end))
          ((and (< next (length content))
                (member (char content next) '(#\Space #\Tab)))
           (incf next))
          (t (return pos)))))))

(defun take-parens-back (content start end anchor pos parens indented)
  "Delete the last entry of a section, between START and END, putting PARENS closing it back at ANCHOR,
behind what's before the entry. POS is where the text following them starts."
  (if (and indented
           (every #'whitespacep (subseq content anchor start)))
      ;; Just the reverse of adding it
      (cut content anchor end)
      (let ((from start)
            (to pos))
        ;; Unless something else follows, the rest of the line goes too.
        (when (or (<= (length content) pos)
                  (member (char content pos) '(#\; #\Newline)))
          (setf from (if indented
                         (1- (line-start content start))
                         (1+ (position-if-not (lambda (char) (member char '(#\Space #\Tab)))
                                              content
                                              :end start :from-end t)))
                to (or (position #\Newline content :start pos)
                       (length content)))
          ;; Keep CRLF together.
          (when (char= (char content (1- from)) #\Return)
            (decf from))
          (when (char= (char content (1- to)) #\Return)
            (decf to)))
        (concatenate 'string
                     (subseq content 0 anchor)
                     parens
                     (subseq content anchor from)
                     (subseq content to)))))

(defun delete-entry (content start end anchor previous-on-line-p)
  "Delete the entry between START and END, with the comments on its lines
unless another entry is on them.
ANCHOR is the end of the entry before it, or of the section's name."
  (let ((pos end)
        (parens '()))
    ;; Look for the end of the line, over comments and closing parens.
    (loop
      (let ((comment-end (block-comment-end content pos)))
        (cond
          (comment-end (setf pos comment-end))
          ((<= (length content) pos) (return))
          ((member (char content pos) '(#\Space #\Tab #\Return)) (incf pos))
          ((char= (char content pos) #\))
           (push ")" parens)
           (incf pos))
          (t (return)))))
    (let ((newline (position #\Newline content :start pos))
          (indented (= (skip-blank content (line-start content start) :line-comments '())
                       start)))
      (flet ((blank-start ()
               (1+ (or (position-if-not (lambda (char) (member char '(#\Space #\Tab)))
                                        content
                                        :end start :from-end t)
                       -1))))
        (cond
          ((and parens (not previous-on-line-p))
           (take-parens-back content start end
                             (after-block-comments content anchor)
                             pos
                             (format nil "~{~A~}" parens)
                             indented))
          ;; Something else is on the line: only the entry goes.
          ((or previous-on-line-p
               (and (< pos (length content))
                    (not (member (char content pos) '(#\; #\Newline)))))
           (if (indentation content start)
               (cut content start
                    (or (position-if-not (lambda (char) (member char '(#\Space #\Tab)))
                                         content :start end)
                        (length content)))
               (cut content (blank-start) end)))
          (t
           (let ((line-end (cond
                             ((< pos (length content))
                              (or newline (length content)))
                             (t pos))))
             (when (and (< 0 line-end)
                        (< line-end (length content))
                        (char= (char content (1- line-end)) #\Return))
               (decf line-end))
             (if indented
                 (splice content (line-start content start)
                         (if newline (1+ newline) (length content))
                         "")
                 (cut content (blank-start) line-end)))))))))

(defun remove-entries (file names)
  "Return the text of FILE without the entries of NAMES, and the names of those removed."
  (let* ((original (read-file-content file))
         (content (strip-bom original))
         (new-content content)
         (removed '()))
    (multiple-value-bind (reader items)
        (read-items file content)
      ;; From the last one, so that the positions before stay right.
      (loop for (item . previous) on (reverse items)
            do (destructuring-bind (section pos source end) item
             (declare (ignore end))
                 (declare (ignore section end))
                 ;; A dist given only by its URL gets its name from there.
                 (prepare-source source)
                 (when (member (source-project-name source) names :test #'equal)
                   (push (source-project-name source) removed)
                   (let ((head-end (loop for (nil head-end close) in (reader-sections reader)
                                         when (<= head-end pos close)
                                         return head-end)))
                     (setf new-content
                           (delete-entry new-content pos (fourth item)
                                         (max head-end (if previous
                                                           (fourth (first previous))
                                                           0))
                                         (and previous
                                              (< (line-start content pos)
                                                 (fourth (first previous)))))))))))
    ;; Never write what can't be read back.
    (read-items file new-content)
    (values (concatenate 'string
                       (subseq original 0 (- (length original) (length content)))
                       new-content)
            removed)))

(defun put-entry (file section entry source &key dev content)
  "Return the text of FILE with ENTRY, the definition of SOURCE, in it, and whether it replaced one.
SECTION is where a new entry goes. A definition of the same thing is replaced where it is,
except that with DEV a library entry goes into :dev-dependencies.
CONTENT, if given, is taken as the text of FILE."
  (let* ((original (or content (read-file-content file)))
         (content (strip-bom original))
         (bom (subseq original 0 (- (length original) (length content))))
         (newline (position #\Newline content))
         (eol (if (and newline (< 0 newline)
                       (char= (char content (1- newline)) #\Return))
                  (coerce '(#\Return #\Newline) 'string)
                  (string #\Newline)))
         (text (entry-string entry)))
    (multiple-value-bind (reader items)
        (read-items file content)
      (let* ((same (remove-if-not (lambda (item)
                                    (same-definition-p section source (first item) (third item)))
                                  items))
             (target (cond
                       (dev :dev-dependencies)
                       ((eq section :dists) section)
                       ((find :dists same :key #'first :test-not #'eq)
                        (first (find :dists same :key #'first :test-not #'eq)))
                       (t section)))
             (kept (find target same :key #'first))
             (new-content content))
        ;; From the last one, so that the positions before stay right.
        (dolist (item (reverse same))
          (setf new-content
                (replace-entry new-content (second item) (fourth item)
                               (and (eq item kept) text)
                               eol)))
        (unless kept
          (when same
            (multiple-value-setq (reader items)
              (read-items file new-content)))
          (setf new-content
                (insert-entry new-content reader items target text eol)))
        ;; Never write what can't be read back.
        (read-items file new-content)
        (values (concatenate 'string bom new-content)
                (not (null same)))))))
