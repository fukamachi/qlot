(defpackage #:qlot/sectioned
  (:use #:cl)
  (:import-from #:qlot/source
                #:make-source
                #:prepare-source
                #:source-dist
                #:source-asdf
                #:source-project-name
                #:source-identifier)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:qlot-simple-error)
  (:import-from #:qlot/utils
                #:split-with
                #:starts-with)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:export #:sectioned-qlfile-p
           #:read-sectioned-qlfile
           #:check-content
           #:entry-string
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
;; Refusals

(defstruct (reader (:constructor %make-reader))
  file
  content
  stream
  ;; (name position-after-the-name position-of-the-close-paren) lists
  (sections '()))

(defun line-number (reader pos)
  (1+ (count #\Newline (reader-content reader)
             :end (min pos (length (reader-content reader))))))

(defun line-at (reader lineno)
  (with-input-from-string (in (reader-content reader))
    (let ((line (loop repeat lineno
                      for line = (read-line in nil "")
                      finally (return line))))
      (string-right-trim '(#\Return) (or line "")))))

(defun refuse (reader lineno control &rest args)
  (error 'qlfile-parse-failed
         :file (reader-file reader)
         :lineno lineno
         :line (line-at reader lineno)
         :error (make-condition 'qlot-simple-error
                                :format-control control
                                :format-arguments args)))

(defun refuse-at (reader pos control &rest args)
  (apply #'refuse reader (line-number reader pos) control args))

;;
;; Entries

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

(defun entry-source (reader pos entry)
  "Return the source of a library ENTRY written at POS."
  (unless (and (proper-list-p* entry)
               (text-p (first entry)))
    (refuse-at reader pos "An entry starts with the library name."))
  (destructuring-bind (name &rest plist) entry
    (let* ((pairs (loop for (key . rest) on plist by #'cddr
                        collect (cons key (if rest (first rest) :missing))))
           (source-pair (find-if (lambda (pair) (member (car pair) *source-keys*)) pairs))
           (source-key (car source-pair))
           (options (allowed-options source-key)))
      (loop for (key) in pairs
            unless (member key (append *source-keys* '(:ref :tag :branch :md5 :version)))
            do (refuse-at reader pos "Unknown key ~A; a newer Qlot may be needed."
                          (let ((*package* (find-package '#:qlot/sectioned/symbols)))
                            (write-to-string key :case :downcase))))
      (unless (and (every (lambda (pair)
                            (and (or (eq pair source-pair)
                                     (member (car pair) options))
                                 (valid-value-p (car pair) (cdr pair))))
                          pairs)
                   (= (length pairs)
                      (length (remove-duplicates (mapcar #'car pairs)))))
        (refuse-at reader pos "Invalid keys or values in the entry."))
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
            (refuse-at reader pos "~A" e)))))))

(defun dist-source (reader pos entry)
  "Return the source of an ENTRY in :dists written at POS."
  (unless (and (consp entry)
               (proper-list-p* entry)
               (member (first entry) '(:quicklisp :dist :asdf)))
    (refuse-at reader pos
               "Unknown entry in :dists (it takes :quicklisp, :dist and :asdf); a newer Qlot may be needed."))
  (destructuring-bind (type &rest args) entry
    (flet ((version-p (value)
             (or (eq value :latest)
                 (text-p value)))
           (url-p (value)
             (and (text-p value)
                  (or (starts-with "http://" value)
                      (starts-with "https://" value)))))
      (ecase type
        (:quicklisp
         (unless (and (<= (length args) 1) (every #'version-p args))
           (refuse-at reader pos "Invalid Quicklisp version."))
         (make-source :ql :all (if args (first args) :latest)))
        (:dist
         (unless (if (url-p (first args))
                     (and (<= (length args) 2) (every #'version-p (rest args)))
                     (and (<= 2 (length args) 3)
                          (text-p (first args))
                          (text-p (second args))
                          (every #'version-p (cddr args))))
           (refuse-at reader pos "Invalid dist."))
         (apply #'make-source :dist args))
        (:asdf
         (unless (and (= (length args) 1) (text-p (first args)))
           (refuse-at reader pos "Invalid ASDF tag."))
         (make-source :asdf (first args)))))))

;;
;; Reading

(defun refuse-unclosed (reader pos)
  (refuse-at reader pos "A list, string or comment starting here is not closed."))

(defun read-datum (reader pos &optional (start pos))
  "Read a datum at POS. Return it and the position after it.
START is where the list holding it opens."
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
        (let ((lineno (line-number reader (file-position stream))))
          (refuse reader lineno "~A~:[~;~%Comments start with ';', not '#'.~]"
                  e (find #\# (line-at reader lineno))))))))

(defun check-header (reader pos form)
  (unless (and (consp form)
               (eq (first form) :qlot-version))
    (refuse-at reader pos "The header (:qlot-version ~S) is missing." *format-version*))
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
          (refuse-at reader pos
                     "This qlfile is of version ~A, but this Qlot reads version ~A. Upgrade Qlot."
                     version *format-version*)
          (refuse-at reader pos "Invalid header; this Qlot reads (:qlot-version ~S)."
                     *format-version*)))))

(defun refuse-not-a-list (reader pos)
  "Refuse the text at POS where only a list can stand."
  (let ((content (reader-content reader)))
    (cond
      ;; SKIP-BLANK passes over a closed '#| ... |#'
      ((starts-with "#|" content :start pos)
       (refuse-unclosed reader pos))
      ((char= (char content pos) #\#)
       (refuse-at reader pos "'#' can't stand here. Comments start with ';'."))
      (t
       (refuse-at reader pos
                  "This isn't a list. A line of the old syntax can't stand in a qlfile written as sections.")))))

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
             (read-datum reader pos)
           (when (and (consp entry)
                      (member (first entry) (cons :qlot-version *section-names*)))
             (refuse-at reader pos "The ~(~S~) section is not closed." name))
           (push (list name pos entry end) entries)
           (setf pos end)))
        (otherwise
         (refuse-not-a-list reader pos))))))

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
               (check-header reader pos form)
               (setf header t
                     pos end))
             (let ((head-pos (skip-blank content (1+ pos))))
               (multiple-value-bind (head head-end)
                   (if (and (< head-pos (length content))
                            (char= (char content head-pos) #\)))
                       (values nil head-pos)
                       (read-datum reader head-pos pos))
                 (cond
                   ((member head *section-names*)
                    (multiple-value-bind (section-entries end)
                        (read-section reader head pos head-end)
                      (push (list head head-end (1- end)) (reader-sections reader))
                      (setf entries (append entries section-entries)
                            pos end)))
                   ((eq head :qlot-version)
                    (refuse-at reader pos "The header is written twice."))
                   ((stringp head)
                    (refuse-at reader pos "This entry is outside of any section."))
                   ((member head '(:quicklisp :dist :asdf))
                    (refuse-at reader pos "This entry is outside of :dists."))
                   (t
                    (refuse-at reader pos
                               "Unknown section (the sections are :overrides, :dev-dependencies and :dists); a newer Qlot may be needed.")))))))
        (#\)
         (refuse-at reader pos "There's an extra ')'."))
        (otherwise
         (refuse-not-a-list reader pos))))))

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
                 (refuse-at reader pos "'~A' is already listed at line ~A."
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
                                          (dist-source reader pos entry)
                                          (entry-source reader pos entry))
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

(defun entry-string (entry)
  "Return ENTRY written on one line."
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*print-case* :downcase))
      (format nil "(~{~S~^ ~})" entry))))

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

(defun line-start (content pos)
  (let ((newline (position #\Newline content :end pos :from-end t)))
    (if newline (1+ newline) 0)))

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

(defun put-entry (file section entry source &key dev)
  "Return the text of FILE with ENTRY, the definition of SOURCE, in it, and whether it replaced one.
SECTION is where a new entry goes. A definition of the same thing is replaced where it is,
except that with DEV a library entry goes into :dev-dependencies."
  (let* ((original (read-file-content file))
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
