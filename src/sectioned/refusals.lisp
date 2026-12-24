(defpackage #:qlot/sectioned/refusals
  (:use #:cl
        #:qlot/source)
  (:import-from #:qlot/line
                #:trim-comment
                #:comment-text
                #:parse-qlfile-line)
  (:import-from #:qlot/errors
                #:qlfile-parse-failed
                #:qlot-simple-error)
  (:import-from #:qlot/utils
                #:starts-with)
  (:import-from #:qlot/utils/ql
                #:quicklisp-distinfo-url)
  (:export #:*whitespaces*
           #:whitespacep
           #:blankp
           #:scan
           #:line-end
           #:skip-blank
           #:indentation
           #:line-start
           #:reader
           #:make-reader
           #:reader-content
           #:reader-stream
           #:reader-sections
           #:line-number
           #:refuse
           #:refuse-at
           #:refuse-span
           #:refuse-extra
           #:refuse-unclosed
           #:refuse-unreadable
           #:refuse-old-line
           #:entry-template
           #:entry-string
           #:source-entry
           #:with-qlfile-syntax))
(defpackage #:qlot/sectioned/symbols
  (:documentation "Where symbols written in a qlfile are read.")
  (:use))
(in-package #:qlot/sectioned/refusals)

;;; What a refusal of a sectioned qlfile says, and the walk over its text, which may be broken.

(defparameter *whitespaces* '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed))

(defun whitespacep (char)
  (member char *whitespaces*))

(defmacro with-qlfile-syntax (&body body)
  "Run BODY with the reader as a qlfile is read."
  `(with-standard-io-syntax
     (let ((*read-eval* nil)
           (*package* (find-package '#:qlot/sectioned/symbols)))
       ,@body)))

;;
;; Scanning
;;
;; The only place which knows where strings and comments start and end.

(defun blankp (char)
  (member char '(#\Space #\Tab)))

(defun line-end (content pos)
  (or (position #\Newline content :start pos)
      (length content)))

(defun block-comment-end (content start)
  "Return the position after the '#| ... |#' comment at START, or NIL if it's not closed."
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
                (return (1+ i)))))))

(defun scan-string (content start)
  "Return the kind of the string at START, and the position after it."
  (loop with kind = :string
        for i from (1+ start) below (length content)
        do (case (char content i)
             (#\\ (incf i))
             (#\Newline (setf kind :broken-string))
             (#\" (return (values kind (1+ i)))))
        finally (return (values :broken-string (length content)))))

(defun scan (content pos)
  "Return the kind of what's at POS in CONTENT, and the position after it, or NIL at the end.
The kinds are :blank, :block (a '#| ... |#' comment), :open-block (a '#|' never closed),
:line (a ';' comment, up to the newline), :sharp (a '#' which looks like an old comment),
:string, :broken-string (not closed on its line), :escape and :char."
  (if (<= (length content) pos)
      nil
      (let ((char (char content pos))
            (next (and (< (1+ pos) (length content))
                       (char content (1+ pos)))))
        (cond
          ((whitespacep char) (values :blank (1+ pos)))
          ((char= char #\;) (values :line (line-end content pos)))
          ((char= char #\") (scan-string content pos))
          ((char= char #\\) (values :escape (+ pos 2)))
          ((char/= char #\#) (values :char (1+ pos)))
          ((eql next #\|)
           (let ((end (block-comment-end content pos)))
             (if end
                 (values :block end)
                 (values :open-block (1+ pos)))))
          ((or (not next) (whitespacep next) (alphanumericp next) (char= next #\#))
           (values :sharp (1+ pos)))
          (t (values :char (1+ pos)))))))

(defun skip-blank (content pos &key (line-comments '(#\;)))
  "Return the position of the first character at or after POS outside blanks and comments."
  (loop
    (multiple-value-bind (kind end) (scan content pos)
      (cond
        ((member kind '(:blank :block)) (setf pos end))
        ((and kind (member (char content pos) line-comments))
         (setf pos (line-end content pos)))
        (t (return pos))))))

(defun line-start (content pos)
  (let ((newline (position #\Newline content :end pos :from-end t)))
    (if newline (1+ newline) 0)))

(defun indentation (content pos)
  "Return the blanks before POS on its line, or NIL if something else is there."
  (let ((indent (subseq content (line-start content pos) pos)))
    (and (every #'blankp indent)
         indent)))

;;
;; Text which may be broken

(defun broken-quote (content)
  "Return the position of the first quote whose string isn't closed on its line, or NIL."
  (let ((pos 0))
    (loop
      (multiple-value-bind (kind end) (scan content pos)
        (case kind
          ;; An unclosed block comment holds the rest.
          ((nil :open-block) (return nil))
          (:broken-string (return pos))
          (:sharp (setf pos (line-end content pos)))
          (t (setf pos end)))))))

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
  (let ((depth 0)
        (pos start))
    (loop
      (multiple-value-bind (kind end) (scan content pos)
        (case kind
          ((nil) (return nil))
          (:broken-string (setf end (length content)))
          (:char (case (char content pos)
                   (#\( (incf depth))
                   (#\) (when (= (decf depth) 0)
                          (return end))))))
        (setf pos end)))))

(defun comment-start (line)
  "Return the position of the old comment in LINE, outside of strings, or NIL."
  (let ((pos 0))
    (loop
      (multiple-value-bind (kind end) (scan line pos)
        (case kind
          ((nil :line) (return nil))
          (:broken-string (setf end (length line)))
          ;; The '#' of '|#' ends a block comment opened on a line above.
          (:sharp (unless (and (< 0 pos) (char= (char line (1- pos)) #\|))
                    (return pos))))
        (setf pos end)))))

(defun line-to-write (line)
  "Return LINE to be written as it is: without the indentation, and with an old comment made a ';;' one."
  (let ((sharp (comment-start line)))
    (string-trim *whitespaces*
                 (if sharp
                     (concatenate 'string (subseq line 0 sharp) (comment-text (subseq line sharp)))
                     line))))

;;
;; Refusals

(defstruct (reader (:constructor make-reader))
  file
  content
  stream
  ;; (name position-after-the-name position-of-the-close-paren) lists
  (sections '()))

(defun line-number (reader pos)
  (1+ (count #\Newline (reader-content reader)
             :end (min pos (length (reader-content reader))))))

(defun line-at (reader lineno)
  (let ((lines (uiop:split-string (reader-content reader) :separator '(#\Newline))))
    (string-right-trim '(#\Return) (or (nth (1- lineno) lines) ""))))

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

(defun closes-p (text opened)
  "Whether TEXT can be read with OPENED and some ')' added."
  (loop for depth from 0 to 4
        thereis (handler-case
                    (with-qlfile-syntax
                      (read-from-string (format nil "~A~%~A~v,,,')A" text opened depth ""))
                      t)
                  (error () nil))))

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

(defun refuse-unreadable (reader pos error-pos template e)
  "Refuse the datum at POS, which failed to be read with E at ERROR-POS. TEMPLATE is what to write."
  (let* ((lineno (line-number reader error-pos))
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
                      template))))))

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
          (let ((source (handler-case
                            (parse-qlfile-line (substitute #\Space #\Tab body))
                          (error () nil))))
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
