(defpackage #:qlot/sectioned
  (:use #:cl
        #:qlot/source
        #:qlot/sectioned/refusals
        #:qlot/sectioned/reading)
  (:import-from #:qlot/errors
                #:qlot-simple-error)
  (:export #:sectioned-qlfile-p
           #:blank-qlfile-p
           #:check-not-old-qlfile
           #:*header-line*
           #:new-qlfile-content
           #:write-new-qlfile
           #:read-sectioned-qlfile
           #:check-content
           #:entry-string
           #:source-entry
           #:put-entry
           #:remove-entries))
(in-package #:qlot/sectioned)

;;
;; New files, and old ones

(defun new-qlfile-content ()
  "Return the text of a qlfile with nothing added yet."
  (format nil "~A~%(:dists~%  (:quicklisp :latest))~%" *header-line*))

(defun write-new-qlfile (file)
  (with-open-file (out file :direction :output)
    (write-string (new-qlfile-content) out)))

(defun check-not-old-qlfile (file)
  "Signal an error if FILE is written in lines, so that it's not edited."
  (unless (or (blank-qlfile-p file)
              (sectioned-qlfile-p file))
    (error 'qlot-simple-error
           :format-control "'~A' is written in lines. Run `qlot2 migrate` to rewrite it into sections, and try again."
           :format-arguments (list file))))

;;
;; Editing
;;
;; Only the text of the entry concerned changes, so that comments and layout stay.

(defun comments-in (content start end)
  "Return the comments between START and END."
  (let ((comments '())
        (pos start))
    (loop while (< pos end)
          do (multiple-value-bind (kind next) (scan content pos)
               (case kind
                 (:block (push (subseq content pos next) comments))
                 (:line (push (string-right-trim '(#\Return) (subseq content pos (min next end)))
                              comments))
                 (otherwise nil))
               (setf pos next)))
    (nreverse comments)))

(defun insertion-point (content pos)
  "Return where to start a new line after POS: at the end of its line, after any comments,
or at POS itself if something else follows on the line."
  (let ((end pos))
    (loop
      (multiple-value-bind (kind next) (scan content end)
        (case kind
          ((nil) (return end))
          (:block (setf end next))
          (otherwise (let ((char (char content end)))
                       (cond
                         ((member char '(#\Space #\Tab #\Return)) (setf end next))
                         ((member char '(#\; #\Newline))
                          (let ((newline (line-end content end)))
                            (return (if (char= (char content (1- newline)) #\Return)
                                        (1- newline)
                                        newline))))
                         (t (return pos))))))))))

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
        (destructuring-bind (head-end close start) (rest place)
          (declare (ignore start))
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
      (when (eq (eq section :dists) (eq other-section :dists))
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
                 (quicklisp-source-p other))))))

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
      (multiple-value-bind (kind end) (scan content next)
        (cond
          ((eq kind :block) (setf pos end))
          ((not (and kind (blankp (char content next))))
           (return pos)))
        (setf next end)))))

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
                         (1+ (position-if-not #'blankp content :end start :from-end t)))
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
  "Delete the entry between START and END, keeping neighboring block comments at the end of a section.
ANCHOR is the end of the entry before it, or of the section's name."
  (let ((pos end)
        (parens '())
        (block-before-close nil))
    ;; Look for the end of the line, over comments and closing parens.
    (loop
      (multiple-value-bind (kind next) (scan content pos)
        (cond
          ((null kind) (return))
          ((and parens (eq kind :block)) (return))
          ((eq kind :block) (setf block-before-close t))
          ((char= (char content pos) #\)) (push ")" parens))
          ((not (member (char content pos) '(#\Space #\Tab #\Return))) (return)))
        (setf pos next)))
    (let ((newline (position #\Newline content :start pos))
          (indented (= (skip-blank content (line-start content start) :line-comments '())
                       start)))
      (flet ((blank-start ()
               (1+ (or (position-if-not #'blankp content :end start :from-end t) -1))))
        (cond
          ((and parens block-before-close
                (not (every #'whitespacep (subseq content anchor start))))
           (cut content (if (indentation content start) start (blank-start)) end))
          ((and parens (not previous-on-line-p))
           (take-parens-back content start end
                             (after-block-comments content anchor)
                             pos
                             (format nil "~{~A~}" parens)
                             (and indented (indentation content start))))
          ((or previous-on-line-p
               (and (not parens)
                    (or block-before-close
                        (and indented (not (indentation content start))))
                    (char= (char content (skip-blank content end)) #\)))
               (and (< pos (length content))
                    (not (member (char content pos) '(#\; #\Newline)))))
           (if (indentation content start)
               (cut content start
                    (or (position-if-not #'blankp content :start end) (length content)))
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

(defun content-eol (content)
  (let ((newline (position #\Newline content)))
    (if (and newline (< 0 newline)
             (char= (char content (1- newline)) #\Return))
        (coerce '(#\Return #\Newline) 'string)
        (string #\Newline))))

(defun remove-emptying-section (content start close items)
  (let ((eol (content-eol content)))
    (cond
      ((comments-in content start (1+ close))
       (dolist (item items content)
         (destructuring-bind (section pos source end) item
           (declare (ignore section source))
           (setf content
                 (if (or (indentation content pos) (comments-in content pos end))
                     (replace-entry content pos end nil eol)
                     (cut content (1+ (position-if-not #'blankp content :end pos :from-end t)) end))))))
      (t
       (replace-entry content start (1+ close) nil eol)))))

(defun remove-section-entries (content section items selected)
  (destructuring-bind (name head-end close start) section
    (declare (ignore name))
    (cond
      ((equal selected items)
       (remove-emptying-section content start close selected))
      (t
       (loop for (item . previous) on items
             when (member item selected)
             do (let ((pos (second item))
                      (anchor (if previous (fourth (first previous)) head-end)))
                  (setf content
                        (delete-entry content pos (fourth item) anchor
                                      (and previous (< (line-start content pos) anchor)))))
             finally (return content))))))

(defun remove-entries (file names)
  "Return the text of FILE without the entries of NAMES, and the names of those removed."
  (multiple-value-bind (content bom) (read-file-content file)
    (let ((new-content content)
          (removed '()))
      (multiple-value-bind (reader items)
          (read-items file content)
        (setf items (reverse items))
        (dolist (item items)
          (prepare-source (third item)))
        (dolist (section (reader-sections reader))
          (destructuring-bind (name head-end close start) section
            (declare (ignore name start))
            (let* ((section-items (remove-if-not (lambda (item) (<= head-end (second item) close)) items))
                   (selected (remove-if-not (lambda (item)
                                              (member (source-project-name (third item)) names :test #'equal))
                                            section-items)))
              (when selected
                (dolist (item selected)
                  (push (source-project-name (third item)) removed))
                (setf new-content (remove-section-entries new-content section section-items selected)))))))
      (read-items file new-content)
      (values (concatenate 'string bom new-content) removed))))

(defun put-entry (file section entry source &key dev content)
  "Return the text of FILE with ENTRY, the definition of SOURCE, in it, and whether it replaced one.
SECTION is where a new entry goes. A definition of the same thing is replaced where it is,
except that with DEV a library entry goes into :dev-dependencies.
CONTENT, if given, is taken as the text of FILE."
  (multiple-value-bind (content bom)
      (if content
          (values content "")
          (read-file-content file))
    (let ((eol (content-eol content))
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
                  (not (null same))))))))
