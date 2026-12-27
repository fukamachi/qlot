(defpackage #:qlot-tests/qlfile-form
  (:use #:cl #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/parser
                #:parse-qlfile
                #:read-qlfile-for-install)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-identifier
                #:source-initargs
                #:source-version
                #:source-version-prefix
                #:source-git-remote-url
                #:source-ql-upstream)
  (:import-from #:qlot/utils/qlot
                #:dump-qlfile-lock
                #:write-qlfile-lock)
  (:import-from #:qlot/errors
                #:qlot-error
                #:qlot-warning)
  (:import-from #:qlot/cli)
  (:import-from #:qlot/init)
  (:import-from #:qlot/install))
(in-package #:qlot-tests/qlfile-form)

(defun write-file (file content)
  (with-open-file (out file :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (write-string content out)))

(defun read-bytes (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defun lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defun describe-source (source)
  (list (type-of source)
        (source-project-name source)
        (source-initargs source)
        (and (slot-boundp source 'qlot/source/base::version)
             (source-version source))))

(defun read-content (content)
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp)))
      (write-file file content)
      (mapcar #'describe-source (parse-qlfile file)))))

(defun crlf (content)
  (with-output-to-string (out)
    (loop for char across content
          do (when (char= char #\Newline)
               (write-char #\Return out))
             (write-char char out))))

(defun with-bom (content)
  (format nil "~C~A" (code-char #xFEFF) content))

(defun sectioned (&rest body)
  (apply #'lines ";; a comment" "" "(:qlot \"2.0\")" body))

(defparameter *library-entries*
  '(("(\"alexandria\")" "ql alexandria")
    ("(\"alexandria\" :ql :latest)" "ql alexandria :latest")
    ("(\"log4cl\" :ql \"2014-03-17\")" "ql log4cl 2014-03-17")
    ("(\"mito\" :ql :upstream)" "ql mito :upstream")
    ("(\"dexador\" :github \"fukamachi/dexador\")" "github dexador fukamachi/dexador")
    ("(\"dexador\" :github \"fukamachi/dexador\")" "github fukamachi/dexador")
    ("(\"a\" :github \"o/a\" :ref \"abc\")" "github a o/a :ref abc")
    ("(\"a\" :github \"o/a\" :tag \"v1\")" "github a o/a :tag v1")
    ("(\"a\" :github \"o/a\" :branch \"dev\")" "github a o/a :branch dev")
    ("(\"lsx\" :git \"https://example.com/lsx\")" "git lsx https://example.com/lsx")
    ("(\"lsx\" :git \"https://example.com/lsx\" :ref \"abc\")" "git lsx https://example.com/lsx :ref abc")
    ("(\"lsx\" :git \"https://example.com/lsx\" :tag \"v1\")" "git lsx https://example.com/lsx :tag v1")
    ("(\"lsx\" :git \"https://example.com/lsx\" :branch \"b\")" "git lsx https://example.com/lsx :branch b")
    ("(\"x\" :path \"../x/\")" "local x ../x/")
    ("(\"x\" :path \"../x(backup)\")" "local x ../x(backup)")
    ("(\"x\" :path \"../x)\")" "local x ../x)")
    ("(\"h\" :http \"https://example.com/h.tar.gz\")" "http h https://example.com/h.tar.gz")
    ("(\"h\" :http \"https://example.com/h.tar.gz\" :md5 \"0123\")" "http h https://example.com/h.tar.gz 0123")
    ("(\"u\" :ultralisp :latest)" "ultralisp u")
    ("(\"u\" :ultralisp \"20200101\")" "ultralisp u 20200101")
    ("(\"q\" :ql-dist \"shirakumo\")" "ql-dist shirakumo q")
    ("(\"q\" :ql-dist \"shirakumo\" :version \"2020\")" "ql-dist shirakumo q 2020")))

(defparameter *dist-entries*
  '(("(:quicklisp)" "ql :all")
    ("(:quicklisp :latest)" "ql :all :latest")
    ("(:quicklisp \"2020-01-01\")" "ql :all 2020-01-01")
    ("(:dist \"http://example.com/d.txt\")" "dist http://example.com/d.txt")
    ("(:dist \"http://example.com/d.txt\" \"1\")" "dist http://example.com/d.txt 1")
    ("(:dist \"d\" \"https://example.com/d.txt\")" "dist d https://example.com/d.txt")
    ("(:dist \"d\" \"https://example.com/d.txt\" \"1\")" "dist d https://example.com/d.txt 1")
    ("(:asdf \"3.3.5\")" "asdf 3.3.5")))

(defun check-same (new old)
  (let ((expected (read-content old)))
    (ok (equal (read-content new) expected) new)
    (ok (equal (read-content (crlf new)) expected) "CRLF")
    (ok (equal (read-content (with-bom new)) expected) "BOM")
    (ok (equal (read-content (with-bom (crlf new))) expected) "BOM and CRLF")))

(deftest library-entries
  (loop for (entry old) in *library-entries*
        do (dolist (section '("(:overrides" "(:dev-dependencies"))
             (check-same (sectioned section (format nil "  ~A)" entry))
                         (lines old)))))

(deftest dists-entries
  (loop for (entry old) in *dist-entries*
        do (check-same (sectioned "(:dists" (format nil "  ~A)" entry))
                       (lines old))))

(deftest order-of-sources
  (check-same (sectioned "(:overrides" "  (\"o1\")" "  (\"o2\"))"
                         "(:dev-dependencies" "  (\"v1\")" "  (\"v2\"))"
                         "(:dists" "  (:dist \"d\" \"https://example.com/d.txt\")"
                         "  (:asdf \"3.3.5\")" "  (:quicklisp))")
              (lines "ql :all" "dist d https://example.com/d.txt" "asdf 3.3.5"
                     "ql v1" "ql v2" "ql o1" "ql o2")))

(deftest detection
  (ok (null (read-content "")))
  (ok (null (read-content (sectioned))))
  (ok (null (read-content (sectioned "(:overrides)" "#| block |#"))))
  (ok (equal (read-content (lines "#| block" " |#" "(:qlot \"2.0\")"))
             '()))
  (ok (equal (read-content (lines "#| not a block" "ql alexandria"))
             (read-content "ql alexandria")))
  (dolist (comment '("#| notes |# (notes)" "#| notes |# (:overrides)"))
    (ok (equal (read-content (lines comment "ql alexandria"))
               (read-content "ql alexandria")))
    (ok (equal (read-content (lines comment comment "ql alexandria"))
               (read-content "ql alexandria")))))

(defun refusal (content)
  "Return the message of the refusal of CONTENT, checking that qlfile is left as it was."
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp)))
      (write-file file content)
      (let ((before (read-bytes file)))
        (prog1 (handler-case (progn (parse-qlfile file) nil)
                 (qlot-error (e)
                   (princ-to-string e)))
          (assert (equalp before (read-bytes file))))))))

;; Each case: the lines after the header, the line number, what to write (NIL when the entry only has
;; to go) and texts the message holds. The header is line 1.
(defparameter *refused*
  '((("(:extras)") 2 "(:overrides)" "Unknown section" "newer Qlot")
    (("(:overrides" "  (\"a\" :svn \"u\"))") 3 "(\"a\"))" "Unknown key :svn" "newer Qlot")
    (("(:overrides" "  (\"a\" foo 1))") 3 "(\"a\"))" "Unknown key foo" "newer Qlot")
    (("(:overrides" "  (\"a\" :github \"o/a\" :md5 \"1\"))") 3 "(\"a\" :github \"o/a\"))" "Invalid keys or values")
    (("(:overrides" "  (\"a\" :git \"u\" :path \"p\"))") 3 "(\"a\" :git \"u\"))" "Invalid keys or values")
    (("(:overrides" "  (\"a\" :github))") 3 "(\"a\" :github \"OWNER/REPO\"))" "Invalid keys or values")
    (("(:overrides" "  (\"a\" :ql 1 :ql \"2\"))") 3 "(\"a\" :ql :latest))" "Invalid keys or values")
    (("(:overrides" "  (\"a/b\"))") 3 "(\"NAME\"))" "name")
    (("(:overrides" "  (\"a/b\" :git \"u\"))") 3 "(\"NAME\" :git \"u\"))" "name")
    (("(:overrides" "  (a :git \"u\"))") 3 "(\"a\" :git \"u\"))" "library name")
    (("(:overrides" "  (:git \"u\"))") 3 "(\"NAME\" :git \"u\"))" "library name")
    (("(:overrides" "  (\"a\" . \"b\"))") 3 "(\"a\"))" "library name")
    (("(:dists" "  (:extra \"https://example.com/d.txt\"))") 3 "(:dist \"https://example.com/d.txt\"))" "Unknown entry" "newer Qlot")
    (("(:dists" "  (:asdf))") 3 "(:asdf \"TAG\"))" "Invalid ASDF tag")
    (("(:dists" "  (:asdf \"3.3.5\" \"x\"))") 3 "(:asdf \"3.3.5\"))" "Invalid ASDF tag")
    (("(:dists" "  (:quicklisp 1))") 3 "(:quicklisp))" "Invalid Quicklisp version")
    (("(:dists" "  (:quicklisp \"2020-01-01\" 1))") 3 "(:quicklisp \"2020-01-01\"))" "Invalid Quicklisp version")
    (("(:dists" "  (:dist \"d\" :latest))") 3 "(:dist \"d\" \"https://URL\" :latest))" "Invalid dist")
    (("(:dists" "  (:dist \"d\"))") 3 "(:dist \"d\" \"https://URL\"))" "Invalid dist")
    (("(:dists" "  (:dist \"d\" \"https://example.com/d.txt\" 1))") 3 "(:dist \"d\" \"https://example.com/d.txt\"))" "Invalid dist")
    (("(:dists" "  (:dist \"a/b\" \"https://example.com/d.txt\"))") 3 "(:dist \"NAME\" \"https://example.com/d.txt\"))" "name")
    (("ql alexandria") 2 "(:overrides (\"alexandria\"))" "old syntax")
    (("dist http://example.com/d.txt") 2 "(:dists (:dist \"https://example.com/d.txt\"))" "old syntax")
    (("(:overrides" "  git a https://example.com/a)") 3 "(\"a\" :git \"https://example.com/a\"))" "old syntax")
    (("(:overrides" "  (\"b\")" "  ql a 2020-01-01 # why" ")") 4 "(\"a\" :ql \"2020-01-01\") ;; why" "old syntax")
    (("(:dists" "  ql :all 2020-01-01)") 3 "(:quicklisp \"2020-01-01\"))" "old syntax")
    (("(:overrides" "  asdf 3.3.5)") 3 "(:dists (:asdf \"3.3.5\"))" "old syntax" "outside of")
    (("(:overrides" "  asdf 3.3.5" ")") 3 "(:dists (:asdf \"3.3.5\"))" "old syntax" "outside of")
    (("local rove ~/Programs/lib/rove") 2 "(:overrides (\"rove\" :path \"~/Programs/lib/rove\"))" "old syntax")
    (("(:overrides" "local x ../x)" "(:|") 3 "(\"x\" :path \"../x\"))" "old syntax")
    (("local rove C:\\lib\\rove\\") 2 "(:overrides (\"rove\" :path \"C:\\\\lib\\\\rove\\\\\"))" "old syntax")
    (("(:overrides" "  \"a\")") 3 "(\"a\"))" "An entry is a list")
    (("(:overrides" "  what is this)") 3 "(\"NAME\"))" "Not an entry")
    (("(:dists" "  what is this)") 3 "(:dist \"https://URL\"))" "Not an entry")
    (("# note") 2 ";; note" "Comments start with ';'")
    (("(:overrides" "  (\"a\") # note" ")") 3 "(\"a\") ;; note" "Comments start with ';'")
    (("(:overrides" "  (\"a\" # note" "  ))") 3 ";; note" "Comments start with ';'")
    ;; A '#' in a string is not a comment.
    (("(:overrides" "  (\"a\" :git \"https://x/a#b\" # c" "  ))") 3 ";; c" "Comments start with ';'")
    (("(:overrides" "  (#.foo))") 3 "(\"NAME\"))")
    (("(\"a\")") 2 "(:overrides (\"a\"))" "outside of any section")
    (("(:quicklisp)") 2 "(:dists (:quicklisp))" "outside of :dists")
    (("(:overrides" "  (\"a\"))" "(:dev-dependencies" "  (\"a\" :ql \"1\"))") 5 nil "'a' is already listed at line 3" "Delete `(\"a\" :ql \"1\")`")
    (("(:overrides" "  (\"a\")" "  (\"a\" :ql \"1\"))") 4 nil "'a' is already listed at line 3" "Delete `(\"a\" :ql \"1\")`")
    (("(:overrides" "  (\"a\")" "  (\"a\" :ql \"1\")" ")") 4 nil "'a' is already listed at line 3" "Delete `(\"a\" :ql \"1\")`")
    (("(:overrides" "  (\"a\")") 2 ")" "not closed")
    (("(:overrides" "  (\"a\")" "(:dists)") 4 ")" "section is not closed")
    (("(:overrides))") 2 nil "extra ')'" "Delete `)`")
    (("(:overrides)" ")") 3 nil "extra ')'" "Delete `)`")
    (("(:overrides" "  (\"a\" :git \"u))") 3 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides (\"a))") 2 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides" "  (alexandria\")" "  (\"lsx\" :git \"https://github.com/f/lsx\"))") 3 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides" "  (alexandria\" :ql \"1\"))") 3 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides" "  (\"lsx :git \"https://github.com/f/lsx\"))") 3 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides" "  (\"x\" :path my dir/\"))") 3 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides" "  (\"x\" :path \"my dir/))") 3 nil "A string is not closed" "Write the missing `\"")
    (("(:overrides" "  (\"a\"" "   :git \"u))") 4 nil "A string is not closed" "Write the missing `\"")
    (("(:qlot \"2.0\")") 2 nil "written twice" "Delete `(:qlot \"2.0\")`")
    (("(") 2 ")" "not closed")
    (("(:overrides" "#| open") 3 "|#" "not closed")
    (("(:overrides)" "#| open") 3 "|#" "not closed")
    (("(:overrides (#| x") 2 "|#" "not closed")
    (("(:overrides" "  (\"a\" :ql \"1\"" "  (\"b\"))") 3 "(\"a\" :ql \"1\")" "not closed")
    (("(:overrides (\"a\" :ql \"1\"" "  (\"b\"))") 2 "(\"a\" :ql \"1\")" "not closed")
    (("(:dists" "  ())") 3 "(:dist \"https://URL\"))" "Unknown entry")
    (("(:overrides" "  (\"a\" :ql \"1\" ; why" "  (\"b\"))") 3 "(\"a\" :ql \"1\")" "not closed")
    ;; An entry over several lines is closed, not replaced: the entry after it stays.
    (("(:overrides" "  (\"a\"" "   :github \"o/a\" ; why" "  ;; b" "  (\"b\")" "))")
     4 ":github \"o/a\")" "not closed")
    (("(:overrides" "  (" "  (\"b\")))") 3 "()" "not closed")
    (("(\"a\" :ql \"1\"" "(:dists))") 2 "(\"a\" :ql \"1\")" "not closed")
    ;; An entry over several lines is replaced as a whole.
    (("(:overrides" "  (\"a\"" "   :svn \"u\"))") 3 "(\"a\"))" "instead of the entry on lines 3 to 4")))

(defun suggestion (message)
  "Return the line which MESSAGE tells to write."
  (let ((start (and message (search "Write `" message :from-end t))))
    (when start
      (incf start (length "Write `"))
      (subseq message start (position #\` message :start start)))))

(deftest refused
  (loop for (body lineno line . texts) in *refused*
        for message = (refusal (apply #'lines "(:qlot \"2.0\")" body))
        do (ok message (format nil "~S" body))
           (ok (and message (search (format nil "line ~A" lineno) message)) message)
           (ok (and message (search "qlfile" message)))
           (ok (equal (suggestion message) line) message)
           (dolist (text texts)
             (ok (and message (search text message)) text))))

;; Each case: broken lines after the header, and what reading them after the suggestion gives.
(defparameter *closed*
  '((("(:overrides" "  (\"a\" :svn \"u\"))") "(:overrides" "  (\"a\"))")
    (("(:overrides" "  (\"a\" :svn \"u\"))  ; why" "(:dists)") "(:overrides" "  (\"a\"))" "(:dists)")
    (("(:overrides" "  (\"a\" :svn \"u\")) #| why ) |#") "(:overrides" "  (\"a\"))")
    (("(:overrides (\"a\" :svn \"u\"))") "(:overrides (\"a\"))")
    (("(:overrides" "  (\"a\" :svn \"u\") (\"b\"))") "(:overrides" "  (\"a\") (\"b\"))")
    (("(:overrides" "  (\"a\"" "   :svn \"u\"))") "(:overrides" "  (\"a\"))")
    (("(:overrides" "  (:git \"u\" :branch \"b\"))") "(:overrides" "  (\"NAME\" :git \"u\" :branch \"b\"))")
    (("(:dists" "  (:dist \"d\" :latest))") "(:dists" "  (:dist \"d\" \"https://URL\" :latest))")
    (("(:overrides" "  (\"a/b\"))") "(:overrides" "  (\"NAME\"))")
    (("(:overrides" "  (#.foo))") "(:overrides" "  (\"NAME\"))")
    (("(:overrides" "  (\"a\" :ql #.x))  ") "(:overrides" "  (\"NAME\"))")
    ;; An unreadable value in an entry over several lines
    (("(:overrides" "  (\"a\"" "   :git https://example.com/a))") "(:overrides" "  (\"NAME\"))")
    (("(:overrides" "  (\"a\" :git https://example.com/a" "   :branch \"b\")" "  (\"b\"))")
     "(:overrides" "  (\"NAME\")" "  (\"b\"))")
    (("(:dists" "  (:dist \"d\"" "   https://example.com/d.txt)) ; why" "(:overrides)")
     "(:dists" "  (:dist \"https://URL\"))" "(:overrides)")
    (("(:dists" "  (:asdf))") "(:dists" "  (:asdf \"TAG\"))")
    (("(:dists" "  (:dist \"a/b\" \"https://example.com/d.txt\"))")
     "(:dists" "  (:dist \"NAME\" \"https://example.com/d.txt\"))")
    (("(:overrides" "  git a https://example.com/a)") "(:overrides" "  (\"a\" :git \"https://example.com/a\"))")
    (("(:overrides" "  local x ../x))") "(:overrides" "  (\"x\" :path \"../x)\"))")
    (("(:overrides" "  what is this)") "(:overrides" "  (\"NAME\"))")
    (("(:overrides" "  \"a\")") "(:overrides" "  (\"a\"))")
    (("(:extras)") "(:overrides)")
    (("(\"a\")") "(:overrides (\"a\"))")))

(defun apply-suggestion (body message)
  "Return BODY, the lines after the header, with the quoted lines replaced by what MESSAGE tells to write."
  (flet ((number-after (text)
           (let ((pos (and message (search text message))))
             (and pos (parse-integer message :start (+ pos (length text)) :junk-allowed t)))))
    ;; The header is line 1.
    (let* ((first (number-after "on lines "))
           (start (- (or first (number-after "at line ") (number-after "line ")) 2))
           (end (if first
                    (- (parse-integer message
                                      :start (+ (search " to " message :start2 (search "on lines " message)) 4)
                                      :junk-allowed t)
                       1)
                    (1+ start))))
      (append (subseq body 0 start)
              (list (suggestion message))
              (subseq body end)))))

(deftest refused-suggestion-closes-what-the-line-closed
  (loop for (body . expected) in *closed*
        for message = (refusal (apply #'lines "(:qlot \"2.0\")" body))
        for fixed = (and (suggestion message) (apply-suggestion body message))
        do (ok (and fixed
                    (equal (read-content (apply #'lines "(:qlot \"2.0\")" fixed))
                           (read-content (apply #'lines "(:qlot \"2.0\")" expected))))
               (format nil "~S: ~A" body message))))

(deftest refused-without-safe-replacement
  (dolist (body '(("(:overrides"
                   "  (\"a\" :git https://example.com/a"
                   "  (\"b\")))")
                  ("(:overrides (\"a\" :git https://example.com/a (\"b\")))")
                  ("(:overrides (\"a\" :git https://example.com/a (\"b\"))")
                  ("(:overrides (\"a\" :git https://example.com/a")
                  ("(:overrides (\"a\" :git https://example.com/a)")
                  ("(:overrides (\"a\" :ql \"1\")")))
    (let ((message (refusal (apply #'sectioned body))))
      (ok message)
      (ng (suggestion message) message))))

(deftest refused-mistyped-key
  (loop for (entry written)
          in '(("\"a\" :github \"o/a\" :branchs \"master\"" "\"a\" :github \"o/a\" :branch \"master\"")
               ("\"a\" :github \"o/a\" :tg \"v1\"" "\"a\" :github \"o/a\" :tag \"v1\"")
               ("\"a\" :git \"u\" :reff \"abc\"" "\"a\" :git \"u\" :ref \"abc\"")
               ("\"a\" :git \"u\" branch \"b\"" "\"a\" :git \"u\" :branch \"b\"")
               ("\"a\" :githb \"o/a\" :brunch \"b\"" "\"a\" :github \"o/a\" :branch \"b\"")
               ("\"a\" :http \"u\" :md6 \"1\"" "\"a\" :http \"u\" :md5 \"1\"")
               ("\"a\" :ql-dist \"d\" :verson \"1\"" "\"a\" :ql-dist \"d\" :version \"1\"")
               ("\"a\" :qll \"2020-01-01\"" "\"a\" :ql \"2020-01-01\"")
               ;; A value which can't be used
               ("\"a\" :git \"u\" :tags 1" "\"a\" :git \"u\" :tag \"TAG\"")
               ;; The key written right wins
               ("\"a\" :git \"u\" :branchs \"x\" :branch \"y\"" "\"a\" :git \"u\" :branch \"y\"")
               ;; Not a key of this entry, or too far from one
               ("\"a\" :path \"p\" :branchs \"b\"" "\"a\" :path \"p\"")
               ("\"a\" :git \"u\" :md \"1\"" "\"a\" :git \"u\"")
               ("\"a\" :git \"u\" :brnch1 \"b\"" "\"a\" :git \"u\"")
               ("\"a\" :git \"u\" :githb \"o/a\"" "\"a\" :git \"u\""))
        for message = (refusal (sectioned "(:overrides" (format nil "  (~A))" entry)))
        do (ok (equal (suggestion message) (format nil "(~A))" written)) message)))

(deftest refused-old-line-suggests-the-same-entry
  (loop for (nil old) in (append *library-entries* *dist-entries*)
        for dists = (find old *dist-entries* :key #'second :test #'equal)
        do (dolist (section (list nil (if dists "(:dists" "(:overrides")
                                 (if dists "(:dists" "(:dev-dependencies")))
             (let* ((body (if section
                              (list section (format nil "  ~A" old) ")")
                              (list old)))
                    (line (suggestion (refusal (apply #'sectioned body))))
                    (fixed (substitute (or line "") (if section (second body) old)
                                       body :test #'equal :count 1)))
               (ok (equal (read-content (apply #'sectioned fixed))
                          (read-content (lines old)))
                   (format nil "~A in ~A: ~A" old section line))))))

(deftest refused-missing-quote
  (let ((body '("(:overrides"
                "  (\"alexandria\")"
                "  (\"lsx\" :git \"https://github.com/f/lsx\")"
                "  (\"a\" :github \"o/a\" :tag \"v1\"))")))
    (loop for line in (rest body)
          for lineno from 3
          do (loop for pos = (position #\" line) then (position #\" line :start (1+ pos))
                   while pos
                   do (let* ((broken (substitute (remove #\" line :start pos :count 1) line
                                                 body :test #'equal))
                             (message (refusal (apply #'sectioned broken)))
                             ;; sectioned puts a comment and a blank line above the header
                             (place (format nil "line ~A" (+ lineno 2))))
                        (ok (and message
                                 (search place message)
                                 (search "A string is not closed. Write the missing `\"` on this line." message)
                                 (not (suggestion message)))
                            message))))))

(deftest refused-header
  (loop for (content line) in (list (list (lines "; c" "(:overrides)") "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer")
                                    (list (lines "; c" "(:qlot 2)") "(:qlot \"2.0\")")
                                    (list (lines "; c" "(:qlot \"1.0\")") "(:qlot \"2.0\")"))
        do (let ((message (refusal content)))
             (ok (and message (search "line 2" message)) message)
             (ok (and message (search "header" message)))
             (ok (equal (suggestion message) line))))
  ;; The header without its ')' holds the whole file: only its line changes.
  (let ((message (refusal (lines "(:qlot \"2.0\"" "(:overrides" "  (\"a\")" "  (\"b\")))"))))
    (ok (and message (search "line 1" message)) message)
    (ok (equal (suggestion message) "(:qlot \"2.0\")") message))
  (dolist (version '("3" "3.1" "2.1" "2.0.1"))
    (let ((message (refusal (lines (format nil "(:qlot ~S)" version) "(:new-section)"))))
      (ok (and message (search (format nil "of version ~A," version) message)) message)
      (ok (and message (search "Upgrade Qlot" message)) message)
      (ok (and message (search "line 1" message)))
      (ok (equal (suggestion message) "(:qlot \"2.0\")")))))

;; The header lines are written out here: they are what the user reads.
(defun apply-to-file (content message)
  "Return CONTENT, the text of a qlfile, changed as MESSAGE tells."
  (let* ((lines (butlast (uiop:split-string content :separator '(#\Newline))))
         (on (search "on lines " message))
         (first (parse-integer message
                               :start (if on
                                          (+ on (length "on lines "))
                                          (+ (search "line " message) (length "line ")))
                               :junk-allowed t))
         (last (if on
                   (parse-integer message :start (+ (search " to " message :start2 on) 4)
                                          :junk-allowed t)
                   first))
         (written (suggestion message))
         (new (cond
                ((search "at the end of the file" message)
                 (append lines (list written)))
                ((search "at the top of the file" message)
                 (cons written lines))
                ((search "as a new line above this one" message)
                 (append (subseq lines 0 (1- first)) (list written) (subseq lines (1- first))))
                ((search "Delete `)`" message)
                 (let* ((line (nth (1- first) lines))
                        (paren (position #\) line :from-end t)))
                   (append (subseq lines 0 (1- first))
                           ;; A line with nothing left is deleted.
                           (remove "" (list (remove #\) line :start paren :count 1))
                                   :test #'equal)
                           (nthcdr first lines))))
                (t
                 (append (subseq lines 0 (1- first)) (list written) (nthcdr last lines))))))
    (apply #'lines new)))

(deftest header-qlot-is-read
  (dolist (header '("(:qlot \"2.0\")"
                    "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer"))
    (ok (equal (read-content (lines header "(:overrides" "  (\"a\"))"))
               (read-content (lines "ql a")))
        header))
  (dolist (version '("2.1" "3.0"))
    (let ((message (refusal (lines (format nil "(:qlot ~S)" version)))))
      (ok (and message (search "Upgrade Qlot" message)) message))))

(defun run-qlot (directory argv)
  "Run `qlot ARGV...` in DIRECTORY without ending this process. Return the exit
status (NIL when it returns) and everything it printed."
  (let ((quit (fdefinition 'uiop:quit))
        (output (make-string-output-stream))
        status)
    (unwind-protect
         (progn
           (setf (fdefinition 'uiop:quit)
                 (lambda (&optional (code 0) finish-output)
                   (declare (ignore finish-output))
                   (throw 'quit code)))
           (uiop:with-current-directory (directory)
             (let ((*default-pathname-defaults* directory)
                   (*standard-output* output)
                   (*error-output* output))
               (setf status (catch 'quit
                              (apply #'qlot/cli:qlot-command argv)
                              nil)))))
      (setf (fdefinition 'uiop:quit) quit))
    (values status (get-output-stream-string output))))

(deftest qlot-version-header-is-refused
  (dolist (content (list (lines "(:qlot-version \"2.0\")")
                         (lines "(:qlot-version \"2.0\")" "(:overrides" "  (\"a\"))")))
    (let ((message (refusal content)))
      (ok (and message (search "line 1" message)) message)
      (ok (equal (suggestion message) "(:qlot \"2.0\")") message))
    ;; It also checks that the commands leave the file as it was.
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "qlfile" tmp)))
        (write-file file content)
        ;; 'qlot2 update' stops at a project which isn't set up, before it reads qlfile.
        (loop for argv in '(("migrate")
                            ("add" "--no-install" "new")
                            ("add" "--no-install" "a")
                            ("add" "--no-install" "--dev" "new")
                            ("add" "--no-install" "dist" "https://example.com/d.txt")
                            ("remove" "--no-install" "a")
                            ("remove" "--no-install" "not-there")
                            ("init" "--dist" "ultralisp"))
              do (multiple-value-bind (status output) (run-qlot tmp argv)
                   (ok (and status
                            (not (eql status 0))
                            (search "(:qlot \"2.0\")" output))
                       (format nil "~S: ~S ~A" argv status output)))
                 (ok (equalp (read-bytes file) (utf-8 content))))))))

(deftest header-suggestion-gives-a-readable-file
  (let ((comment "; this file needs Qlot 2.0 or newer")
        (full "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer")
        (a '("(:overrides" "  (\"a\"))")))
    (loop for (before after)
            in (list (list (cons "(:qlot-version \"2.0\")" a)
                           (cons "(:qlot \"2.0\")" a))
                     (list (cons (format nil "(:qlot-version \"2.0\") ~A" comment) a)
                           (cons full a))
                     (list '("(:qlot-version \"2.0\") (:overrides" "  (\"a\"))")
                           '("(:qlot \"2.0\") (:overrides" "  (\"a\"))"))
                     (list '("(:qlot-version \"2.0\") (:overrides (\"a\")) ; c")
                           '("(:qlot \"2.0\") (:overrides (\"a\")) ; c"))
                     (list '("(:qlot \"1.0\") (:overrides (\"a\"))")
                           '("(:qlot \"2.0\") (:overrides (\"a\"))"))
                     (list '("(:qlot-version" " \"2.0\") (:overrides (\"a\"))")
                           '("(:qlot \"2.0\") (:overrides (\"a\"))"))
                     ;; The header misses its ')', and a section starts on its line.
                     (list '("(:qlot \"2.0\" (:overrides (\"a\")))")
                           '("(:qlot \"2.0\") (:overrides (\"a\"))"))
                     (list '("(:qlot-version \"2.0\" (:overrides" "  (\"a\")))")
                           '("(:qlot \"2.0\") (:overrides" "  (\"a\"))"))
                     (list '("(:qlot \"2.0\" (:overrides" "  (\"a\"))")
                           '("(:qlot \"2.0\") (:overrides" "  (\"a\"))"))
                     (list '("(:qlot \"2.0\")" "(:qlot \"2.0\" (:overrides (\"a\")))")
                           '("(:qlot \"2.0\")" "(:overrides (\"a\"))"))
                     (list '("(:qlot \"2.0\")" "(:qlot \"2.0\" :dev-dependencies (\"a\"))")
                           '("(:qlot \"2.0\")" "(:dev-dependencies (\"a\"))"))
                     (list '("(:qlot \"2.0\" :overrides (\"a\"))")
                           '("(:qlot \"2.0\") (:overrides (\"a\"))"))
                     (list '("(:qlot \"2.0\")" "(:overrides (\"a\" (\"b\")))")
                           '("(:qlot \"2.0\")" "(:overrides (\"a\") (\"b\"))"))
                     (list '("(:qlot \"2.0\") :overrides (\"a\"))")
                           '("(:qlot \"2.0\") (:overrides (\"a\"))"))
                     (list '("(:qlot \"2.0\")" "(:overrides" " local x ../x)"
                             "(:dev-dependencies" " local y ../y))")
                           '("(:qlot \"2.0\")" "(:overrides" "(\"x\" :path \"../x\"))"
                             "(:dev-dependencies" "(\"y\" :path \"../y)\"))"))
                     (list a (cons full a))
                     (list '("#| about" "|# (:overrides (\"a\"))")
                           (list full "#| about" "|# (:overrides (\"a\"))")))
          do (let ((content (apply #'lines before)))
               (loop repeat 4
                     for message = (refusal content)
                     while message
                     do (setf content (apply-to-file content message)))
               (ok (equal content (apply #'lines after))
                   (format nil "~S: ~S" before content))
               (ok (null (refusal content)) content)))))

;; Set by the code of a '#.' form, if it ever runs.
(defvar *evaluated* nil)

(deftest read-eval-is-off
  ;; The symbols are qualified: a qlfile is read in a package which uses no other.
  (let ((code "#.(cl:setf qlot-tests/qlfile-form::*evaluated* cl:t)")
        (header "(:qlot \"2.0\")"))
    (dolist (content (list (lines (format nil "(:qlot ~A)" code))
                           (lines header (format nil "(~A)" code))
                           (lines header (format nil "(:overrides (~A))" code))
                           (lines header (format nil "(:overrides (\"a\" :ql ~A))" code))
                           (lines header (format nil "(:dists (:asdf ~A))" code))
                           ;; A list which isn't closed is read again, to tell how to close it
                           (lines header (format nil "(:overrides (~A" code))))
      (let ((*evaluated* nil))
        (ok (refusal content) content)
        (ng *evaluated* content)))))

(defun add-to (content &rest definitions)
  "Run `qlot2 add` for each of DEFINITIONS on a qlfile of CONTENT. Return the new bytes of it and its sources."
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp)))
      (write-file file content)
      (uiop:with-current-directory (tmp)
        (let ((*default-pathname-defaults* tmp))
          (dolist (definition definitions)
            (qlot/cli::qlot-command-add (cons "--no-install" (uiop:split-string definition))))))
      (values (read-bytes file)
              (mapcar #'describe-source (parse-qlfile file))))))

(defun utf-8 (content)
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "expected" tmp)))
      (write-file file content)
      (read-bytes file))))

;; What `qlot2 add` takes, and the old line of the same meaning.
(defparameter *definitions*
  '(("new" "ql new")
    ("new --upstream" "ql new :upstream")
    ("owner/new" "github owner/new")
    ("github owner/new --ref abc" "github owner/new :ref abc")
    ("github new owner/repo --branch dev" "github new owner/repo :branch dev")
    ("github new owner/repo --tag v1" "github new owner/repo :tag v1")
    ("git new https://example.com/new" "git new https://example.com/new")
    ("git new https://example.com/new --ref abc" "git new https://example.com/new :ref abc")
    ("git new https://example.com/new --tag v1" "git new https://example.com/new :tag v1")
    ("git new https://example.com/new --branch b" "git new https://example.com/new :branch b")
    ("http new https://example.com/n.tar.gz" "http new https://example.com/n.tar.gz")
    ("http new https://example.com/n.tar.gz 0123" "http new https://example.com/n.tar.gz 0123")
    ("local new ../new/" "local new ../new/")
    ("ql new 2020-01-01" "ql new 2020-01-01")
    ("ql new --latest" "ql new :latest")
    ("ultralisp new" "ultralisp new")
    ("ultralisp new 20200101" "ultralisp new 20200101")
    ("ql-dist shirakumo new" "ql-dist shirakumo new")
    ("ql-dist shirakumo new 2020" "ql-dist shirakumo new 2020")))

(deftest add-library
  (let* ((content (sectioned "(:overrides" "  ;; about a" "  (\"a\") ; keep" ")"
                             "#| the end |#"))
         (kept (read-content content)))
    (loop for (definition old) in *definitions*
          do (dolist (variant (list #'identity #'crlf #'with-bom
                                    (lambda (c) (with-bom (crlf c)))))
               (multiple-value-bind (bytes sources)
                   (add-to (funcall variant content) definition)
                 (ok (equal sources (append kept (read-content old))) definition)
                 ;; One new line, after the last entry's
                 (let* ((text (map 'string #'code-char bytes))
                        (before (map 'string #'code-char (utf-8 (funcall variant content))))
                        (start (mismatch text before))
                        (added (- (length text) (length before))))
                   (ok (and start
                            (< 0 added)
                            (string= (subseq text (+ start added)) (subseq before start))
                            (= 1 (count #\Newline text :start start :end (+ start added)))
                            (eql (not (find #\Return before))
                                 (not (find #\Return text :start start :end (+ start added)))))
                       definition)))))))

(deftest add-places-the-entry
  (flet ((check (before definition after)
           (dolist (variant (list #'identity #'crlf (lambda (c) (with-bom (crlf c)))))
             (ok (equalp (add-to (funcall variant before) definition)
                         (utf-8 (funcall variant after)))
                 (format nil "~S" before)))))
    (check (sectioned "(:overrides" "  (\"a\"))") "new"
           (sectioned "(:overrides" "  (\"a\")" "  (\"new\"))"))
    (check (sectioned "(:overrides)") "new"
           (sectioned "(:overrides" "  (\"new\"))"))
    (check (sectioned "(:overrides ; mine" "    ;; none yet" "    )") "new"
           (sectioned "(:overrides ; mine" "  (\"new\")" "    ;; none yet" "    )"))
    (check (sectioned "(:overrides" "    (\"a\") #| one" "    two |#" "    )") "new"
           (sectioned "(:overrides" "    (\"a\") #| one" "    two |#" "    (\"new\")" "    )"))
    ;; A missing section is appended
    (check (sectioned) "new"
           (sectioned "(:overrides" "  (\"new\"))"))
    (check (sectioned "(:dev-dependencies" "  (\"a\"))") "new"
           (sectioned "(:dev-dependencies" "  (\"a\"))" "(:overrides" "  (\"new\"))")))
  ;; No line end at the end of the file
  (ok (equalp (add-to "(:qlot \"2.0\") ; é" "new")
              (utf-8 (lines "(:qlot \"2.0\") ; é" "(:overrides" "  (\"new\"))")))))

(deftest add-replaces-the-entry
  (flet ((check (before definitions after)
           (dolist (variant (list #'identity (lambda (c) (with-bom (crlf c)))))
             (ok (equalp (apply #'add-to (funcall variant before) definitions)
                         (utf-8 (funcall variant after)))
                 (format nil "~S ~S" before definitions)))))
    (dolist (section '("(:overrides" "(:dev-dependencies"))
      (check (sectioned section "  (\"a\")" "  (\"new\" :ql \"1\") ; pinned" "  (\"b\"))")
             '("owner/new")
             (sectioned section "  (\"a\")" "  (\"new\" :github \"owner/new\") ; pinned" "  (\"b\"))")))
    ;; Twice
    (check (sectioned "(:dev-dependencies" "  (\"new\"))")
           '("ql new 1" "ql new 2")
           (sectioned "(:dev-dependencies" "  (\"new\" :ql \"2\"))"))
    (check (sectioned) '("new" "new")
           (sectioned "(:overrides" "  (\"new\"))"))
    ;; Comments inside the entry are kept, above it
    (check (sectioned "(:overrides" "  (\"new\" ; why ) \"" "   :ql #| old |# \"1;\"))")
           '("new")
           (sectioned "(:overrides" "  ; why ) \"" "  #| old |#" "  (\"new\"))")))
  (let ((content (sectioned "(:overrides" "  (\"new\")" "  (\"a\")" "  (\"new\" :ql-dist \"d\"))")))
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "qlfile" tmp)))
        (write-file file content)
        (dolist (argv '(("add" "--no-install" "new") ("remove" "--no-install" "new")))
          (multiple-value-bind (status output) (run-qlot tmp argv)
            (ok (and status (not (zerop status))))
            (ok (search "line 5" output))
            (ok (search "line 7" output)))
          (ok (equalp (read-bytes file) (utf-8 content))))))))

(deftest add-refuses
  (dolist (case '(("(\"other\" :github \"owner/new\")" "owner/new")
                  ("(\"a\")" "github a b/c --svn x")
                  ("(\"a\")" "git a")))
    (destructuring-bind (entry definition) case
      (with-tmp-directory (tmp)
        (let ((file (merge-pathnames "qlfile" tmp)))
          (write-file file (sectioned "(:overrides" (format nil "  ~A)" entry)))
          (let ((before (read-bytes file)))
            (uiop:with-current-directory (tmp)
              (let ((*default-pathname-defaults* tmp))
                (ok (signals (qlot/cli::qlot-command-add
                              (cons "--no-install" (uiop:split-string definition)))
                             'qlot-error)
                    definition)))
            (ok (equalp (read-bytes file) before))))))))

(defmacro with-distinfo (&body body)
  "Run BODY with every fetch answering with a distinfo of the name in the URL's file name."
  `(let ((original (fdefinition 'qlot/http:fetch)))
     (unwind-protect
          (progn
            (setf (fdefinition 'qlot/http:fetch)
                  (lambda (url file &rest args)
                    (declare (ignore args))
                    (write-file file (format nil "name: ~A~%"
                                             (if (search "quicklisp" url)
                                                 "quicklisp"
                                                 (pathname-name (subseq url (1+ (position #\/ url :from-end t)))))))))
            ,@body)
       (setf (fdefinition 'qlot/http:fetch) original))))

(defun quicklisp-count (sources)
  (count "quicklisp" sources :test #'equal :key #'second))

;; What `qlot2 add` takes into :dists, and the old line of the same meaning.
(defparameter *dist-definitions*
  '(("dist https://example.com/d.txt" "dist https://example.com/d.txt")
    ("dist http://example.com/d.txt 1" "dist http://example.com/d.txt 1")
    ("dist d https://example.com/d.txt" "dist d https://example.com/d.txt")
    ("dist d https://example.com/d.txt 1" "dist d https://example.com/d.txt 1")
    ("asdf 3.3.5" "asdf 3.3.5")
    ("ql :all" "ql :all")
    ("ql --all --latest" "ql :all :latest")
    ("ql :all 2020-01-01" "ql :all 2020-01-01")))

(deftest add-dist
  (with-distinfo
    (loop for (definition old) in *dist-definitions*
          do (dolist (variant (list #'identity (lambda (c) (with-bom (crlf c)))))
               (dolist (body '(() ("(:dists)") ("(:overrides" "  (\"a\"))")))
                 (let ((sources (nth-value 1 (add-to (funcall variant (apply #'sectioned body))
                                                     definition))))
                   (ok (equal (remove "a" sources :test #'equal :key #'second)
                              (read-content old))
                       definition)))))))

(deftest add-dist-replaces
  (with-distinfo
    (flet ((check (before definitions after)
             (dolist (variant (list #'identity (lambda (c) (with-bom (crlf c)))))
               (ok (equalp (apply #'add-to (funcall variant before) definitions)
                           (utf-8 (funcall variant after)))
                   (format nil "~S ~S" before definitions)))))
      (check (sectioned "(:dists" "  (:quicklisp \"2019-01-01\") ; pinned" "  (:asdf \"3.3.1\"))")
             '("ql :all 2020-01-01" "asdf 3.3.5")
             (sectioned "(:dists" "  (:quicklisp \"2020-01-01\") ; pinned" "  (:asdf \"3.3.5\"))"))
      ;; Twice
      (check (sectioned) '("ql :all" "ql :all")
             (sectioned "(:dists" "  (:quicklisp :latest))"))
      ;; Quicklisp written as a dist
      (dolist (entry '("(:dist \"quicklisp\" \"https://example.com/mirror.txt\")"
                       "(:dist \"https://beta.quicklisp.org/dist/quicklisp.txt\")"
                       "(:dist \"https://beta.quicklisp.org/dist/quicklisp/2019-01-01/distinfo.txt\")"))
        (check (sectioned "(:dists" (format nil "  ~A)" entry))
               '("ql :all 2020-01-01")
               (sectioned "(:dists" "  (:quicklisp \"2020-01-01\"))")))
      (check (sectioned "(:dists" "  (:quicklisp))")
             '("dist http://beta.quicklisp.org/dist/quicklisp.txt")
             (sectioned "(:dists" "  (:dist \"https://beta.quicklisp.org/dist/quicklisp.txt\"))"))
      ;; The same name or the same URL
      (check (sectioned "(:dists" "  (:dist \"d\" \"https://example.com/d.txt\"))")
             '("dist https://example.org/d.txt 2")
             (sectioned "(:dists" "  (:dist \"https://example.org/d.txt\" \"2\"))"))
      (check (sectioned "(:dists" "  (:dist \"https://example.com/d.txt\"))")
             '("dist e https://example.com/d.txt")
             (sectioned "(:dists" "  (:dist \"e\" \"https://example.com/d.txt\"))"))
      ;; A library of a dist's name is another thing, but asdf is one
      (check (sectioned "(:overrides" "  (\"d\"))")
             '("dist d https://example.com/d.txt")
             (sectioned "(:overrides" "  (\"d\"))" "(:dists" "  (:dist \"d\" \"https://example.com/d.txt\"))"))
      (check (sectioned "(:overrides" "  (\"asdf\" :github \"o/asdf\")" ")")
             '("asdf 3.3.5")
             (sectioned "(:overrides" ")" "(:dists" "  (:asdf \"3.3.5\"))"))
      (check (sectioned "(:dists" "  (:asdf \"3.3.5\")" ")")
             '("github asdf o/asdf")
             (sectioned "(:dists" ")" "(:overrides" "  (\"asdf\" :github \"o/asdf\"))")))))

(deftest add-dev
  (let ((dev (sectioned "(:dev-dependencies" "  (\"new\"))")))
    (dolist (definition '("--dev new" "new --dev" "--dev -- ql new" "--dev new --dev"))
      (ok (equalp (add-to (sectioned) definition) (utf-8 dev)) definition))
    (ok (equalp (add-to (sectioned) "owner/new --dev --branch b")
                (utf-8 (sectioned "(:dev-dependencies" "  (\"new\" :github \"owner/new\" :branch \"b\"))"))))
    ;; Moved from :overrides
    (dolist (definition '("--dev new" "new --dev"))
      (ok (equalp (add-to (sectioned "(:overrides" "  (\"new\" :ql \"1\")" "  (\"a\"))"
                                     "(:dev-dependencies" "  (\"b\"))")
                          definition)
                  (utf-8 (sectioned "(:overrides" "  (\"a\"))"
                                    "(:dev-dependencies" "  (\"b\")" "  (\"new\"))")))
          definition))
    ;; Already there, and then added again without --dev
    (ok (equalp (add-to dev "new --dev" "ql new 2")
                (utf-8 (sectioned "(:dev-dependencies" "  (\"new\" :ql \"2\"))")))))
  ;; Refused: a dist, and a qlfile without sections
  (dolist (case (list (list (sectioned) "--dev asdf 3.3.5")
                      (list (sectioned) "ql :all --dev")
                      (list (lines "ql a") "new --dev")))
    (destructuring-bind (content definition) case
      (with-tmp-directory (tmp)
        (let ((file (merge-pathnames "qlfile" tmp)))
          (write-file file content)
          (let ((before (read-bytes file)))
            (uiop:with-current-directory (tmp)
              (let ((*default-pathname-defaults* tmp))
                (ok (signals (qlot/cli::qlot-command-add
                              (cons "--no-install" (uiop:split-string definition)))
                             'qlot-error)
                    definition)))
            (ok (equalp (read-bytes file) before))))))))

(defun remove-from (content &rest names)
  "Run `qlot2 remove` for NAMES on a qlfile of CONTENT.
Return the new bytes of it and whether the command failed."
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp))
          (failed nil))
      (write-file file content)
      (uiop:with-current-directory (tmp)
        (let ((*default-pathname-defaults* tmp))
          (handler-case
              (qlot/cli::qlot-command-remove (cons "--no-install" names))
            (qlot-error () (setf failed t)))))
      (values (read-bytes file) failed))))

(defun check-removed (before names after)
  (dolist (variant (list #'identity #'crlf #'with-bom (lambda (c) (with-bom (crlf c)))))
    (multiple-value-bind (bytes failed)
        (apply #'remove-from (funcall variant before) names)
      (ok (not failed))
      (ok (equalp bytes (utf-8 (funcall variant after)))
          (format nil "~S ~S: ~S" before names (map 'string #'code-char bytes)))
      (ok (null (refusal (funcall variant after))) "reads back"))))

(deftest remove-entries
  (dolist (section '("(:overrides" "(:dev-dependencies"))
    ;; The entry's own lines go, with their comments. A comment line above stays.
    (check-removed (sectioned section "  ;; above a" "  (\"a\" ; why" "   :ql \"1\") ; pinned"
                              "  (\"b\") ; keep" "  #| c |# (\"c\") #| one" "  two |#" "  (\"d\"))")
                   '("a" "c")
                   (sectioned section "  ;; above a" "  (\"b\") ; keep" "  (\"d\"))")))
  ;; The last entry of a section, and the only one
  (check-removed (sectioned "(:overrides" "  (\"a\") ; keep" "  (\"b\")) ; about b" "#| end |#")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\")) ; keep" "#| end |#"))
  (check-removed (sectioned "(:overrides (\"a\")) ; about a" "(:dists (:quicklisp))")
                 '("a")
                 (sectioned " ; about a" "(:dists (:quicklisp))"))
  (check-removed (sectioned "(:overrides (\"a\") ; about a" ")")
                 '("a")
                 (sectioned "(:overrides ; about a" ")"))
  (let ((shared (sectioned "(:overrides" "  (\"a\") (\"b\") (\"c\") ; all" ")")))
    (check-removed shared '("a") (sectioned "(:overrides" "  (\"b\") (\"c\") ; all" ")"))
    (check-removed shared '("b") (sectioned "(:overrides" "  (\"a\") (\"c\") ; all" ")"))
    (check-removed shared '("c") (sectioned "(:overrides" "  (\"a\") (\"b\") ; all" ")"))
    (check-removed shared '("c" "a" "b") (sectioned "(:overrides" "   ; all" ")")))
  (check-removed (sectioned "(:overrides (\"a\") (\"b\")) (:dists (:quicklisp)) ; end")
                 '("b")
                 (sectioned "(:overrides (\"a\")) (:dists (:quicklisp)) ; end"))
  ;; A comment ending on the entry's line stays
  (check-removed (sectioned "(:overrides" "#| above" "|# (\"a\")" "  (\"b\"))")
                 '("a")
                 (sectioned "(:overrides" "#| above" "|#" "  (\"b\"))"))
  ;; A block comment is not glued to the section's name
  (check-removed (sectioned "(:overrides (\"a\") #| b |# (\"b\"))")
                 '("a")
                 (sectioned "(:overrides #| b |# (\"b\"))"))
  (check-removed (sectioned "(:overrides(\"a\")#| b |# (\"b\"))")
                 '("a")
                 (sectioned "(:overrides #| b |# (\"b\"))"))
  ;; A name given twice
  (check-removed (sectioned "(:overrides" "  (\"a\")" "  (\"b\"))")
                 '("a" "a")
                 (sectioned "(:overrides" "  (\"b\"))")))

(deftest remove-entry-with-neighboring-block-comment
  (check-removed (sectioned "(:overrides" "  #| keep |# (\"a\"))")
                 '("a")
                 (sectioned "(:overrides" "  #| keep |#)"))
  (check-removed (sectioned "(:overrides" "  (\"a\")" "  #| keep |# (\"b\"))")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\"))" "  #| keep |#"))
  (check-removed (sectioned "(:overrides" "  (\"a\") ; first" "  (\"b\")) #| keep |#")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\")) ; first" "  #| keep |#"))
  (check-removed (sectioned "(:overrides" "  (\"a\") ; first" "  (\"b\") #| keep |#)")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\") ; first" "   #| keep |#)"))
  (dolist (line '("  #| keep |# (\"b\")" "  (\"b\") #| keep |#"))
    (check-removed (sectioned "(:overrides" "  (\"a\")" line ")")
                   '("b")
                   (sectioned "(:overrides" "  (\"a\")" "  #| keep |#" ")"))))

(deftest remove-dists
  (with-distinfo
    (let ((content (sectioned "(:overrides" "  (\"a\"))"
                              "(:dists" "  (:quicklisp) ; q"
                              "  (:dist \"d\" \"https://example.com/x.txt\")"
                              "  (:dist \"https://example.com/e.txt\")"
                              "  (:asdf \"3.3.5\")" "  )")))
      (check-removed content '("quicklisp" "d" "e" "asdf")
                     (sectioned "(:overrides" "  (\"a\"))" "(:dists" "   ; q" "  )"))
      (check-removed content '("e" "a")
                     (sectioned "(:dists" "  (:quicklisp) ; q"
                                "  (:dist \"d\" \"https://example.com/x.txt\")"
                                "  (:asdf \"3.3.5\")" "  )")))))

(deftest remove-unknown
  (let ((content (with-bom (crlf (sectioned "(:overrides" "  (\"a\"))")))))
    (dolist (names '(("nothing") ("a" "nothing") ("A")))
      (multiple-value-bind (bytes failed)
          (apply #'remove-from content names)
        (ok failed names)
        (ok (equalp bytes (utf-8 content)) names)))))

(deftest add-then-remove
  (flet ((check (content expected)
           (dolist (variant (list #'identity #'crlf #'with-bom (lambda (c) (with-bom (crlf c)))))
             (let* ((before (funcall variant content))
                    (added (map 'string #'code-char (add-to before "alexandria"))))
               (when (char= (char added 0) (code-char #xEF))
                 (setf added (format nil "~C~A" (code-char #xFEFF) (subseq added 3))))
               (ok (equalp (remove-from added "alexandria") (utf-8 (funcall variant expected)))
                   (format nil "~S" before))))))
    (dolist (content (list (sectioned "(:dists (:quicklisp))")
                           (sectioned "(:overrides" "  (\"a\"))")
                           (sectioned "(:overrides" "  (\"a\") )")
                           (sectioned "(:overrides" "  (\"a\")) ; end")
                           (sectioned "(:overrides" "  (\"a\") #| one" "    two |#)")
                           (sectioned "(:overrides" "  (\"a\") ; keep" "  )")
                           (sectioned "(:overrides (\"a\")) (:dists (:quicklisp))")
                           (sectioned "(:overrides(\"a\"))")))
      (check content content))
    (check (sectioned "(:overrides)") (sectioned))
    (check (sectioned "(:overrides) ; none") (sectioned " ; none"))))

(deftest remove-last-entry-after-comment
  (check-removed (sectioned "(:overrides" "  (\"a\") ; keep" "  (\"b\"))")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\")) ; keep"))
  (check-removed (sectioned "(:overrides" "  (\"a\")" "  ;; about b" "  (\"b\"))")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\"))" "  ;; about b"))
  (check-removed (sectioned "(:overrides" "  (\"a\") #| c |# ; d" "  #| e |#" "  (\"b\"))")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\") #| c |#) ; d" "  #| e |#"))
  (check-removed (sectioned "(:overrides ; mine" "  (\"a\"))")
                 '("a")
                 (sectioned "(:overrides ; mine" "  )"))
  ;; Several of the last ones
  (check-removed (sectioned "(:overrides" "  (\"a\") ; keep" "  (\"b\")" "  (\"c\"))")
                 '("b" "c")
                 (sectioned "(:overrides" "  (\"a\")) ; keep"))
  ;; A section which follows on the line of the removed entry stays
  (check-removed (sectioned "(:overrides" "  (\"a\") ; keep" "  (\"b\")) (:dists (:quicklisp))")
                 '("b")
                 (sectioned "(:overrides" "  (\"a\")) ; keep" "  (:dists (:quicklisp))")))

(defun migrate (content &key lock)
  "Run `qlot2 migrate` on a qlfile of CONTENT, or on none if it's NIL, with a qlfile.lock of LOCK.
Return the new text of qlfile, whether the command failed, the warnings and the bytes of qlfile.lock."
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp))
          (lock-file (merge-pathnames "qlfile.lock" tmp))
          (failed nil)
          (warnings '()))
      (when content
        (write-file file content))
      (when lock
        (write-file lock-file lock))
      (uiop:with-current-directory (tmp)
        (let ((*default-pathname-defaults* tmp))
          (handler-case
              (handler-bind ((qlot-warning (lambda (w)
                                             (push (princ-to-string w) warnings)
                                             (invoke-restart (find-restart 'continue w)))))
                (qlot/cli::qlot-command-migrate '()))
            (qlot-error () (setf failed t)))))
      (values (and (uiop:file-exists-p file)
                   (map 'string #'code-char (read-bytes file)))
              failed
              (nreverse warnings)
              (and (uiop:file-exists-p lock-file)
                   (read-bytes lock-file))))))

(defparameter *old-qlfile*
  (lines "# head comment"
         "; second"
         ""
         "ql :all 2020-01-01 # pinned"
         "dist https://example.com/d.txt ; url only"
         "dist named https://example.com/n.txt 3"
         "asdf 3.3.5"
         "  ;; indented"
         "ql alexandria"
         "ql log4cl 2014-03-17"
         "ql mito :upstream"
         "github fukamachi/dexador"
         "github a o/a :ref abc"
         "github b o/b :tag v1"
         "github c o/c :branch dev"
         "git lsx https://example.com/lsx"
         "git m https://example.com/m :ref abc"
         "git n https://example.com/n :tag v1"
         "git o https://example.com/o :branch b"
         "local x ../x/"
         "http h https://example.com/h.tar.gz"
         "http i https://example.com/i.tar.gz 0123"
         "ultralisp u"
         "ultralisp v 20200101"
         "ql-dist named q"
         "ql-dist named r 2020"
         "# the end"))

(defun read-for-install (qlfile-content &key lock)
  "Return the sources install reads, and the text of a qlfile.lock that pins each of them when LOCK is nil."
  (with-tmp-directory (tmp)
    (let ((file (merge-pathnames "qlfile" tmp))
          (lock-file (merge-pathnames "qlfile.lock" tmp)))
      (write-file file qlfile-content)
      (when lock
        (write-file lock-file lock))
      (let ((sources (read-qlfile-for-install file :silent t)))
        (unless lock
          (loop for source in sources
                for i from 0
                unless (typep source 'qlot/source:source-local)
                do (when (typep source 'source-ql-upstream)
                     (setf (source-git-remote-url source) "https://example.com/up"))
                   (setf (source-version source)
                         (format nil "~Av~D" (source-version-prefix source) i)))
          ;; The class names must be written with their packages.
          (let ((*package* (find-package '#:cl-user)))
            (dump-qlfile-lock lock-file sources)))
        (values sources (uiop:read-file-string lock-file))))))

(defun pins (sources)
  (sort (loop for source in sources
              collect (format nil "~S"
                              (list (type-of source)
                                    (source-identifier source)
                                    (and (slot-boundp source 'qlot/source/base::version)
                                         (source-version source)))))
        #'string<))

(deftest migrate-sources-and-lock
  (with-distinfo
    (dolist (variant (list #'identity #'crlf))
      (let ((old (funcall variant *old-qlfile*)))
        (multiple-value-bind (new failed warnings) (migrate old)
          (ok (not failed))
          (ok (null warnings))
          (ok (equal (sort (mapcar #'prin1-to-string (read-content new)) #'string<)
                     (sort (mapcar #'prin1-to-string (read-content old)) #'string<)))
          (ok (= 1 (quicklisp-count (read-content new))))
          (dolist (comment '(";; head comment" ";; second" ";; pinned" ";; url only"
                             ";; indented" ";; the end"))
            (ok (search comment new) comment))
          (ok (not (find #\# new)))
          (ok (eql (not (find #\Return old)) (not (find #\Return new))))
          (multiple-value-bind (old-sources lock) (read-for-install old)
            (ok (equal (pins (read-for-install new :lock lock))
                       (pins old-sources)))))))))

(deftest migrate-quicklisp
  (with-distinfo
    (flet ((check (old &rest expected)
             (multiple-value-bind (new failed) (migrate old)
               (ok (not failed) old)
               (ok (equal new (apply #'lines expected)) old)))
           (header () "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer"))
      (check "" (header) "(:dists" "  (:quicklisp :latest))")
      (check (lines "# only" "" ";; comments ##")
             ";; only" ";; comments ##" (header) "(:dists" "  (:quicklisp :latest))")
      (check (lines "# file" "" "# web" "ql a")
             ";; file" (header) "(:overrides" "  ;; web" "  (\"a\"))"
             "(:dists" "  (:quicklisp :latest))")
      (check (lines "dist http://beta.quicklisp.org/dist/quicklisp.txt 2019-01-01")
             (header) "(:dists" "  (:quicklisp \"2019-01-01\"))")
      (check (lines "dist quicklisp https://beta.quicklisp.org/dist/quicklisp.txt # q")
             (header) "(:dists" "  (:quicklisp :latest) ;; q" "  )")
      (check (lines "asdf 3.3.5" "ql :all 2020-01-01" "# after")
             (header) "(:dists" "  (:asdf \"3.3.5\")" "  (:quicklisp \"2020-01-01\"))" ";; after"))))

(deftest migrate-warns-about-priority
  (with-distinfo
    (multiple-value-bind (new failed warnings)
        (migrate (lines "github a o/a" "local l ../l/" "asdf 3.3.5" "dist https://example.com/d.txt"
                        "ql b"))
      (declare (ignore new))
      (ok (not failed))
      (ok (= 1 (length warnings)))
      (ok (search "dist https://example.com/d.txt" (first warnings)))
      (ok (search "github a o/a" (first warnings)))
      (ok (not (search "local l" (first warnings)))))
    (multiple-value-bind (new failed warnings)
        (migrate (lines "ql a" "dist https://example.com/d.txt" "ql :all"))
      (declare (ignore new))
      (ok (not failed))
      ;; The dist and Quicklisp below a, and Quicklisp below the dist
      (ok (= 3 (length warnings))))))

(deftest migrate-sectioned-legacy-encoding
  (dolist (content (list (sectioned (format nil ";; caf~C" (code-char 233)))
                         (format nil ";; caf~C~%~A" (code-char 233)
                                 (sectioned "(:dists (:quicklisp))"))))
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "qlfile" tmp)))
        (with-open-file (out file :direction :output :external-format :iso-8859-1)
          (write-string content out))
        (let ((before (read-bytes file)))
          (ok (signals (run-in tmp #'qlot/cli::qlot-command-migrate)
                       'qlot/errors:qlot-simple-error))
          (ok (equalp before (read-bytes file))))))))

(deftest migrate-fails
  (with-distinfo
    (let ((lock (lines "(\"a\" . (:class qlot/source/ql:source-ql))")))
      (loop for content in (list nil
                                 (sectioned "(:overrides" "  (\"a\"))")
                                 (lines "ql a" "svn b c")
                                 (lines "ql a" "git b")
                                 (lines "ql a" "github a o/a")
                                 (lines "dist file:///tmp/d.txt")
                                 ;; A dist which only its distinfo names quicklisp
                                 (lines "dist https://example.com/quicklisp.txt")
                                 ;; Sections would fetch it over https
                                 (lines "ql :all :latest :distribution http://example.com/q.txt")
                                 ;; Quicklisp twice
                                 (lines "ql :all" "dist quicklisp https://example.com/q.txt")
                                 (lines "dist quicklisp https://example.com/q.txt"
                                        "dist quicklisp https://example.com/r.txt")
                                 (lines "dist myql https://beta.quicklisp.org/dist/quicklisp.txt"
                                        "ql :all 2020-01-01 :distribution https://example.com/q.txt"))
            do (multiple-value-bind (new failed warnings lock-bytes)
                   (migrate content :lock lock)
                 (declare (ignore warnings))
                 (ok failed content)
                 (ok (equal new (and content (map 'string #'code-char (utf-8 content)))) content)
                 (ok (equalp lock-bytes (utf-8 lock)) content)))
      ;; A successful one leaves the lock too
      (ok (equalp (nth-value 3 (migrate (lines "ql a") :lock lock))
                  (utf-8 lock))))))

(deftest undeclared-ql-dist
  (loop for (content shown hidden)
          in (list (list (sectioned "(:overrides" "  (\"q\" :ql-dist \"shirakumo\"))")
                         "(:dist \"shirakumo\" \"URL\")" "dist shirakumo <url>")
                   (list (sectioned "(:dev-dependencies" "  (\"q\" :ql-dist \"shirakumo\"))")
                         "(:dist \"shirakumo\" \"URL\")" "dist shirakumo <url>")
                   (list (lines "ql-dist shirakumo q")
                         "dist shirakumo <url>" "(:dist"))
        do (dolist (read (list (lambda (file) (read-qlfile-for-install file :silent t))
                               #'qlot/parser:read-qlfile-for-outdated))
             (with-tmp-directory (tmp)
               (let ((file (merge-pathnames "qlfile" tmp)))
                 (write-file file content)
                 (let ((message (handler-case (progn (funcall read file) nil)
                                  (qlot-error (e) (princ-to-string e)))))
                   (ok (and message (search shown message)) message)
                   (ng (and message (search hidden message)) message)
                   (when (search "(:dist" shown)
                     (ok (and message (search ":dists" message)) message))))))))

;; What `qlot2 install` does with qlfile and qlfile.lock, without installing.
(defun lock-after (dir content)
  "Put CONTENT into the qlfile of DIR, write its qlfile.lock as install does and return the lock's text."
  (let ((file (merge-pathnames "qlfile" dir)))
    (write-file file content)
    (let ((sources (read-qlfile-for-install file :silent t)))
      (dolist (source sources)
        ;; Writing the lock would otherwise ask Quickdocs for the URL.
        (when (typep source 'source-ql-upstream)
          (setf (source-git-remote-url source) "https://example.com/up"))
        (unless (or (typep source 'qlot/source:source-local)
                    (slot-boundp source 'qlot/source/base::version))
          (setf (source-version source)
                (format nil "~Av1" (source-version-prefix source)))))
      (let ((*package* (find-package '#:cl-user)))
        (write-qlfile-lock file sources)))
    (uiop:read-file-string (merge-pathnames "qlfile.lock" dir))))

(defun locked-names (lock)
  (with-input-from-string (in lock)
    (uiop:with-safe-io-syntax ()
      (mapcar #'first (uiop:slurp-stream-forms in)))))

(deftest lock-kept-over-migrate
  (with-distinfo
    (dolist (content (list (lines "ql alexandria" "asdf 3.3.5")
                           (lines "ql alexandria" "github a o/a" "dist https://example.com/d.txt"
                                  "local x ../x/")
                           (lines "ql alexandria" "ql :all 2020-01-01" "ql log4cl")
                           *old-qlfile*))
      (with-tmp-directory (tmp)
        (let ((before (lock-after tmp content))
              (new (migrate content)))
          (ok (equal (lock-after tmp new) before) content)
          (ok (equal (lock-after tmp new) before) "again"))))))

(deftest migrate-other-quicklisp
  (with-distinfo
    (loop for (line entry) in '(("dist quicklisp https://example.com/q.txt"
                                 "(:dist \"quicklisp\" \"https://example.com/q.txt\")")
                                ("dist quicklisp http://example.com/q.txt 2019-01-01"
                                 "(:dist \"quicklisp\" \"https://example.com/q.txt\" \"2019-01-01\")")
                                ("ql :all :latest :distribution https://example.com/q.txt"
                                 "(:dist \"quicklisp\" \"https://example.com/q.txt\")")
                                ("ql :all 2020-01-01 :distribution https://example.com/q.txt"
                                 "(:dist \"quicklisp\" \"https://example.com/q.txt\" \"2020-01-01\")"))
          do (with-tmp-directory (tmp)
               (let* ((old (lines "ql a" line "ql-dist quicklisp b"))
                      (before (lock-after tmp old)))
                 (multiple-value-bind (new failed warnings) (migrate old)
                   (ok (not failed) line)
                   ;; Quicklisp comes before the other dists, and it had priority over 'ql a'
                   (ok (= 1 (length warnings)) line)
                   (ok (equal new (lines "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer"
                                         "(:overrides" "  (\"a\")" "  (\"b\" :ql-dist \"quicklisp\"))"
                                         "(:dists" (format nil "  ~A)" entry)))
                       new)
                   (ok (equal (lock-after tmp new) before) line)))))))

(deftest migrate-bare-quicklisp
  (with-distinfo
    (loop for (line written) in '(("dist https://example.com/quicklisp.txt"
                                   "dist quicklisp https://example.com/quicklisp.txt")
                                  ("dist http://example.com/quicklisp.txt 2019-01-01 # why"
                                   "dist quicklisp https://example.com/quicklisp.txt 2019-01-01"))
          do (let ((old (lines "ql a" line)))
               (with-tmp-directory (tmp)
                 (let ((file (merge-pathnames "qlfile" tmp)))
                   (write-file file old)
                   (let ((message (handler-case
                                      (uiop:with-current-directory (tmp)
                                        (let ((*default-pathname-defaults* tmp))
                                          (qlot/cli::qlot-command-migrate '())
                                          nil))
                                    (qlot-error (e) (princ-to-string e)))))
                     (ok (and message (search "line 2" message)) message)
                     (ok (and message (search "names itself quicklisp" message)) message)
                     (ng (and message (search "installed beside" message)) message)
                     (ok (equal (suggestion message) written) message)
                     (ok (equal (uiop:read-file-string file) old) "left as it was"))))
               ;; The line to write is taken
               (multiple-value-bind (new failed) (migrate (lines "ql a" written))
                 (declare (ignore new))
                 (ok (not failed) written))))))

(deftest lock-order
  (with-distinfo
    (with-tmp-directory (tmp)
      (flet ((names (content)
               (locked-names (lock-after tmp content))))
        (names (lines "ql a" "ql b" "asdf 3.3.5"))
        (let ((head (list (sectioned "(:dists" "  (:asdf \"3.3.5\"))" "(:overrides"))))
          (flet ((sectioned-names (&rest entries)
                   (names (apply #'lines (append head entries (list ")"))))))
            (ok (equal (sectioned-names "(\"new\")" "(\"b\")" "(\"a\")")
                       '("quicklisp" "a" "b" "asdf" "new")))
            (ok (equal (sectioned-names "(\"new\")" "(\"b\")")
                       '("quicklisp" "b" "asdf" "new")))
            ;; A library from another place is still the same entry
            (ok (equal (sectioned-names "(\"new\")" "(\"b\" :github \"o/b\")")
                       '("quicklisp" "b" "asdf" "new")))))
        ;; An old qlfile is written in its own order
        (ok (equal (names (lines "ql new" "asdf 3.3.5" "ql b"))
                   '("quicklisp" "new" "asdf" "b")))))
    ;; A dist and a library of one name keep their own places
    (with-tmp-directory (tmp)
      (flet ((lock (&rest body)
               (lock-after tmp (apply #'sectioned body))))
        (lock-after tmp (lines "ql d" "dist https://example.com/d.txt"))
        (let ((lock (lock "(:dists" "  (:dist \"https://example.com/d.txt\"))"
                          "(:overrides" "  (\"d\"))")))
          (ok (equal (locked-names lock) '("quicklisp" "d" "d")))
          (ok (< (search (format nil "source-ql~%") lock) (search "d.txt" lock))))))
    ;; A lock that can't be read is written over, as `qlot2 update` does
    (with-tmp-directory (tmp)
      (let ((file (merge-pathnames "qlfile" tmp)))
        (write-file file (sectioned "(:overrides" "  (\"a\"))"))
        (dolist (broken '("" "((" "a \"b\" (1 . 2)"))
          (write-file (merge-pathnames "qlfile.lock" tmp) broken)
          (let ((sources (read-qlfile-for-install file :ignore-lock t :silent t)))
            (dolist (source sources)
              (setf (source-version source) "ql-v1"))
            (write-qlfile-lock file sources))
          (ok (equal (locked-names (uiop:read-file-string (merge-pathnames "qlfile.lock" tmp)))
                     '("quicklisp" "a"))
              broken))))))

(deftest migrate-renamed-quicklisp
  (with-distinfo
    (loop for (reference written) in '(("ql-dist myql foo" "ql-dist quicklisp foo")
                                       ("ql-dist myql bar 2020 # why" "ql-dist quicklisp bar 2020"))
          do (let ((old (lines "dist myql https://beta.quicklisp.org/dist/quicklisp.txt"
                               "ql a" reference)))
               (with-tmp-directory (tmp)
                 (let ((file (merge-pathnames "qlfile" tmp)))
                   (write-file file old)
                   (let ((message (handler-case
                                      (uiop:with-current-directory (tmp)
                                        (let ((*default-pathname-defaults* tmp))
                                          (qlot/cli::qlot-command-migrate '())
                                          nil))
                                    (qlot-error (e) (princ-to-string e)))))
                     (ok (and message (search "line 3" message)) message)
                     (ok (equal (suggestion message) written) message)
                     (ok (equal (uiop:read-file-string file) old) "left as it was"))))))))

(deftest migrate-url-only-quicklisp
  (with-distinfo
    (let ((content (migrate (lines "dist http://beta.quicklisp.org/dist/quicklisp.txt"
                                   "github fukamachi/rove"))))
      (ok (search "(\"rove\" :github \"fukamachi/rove\")" content) content)
      (ok (search "(:quicklisp :latest)" content) content))))

;; What Qlot writes into a qlfile it creates.
(defparameter *new-qlfile*
  (lines "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer"
         "(:dists"
         "  (:quicklisp :latest))"))

(defun run-in (directory command &rest args)
  "Run the COMMAND of Qlot in DIRECTORY."
  (uiop:with-current-directory (directory)
    (let ((*default-pathname-defaults* directory))
      (funcall command args))))

(defun init-command (args)
  (apply #'qlot/cli::%qlot-command "init" args))

(defun text-of (file)
  (and (uiop:file-exists-p file)
       (uiop:read-file-string file)))

(defun create-by-install (qlfile)
  "Let `qlot2 install` create QLFILE, stopping before anything gets installed."
  (let ((original (fdefinition 'qlot/install::local-quicklisp-installed-p)))
    (unwind-protect
         (progn
           (setf (fdefinition 'qlot/install::local-quicklisp-installed-p)
                 (lambda (&rest args)
                   (declare (ignore args))
                   (throw 'created nil)))
           (catch 'created
             (handler-bind ((qlot/errors:qlfile-not-found
                              (lambda (e)
                                (invoke-restart (find-restart 'qlot/install::create-qlfile e)))))
               (qlot/install:install-qlfile qlfile))))
      (setf (fdefinition 'qlot/install::local-quicklisp-installed-p) original))))

#+sbcl
(deftest interrupted-add-or-remove-reports-backup
  (let ((install (fdefinition 'qlot/install:install-project)))
    (unwind-protect
         (progn
           (setf (fdefinition 'qlot/install:install-project)
                 (lambda (&rest args)
                   (declare (ignore args))
                   (error 'sb-sys:interactive-interrupt)))
           (loop for (command name) in (list (list #'qlot/cli::qlot-command-add "b")
                                            (list #'qlot/cli::qlot-command-remove "a"))
                 do (with-tmp-directory (tmp)
                      (let* ((file (merge-pathnames "qlfile" tmp))
                             (uiop:*temporary-directory* tmp)
                             (before (sectioned "(:overrides (\"a\"))"))
                             (output (make-string-output-stream))
                             (*error-output* output)
                             (qlot/logger:*logger-message-stream* output))
                        (write-file file before)
                        (ok (handler-case
                                (progn (run-in tmp command name) nil)
                              (sb-sys:interactive-interrupt () t)))
                        (ok (not (equalp (read-bytes file) (utf-8 before))))
                        (let ((backups (uiop:directory-files tmp "qlfile-*.bak")))
                          (ok (= 1 (length backups)))
                          (when backups
                            (ok (equalp (read-bytes (first backups)) (utf-8 before)))
                            (ok (search (namestring (first backups)) (get-output-stream-string output)))))))))
      (setf (fdefinition 'qlot/install:install-project) install))))

(deftest new-qlfile
  (flet ((check (before run &optional (expected *new-qlfile*))
           (with-tmp-directory (tmp)
             (let ((file (merge-pathnames "qlfile" tmp)))
               (when before
                 (write-file file before))
               (funcall run tmp)
               (ok (equal (text-of file) expected) (format nil "~S" expected))
               (ok (find "quicklisp" (parse-qlfile file)
                         :key #'source-project-name :test #'equal))))))
    (check nil (lambda (dir) (run-in dir #'init-command)))
    (check nil (lambda (dir) (create-by-install (merge-pathnames "qlfile" dir))))
    (with-distinfo
      (check nil (lambda (dir) (run-in dir #'init-command "--dist" "https://example.com/d.txt"))
             (lines "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer" "(:dists" "  (:quicklisp :latest)"
                    "  (:dist \"https://example.com/d.txt\"))"))
      ;; Quicklisp's own URL is still written as (:quicklisp ...)
      (let ((url "https://beta.quicklisp.org/dist/quicklisp.txt"))
        (check nil (lambda (dir) (run-in dir #'init-command "--dist" url)))
        (check nil (lambda (dir) (run-in dir #'qlot/cli::qlot-command-add "--no-install" "dist" url))))
      (dolist (before (list nil "" (lines "" "  ")))
        (flet ((add (&rest args)
                 (lambda (dir)
                   (apply #'run-in dir #'qlot/cli::qlot-command-add "--no-install" args))))
          (check before (add "a")
                 (format nil "~A~A" *new-qlfile* (lines "(:overrides" "  (\"a\"))")))
          (check before (add "--dev" "a")
                 (format nil "~A~A" *new-qlfile* (lines "(:dev-dependencies" "  (\"a\"))")))
          (check before (add "ql" ":all" "2020-01-01")
                 (lines "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer" "(:dists" "  (:quicklisp \"2020-01-01\"))")))))))

;; The commands which edit qlfile or rewrite qlfile.lock from it.
(defparameter *editing-commands*
  (list (list #'qlot/cli::qlot-command-add "--no-install" "new")
        (list #'qlot/cli::qlot-command-add "--no-install" "a")
        (list #'qlot/cli::qlot-command-add "--no-install" "--dev" "new")
        (list #'qlot/cli::qlot-command-add "--no-install" "dist" "https://example.com/d.txt")
        (list #'qlot/cli::qlot-command-remove "--no-install" "a")
        (list #'qlot/cli::qlot-command-remove "--no-install" "not-there")
        (list #'qlot/cli::qlot-command-update)
        (list #'qlot/cli::qlot-command-update "a")
        (list #'init-command "--dist" "ultralisp")))

(defun check-refused-by-commands (content)
  (with-distinfo
   (loop with lock = (lines "(\"a\" . (:class qlot/source/ql:source-ql))")
        for (command . args) in *editing-commands*
        do (with-tmp-directory (tmp)
             (let ((file (merge-pathnames "qlfile" tmp))
                   (lock-file (merge-pathnames "qlfile.lock" tmp)))
               (write-file file content)
               (write-file lock-file lock)
               (ensure-directories-exist (merge-pathnames ".git/" tmp))
               (let ((message (handler-case (progn (apply #'run-in tmp command args) nil)
                                (qlot-error (e)
                                  (princ-to-string e)))))
                 (ok (and message (search "`qlot2 migrate`" message))
                     (format nil "~S ~S" args message)))
               (ok (equalp (read-bytes file) (utf-8 content)))
               (ok (equalp (read-bytes lock-file) (utf-8 lock)))
               (ok (not (uiop:file-exists-p (merge-pathnames ".gitignore" tmp)))))))))

(deftest old-qlfile-is-not-edited
  (check-refused-by-commands (format nil "# c~C~%ql a" #\Return))
  (check-refused-by-commands (lines "ql a")))

(deftest only-comments-are-refused
  (loop for (content lineno) in (list (list (lines "# only") 1)
                                      (list (lines "" "; only" "# comments") 2)
                                      (list (with-bom (crlf (lines "" "" ";; only"))) 3))
        do (let ((message (refusal content)))
             (ok (and message (search (format nil "line ~A:" lineno) message)) message)
             (ok (equal (suggestion message) "(:qlot \"2.0\") ; this file needs Qlot 2.0 or newer") message)
             (ok (and message (search "`qlot2 migrate`" message)) message))
           (check-refused-by-commands content)
           (multiple-value-bind (new failed) (migrate content)
             (ok (not failed) content)
             (ok (search "(:quicklisp :latest)" new) new))))
