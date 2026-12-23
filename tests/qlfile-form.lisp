(defpackage #:qlot-tests/qlfile-form
  (:use #:cl #:rove)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory)
  (:import-from #:qlot/parser
                #:parse-qlfile)
  (:import-from #:qlot/source
                #:source-project-name
                #:source-identifier
                #:source-initargs
                #:source-version)
  (:import-from #:qlot/errors
                #:qlot-error)
  (:import-from #:qlot/cli))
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
  (apply #'lines ";; a comment" "" "(:qlot-version \"2.0\")" body))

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
  (ok (null (read-content (lines "" "# only" "; comments"))))
  (ok (null (read-content (sectioned))))
  (ok (null (read-content (sectioned "(:overrides)" "#| block |#"))))
  (ok (equal (read-content (lines "#| block" " |#" "(:qlot-version \"2.0\")"))
             '()))
  (ok (equal (read-content (lines "#| not a block" "ql alexandria"))
             (read-content "ql alexandria"))))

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

;; Each case: the lines after the header, the line number, and texts the message holds.
;; The header is line 1.
(defparameter *refused*
  '((("(:extras)") 2 "Unknown section" "newer Qlot")
    (("(:overrides" "  (\"a\" :svn \"u\"))") 3 "Unknown key :svn" "newer Qlot")
    (("(:overrides" "  (\"a\" foo 1))") 3 "Unknown key foo" "newer Qlot")
    (("(:overrides" "  (\"a\" :github \"o/a\" :md5 \"1\"))") 3 "Invalid keys or values")
    (("(:overrides" "  (\"a\" :git \"u\" :path \"p\"))") 3 "Invalid keys or values")
    (("(:overrides" "  (\"a\" :github))") 3 "Invalid keys or values")
    (("(:overrides" "  (\"a/b\"))") 3 "name")
    (("(:overrides" "  (a))") 3 "library name")
    (("(:dists" "  (:extra \"u\"))") 3 "Unknown entry" "newer Qlot")
    (("(:dists" "  (:asdf))") 3 "Invalid ASDF tag")
    (("(:dists" "  (:quicklisp 1))") 3 "Invalid Quicklisp version")
    (("(:dists" "  (:dist \"d\"))") 3 "Invalid dist")
    (("ql alexandria") 2 "old syntax")
    (("dist http://example.com/d.txt") 2 "old syntax")
    (("(:overrides" "  git a https://example.com/a)") 3 "old syntax")
    (("(:overrides" "  (\"b\")" "  ql a 2020-01-01" ")") 4 "old syntax")
    (("(:dists" "  ql :all 2020-01-01)") 3 "old syntax")
    (("local rove ~/Programs/lib/rove") 2 "old syntax" "~/Programs/lib/rove")
    (("# note") 2 "Comments start with ';'")
    (("(:overrides" "  (\"a\") # note" ")") 3 "Comments start with ';'")
    (("(:overrides" "  (\"a\" # note" "  ))") 3 "Comments start with ';'")
    (("(\"a\")") 2 "outside of any section")
    (("(:overrides" "  (\"a\"))" "(:dev-dependencies" "  (\"a\" :ql \"1\"))") 5 "'a' is already listed at line 3")
    (("(:overrides" "  (\"a\")" "  (\"a\" :ql \"1\"))") 4 "'a' is already listed at line 3")
    (("(:overrides" "  (\"a\")") 2 "not closed")
    (("(:overrides" "  (\"a\")" "(:dists)") 4 "section is not closed")
    (("(:overrides))") 2 "extra ')'")
    (("(:overrides" "  (\"a\" :git \"u))") 3 "not closed")
    (("(:qlot-version \"2.0\")") 2 "written twice")
    (("(") 2 "not closed")
    (("(:overrides" "#| open") 3 "not closed")))

(deftest refused
  (loop for (body lineno . texts) in *refused*
        for message = (refusal (apply #'lines "(:qlot-version \"2.0\")" body))
        do (ok message (format nil "~S" body))
           (ok (and message (search (format nil "line ~A" lineno) message)) message)
           (ok (and message (search "qlfile" message)))
           (ok (and message (not (search "Write `" message))) "suggests no line")
           (dolist (text texts)
             (ok (and message (search text message)) text))))

(deftest refused-header
  (dolist (content (list (lines "; c" "(:overrides)")
                         (lines "; c" "(:qlot-version 2)")
                         (lines "; c" "(:qlot-version \"1.0\")")))
    (let ((message (refusal content)))
      (ok (and message (search "line 2" message)) message)
      (ok (and message (search "header" message)))
      (ok (and message (not (search "Write `" message))))))
  (let ((message (refusal (lines "(:qlot-version \"3.1\")" "(:new-section)"))))
    (ok (and message (search "3.1" message) (search "2.0" message)) message)
    (ok (and message (search "line 1" message)))
    (ok (and message (not (search "Write `" message))))))

(deftest read-eval-is-off
  (ok (refusal (lines "(:qlot-version \"2.0\")" "(:overrides (#.(error \"evaluated\")))"))))

(deftest add-and-remove-stop
  (with-tmp-directory (tmp)
    (let ((qlfile (merge-pathnames "qlfile" tmp)))
      (write-file qlfile (with-bom (crlf (sectioned "(:overrides" "  (\"alexandria\"))"))))
      (let ((before (read-bytes qlfile)))
        (uiop:with-current-directory (tmp)
          (let ((*default-pathname-defaults* tmp))
            (ok (signals (qlot/cli::qlot-command-add '("--no-install" "split-sequence")) 'qlot-error))
            (ok (signals (qlot/cli::qlot-command-add '("--no-install" "alexandria")) 'qlot-error))
            (ok (signals (qlot/cli::qlot-command-add '("split-sequence")) 'qlot-error))
            (ok (signals (qlot/cli::qlot-command-remove '("--no-install" "alexandria")) 'qlot-error))
            (ok (signals (qlot/cli::qlot-command-remove '("nothing")) 'qlot-error))))
        (ok (equalp (read-bytes qlfile) before))))))
