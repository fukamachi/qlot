(defpackage #:qlot/credentials
  (:use #:cl)
  (:export #:mask-credentials
           #:*url-secrets*
           #:url-secrets-table))
(in-package #:qlot/credentials)

;;; Secrets are compared as octets, so that a percent-encoded character in the text
;;; equals the character itself.

(defparameter *mask* "***")

(defparameter *proxy-variables*
  '("http_proxy" "HTTP_PROXY" "https_proxy" "HTTPS_PROXY" "all_proxy" "ALL_PROXY"))

(defparameter *credential-names* '("authorization" "basic-auth" "bearer-auth"))

(defun blank-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun line-end (text start)
  (or (position-if (lambda (char) (member char '(#\Newline #\Return))) text :start start)
      (length text)))

;;; Forms of a secret

(defun char-octet-count (code)
  (cond
    ((< code #x80) 1)
    ((< code #x800) 2)
    ((< code #x10000) 3)
    (t 4)))

(defun char-octet (code count index)
  "The octet at INDEX of the COUNT octets of the character CODE in UTF-8."
  (let ((bits (ash code (* -6 (- count index 1)))))
    (cond
      ((= count 1) code)
      ((= index 0) (logior (logand #xFF (ash #xF00 (- count))) bits))
      (t (logior #x80 (logand #x3F bits))))))

(defun char-octets (char)
  "The octets of CHAR in UTF-8."
  (let* ((code (char-code char))
         (count (char-octet-count code)))
    (loop for i below count
          collect (char-octet code count i))))

(defun encoded-octet (text position)
  "The octet that a percent-encoded character at POSITION stands for, or NIL."
  (declare (type simple-string text))
  (when (and (< (+ position 2) (length text))
             (char= (char text position) #\%))
    (let ((high (digit-char-p (char text (+ position 1)) 16))
          (low (digit-char-p (char text (+ position 2)) 16)))
      (and high low (+ (* 16 high) low)))))

(defun string-octets (string &key decode)
  (loop with i = 0
        while (< i (length string))
        for encoded = (and decode (encoded-octet string i))
        append (if encoded (list encoded) (char-octets (char string i)))
        do (incf i (if encoded 3 1))))

(defun base64-octets (octets)
  "The octets of OCTETS written in Base64, without the padding."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (loop for (a b c) on octets by #'cdddr
          for bits = (logior (ash a 16) (ash (or b 0) 8) (or c 0))
          append (loop for shift in '(18 12 6 0)
                       repeat (cond (c 4) (b 3) (t 2))
                       collect (char-code (char alphabet (ldb (byte 6 shift) bits)))))))

(defun escape-octets (octets)
  "OCTETS as the Lisp printer escapes them within a string."
  (loop for octet in octets
        when (member octet '(34 92))
          collect 92
        collect octet))

(defun secret-forms (secret)
  "Every form in which the string SECRET can be in a text, as lists of octets."
  (let ((plain (list (string-octets secret) (string-octets secret :decode t))))
    ;; Some libraries take a character for an octet
    (when (some (lambda (char) (< 127 (char-code char) 256)) secret)
      (push (map 'list (lambda (char) (logand 255 (char-code char))) secret) plain))
    (append (mapcar #'base64-octets plain)
            (loop for octets in plain
                  ;; A string can be printed within another one
                  append (loop repeat 4
                               for escaped = octets then (escape-octets escaped)
                               collect escaped)))))

;;; Finding a secret. This runs on every message, so it doesn't allocate, and a text without
;;; a secret is read only once.

(defun secrets-table (secrets)
  "A vector of the forms of the strings SECRETS, as vectors of octets, by their first octet."
  (let ((table (make-array 256 :initial-element '())))
    (dolist (secret (remove-duplicates secrets :test #'string=) table)
      (dolist (octets (secret-forms secret))
        (when octets
          (pushnew (coerce octets '(simple-array (unsigned-byte 8) (*)))
                   (svref table (first octets))
                   :test #'equalp))))))

(defun percent-sign-encoded-p (octets position)
  "Whether OCTETS have \"%25\" at POSITION."
  (and (< (+ position 2) (length octets))
       (= (aref octets position) 37)
       (= (aref octets (+ position 1)) 50)
       (= (aref octets (+ position 2)) 53)))

(defun match-octets (octets text start &key decode)
  "The end of OCTETS in TEXT at START, or NIL.
Where \"%25\" in TEXT can be both the same in OCTETS and an encoded \"%\", it is the latter if
DECODE is true. Without it, both are tried."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type simple-string text))
  (loop with i of-type fixnum = start
        with j of-type fixnum = 0
        with ambiguous = nil
        while (< j (length octets))
        do (let* ((code (if (< i (length text)) (char-code (schar text i)) -1))
                  (literal (and (< -1 code 128) (= code (aref octets j))))
                  (encoded (and (= code 37) (eql (encoded-octet text i) (aref octets j)))))
             (when (and literal encoded)
               (if (percent-sign-encoded-p octets j)
                   (setf ambiguous t
                         encoded decode)
                   (setf literal nil)))
             (cond
               (encoded
                (incf i 3)
                (incf j))
               (literal
                (incf i)
                (incf j))
               ((and (<= 128 code)
                     (loop with count = (char-octet-count code)
                           for k below count
                           always (and (< (+ j k) (length octets))
                                       (= (aref octets (+ j k)) (char-octet code count k)))))
                (incf i)
                (incf j (char-octet-count code)))
               (t
                (return (and ambiguous
                             (not decode)
                             (match-octets octets text start :decode t))))))
        finally (return i)))

(defun octet-number (text start)
  "Read the decimal number of an octet in TEXT at START. Return it and its end, or NIL."
  (declare (type simple-string text)
           (type fixnum start))
  (loop with number of-type fixnum = 0
        for i of-type fixnum from start below (min (length text) (+ start 4))
        for digit = (digit-char-p (schar text i))
        while digit
        do (setf number (+ (* 10 number) digit))
        finally (return (and (< start i) (< number 256) (values number i)))))

(defun match-numbers (octets text start)
  "The end of OCTETS in TEXT at START, printed as a vector of numbers, or NIL.
The printer can cut a vector off with \"...\" after some of the numbers."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type simple-string text))
  (loop with i = start
        with last = (1- (length octets))
        for j from 0 to last
        do (when (and (< 3 j)
                      (<= (+ i 3) (length text))
                      (string= "..." text :start2 i :end2 (+ i 3)))
             (return i))
           (multiple-value-bind (number end) (octet-number text i)
             (cond
               ((not (eql number (aref octets j)))
                (return nil))
               ((= j last)
                (return end)))
             (setf i (or (position-if-not #'blank-p text :start end) (length text))))))

(defun standing-alone-p (text start end)
  "Whether the text from START to END isn't a part of a longer word."
  (and (or (= start 0)
           (not (alphanumericp (char text (1- start))))
           (and (<= 3 start) (encoded-octet text (- start 3))))
       (or (= end (length text))
           (not (alphanumericp (char text end))))))

(defun secret-end (table text start)
  "The end of the longest secret of TABLE that begins in TEXT at START, or NIL."
  (declare (type simple-vector table)
           (type simple-string text)
           (type fixnum start))
  (let* ((char (schar text start))
         (code (char-code char))
         (longest nil))
    (flet ((look (octet)
             (dolist (octets (svref table octet))
               (let ((end (match-octets octets text start)))
                 (when (and end
                            (or (null longest) (< longest end))
                            ;; A short secret can be a part of an ordinary word
                            (or (<= 8 (length octets))
                                (standing-alone-p text start end)))
                   (setf longest end))))))
      (cond
        ((<= 128 code)
         (look (char-octet code (char-octet-count code) 0)))
        (t
         (look code)
         (when (char= char #\%)
           (let ((encoded (encoded-octet text start)))
             (when (and encoded (/= encoded code))
               (look encoded))))
         (when (and (char<= #\0 char #\9)
                    (or (= start 0)
                        (not (digit-char-p (schar text (1- start))))))
           (let ((number (octet-number text start)))
             (when number
               (dolist (octets (svref table number))
                 (when (<= 4 (length octets))
                   (let ((end (match-numbers octets text start)))
                     (when (and end (or (null longest) (< longest end)))
                       (setf longest end)))))))))))
    longest))

(defun secret-p (table text)
  (loop for i from 0 below (length text)
          thereis (secret-end table text i)))

(defun mark-secrets (table text marks)
  (dotimes (i (length text))
    (let ((end (secret-end table text i)))
      (when end
        (fill marks 1 :start i :end end)))))

;;; Strings of the Lisp printer. The quotes of a string printed within another one have
;;; backslashes in front.

(defun backslashes-before (text position)
  (loop for i downfrom (1- position)
        while (and (<= 0 i) (char= (char text i) #\\))
        count t))

(defun string-end (text quote)
  "The position of the quote that closes the string opened at QUOTE."
  (let ((outer (backslashes-before text quote)))
    (or (loop for i = (position #\" text :start (1+ quote))
                then (position #\" text :start (1+ i))
              while i
              when (= outer (mod (min (backslashes-before text i) (- i quote 1))
                                 (* 2 (1+ outer))))
                return i)
        (length text))))

(defun unescape (string)
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length string))
          do (when (and (char= (char string i) #\\) (< (1+ i) (length string)))
               (incf i))
             (write-char (char string i) out)
             (incf i))))

;;; Credentials in a URL

(defun url-separator (text start)
  "The position of the first \"://\" in TEXT from START, or NIL."
  (declare (type simple-string text)
           (type fixnum start))
  (loop for i of-type fixnum from start below (- (length text) 2)
        when (and (char= (schar text i) #\:)
                  (char= (schar text (+ i 1)) #\/)
                  (char= (schar text (+ i 2)) #\/))
          return i))

(defun host-like-p (text start end)
  (and (< start end)
       (or (alphanumericp (char text start))
           (char= (char text start) #\[))))

(defun last-userinfo-end (text start end)
  "The last @ between START and END that a host can follow."
  (loop for at = (position #\@ text :start start :end end :from-end t)
          then (position #\@ text :start start :end at :from-end t)
        while at
        when (host-like-p text (1+ at) end)
          return at))

(defun port-p (text colon end)
  "Whether the text after COLON can be a port, or a colon that ends a word."
  (let ((digits-end (or (position-if-not #'digit-char-p text :start (1+ colon) :end end) end)))
    (and (every (lambda (char) (find char ":.,;")) (subseq text digits-end end))
         (or (< (1+ colon) digits-end)
             (= end (length text))
             (not (find (char text end) "/?#"))))))

(defun url-word-end (text start limit)
  (or (position-if (lambda (char) (or (blank-p char) (find char "\"'<>()`")))
                   text :start start :end limit)
      limit))

(defun user-like-p (text start colon limit)
  (let* ((word-end (or (position-if #'blank-p text :start colon :end limit) limit))
         (at (last-userinfo-end text colon word-end)))
    (and at
         (or (and (not (find #\. text :start start :end colon))
                  (not (string-equal "localhost" (subseq text start colon))))
             (and (< at (url-word-end text colon word-end))
                  (find #\/ text :start colon :end at)
                  (not (find-if (lambda (char) (find char "?#")) text :start colon :end at))
                  (find #\. text :start (1+ at)
                        :end (or (position-if (lambda (char) (find char "/?#:"))
                                              text :start (1+ at) :end word-end)
                                 word-end)))))))

(defun userinfo-secrets (user password &key (pieces t))
  "The strings that a library or a qlfile parser can make of USER and PASSWORD."
  (append
   (list (format nil "~A:~A" user password) password)
   ;; The user is the token in such a URL
   (when (member password '("" "x-oauth-basic") :test #'string=)
     (list user))
   ;; A raw special character splits the password
   (when pieces
     (remove-if (lambda (piece) (< (length piece) 4))
                (uiop:split-string password :separator '(#\Space #\Tab #\@ #\: #\/ #\# #\? #\;))))))

(defun url-userinfo (text start limit)
  "Read the URL authority at START. Return the end of its user and password if it has any,
and the secrets in them."
  (let* ((end (or (position-if (lambda (char) (or (blank-p char) (find char "/?#\"'<>()`")))
                               text :start start :end limit)
                  limit))
         (at (position #\@ text :start start :end end :from-end t))
         (colon (unless (and (< start end) (char= (char text start) #\[))
                  (position #\: text :start start :end end))))
    (when (and at colon (< at colon)
               (< (1+ at) end) (char= (char text (1+ at)) #\[))
      (setf colon nil))
    (cond
      ((and colon at (< colon at)
            (= end (url-word-end text (1+ at) limit))
            (not (find-if (lambda (char) (find char ".:")) text :start (1+ at) :end end))
            (not (string-equal "localhost" (subseq text (1+ at) end))))
       (values end (userinfo-secrets (subseq text start colon) (subseq text (1+ colon) end))))
      ((and colon
            (or (and at (< colon at))
                (not (port-p text colon end))
                (user-like-p text start colon limit)))
       (let ((last (last-userinfo-end text (1+ colon) limit)))
         (if last
             (let* ((user (subseq text start colon))
                    (first (position #\@ text :start (1+ colon)))
                    (host-end (or (position-if (lambda (char)
                                                 (not (or (alphanumericp char) (find char ".-"))))
                                               text :start (1+ first) :end limit)
                                  limit))
                    ;; What follows the first @ is rather a host and its path
                    (host-p (or (= first last)
                                (find #\. text :start (1+ first) :end host-end)
                                (find-if #'blank-p text :start (1+ colon) :end last))))
               (values last
                       (append
                        (userinfo-secrets user (subseq text (1+ colon) first))
                        (userinfo-secrets user (subseq text (1+ colon) last)
                                          :pieces (not host-p))
                        (unless host-p
                          (list (subseq text (1+ first) last))))))
             (let ((word-end (url-word-end text end limit)))
               (values word-end
                       (userinfo-secrets (subseq text start colon)
                                         (subseq text (1+ colon) word-end)))))))
      ((and at (< start at))
       (values at (list (subseq text start at)))))))

(defun repeated-forms (secrets)
  "The strings in which SECRETS can be repeated elsewhere in the text."
  ;; A short one, such as "git", is rather a word
  (loop for secret in secrets
        for unescaped = (unescape secret)
        when (<= 4 (length secret))
          append (remove-duplicates
                  (list secret unescaped (unescape unescaped))
                  :test #'string=)))

(defun mark-urls (text marks)
  "Mark the user and password of every URL in TEXT. Return the secrets in them."
  (flet ((scheme-start (separator)
           (let ((before (position-if-not (lambda (char)
                                            (or (alphanumericp char) (find char "+-.")))
                                          text :end separator :from-end t)))
             (if before (1+ before) 0))))
    (loop for separator = (url-separator text 0) then next
          while separator
          for next = (url-separator text (+ separator 3))
          append
             (let* ((start (+ separator 3))
                    (scheme (scheme-start separator))
                    (quoted (and (< 0 scheme) (char= (char text (1- scheme)) #\")))
                    (limit (min (line-end text start)
                                (if quoted
                                    (string-end text (1- scheme))
                                    (length text))
                                (if next
                                    (max start (scheme-start next))
                                    (length text)))))
               (multiple-value-bind (end secrets) (url-userinfo text start limit)
                 (when end
                   (fill marks 1 :start start :end end))
                 (repeated-forms secrets))))))

(defvar *url-secrets* nil)

(defun url-secrets-table (url)
  (let* ((url (coerce url 'simple-string))
         (secrets (mark-urls url (make-array (length url) :element-type 'bit :initial-element 0))))
    (when secrets
      (secrets-table secrets))))

(defun host-header-value (text start)
  "Return the start and the end of the value if TEXT has a Host header with an @ at START.
An HTTP client can take the user and password of a URL for a part of the host."
  (declare (type simple-string text)
           (type fixnum start))
  (when (and (char-equal #\h (schar text start))
             (<= (+ start 5) (length text))
             (string-equal "host:" text :start2 start :end2 (+ start 5))
             (or (= start 0)
                 (not (alphanumericp (schar text (1- start))))))
    (let* ((value (or (position-if-not (lambda (char) (member char '(#\Space #\Tab)))
                                       text :start (+ start 5))
                      (length text)))
           (end (or (position-if (lambda (char) (or (blank-p char) (char= char #\")))
                                 text :start value)
                    (length text))))
      (when (find #\@ text :start value :end end)
        (values value end)))))

(defun mark-host-headers (text marks)
  "Mark the user and password in every Host header in TEXT. Return the secrets in them."
  (loop for i from 0 below (length text)
        append (multiple-value-bind (start limit) (host-header-value text i)
                 (when start
                   (multiple-value-bind (end secrets) (url-userinfo text start limit)
                     (when end
                       (fill marks 1 :start start :end end))
                     (repeated-forms secrets))))))

;;; Headers and arguments

(defun credential-name-end (text start)
  "The end of the credential name in TEXT at START, or NIL."
  (declare (type simple-string text)
           (type fixnum start))
  (let ((char (schar text start)))
    (dolist (name *credential-names*)
      (declare (type simple-string name))
      (let ((end (+ start (length name))))
        (when (and (char-equal char (char name 0))
                   (<= end (length text))
                   (string-equal name text :start2 start :end2 end))
          (return end))))))

(defun list-end (text start)
  "The position of the parenthesis that closes the list opened at START."
  (loop with depth = 0
        with i = start
        while (< i (length text))
        do (case (char text i)
             (#\( (incf depth))
             (#\) (when (= 0 (decf depth))
                    (return i)))
             (#\" (setf i (string-end text i)))
             (otherwise))
           (incf i)
        finally (return (length text))))

(defun header-end (text start)
  "The end of the header value at START: the end of the line or of the string around it."
  (let ((end (line-end text start)))
    (or (loop for quote = (position #\" text :start start :end end)
                then (position #\" text :start (1+ quote) :end end)
              while quote
              when (and (= 0 (backslashes-before text quote))
                        (or (= (1+ quote) (length text))
                            (blank-p (char text (1+ quote)))
                            (char= (char text (1+ quote)) #\))))
                return quote)
        end)))

(defun credential-value (text name-start name-end)
  "Return the start and the end of the value that belongs to the credential name, or NIL."
  (let* ((word (position-if-not (lambda (char) (or (alphanumericp char) (char= char #\-)))
                                text :end name-start :from-end t))
         (keyword-p (and word (char= (char text word) #\:)))
         (header-p (and (< name-end (length text))
                        (find (char text name-end) ":=")))
         (limit (if header-p (line-end text name-end) (length text)))
         (start (or (position-if-not (lambda (char) (or (blank-p char) (find char "\"\\.:='")))
                                     text :start name-end :end limit)
                    limit)))
    (when (and (< start limit)
               (< name-end start)
               (char/= (char text start) #\))
               (or keyword-p header-p
                   (find-if (lambda (char) (find char "\"='(")) text :start name-end :end (1+ start))
                   (search " . " text :start2 name-end :end2 start)))
      (cond
        ((char= (char text start) #\()
         (values (1+ start) (list-end text start)))
        ((char= (char text (1- start)) #\")
         (values start (string-end text (1- start))))
        ((and keyword-p (not header-p))
         (let ((end (or (position-if (lambda (char) (or (blank-p char) (char= char #\))))
                                     text :start start)
                        (length text))))
           (unless (string-equal "nil" (subseq text start end))
             (values start end))))
        (t
         (values start (header-end text start)))))))

(defun header-secret (value)
  "The credential in the header VALUE, such as \"Basic Zm9v\", or NIL."
  (let* ((words (uiop:split-string value :separator '(#\Space #\" #\\ #\))))
         (scheme (first words))
         (credential (second words)))
    (and credential
         (member scheme '("basic" "bearer" "token") :test #'string-equal)
         (<= 4 (length credential))
         credential)))

(defun mark-credential-values (text marks)
  "Mark the value of every authorization header and basic-auth argument in TEXT. Return the
secrets in them."
  (loop with i = 0
        while (< i (length text))
        for end = (credential-name-end text i)
        when (and end
                  (not (and (< end (length text))
                            (or (alphanumericp (char text end))
                                (find (char text end) "-_")))))
          append
             (multiple-value-bind (value-start value-end) (credential-value text i end)
               (when value-start
                 (fill marks 1 :start value-start :end value-end)
                 (let ((secret (header-secret (subseq text value-start value-end))))
                   (and secret (list secret)))))
        do (setf i (or end (1+ i)))))

(defun credential-place-p (text)
  "Whether TEXT has a URL or a Host header that can hold a user, or the name of a credential."
  (or (let ((separator (url-separator text 0)))
        (and separator
             (find-if (lambda (char) (or (char= char #\@) (char= char #\:)))
                      text :start (+ separator 3))))
      (loop for i from 0 below (length text)
              thereis (or (credential-name-end text i)
                          (host-header-value text i)))))

;;; Known secrets

(defun proxy-secrets (proxy)
  (let* ((scheme (search "://" proxy))
         (start (if scheme (+ scheme 3) 0))
         (end (position #\@ proxy :start start :from-end t))
         (colon (and end (position #\: proxy :start start :end end))))
    (cond
      (colon (userinfo-secrets (subseq proxy start colon) (subseq proxy (1+ colon) end)))
      (end (list (subseq proxy start end))))))

(defun variable-secrets (token &rest proxies)
  (append (when token
            (list token (format nil "x-access-token:~A" token)))
          (loop for proxy in proxies
                when proxy
                  append (proxy-secrets proxy))))

(defvar *known-secrets* nil
  "A cons of the values of the environment variables and the table of the secrets in them.")

(defun known-secrets ()
  "The table of the secrets in the environment variables that Qlot reads."
  (let ((known *known-secrets*)
        (values (#+sbcl sb-sys:without-interrupts #-sbcl progn
                 (cons (uiop:getenvp "GITHUB_TOKEN")
                       (mapcar #'uiop:getenvp *proxy-variables*)))))
    (unless (and known (equal values (car known)))
      ;; Set at once, because other threads read it
      (setf known (cons values (secrets-table (apply #'variable-secrets values)))
            *known-secrets* known))
    (cdr known)))

(defun replace-marked (text marks)
  (with-output-to-string (out)
    (loop with start = 0
          for masked = (position 1 marks :start start)
          do (write-string text out :start start :end masked)
          while masked
          do (write-string *mask* out)
             (setf start (or (position 0 marks :start masked) (length text))))))

(defun mask-credentials (text)
  "Return TEXT with *** in place of every credential: the user and password of a URL
or a Host header, the values of authorization headers and basic-auth arguments, and the secrets in the proxy and
GITHUB_TOKEN environment variables. A text without credentials is returned as it is.
Give the whole text at once, because a credential in one place also tells where it is
repeated in another form."
  (let ((text (coerce text 'simple-string)))
    (if (string= text "")
        text
        (let ((known (known-secrets)))
          (if (or (credential-place-p text)
                  (secret-p known text)
                  (and *url-secrets* (secret-p *url-secrets* text)))
              (let* ((marks (make-array (length text) :element-type 'bit :initial-element 0))
                     (secrets (append (mark-urls text marks)
                                      (mark-host-headers text marks)
                                      (mark-credential-values text marks))))
                (mark-secrets known text marks)
                (when *url-secrets*
                  (mark-secrets *url-secrets* text marks))
                (when secrets
                  (mark-secrets (secrets-table secrets) text marks))
                (if (find 1 marks)
                    (replace-marked text marks)
                    text))
              text)))))
