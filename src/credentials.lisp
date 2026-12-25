(defpackage #:qlot/credentials
  (:use #:cl)
  (:export #:mask-credentials))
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

(defun char-octets (char)
  "The octets of CHAR in UTF-8."
  (let ((code (char-code char)))
    (flet ((tail (shift) (logior #x80 (ldb (byte 6 shift) code))))
      (cond
        ((< code #x80) (list code))
        ((< code #x800) (list (logior #xC0 (ash code -6)) (tail 0)))
        ((< code #x10000) (list (logior #xE0 (ash code -12)) (tail 6) (tail 0)))
        (t (list (logior #xF0 (ash code -18)) (tail 12) (tail 6) (tail 0)))))))

(defun encoded-octet (text position)
  "The octet that a percent-encoded character at POSITION stands for, or NIL."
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

;;; Finding a secret

(defun match-octets (octets text start)
  "The end of OCTETS in TEXT at START, or NIL."
  (labels ((match (octets i)
             (cond
               ((null octets) i)
               ((<= (length text) i) nil)
               (t
                (let ((rest (if (< (char-code (char text i)) 128)
                                (and (= (char-code (char text i)) (first octets))
                                     (list (rest octets)))
                                (let* ((expected (char-octets (char text i)))
                                       (end (mismatch expected octets)))
                                  (and (or (null end) (= end (length expected)))
                                       (list (nthcdr (length expected) octets)))))))
                  (or (and rest (match (first rest) (1+ i)))
                      (and (eql (encoded-octet text i) (first octets))
                           (match (rest octets) (+ i 3)))))))))
    (match octets start)))

(defun match-numbers (octets text start)
  "The end of OCTETS in TEXT at START, printed as a vector of numbers, or NIL.
The printer can cut a vector off with \"...\" after some of the numbers."
  (loop with i = start
        for (octet . more) on octets
        for count from 0
        for end = (or (position-if-not #'digit-char-p text :start i) (length text))
        when (and (< 3 count) (eql i (search "..." text :start2 i :end2 (min (+ i 3) (length text)))))
          return i
        unless (and (< i end (+ i 4))
                    (= octet (parse-integer text :start i :end end)))
          return nil
        when (null more)
          return end
        do (setf i (or (position-if-not #'blank-p text :start end) (length text)))))

(defun standing-alone-p (text start end)
  "Whether the text from START to END isn't a part of a longer word."
  (and (or (= start 0)
           (not (alphanumericp (char text (1- start))))
           (and (<= 3 start) (encoded-octet text (- start 3))))
       (or (= end (length text))
           (not (alphanumericp (char text end))))))

(defun mark-secret (octets text marks)
  (let ((first (first octets))
        ;; A short secret can be a part of an ordinary word
        (short (< (length octets) 8)))
    (when octets
      (dotimes (i (length text))
        (let ((char (char text i)))
          (when (or (= (char-code char) first)
                    (char= char #\%)
                    (< 127 (char-code char)))
            (let ((end (match-octets octets text i)))
              (when (and end (or (not short) (standing-alone-p text i end)))
                (fill marks 1 :start i :end end))))
          (when (and (nthcdr 3 octets)
                     (digit-char-p char)
                     (or (= i 0) (not (digit-char-p (char text (1- i))))))
            (let ((end (match-numbers octets text i)))
              (when end
                (fill marks 1 :start i :end end)))))))))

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

(defun user-like-p (text start colon limit)
  "Whether the name before COLON is rather a user than a host: it has no domain, and an @
follows in the same word."
  (let ((word-end (or (position-if #'blank-p text :start colon :end limit) limit)))
    (and (not (find #\. text :start start :end colon))
         (not (string-equal "localhost" (subseq text start colon)))
         (last-userinfo-end text colon word-end))))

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
                                          :pieces (not host-p)))))
             ;; The rest is cut off, as after a "#" in a qlfile
             (values end '()))))
      ((and at (< start at))
       (values at (list (subseq text start at)))))))

(defun mark-urls (text marks)
  "Mark the user and password of every URL in TEXT. Return the secrets in them."
  (flet ((scheme-start (separator)
           (let ((before (position-if-not (lambda (char)
                                            (or (alphanumericp char) (find char "+-.")))
                                          text :end separator :from-end t)))
             (if before (1+ before) 0))))
    (loop for separator = (search "://" text) then next
          while separator
          for next = (search "://" text :start2 (+ separator 3))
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
                 ;; A short one, such as "git", is rather a word
                 (loop for secret in secrets
                       for unescaped = (unescape secret)
                       when (<= 4 (length secret))
                         append (remove-duplicates
                                 (list secret unescaped (unescape unescaped))
                                 :test #'string=)))))))

;;; Headers and arguments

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
  (destructuring-bind (scheme &optional (credential "") &rest rest)
      (uiop:split-string value :separator '(#\Space #\" #\\ #\)))
    (declare (ignore rest))
    (and (member scheme '("basic" "bearer" "token") :test #'string-equal)
         (<= 4 (length credential))
         credential)))

(defun mark-credential-values (text marks)
  "Mark the value of every authorization header and basic-auth argument in TEXT. Return the
secrets in them."
  (loop for name in *credential-names*
        append
           (loop for start = (search name text :test #'char-equal)
                   then (search name text :start2 end :test #'char-equal)
                 while start
                 for end = (+ start (length name))
                 unless (and (< end (length text))
                             (or (alphanumericp (char text end))
                                 (find (char text end) "-_")))
                   append
                      (multiple-value-bind (value-start value-end) (credential-value text start end)
                        (when value-start
                          (fill marks 1 :start value-start :end value-end)
                          (let ((secret (header-secret (subseq text value-start value-end))))
                            (and secret (list secret))))))))

;;; Known secrets

(defun proxy-secrets (proxy)
  (let* ((scheme (search "://" proxy))
         (start (if scheme (+ scheme 3) 0))
         (end (position #\@ proxy :start start :from-end t))
         (colon (and end (position #\: proxy :start start :end end))))
    (cond
      (colon (userinfo-secrets (subseq proxy start colon) (subseq proxy (1+ colon) end)))
      (end (list (subseq proxy start end))))))

(defun known-secrets ()
  "The secrets in the environment variables that Qlot reads."
  (let ((token (uiop:getenvp "GITHUB_TOKEN")))
    (append (when token
              (list token (format nil "x-access-token:~A" token)))
            (loop for name in *proxy-variables*
                  for proxy = (uiop:getenvp name)
                  when proxy
                    append (proxy-secrets proxy)))))

(defun mask-credentials (text)
  "Return TEXT with *** in place of every credential: the user and password of a URL, the
values of authorization headers and basic-auth arguments, and the secrets in the proxy and
GITHUB_TOKEN environment variables. A text without credentials is returned as it is.
Give the whole text at once, because a credential in one place also tells where it is
repeated in another form."
  (let* ((text (coerce text 'simple-string))
         (marks (make-array (length text) :element-type 'bit :initial-element 0))
         (secrets (append (known-secrets)
                          (mark-urls text marks)
                          (mark-credential-values text marks))))
    (dolist (octets (remove-duplicates (mapcan #'secret-forms
                                               (remove-duplicates secrets :test #'string=))
                                       :test #'equal))
      (mark-secret octets text marks))
    (if (find 1 marks)
        (with-output-to-string (out)
          (loop with start = 0
                for masked = (position 1 marks :start start)
                do (write-string text out :start start :end masked)
                while masked
                do (write-string *mask* out)
                   (setf start (or (position 0 marks :start masked) (length text)))))
        text)))
