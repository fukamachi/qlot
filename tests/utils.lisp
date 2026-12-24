(defpackage #:qlot-tests/utils
  (:use #:cl
        #:rove
        #:qlot/utils)
  (:import-from #:qlot/source/base
                #:make-source)
  (:import-from #:qlot/source/git
                #:source-git-ref)
  (:import-from #:qlot/distify/git)
  (:import-from #:qlot/utils/git
                #:git-ref)
  (:import-from #:qlot/utils/tmp
                #:with-tmp-directory))
(in-package #:qlot-tests/utils)

(deftest make-keyword-tests
  (ok (eq (make-keyword "foo") :foo))
  (ok (eq (make-keyword "FOO") :foo))
  (ok (eq (make-keyword "Foo") :foo))
  (ok (eq (make-keyword :|foo|) :foo))
  (ok (eq (make-keyword '|foo|) :foo))
  (ok (signals (make-keyword 1))))

(deftest split-with-tests
  (ok (equal (split-with #\Space "a b c")
             '("a" "b" "c")))
  (ok (equal (split-with #\Space "  a   b c ")
             '("a" "b" "c")))
  (ok (equal (split-with #\Space "abc")
             '("abc")))
  (ok (equal (split-with #\Space "a b c " :limit 2)
             '("a" "b c "))))

(deftest scrub-url-credentials-tests
  ;; Credentialed forms — userinfo must be stripped
  (ok (equal (qlot/utils::scrub-url-credentials "https://x-access-token:TOKEN@github.com/foo/bar")
             "https://github.com/foo/bar")
      "token:password form stripped")
  (ok (equal (qlot/utils::scrub-url-credentials "https://ghp_secret@github.com/foo/bar")
             "https://github.com/foo/bar")
      "bare-token userinfo (no colon) stripped")
  (ok (equal (qlot/utils::scrub-url-credentials "https://user:pass@gitlab.com/a/b.git")
             "https://gitlab.com/a/b.git")
      "user:pass form stripped")
  ;; Non-credentialed inputs — must pass through unchanged
  (ok (equal (qlot/utils::scrub-url-credentials "https://github.com/foo/bar")
             "https://github.com/foo/bar")
      "URL without credentials unchanged")
  (ok (equal (qlot/utils::scrub-url-credentials "git@github.com:foo/bar")
             "git@github.com:foo/bar")
      "SCP form (no ://) unchanged")
  (ok (null (qlot/utils::scrub-url-credentials nil))
      "nil passes through as NIL")
  ;; @ outside authority must not be stripped
  (ok (equal (qlot/utils::scrub-url-credentials "https://github.com/foo/bar?e=a@b.com")
             "https://github.com/foo/bar?e=a@b.com")
      "@ in query string not stripped")
  ;; A literal @ inside the userinfo (e.g. a token containing @) must be
  ;; fully stripped to the last @ in the authority, leaving no residue
  (ok (equal (qlot/utils::scrub-url-credentials "https://user:p@ss@github.com/foo/bar")
             "https://github.com/foo/bar")
      "@ within userinfo stripped to the last authority @"))

(defun run-git (directory &rest args)
  (string-right-trim
   '(#\Newline #\Return)
   (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                            "-c" "user.name=qlot" "-c" "user.email=qlot@example.invalid"
                            "-c" "commit.gpgsign=false" "-c" "tag.gpgsign=false"
                            args)
                     :output :string
                     :error-output :string)))

(defun resolved-ref (repository &rest args)
  "The commit a qlfile `git` line pointing at REPOSITORY resolves to."
  (let ((source (apply #'make-source :git "app" (uiop:native-namestring repository) args)))
    (qlot/distify/git::load-source-git-version source)
    (source-git-ref source)))

(deftest git-ref-exact-name-tests
  (with-tmp-directory (repo)
    (flet ((commit (message)
             (run-git repo "commit" "--quiet" "--allow-empty" "-m" message)
             (run-git repo "rev-parse" "HEAD")))
      (run-git repo "init" "--quiet")
      (run-git repo "symbolic-ref" "HEAD" "refs/heads/main")
      (let ((old (commit "old"))
            (new (commit "new")))
        ;; These sort before refs/heads/main and refs/tags/v1
        (run-git repo "branch" "backup/main" old)
        (run-git repo "tag" "backup/v1" old)
        (run-git repo "tag" "v1" new)
        (run-git repo "tag" "-a" "-m" "annotated" "v2" new)
        ;; A branch and a tag sharing one name
        (run-git repo "branch" "both" old)
        (run-git repo "tag" "both" new)
        (ok (equal (resolved-ref repo :branch "main") new)
            ":branch is not taken from a branch whose name only ends with it")
        (ok (equal (resolved-ref repo) new)
            "HEAD without :branch or :tag")
        (ok (equal (resolved-ref repo :tag "v1") new)
            ":tag resolves to that tag")
        (ok (equal (resolved-ref repo :tag "v2")
                   (run-git repo "rev-parse" "refs/tags/v2"))
            "an annotated tag resolves to its tag object")
        (ok (equal (resolved-ref repo :branch "both") old)
            ":branch prefers the branch")
        (ok (equal (resolved-ref repo :tag "both") new)
            ":tag prefers the tag")
        (ok (equal (resolved-ref repo :branch "v1") new)
            ":branch naming only a tag still resolves")
        (ok (equal (git-ref (uiop:native-namestring repo) "refs/heads/main") new)
            "a full ref name")
        (dolist (args '((:branch "nothing") (:tag "nothing") (:branch "ain")
                        (:branch "ma*") (:branch "")))
          (ok (handler-case (progn (apply #'resolved-ref repo args) nil)
                (error (e)
                  (search "No git references named" (princ-to-string e))))
              (format nil "~{~S ~S~} does not exist" args)))))))
