(defsystem "qlot-tests"
  :class :package-inferred-system
  :pathname "tests"
  :depends-on ("rove"
               "qlot"
               "qlot-tests/main"
               "qlot-tests/add"
               "qlot-tests/parser"
               "qlot-tests/qlfile-form"
               "qlot-tests/qlfile-version"
               "qlot-tests/proxy"
               "qlot-tests/http"
               "qlot-tests/distify/ql"
               "qlot-tests/distify/git"
               "qlot-tests/distify/http"
               "qlot-tests/distify/github"
               "qlot-tests/distify/github-errors"
               "qlot-tests/distify/dist"
               "qlot-tests/distify/ql-dist"
               "qlot-tests/distify/ultralisp"
               "qlot-tests/distify"
               "qlot-tests/server"
               "qlot-tests/install/quicklisp"
               "qlot-tests/install/cache"
               "qlot-tests/install/retry"
               "qlot-tests/install"
               "qlot-tests/prefetch"
               "qlot-tests/archive-md5"
               "qlot-tests/cache"
               "qlot-tests/delete-links"
               "qlot-tests/cache-core"
               "qlot-tests/cache-releases"
               "qlot-tests/utils"
               "qlot-tests/utils/ql"
               "qlot-tests/utils/asdf"
               "qlot-tests/credentials"
               "qlot-tests/utils/archive"
               "qlot-tests/shell"
               "qlot-tests/bundle"
               "qlot-tests/bundle-conditional"
               "qlot-tests/cli")
  :perform (test-op (op c) (symbol-call :rove :run c)))

;; Tests that require patched quicklisp-client (with *install-release-hook*).
;; These tests verify symlink-based caching which only works with the patched client.
;; CI runs each of the two test systems by itself (.github/workflows/ci.yaml): Rove runs no test
;; for (rove:run :qlot-tests/patched), as neither is named under "qlot-tests/patched/".
(defsystem "qlot-tests/patched"
  :class :package-inferred-system
  :pathname "tests"
  :depends-on ("rove"
               "qlot"
               "qlot-tests/cache-integration"
               "qlot-tests/quicklisp/clean")
  :perform (test-op (op c) (symbol-call :rove :run c)))
