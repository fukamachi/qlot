#!/bin/sh

set -eu

if [ "${1:-}" = "--supports-url-input" ]; then
  printf 'url-input\n'
  exit 0
fi

QLOT_SOURCE_DIR=$(dirname -- "${0%/*}")

ansi() {
  [ $# -gt 0 ] || return
  printf "\033[%sm" "$@"
}
[ -t 1 ] || ansi() { :; }
errmsg() { printf "%sError: %s%s\n" "$(ansi 31)" "$1" "$(ansi 0)"; }

if command -v sbcl >/dev/null 2>&1; then
  lisp="sbcl"
elif command -v ros >/dev/null 2>&1; then
  lisp="ros +Q -L sbcl-bin run --"
else
  errmsg "sbcl is required by Qlot."
  exit 1
fi

if [ -f "$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp" ]; then
  setup_file="$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp"
elif [ -f "$QLOT_SOURCE_DIR/.bundle-libs/bundle.lisp" ]; then
  setup_file="$QLOT_SOURCE_DIR/.bundle-libs/bundle.lisp"
elif [ -f "$QLOT_SOURCE_DIR/.qlot/setup.lisp" ]; then
  setup_file="$QLOT_SOURCE_DIR/.qlot/setup.lisp"
else
  echo "Qlot is not setup yet." >&2
  echo "Run '$QLOT_SOURCE_DIR/scripts/setup.sh' first." >&2
  exit 1
fi

# Absolute, and in Lisp's form of the path under MSYS2
lisp_source_dir=$(CDPATH='' cd -- "$QLOT_SOURCE_DIR" && pwd)
if command -v cygpath >/dev/null 2>&1; then
  lisp_source_dir=$(cygpath -m "$lisp_source_dir")
fi

# The central registry takes precedence over the source registry, which may hold
# the qlot.asd of another Qlot.
exec $lisp --noinform --no-sysinit --no-userinit --non-interactive \
  --eval '(require :asdf)' \
  --eval "(push #P\"$lisp_source_dir/\" asdf:*central-registry*)" \
  --load "$setup_file" \
  --eval "(asdf:load-asd #P\"$lisp_source_dir/qlot.asd\")" \
  --eval '(let ((*standard-output* (make-broadcast-stream)) (*trace-output* (make-broadcast-stream))) (handler-bind (#+sbcl (sb-kernel:redefinition-warning (function muffle-warning))) (asdf:load-system :qlot/fetch)))' \
  --eval '(qlot/fetch::main)' -- "$@"
