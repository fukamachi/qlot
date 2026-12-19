#!/bin/sh

set -eux

QLOT_SOURCE_DIR=$(realpath "$(dirname -- "${0%/*}")")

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
  errmsg "sbcl is required to setup Qlot."
  exit 1
fi

export QLOT_FETCH=curl

if [ ! -f "$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp" ]; then
  if [ ! -f "$QLOT_SOURCE_DIR/.qlot/setup.lisp" ]; then
    $lisp --noinform --no-sysinit --no-userinit --non-interactive \
      --eval '(require :asdf)' \
      --eval "(asdf:load-asd #P\"$QLOT_SOURCE_DIR/qlot.asd\")" \
      --eval '(asdf:load-system :qlot/install/quicklisp)' \
      --eval "(qlot/install/quicklisp:install-quicklisp \"$QLOT_SOURCE_DIR/.qlot/\")"
    if [ ! -d "$QLOT_SOURCE_DIR/.qlot/dists/quicklisp" ]; then
      $lisp --noinform --no-sysinit --no-userinit --non-interactive \
        --load "$QLOT_SOURCE_DIR/.qlot/setup.lisp" \
        --eval '(ql-dist:install-dist "https://beta.quicklisp.org/dist/quicklisp.txt" :prompt nil)'
    fi
  fi
  # Quicklisp's cl+ssl fails on OpenSSL 4 (issue #363). Delete once Quicklisp ships the fix.
  commit=6f2054573e91fc786baa1284722014cf6e792524
  checksum=b94fb578c57ab73a51105b789cb60ef1373d50328edb1f5cf37ee5189b9e2eca
  if [ ! -d "$QLOT_SOURCE_DIR/.qlot/local-projects/cl-plus-ssl-$commit" ]; then
    url="https://codeload.github.com/cl-plus-ssl/cl-plus-ssl/tar.gz/$commit"
    archive="$QLOT_SOURCE_DIR/.qlot/tmp/cl-plus-ssl.tar.gz"
    if command -v curl >/dev/null; then
      curl -sSfL "$url" -o "$archive"
    else
      wget -q "$url" -O "$archive"
    fi
    if command -v sha256sum >/dev/null; then
      sum=$(sha256sum "$archive")
    else
      sum=$(shasum -a 256 "$archive")
    fi
    if [ "${sum%% *}" != "$checksum" ]; then
      echo "Checksum mismatch: $url" >&2
      exit 1
    fi
    tar xzf "$archive" -C "$QLOT_SOURCE_DIR/.qlot/tmp"
    mv "$QLOT_SOURCE_DIR/.qlot/tmp/cl-plus-ssl-$commit" "$QLOT_SOURCE_DIR/.qlot/local-projects/"
    rm -f "$QLOT_SOURCE_DIR/.qlot/local-projects/system-index.txt"
  fi
fi

if [ -f "$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp" ]; then
  $lisp --noinform --no-sysinit --no-userinit --non-interactive \
    --load "$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp" \
    --eval "(asdf:load-asd #P\"$QLOT_SOURCE_DIR/qlot.asd\")" \
    --eval '(let ((*standard-output* (make-broadcast-stream)) (*trace-output* (make-broadcast-stream))) (mapc (function asdf:load-system) (list :qlot :qlot/subcommands :qlot/cli :qlot/fetch)))'
else
  $lisp --noinform --no-sysinit --no-userinit --non-interactive \
    --load "$QLOT_SOURCE_DIR/.qlot/setup.lisp" \
    --eval "(asdf:load-asd #P\"$QLOT_SOURCE_DIR/qlot.asd\")" \
    --eval '(ql:quickload (list :qlot :qlot/subcommands :qlot/cli :qlot/fetch))'
fi
