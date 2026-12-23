#!/bin/sh

set -e

QLOT_SOURCE_DIR=$(dirname -- "${0%/*}")

ansi() {
  [ $# -gt 0 ] || return
  printf "\033[%sm" "$@"
}
if ! [ -t 1 ]; then
  ansi() { :; }
  export QLOT_NO_TERMINAL=1
fi
errmsg() { printf "%sError: %s%s\n" "$(ansi 31)" "$1" "$(ansi 0)"; }

# shellcheck disable=SC2153
if [ "$LISP" = "" ]; then
  if command -v sbcl >/dev/null 2>&1; then
    lisp="sbcl"
  elif command -v ros >/dev/null 2>&1; then
    lisp="ros"
  elif command -v ecl >/dev/null 2>&1; then
    lisp="ecl"
  elif command -v clasp >/dev/null 2>&1; then
    lisp="clasp"
  elif command -v abcl >/dev/null 2>&1; then
    lisp="abcl"
  else
    errmsg "A Lisp implementation is required to run Qlot."
    exit 1
  fi
else
  lisp="$LISP"
fi

case "$lisp" in
  ros)
    lisp_cmd="ros +Q -L sbcl-bin run --"
    lisp_init_options="--noinform --no-sysinit --no-userinit --non-interactive"
    eval_option="--eval"
    ;;
  sbcl)
    lisp_cmd="sbcl"
    lisp_init_options="--noinform --no-sysinit --no-userinit --non-interactive"
    eval_option="--eval"
    ;;
  ecl)
    lisp_cmd="ecl"
    lisp_init_options="-norc"
    eval_option="-eval"
    ;;
  clasp)
    lisp_cmd="clasp"
    lisp_init_options="--noinform --norc --non-interactive"
    eval_option="-e"
    ;;
  clisp)
    lisp_cmd="clisp"
    lisp_init_options="-norc --quiet --silent -on-error exit"
    eval_option="-x"
    ;;
  abcl)
    lisp_cmd="abcl"
    lisp_init_options="--noinform --noinit --nosystem"
    eval_option="--eval"
    ;;
  *)
    lisp_cmd="$lisp"
    ;;
esac

if [ "$QLOT_SETUP_FILE" = "" ]; then
  if [ -f "$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp" ]; then
    QLOT_SETUP_FILE="$QLOT_SOURCE_DIR/.bundle-libs/setup.lisp"
  elif [ -f "$QLOT_SOURCE_DIR/.bundle-libs/bundle.lisp" ]; then
    QLOT_SETUP_FILE="$QLOT_SOURCE_DIR/.bundle-libs/bundle.lisp"
  elif [ -f "$QLOT_SOURCE_DIR/.qlot/setup.lisp" ]; then
    QLOT_SETUP_FILE="$QLOT_SOURCE_DIR/.qlot/setup.lisp"
  else
    echo "Qlot is not setup yet." >&2
    echo "Run '$QLOT_SOURCE_DIR/scripts/setup.sh' first." >&2
    exit 1
  fi
elif [ "$(basename "$QLOT_SETUP_FILE")" = "bundle.lisp" ] && [ ! -f "$QLOT_SETUP_FILE" ]; then
  QLOT_SETUP_FILE="$(dirname "$QLOT_SETUP_FILE")"/setup.lisp
fi

if [ ! -f "$QLOT_SETUP_FILE" ]; then
  echo "$QLOT_SETUP_FILE doesn't exist"
  exit 1
fi

# Absolute, as Qlot changes the current directory to the project root.
lisp_source_dir=$(CDPATH='' cd -- "$QLOT_SOURCE_DIR" && pwd)
# Under MSYS2, Lisp doesn't understand the shell's paths inside a form.
if command -v cygpath >/dev/null 2>&1; then
  lisp_source_dir=$(cygpath -m "$lisp_source_dir")
  lisp_setup_file=$(cygpath -m "$QLOT_SETUP_FILE")
else
  lisp_setup_file=$QLOT_SETUP_FILE
fi

# The central registry takes precedence over the source registry, which may hold
# the qlot.asd of another Qlot. Set it first: loading the setup file looks for qlot.
# shellcheck disable=SC2086
exec $lisp_cmd $lisp_init_options \
  "$eval_option" "(require :asdf)" \
  "$eval_option" "(push #P\"$lisp_source_dir/\" asdf:*central-registry*)" \
  "$eval_option" "(let (*load-verbose*) (load \"$lisp_setup_file\"))" \
  "$eval_option" "(let (*load-verbose*) (asdf:load-asd #P\"$lisp_source_dir/qlot.asd\"))" \
  "$eval_option" '(let ((*standard-output* (make-broadcast-stream)) (*trace-output* (make-broadcast-stream))) (asdf:load-system :qlot/cli))' \
  "$eval_option" '(qlot/cli:main)' -- "$@"
