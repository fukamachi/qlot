#!/bin/sh

set -eu

# Check if a directory is in PATH
check_in_path() {
  case ":$PATH:" in
    *":$1:"*) return 0 ;;
    *) return 1 ;;
  esac
}

# A path with a trailing slash means what a link points to, not the link
strip_trailing_slashes() {
  path=$1
  while :; do
    case "$path" in
      ?*/) path=${path%/} ;;
      *) break ;;
    esac
  done
  printf '%s\n' "$path"
}

# What a Qlot source tree holds at its top, in any 1.8 version, and what the setup adds
SOURCE_ENTRIES='.bundle-libs .dockerignore .gitattributes .github .gitignore .mallet.lisp .qlot
  Dockerfile LICENSE.txt Makefile README.markdown bin local-init qlfile qlfile.lock
  qlot-tests.asd qlot.asd quicklisp-client roswell scripts src tests'

LEGACY_SOURCE_ENTRIES='.gitmodules .travis.yml add.lisp bundle.lisp cli.lisp color.lisp
  distify.lisp distify errors.lisp fetch.lisp http.lisp install.lisp install logger.lisp
  main.lisp parser.lisp proxy.lisp quicklisp secure-downloader.lisp server.lisp source.lisp
  source utils.lisp utils'

remove_legacy_entries() {
  if [ -e "$1/src" ] || [ -L "$1/src" ] ||
    ! grep -Eq '^[[:space:]]*:version "(1\.2\.(9|1[0-6])|1\.3\.[0-3])"' "$1/qlot.asd" 2>/dev/null; then
    return 0
  fi
  for entry in $LEGACY_SOURCE_ENTRIES; do
    rm -rf "${1:?}/$entry"
  done
}

# The scripts write this file in a source tree before they change its entries. After an
# interrupted run, it still identifies the tree.
MARKER=.qlot-incomplete

# The installer never makes a Git repository. A clone of Qlot is not its tree.
is_source_tree() {
  [ ! -e "$1/.git" ] || return 1
  [ ! -f "$1/$MARKER" ] || return 0
  [ -f "$1/scripts/qlot-installer.sh" ] && [ -f "$1/qlot.asd" ] &&
    grep -q '^(defsystem "qlot"' "$1/qlot.asd"
}

# Qlot installs a link, and up to 1.7.2 a script
is_qlot_command() {
  [ -L "$1" ] || grep -q '^exec [^"].*/scripts/run\.sh "\$@"$' "$1" 2>/dev/null
}

# Remove the archive that an interrupted installation left in the directory $1.
# Remove its extracted directories too. Keep one that has a file from elsewhere.
remove_leftovers() {
  [ ! -L "$1" ] || return 0
  for left in "$1"/qlot* "$1"/extract.??????; do
    if [ -L "$left" ] || [ ! -d "$left" ]; then
      continue
    fi
    case "${left##*/}" in
      extract.*) base=$left; top=. ;;
      *) base=$1; top=./${left##*/} ;;
    esac
    others=$({
      tar tzf "$1/qlot.tar.gz" 2>/dev/null || :
      echo ''
      (CDPATH='' cd -- "$base" && find "$top" ! -type d) || echo unreadable
    } | sed 's|^\./||' | awk '
      !listed && $0 == "" { listed = 1; next }
      !listed { archived[$0]; next }
      !($0 in archived)')
    [ -n "$others" ] || rm -rf "$left"
  done
  if [ -f "$1/qlot.tar.gz" ] || [ -L "$1/qlot.tar.gz" ]; then
    rm -f "$1/qlot.tar.gz"
  fi
}

if [ "$(id -u)" -eq 0 ]; then
  QLOT2_BASE=${QLOT2_BASE:-/usr/local}
  QLOT2_HOME=${QLOT2_HOME:-"$QLOT2_BASE/lib/qlot2"}
  QLOT2_BIN_DIR=${QLOT2_BIN_DIR:-"$QLOT2_BASE/bin"}
else
  if [ -n "${XDG_DATA_HOME:-}" ]; then
    QLOT2_HOME="$XDG_DATA_HOME/qlot2"
  else
    QLOT2_HOME=${QLOT2_HOME:-~/.qlot2}
  fi

  if [ -z "${QLOT2_BIN_DIR:-}" ]; then
    if [ -n "${XDG_BIN_HOME:-}" ]; then
      QLOT2_BIN_DIR="$XDG_BIN_HOME"
    elif check_in_path "$HOME/.local/bin"; then
      QLOT2_BIN_DIR="$HOME/.local/bin"
    else
      QLOT2_BIN_DIR="$QLOT2_HOME/bin"
    fi
  fi
fi
QLOT2_HOME=$(strip_trailing_slashes "$QLOT2_HOME")
if [ "$(id -u)" -eq 0 ]; then
  QLOT2_SOURCE_DIR="$QLOT2_HOME/qlot2"
else
  QLOT2_SOURCE_DIR=$(strip_trailing_slashes "${QLOT2_SOURCE_DIR:-$QLOT2_HOME/qlot2}")
  case "$QLOT2_HOME/" in
    "$QLOT2_SOURCE_DIR"/*)
      printf '%s\n' "QLOT2_SOURCE_DIR '$QLOT2_SOURCE_DIR' must not hold QLOT2_HOME '$QLOT2_HOME'." >&2
      exit 1 ;;
  esac
fi

ansi() {
  [ $# -gt 0 ] || return
  printf "\033[%sm" "$@"
}
[ -t 1 ] || ansi() { :; }

if [ "$(id -u)" -ne 0 ]; then
  if [ ! -L "$QLOT2_SOURCE_DIR" ] && [ -d "$QLOT2_SOURCE_DIR" ] &&
     grep -Eq '^[[:space:]]*:version "1\.' "$QLOT2_SOURCE_DIR/qlot.asd" 2>/dev/null; then
    echo "Leaving Qlot 1.x in '$QLOT2_SOURCE_DIR'."
    exit 0
  fi
  local_bin="$HOME/.local/bin/qlot2"
  if [ -L "$local_bin" ] && [ -d "$QLOT2_SOURCE_DIR" ] &&
     [ "$(readlink "$local_bin")" = "$(cd "$QLOT2_SOURCE_DIR" && pwd -P)/bin/qlot2" ]; then
    rm "$local_bin"
  fi
fi

for bin in "$QLOT2_BIN_DIR/qlot2" "$QLOT2_HOME/bin/qlot2"; do
  if [ ! -L "$QLOT2_HOME" ] || [ -L "$bin" ]; then
    if is_qlot_command "$bin"; then
      rm -f "$bin"
    fi
  fi
done

remove_source_dir() {
  if [ -L "$QLOT2_SOURCE_DIR" ]; then
    rm "$QLOT2_SOURCE_DIR"
  elif is_source_tree "$QLOT2_SOURCE_DIR"; then
    : > "$QLOT2_SOURCE_DIR/$MARKER"
    find "$QLOT2_SOURCE_DIR" -mindepth 1 -maxdepth 1 ! -name "$MARKER" -exec rm -rf {} +
    rm -rf "$QLOT2_SOURCE_DIR"
  fi
}

if [ -L "$QLOT2_HOME" ]; then
  if home_target=$(CDPATH='' cd -- "$QLOT2_HOME" 2>/dev/null && pwd -P); then
    if [ ! -L "$QLOT2_SOURCE_DIR" ] && [ -d "$QLOT2_SOURCE_DIR" ]; then
      source_path=$(CDPATH='' cd -- "$QLOT2_SOURCE_DIR" && pwd -P)
    elif source_parent=$(CDPATH='' cd -- "$(dirname -- "$QLOT2_SOURCE_DIR")" 2>/dev/null && pwd -P); then
      source_path="$source_parent/$(basename -- "$QLOT2_SOURCE_DIR")"
    else
      source_path="$home_target"
    fi
    case "$source_path/" in
      "${home_target%/}/"*) ;;
      *)
        case "$home_target/" in
          "$source_path/"*) ;;
          *) remove_source_dir ;;
        esac ;;
    esac
  else
    remove_source_dir
  fi
  rm "$QLOT2_HOME"
elif [ -d "$QLOT2_HOME" ]; then
  if [ "$(id -u)" -eq 0 ] && is_source_tree "$QLOT2_HOME"; then
    : > "$QLOT2_HOME/$MARKER"
    remove_legacy_entries "$QLOT2_HOME"
    for entry in $SOURCE_ENTRIES "$MARKER"; do
      rm -rf "${QLOT2_HOME:?}/$entry"
    done
  fi
  remove_source_dir
  remove_leftovers "$QLOT2_HOME/tmp"
  if [ ! -L "$QLOT2_HOME/logs" ]; then
    for log in "$QLOT2_HOME"/logs/install-*.log; do
      time=${log##*/install-}
      case "${time%.log}" in
        '' | *[!0-9]*) ;;
        *) rm -f "$log" ;;
      esac
    done
  fi
  for dir in "$QLOT2_HOME/qlot2" "$QLOT2_HOME/tmp" "$QLOT2_HOME/logs" "$QLOT2_HOME/bin" "$QLOT2_HOME"; do
    # Only when it is empty
    rmdir "$dir" 2>/dev/null || :
  done
  if [ -d "$QLOT2_HOME" ]; then
    echo "Left in '$QLOT2_HOME', as Qlot did not install it:"
    find "$QLOT2_HOME" -mindepth 1 -maxdepth 1 -exec printf '  %s\n' {} +
  fi
elif [ ! -e "$QLOT2_HOME" ]; then
  remove_source_dir
fi

printf "%sQlot has been successfully deleted.%s\n" "$(ansi 32)" "$(ansi 0)"
echo 'Bye!'
