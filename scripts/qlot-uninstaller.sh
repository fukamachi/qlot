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
  QLOT_BASE=${QLOT_BASE:-/usr/local}
  QLOT_HOME=${QLOT_HOME:-"$QLOT_BASE/lib/qlot"}
  QLOT_BIN_DIR=${QLOT_BIN_DIR:-"$QLOT_BASE/bin"}
else
  if [ -n "${XDG_DATA_HOME:-}" ]; then
    QLOT_HOME="$XDG_DATA_HOME/qlot"
  else
    QLOT_HOME=${QLOT_HOME:-~/.qlot}
  fi

  if [ -z "${QLOT_BIN_DIR:-}" ]; then
    if [ -n "${XDG_BIN_HOME:-}" ]; then
      QLOT_BIN_DIR="$XDG_BIN_HOME"
    elif check_in_path "$HOME/.local/bin"; then
      QLOT_BIN_DIR="$HOME/.local/bin"
    else
      QLOT_BIN_DIR="$QLOT_HOME/bin"
    fi
  fi
fi
QLOT_HOME=$(strip_trailing_slashes "$QLOT_HOME")

ansi() {
  [ $# -gt 0 ] || return
  printf "\033[%sm" "$@"
}
[ -t 1 ] || ansi() { :; }

# "$QLOT_HOME/bin/qlot" is for backward compatibility
for bin in "$QLOT_BIN_DIR/qlot" "$QLOT_HOME/bin/qlot"; do
  # If QLOT_HOME is a symlink, a real file may belong to the directory it points to
  if [ ! -L "$QLOT_HOME" ] || [ -L "$bin" ]; then
    if is_qlot_command "$bin"; then
      rm -f "$bin"
    fi
  fi
done

# If QLOT_HOME is a symlink, just remove the link
# Otherwise, remove what Qlot installed. Remove the directory if it is then empty.
if [ -L "$QLOT_HOME" ]; then
  rm "$QLOT_HOME"
elif [ -d "$QLOT_HOME" ]; then
  if [ "$(id -u)" -eq 0 ] && is_source_tree "$QLOT_HOME"; then
    : > "$QLOT_HOME/$MARKER"
    remove_legacy_entries "$QLOT_HOME"
    for entry in $SOURCE_ENTRIES "$MARKER"; do
      rm -rf "${QLOT_HOME:?}/$entry"
    done
  fi
  if [ -L "$QLOT_HOME/qlot" ]; then
    rm "$QLOT_HOME/qlot"
  elif is_source_tree "$QLOT_HOME/qlot"; then
    : > "$QLOT_HOME/qlot/$MARKER"
    find "$QLOT_HOME/qlot" -mindepth 1 -maxdepth 1 ! -name "$MARKER" -exec rm -rf {} +
    rm -rf "$QLOT_HOME/qlot"
  fi
  remove_leftovers "$QLOT_HOME/tmp"
  if [ ! -L "$QLOT_HOME/logs" ]; then
    for log in "$QLOT_HOME"/logs/install-*.log; do
      time=${log##*/install-}
      case "${time%.log}" in
        '' | *[!0-9]*) ;;
        *) rm -f "$log" ;;
      esac
    done
  fi
  for dir in "$QLOT_HOME/qlot" "$QLOT_HOME/tmp" "$QLOT_HOME/logs" "$QLOT_HOME/bin" "$QLOT_HOME"; do
    # Only when it is empty
    rmdir "$dir" 2>/dev/null || :
  done
  if [ -d "$QLOT_HOME" ]; then
    echo "Left in '$QLOT_HOME', as Qlot did not install it:"
    find "$QLOT_HOME" -mindepth 1 -maxdepth 1 -exec printf '  %s\n' {} +
  fi
fi

if [ "$(id -u)" -eq 0 ]; then
  REGISTRY_DIR=/usr/local/share/common-lisp/systems
else
  REGISTRY_DIR="${XDG_DATA_HOME:-$HOME/.local/share}/common-lisp/systems"
fi

if [ -L "$REGISTRY_DIR/qlot.asd" ]; then
  rm -f "$REGISTRY_DIR/qlot.asd"
fi

printf "%sQlot has been successfully deleted.%s\n" "$(ansi 32)" "$(ansi 0)"
echo 'Bye!'
