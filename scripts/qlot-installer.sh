#!/bin/sh

set -eu

VERSION=${VERSION:-heads/next}
QLOT2_ARCHIVE=${QLOT2_ARCHIVE:-https://github.com/fukamachi/qlot/archive/refs/$VERSION.tar.gz}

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
  remove_leftovers "$1/tmp"
  rmdir "$1/tmp" 2>/dev/null || :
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
  QLOT2_SOURCE_DIR="$QLOT2_HOME"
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
  QLOT2_TMP_DIR="$QLOT2_HOME/tmp"
  QLOT2_SOURCE_DIR=${QLOT2_SOURCE_DIR:-"$QLOT2_HOME/qlot2"}
  QLOT2_LOGS_DIR="$QLOT2_HOME/logs"
fi
QLOT2_SOURCE_DIR=$(strip_trailing_slashes "$QLOT2_SOURCE_DIR")

ansi() {
  [ $# -gt 0 ] || return
  printf "\033[%sm" "$@"
}
[ -t 1 ] || ansi() { :; }
errmsg() { printf "%sError: %s%s\n" "$(ansi 31 1)" "$1" "$(ansi 0)"; }
notice() { printf "%s%s%s\n" "$(ansi 33)" "$1" "$(ansi 0)"; }
success() { printf "%s%s%s\n" "$(ansi 32)" "$1" "$(ansi 0)"; }

check_requirement() {
  for cmd in "$@"
  do
    if command -v "$cmd" >/dev/null 2>&1; then
      return
    fi
  done
  if [ $# -eq 1 ]; then
    errmsg "$1 is required to install Qlot"
  else
    all_cmds=$(printf '%s, ' "$@")
    errmsg "One of ${all_cmds%, } is required to install Qlot"
  fi
  exit 1
}

if command -v sbcl >/dev/null 2>&1; then
  lisp="sbcl"
elif command -v ros >/dev/null 2>&1; then
  lisp="ros +Q -L sbcl-bin run --"
else
  errmsg "sbcl is required to setup Qlot."
  exit 1
fi

qlot_version() {
  $lisp --noinform --no-sysinit --no-userinit --non-interactive \
    --eval '(require :asdf)' --eval "(asdf:load-asd \"$QLOT2_SOURCE_DIR/qlot.asd\")" \
    --eval '(progn (princ (asdf:component-version (asdf:find-system :qlot))) (fresh-line))'
}

check_requirement "curl" "wget"
check_requirement "tar"

check_source_dir() {
  if [ "$(id -u)" -ne 0 ] && [ ! -L "$QLOT2_SOURCE_DIR" ] && [ -d "$QLOT2_SOURCE_DIR" ] &&
     grep -Eq '^[[:space:]]*:version "1\.' "$QLOT2_SOURCE_DIR/qlot.asd" 2>/dev/null; then
    errmsg "'$QLOT2_SOURCE_DIR' holds Qlot 1.x. Set another QLOT2_SOURCE_DIR."
    exit 1
  fi
  if [ ! -L "$QLOT2_SOURCE_DIR" ] && [ -d "$QLOT2_SOURCE_DIR" ] &&
     ! is_source_tree "$QLOT2_SOURCE_DIR" && [ -n "$(ls -A "$QLOT2_SOURCE_DIR")" ]; then
    errmsg "'$QLOT2_SOURCE_DIR' is not empty and was not installed by this installer. Move it away, or set another directory."
    exit 1
  fi
}

# Check this before the first change
check_source_dir
if [ "$(id -u)" -ne 0 ]; then
  case "$QLOT2_HOME/" in
    "$QLOT2_SOURCE_DIR"/*)
      errmsg "QLOT2_SOURCE_DIR '$QLOT2_SOURCE_DIR' must not hold QLOT2_HOME '$QLOT2_HOME'."
      exit 1
      ;;
  esac
fi
if [ -f "$QLOT2_BIN_DIR/qlot2" ] && ! is_qlot_command "$QLOT2_BIN_DIR/qlot2"; then
  errmsg "'$QLOT2_BIN_DIR/qlot2' was not installed by Qlot. Move it away, or set QLOT2_BIN_DIR."
  exit 1
fi

if ! mkdir -p "$QLOT2_BIN_DIR" || [ ! -w "$QLOT2_BIN_DIR" ] || [ ! -x "$QLOT2_BIN_DIR" ]; then
  errmsg "Cannot write to bin directory '$QLOT2_BIN_DIR'."
  exit 1
fi

success 'Welcome to Qlot automatic installer!'
echo ''
echo "Installation path: $QLOT2_HOME"

if [ "$(id -u)" -eq 0 ]; then
  mkdir -p "$(dirname -- "$QLOT2_SOURCE_DIR")"
  QLOT2_TMP_DIR=$(mktemp -d "${TMPDIR:-/tmp}/qlot-installer.XXXXXX")
  QLOT2_LOGS_DIR="$QLOT2_TMP_DIR/logs"
else
  mkdir -p "$QLOT2_HOME"
  mkdir -p "$QLOT2_TMP_DIR"
  remove_leftovers "$QLOT2_TMP_DIR"
fi

#
# Download

printf "Downloading an archive from '%s'..." "$QLOT2_ARCHIVE"
download_status=0
if command -v curl >/dev/null 2>&1; then
  curl -fsSL "$QLOT2_ARCHIVE" -o "$QLOT2_TMP_DIR/qlot.tar.gz" || download_status=$?
else
  wget -q "$QLOT2_ARCHIVE" -O "$QLOT2_TMP_DIR/qlot.tar.gz" || download_status=$?
fi
if [ "$download_status" -ne 0 ]; then
  echo ''
  # wget creates the file even when it fails
  rm -f "$QLOT2_TMP_DIR/qlot.tar.gz"
  errmsg "Failed to download an archive from '$QLOT2_ARCHIVE'."
  exit "$download_status"
fi

extract_dir=$(mktemp -d "$QLOT2_TMP_DIR/extract.XXXXXX")
trap 'rm -rf "$extract_dir"' EXIT
trap 'exit 1' HUP INT TERM
tar zxf "$QLOT2_TMP_DIR/qlot.tar.gz" -C "$extract_dir"
new_source_dir=$(find "$extract_dir" -maxdepth 1 -mindepth 1 -type d -name "qlot*")

echo "done"

if [ ! -d "$new_source_dir" ]; then
  errmsg "No directory of Qlot is found in the archive."
  exit 1
fi

if [ ! -f "$new_source_dir/bin/qlot2" ] || [ ! -x "$new_source_dir/bin/qlot2" ]; then
  errmsg "The archive does not contain the Qlot 2 command. Select a Qlot 2 archive."
  exit 1
fi

mkdir -p "$QLOT2_LOGS_DIR"
install_log_path="$QLOT2_LOGS_DIR/install-$(date '+%s').log"
echo "Setting it up. This may take a while..."

setup_failed() {
  errmsg "Setup process is failed. See '$install_log_path' for the detailed logs."
  errmsg "If it can be a bug, please report an issue at https://github.com/fukamachi/qlot/issues."
}

setup_interrupted() {
  if [ -n "${!:-}" ]; then
    kill "$!" 2>/dev/null || :
    wait "$!" 2>/dev/null || :
  fi
  setup_failed
  exit 1
}

: > "$install_log_path"
trap setup_interrupted HUP INT TERM
(cd "$new_source_dir" && exec sh scripts/setup.sh) >> "$install_log_path" 2>&1 &
setup_success=0
wait "$!" || setup_success=$?
trap 'exit 1' HUP INT TERM
if [ "$setup_success" -ne 0 ]; then
  setup_failed
  exit "$setup_success"
fi
rm -f "$new_source_dir/.qlot/qlot.conf"

check_source_dir
if [ -L "$QLOT2_SOURCE_DIR" ]; then
  notice "Replacing '$QLOT2_SOURCE_DIR', a link to '$(readlink "$QLOT2_SOURCE_DIR")'."
  rm -f "$QLOT2_SOURCE_DIR"
elif [ -d "$QLOT2_SOURCE_DIR" ]; then
  : > "$QLOT2_SOURCE_DIR/$MARKER"
  if [ "$(id -u)" -eq 0 ]; then
    remove_legacy_entries "$QLOT2_SOURCE_DIR"
    for entry in $SOURCE_ENTRIES; do
      rm -rf "${QLOT2_SOURCE_DIR:?}/$entry"
    done
  else
    find "$QLOT2_SOURCE_DIR" -mindepth 1 -maxdepth 1 ! -name "$MARKER" -exec rm -rf {} +
  fi
elif [ -e "$QLOT2_SOURCE_DIR" ]; then
  notice "Replacing '$QLOT2_SOURCE_DIR', a file."
  rm -f "$QLOT2_SOURCE_DIR"
fi
if [ ! -d "$QLOT2_SOURCE_DIR" ]; then
  mkdir "$QLOT2_SOURCE_DIR"
  # Other users run the Qlot that root installs
  [ "$(id -u)" -ne 0 ] || chmod 755 "$QLOT2_SOURCE_DIR"
fi
: > "$QLOT2_SOURCE_DIR/$MARKER"
for entry in "$new_source_dir"/.[!.]* "$new_source_dir"/*; do
  if [ -e "$entry" ] || [ -L "$entry" ]; then
    rm -rf "${QLOT2_SOURCE_DIR:?}/${entry##*/}"
    mv "$entry" "$QLOT2_SOURCE_DIR/"
  fi
done
rm -f "$QLOT2_SOURCE_DIR/$MARKER"

cd "$QLOT2_SOURCE_DIR"

install_success=0
QLOT2_BIN_DIR="$QLOT2_BIN_DIR" scripts/install.sh >> "$install_log_path" 2>&1 || install_success=$?

if [ "$install_success" -ne 0 ]; then
  errmsg "Install process is failed. See '$install_log_path' for the detailed logs."
  errmsg "If it can be a bug, please report an issue at https://github.com/fukamachi/qlot/issues."
  exit "$install_success"
fi

if [ "$(id -u)" -eq 0 ]; then
  rm -rf "$QLOT2_TMP_DIR"
else
  rm -rf "$extract_dir"
  rm -f "$QLOT2_TMP_DIR/qlot.tar.gz"
  # Other files may be there
  rmdir "$QLOT2_TMP_DIR" 2>/dev/null || :
fi

trap - EXIT HUP INT TERM

echo ''
success "Qlot v$(qlot_version) has been successfully installed under '$QLOT2_HOME'."
echo ''

if [ "$(id -u)" -ne 0 ]; then
  if ! check_in_path "$QLOT2_BIN_DIR"; then
    echo "$(ansi 33)The executable script is located at '$QLOT2_BIN_DIR/qlot2'.$(ansi 0)"
    echo "To make it runnable by your shell, please add '$QLOT2_BIN_DIR' to '\$PATH'."
    echo ''
    echo "    export PATH=\"$QLOT2_BIN_DIR:\$PATH\""
    echo ''
  fi
fi
echo 'Enjoy!'
