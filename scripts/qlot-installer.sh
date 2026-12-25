#!/bin/sh

set -eu

VERSION=${VERSION:-heads/master}
QLOT_ARCHIVE=${QLOT_ARCHIVE:-https://github.com/fukamachi/qlot/archive/refs/$VERSION.tar.gz}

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

if [ "$(id -u)" -eq 0 ]; then
  QLOT_BASE=${QLOT_BASE:-/usr/local}
  QLOT_HOME=${QLOT_HOME:-"$QLOT_BASE/lib/qlot"}
  QLOT_BIN_DIR=${QLOT_BIN_DIR:-"$QLOT_BASE/bin"}
  QLOT_SOURCE_DIR="$QLOT_HOME"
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
  QLOT_TMP_DIR="$QLOT_HOME/tmp"
  QLOT_SOURCE_DIR=${QLOT_SOURCE_DIR:-"$QLOT_HOME/qlot"}
  QLOT_LOGS_DIR="$QLOT_HOME/logs"
fi
QLOT_SOURCE_DIR=$(strip_trailing_slashes "$QLOT_SOURCE_DIR")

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
    --eval '(require :asdf)' --eval "(asdf:load-asd \"$QLOT_SOURCE_DIR/qlot.asd\")" \
    --eval '(progn (princ (asdf:component-version (asdf:find-system :qlot))) (fresh-line))'
}

check_requirement "curl" "wget"
check_requirement "tar"

success 'Welcome to Qlot automatic installer!'
echo ''
echo "Installation path: $QLOT_HOME"

if [ "$(id -u)" -eq 0 ]; then
  # QLOT_HOME is QLOT_SOURCE_DIR here, and may be a broken link or a file to replace
  mkdir -p "$(dirname -- "$QLOT_SOURCE_DIR")"
  QLOT_TMP_DIR=$(mktemp -d "${TMPDIR:-/tmp}/qlot-installer.XXXXXX")
  QLOT_LOGS_DIR="$QLOT_TMP_DIR/logs"
else
  mkdir -p "$QLOT_HOME"
  mkdir -p "$QLOT_TMP_DIR"
fi

#
# Download

printf "Downloading an archive from '%s'..." "$QLOT_ARCHIVE"
download_status=0
if command -v curl >/dev/null 2>&1; then
  curl -fsSL "$QLOT_ARCHIVE" -o "$QLOT_TMP_DIR/qlot.tar.gz" || download_status=$?
else
  wget -q "$QLOT_ARCHIVE" -O "$QLOT_TMP_DIR/qlot.tar.gz" || download_status=$?
fi
if [ "$download_status" -ne 0 ]; then
  echo ''
  # wget creates the file even when it fails
  rm -f "$QLOT_TMP_DIR/qlot.tar.gz"
  errmsg "Failed to download an archive from '$QLOT_ARCHIVE'."
  exit "$download_status"
fi

extract_dir=$(mktemp -d "$QLOT_TMP_DIR/extract.XXXXXX")
tar zxf "$QLOT_TMP_DIR/qlot.tar.gz" -C "$extract_dir"
new_source_dir=$(find "$extract_dir" -maxdepth 1 -mindepth 1 -type d -name "qlot*")

echo "done"

if [ ! -d "$new_source_dir" ]; then
  errmsg "No directory of Qlot is found in the archive."
  exit 1
fi

if [ -L "$QLOT_SOURCE_DIR" ]; then
  notice "Replacing '$QLOT_SOURCE_DIR', a link to '$(readlink "$QLOT_SOURCE_DIR")'."
  rm -f "$QLOT_SOURCE_DIR"
elif [ -d "$QLOT_SOURCE_DIR" ]; then
  rm -rf "${QLOT_SOURCE_DIR:?}"
elif [ -e "$QLOT_SOURCE_DIR" ]; then
  notice "Replacing '$QLOT_SOURCE_DIR', a file."
  rm -f "$QLOT_SOURCE_DIR"
fi
mv "$new_source_dir" "$QLOT_SOURCE_DIR"

#
# Setup

cd "$QLOT_SOURCE_DIR"

mkdir -p "$QLOT_LOGS_DIR"
install_log_path="$QLOT_LOGS_DIR/install-$(date '+%s').log"
echo "Setting it up. This may take a while..."
# Keep `set -e` from ending the script before the failure is reported
setup_success=0
scripts/setup.sh > "$install_log_path" 2>&1 || setup_success=$?

if [ "$setup_success" -ne 0 ]; then
  errmsg "Setup process is failed. See '$install_log_path' for the detailed logs."
  errmsg "If it can be a bug, please report an issue at https://github.com/fukamachi/qlot/issues."
  exit "$setup_success"
fi

install_success=0
QLOT_BIN_DIR="$QLOT_BIN_DIR" scripts/install.sh >> "$install_log_path" 2>&1 || install_success=$?

if [ "$install_success" -ne 0 ]; then
  errmsg "Install process is failed. See '$install_log_path' for the detailed logs."
  errmsg "If it can be a bug, please report an issue at https://github.com/fukamachi/qlot/issues."
  exit "$install_success"
fi

rm -rf "$QLOT_TMP_DIR"

echo ''
success "Qlot v$(qlot_version) has been successfully installed under '$QLOT_HOME'."
echo ''

if [ "$(id -u)" -ne 0 ]; then
  if ! check_in_path "$QLOT_BIN_DIR"; then
    echo "$(ansi 33)The executable script is located at '$QLOT_BIN_DIR/qlot2'.$(ansi 0)"
    echo "To make it runnable by your shell, please add '$QLOT_BIN_DIR' to '\$PATH'."
    echo ''
    echo "    export PATH=\"$QLOT_BIN_DIR:\$PATH\""
    echo ''
  fi
fi
echo 'Enjoy!'
