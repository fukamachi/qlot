#!/bin/sh

set -eux

QLOT2_SOURCE_DIR=$(realpath "$(dirname -- "${0%/*}")")

ansi() {
  [ $# -gt 0 ] || return
  printf "\033[%sm" "$@"
}
[ -t 1 ] || ansi() { :; }
errmsg() { printf "%sError: %s%s\n" "$(ansi 31)" "$1" "$(ansi 0)"; }

# Check if a directory is in PATH
check_in_path() {
  case ":$PATH:" in
    *":$1:"*) return 0 ;;
    *) return 1 ;;
  esac
}

if [ "$(id -u)" -eq 0 ]; then
  QLOT2_BASE=${QLOT2_BASE:-/usr/local}
  QLOT2_BIN_DIR=${QLOT2_BIN_DIR:-$QLOT2_BASE/bin}
else
  if [ -z "${QLOT2_BIN_DIR:-}" ]; then
    if [ -n "${XDG_BIN_HOME:-}" ]; then
      QLOT2_BIN_DIR="$XDG_BIN_HOME"
    elif check_in_path "$HOME/.local/bin"; then
      QLOT2_BIN_DIR="$HOME/.local/bin"
    elif [ -n "${XDG_DATA_HOME:-}" ]; then
      QLOT2_BIN_DIR="$XDG_DATA_HOME/qlot2/bin"
    else
      QLOT2_BIN_DIR="${QLOT2_HOME:-$HOME/.qlot2}/bin"
    fi
  fi
fi

mkdir -p "$QLOT2_BIN_DIR"

# Check that Qlot is setup
if [ ! -f "$QLOT2_SOURCE_DIR/.bundle-libs/setup.lisp" ] && \
   [ ! -f "$QLOT2_SOURCE_DIR/.bundle-libs/bundle.lisp" ] && \
   [ ! -f "$QLOT2_SOURCE_DIR/.qlot/setup.lisp" ]; then
  errmsg "Qlot isn't setup yet. Run 'scripts/setup.sh' first."
  exit 1
fi

is_qlot_tree() {
  [ "$1" = "$QLOT2_SOURCE_DIR" ] ||
    { [ -f "$1/scripts/qlot-installer.sh" ] &&
      grep -q '^(defsystem "qlot"' "$1/qlot.asd" 2>/dev/null; }
}

is_legacy_qlot_command() {
  [ -f "$1" ] || return 1
  tree=$(sed -n 's|^exec \(/.*\)/scripts/run\.sh "\$@"$|\1|p' "$1")
  [ -n "$tree" ] && is_qlot_tree "$tree" || return 1
  if printf '#!/bin/sh\nexec %s/scripts/run.sh "$@"\n' "$tree" | cmp -s - "$1"; then
    return 0
  fi
  for setup in .bundle-libs/setup.lisp .bundle-libs/bundle.lisp .qlot/setup.lisp; do
    if printf '#!/bin/sh\nexport QLOT_SETUP_FILE=%s/%s\nexec %s/scripts/run.sh "$@"\n' \
         "$tree" "$setup" "$tree" | cmp -s - "$1"; then
      return 0
    fi
  done
  return 1
}

is_qlot_command() {
  if [ -L "$1" ]; then
    target=$(realpath "$1") || return 1
    [ -f "$target" ] || return 1
    case "$target" in
      */bin/qlot2) is_qlot_tree "${target%/bin/qlot2}" ;;
      *) return 1 ;;
    esac
  else
    is_legacy_qlot_command "$1"
  fi
}

command_path="$QLOT2_BIN_DIR/qlot2"
if { [ -e "$command_path" ] || [ -L "$command_path" ]; } && ! is_qlot_command "$command_path"; then
  errmsg "'$command_path' was not installed by Qlot. Move it away, or set QLOT2_BIN_DIR."
  exit 1
fi
ln -sf "$QLOT2_SOURCE_DIR/bin/qlot2" "$command_path"
