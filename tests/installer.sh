#!/bin/sh

# Tests of scripts/qlot-installer.sh and scripts/qlot-uninstaller.sh.
#
#   sh tests/installer.sh        Try each case with a small stub archive (no network)
#   sh tests/installer.sh real   Install this checkout twice (needs the network and sbcl)
#
# Every case runs in a throwaway HOME with a clean environment. `id -u` is always a stub, so that
# the result is the same for any user. Never run the uninstaller as uid 0, not even a faked one:
# it removes a file under /usr/local whatever QLOT_BASE is.

# The cases are called by name.
# shellcheck disable=SC2317,SC2329

set -u

ROOT=$(cd "$(dirname -- "$0")/.." && pwd -P) || exit 1
WORK=$(mktemp -d "${TMPDIR:-/tmp}/qlot-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
trap 'exit 1' HUP INT TERM
WORK=$(cd "$WORK" && pwd -P) || exit 1
STUBS="$WORK/stubs"

#
# Fixtures

make_stubs() {
  mkdir "$STUBS"
  cat > "$STUBS/id" <<'STUB'
#!/bin/sh
echo "${FAKE_UID:?}"
STUB
  chmod +x "$STUBS/id"
}

# An archive with a file "version" that holds $1, and the installer that downloads it
make_release() {
  release="$WORK/release-$1"
  mkdir -p "$release/qlot/scripts" "$release/qlot/bin"
  echo "$1" > "$release/qlot/version"
  echo "qlot2 $1" > "$release/qlot/bin/qlot2"
  cat > "$release/qlot/scripts/setup.sh" <<'STUB'
#!/bin/sh
touch setup-done
STUB
  cat > "$release/qlot/scripts/install.sh" <<'STUB'
#!/bin/sh
set -eu
mkdir -p "$QLOT_BIN_DIR"
ln -sf "$(pwd)/bin/qlot2" "$QLOT_BIN_DIR/qlot2"
STUB
  chmod +x "$release/qlot/scripts/setup.sh" "$release/qlot/scripts/install.sh"
  tar czf "$WORK/$1.tar.gz" -C "$release" qlot
  sh "$ROOT/scripts/make-installer.sh" "$1" "file://$WORK/$1.tar.gz" > "$WORK/installer-$1.sh"
}

# A directory that belongs to the user
make_checkout() {
  mkdir -p "$1/bin"
  echo precious > "$1/canary"
  echo "own script" > "$1/bin/qlot2"
}

#
# Running the scripts. Each case has its own $dir, $home and $tmp.

# run UID [NAME=VALUE...] SCRIPT
run() {
  uid=$1
  shift
  echo "+ uid=$uid $*"
  env -i HOME="$home" TMPDIR="$tmp" PATH="$STUBS:/usr/bin:/bin" FAKE_UID="$uid" "$@" > "$dir/out" 2>&1 || {
    status=$?
    cat "$dir/out"
    return "$status"
  }
  cat "$dir/out"
}

install_as() {
  uid=$1
  version=$2
  shift 2
  run "$uid" "$@" sh "$WORK/installer-$version.sh"
}
install_user() { install_as 1000 "$@"; }
install_root() { install_as 0 "$@" QLOT_BASE="$dir/base"; }
uninstall_user() { run 1000 "$@" sh "$ROOT/scripts/qlot-uninstaller.sh"; }

#
# Checks

fail() {
  echo "NG: $*"
  exit 1
}

check_installed() {
  [ ! -L "$1" ] || fail "$1 is a link"
  [ -d "$1" ] || fail "$1 is not a directory"
  [ "$(cat "$1/version")" = "$2" ] || fail "$1 does not hold version $2"
  [ -f "$1/setup-done" ] || fail "$1 is not set up"
}

check_checkout() {
  [ "$(cat "$1/canary")" = precious ] || fail "$1/canary is changed"
  [ "$(cat "$1/bin/qlot2")" = "own script" ] || fail "$1/bin/qlot2 is changed"
  [ "$(find "$1" | wc -l)" -eq 4 ] || fail "$1 has other files than before"
}

# The wording of the output is free. Only the target of a replaced link must be in it.
check_link_target_shown() {
  grep -Fq -- "$1" "$dir/out" || fail "the output does not hold the link's target: $1"
}

check_gone() {
  if [ -e "$1" ] || [ -L "$1" ]; then
    fail "$1 is left"
  fi
}

check_no_temporary_files() {
  [ -z "$(find "$tmp" -name 'qlot-installer.*')" ] || fail "a temporary directory is left"
}

#
# Cases: installation

case_make_installer() {
  printf '%s\n' '#!/bin/sh' '' 'set -eu' '' 'VERSION=refs/tags/1.8.7' \
    'QLOT_ARCHIVE=https://github.com/fukamachi/qlot/releases/download/1.8.7/qlot-1.8.7.tar.gz' '' \
    > "$dir/expected"
  tail -n +7 "$ROOT/scripts/qlot-installer.sh" >> "$dir/expected"
  sh "$ROOT/scripts/make-installer.sh" 1.8.7 > "$dir/actual"
  diff "$dir/expected" "$dir/actual"
}

case_clean() {
  install_user v1
  check_installed "$home/.qlot/qlot" v1
  check_gone "$home/.qlot/tmp"
}

case_second_installation() {
  install_user v1
  install_user v2
  check_installed "$home/.qlot/qlot" v2
}

case_plain_directory() {
  mkdir -p "$home/.qlot/qlot"
  touch "$home/.qlot/qlot/old"
  install_user v1
  check_installed "$home/.qlot/qlot" v1
  check_gone "$home/.qlot/qlot/old"
}

case_link_to_directory() {
  make_checkout "$dir/checkout"
  mkdir "$home/.qlot"
  ln -s "$dir/checkout" "$home/.qlot/qlot"
  install_user v1
  check_installed "$home/.qlot/qlot" v1
  check_checkout "$dir/checkout"
  check_link_target_shown "$dir/checkout"
}

case_link_with_trailing_slashes() {
  make_checkout "$dir/checkout"
  ln -s "$dir/checkout" "$dir/link"
  install_user v1 QLOT_SOURCE_DIR="$dir/link//"
  check_installed "$dir/link" v1
  check_checkout "$dir/checkout"
}

case_link_to_nothing() {
  mkdir "$home/.qlot"
  ln -s "$dir/nothing" "$home/.qlot/qlot"
  install_user v1
  check_installed "$home/.qlot/qlot" v1
  check_gone "$dir/nothing"
  check_link_target_shown "$dir/nothing"
}

case_plain_file() {
  mkdir "$home/.qlot"
  echo file > "$home/.qlot/qlot"
  install_user v1
  check_installed "$home/.qlot/qlot" v1
}

case_leftover_in_tmp() {
  mkdir -p "$home/.qlot/tmp/qlot-old"
  install_user v1
  check_installed "$home/.qlot/qlot" v1
  check_gone "$home/.qlot/tmp"
}

# The old installation stays when the download is broken or holds no Qlot.
case_bad_archive() {
  make_checkout "$dir/checkout"
  mkdir "$home/.qlot" "$dir/other"
  ln -s "$dir/checkout" "$home/.qlot/qlot"
  echo broken > "$dir/broken.tar.gz"
  tar czf "$dir/other.tar.gz" -C "$dir" other
  for name in broken other missing; do
    sh "$ROOT/scripts/make-installer.sh" v1 "file://$dir/$name.tar.gz" > "$dir/installer.sh"
    if run 1000 sh "$dir/installer.sh"; then
      fail "the installer succeeded with the $name archive"
    fi
    [ -L "$home/.qlot/qlot" ] || fail "the link is removed with the $name archive"
    check_checkout "$dir/checkout"
  done
}

case_xdg_data_home() {
  install_user v1 XDG_DATA_HOME="$dir/data"
  check_installed "$dir/data/qlot/qlot" v1
  check_gone "$home/.qlot"
}

case_qlot_home_is_link() {
  mkdir "$dir/target"
  echo precious > "$dir/target/canary"
  ln -s "$dir/target" "$dir/link"
  install_user v1 QLOT_HOME="$dir/link"
  check_installed "$dir/target/qlot" v1
  [ -L "$dir/link" ] || fail "the link is removed"
  [ "$(cat "$dir/target/canary")" = precious ] || fail "canary is changed"

  uninstall_user QLOT_HOME="$dir/link"
  check_gone "$dir/link"
  check_gone "$dir/target/bin/qlot2"
  check_installed "$dir/target/qlot" v1
}

case_dot_qlot_is_link() {
  mkdir "$dir/target"
  echo precious > "$dir/target/canary"
  ln -s "$dir/target" "$home/.qlot"
  install_user v1
  install_user v2
  check_installed "$dir/target/qlot" v2
  [ -L "$home/.qlot" ] || fail "the link is removed"
  [ "$(cat "$dir/target/canary")" = precious ] || fail "canary is changed"
}

case_root() {
  install_root v1
  check_installed "$dir/base/lib/qlot" v1
  install_root v2
  check_installed "$dir/base/lib/qlot" v2
  check_no_temporary_files
}

case_root_link_to_directory() {
  make_checkout "$dir/checkout"
  mkdir -p "$dir/base/lib"
  ln -s "$dir/checkout" "$dir/base/lib/qlot"
  install_root v1
  check_installed "$dir/base/lib/qlot" v1
  check_checkout "$dir/checkout"
  check_link_target_shown "$dir/checkout"
}

case_root_link_to_nothing() {
  mkdir -p "$dir/base/lib"
  ln -s "$dir/nothing" "$dir/base/lib/qlot"
  install_root v1
  check_installed "$dir/base/lib/qlot" v1
  check_gone "$dir/nothing"
}

case_root_plain_file() {
  mkdir -p "$dir/base/lib"
  echo file > "$dir/base/lib/qlot"
  install_root v1
  check_installed "$dir/base/lib/qlot" v1
}

case_root_checkout_in_tmpdir() {
  make_checkout "$tmp/qlot"
  install_root v1
  check_installed "$dir/base/lib/qlot" v1
  check_checkout "$tmp/qlot"
  check_no_temporary_files
}

#
# Cases: uninstallation

case_uninstall() {
  install_user v1
  uninstall_user
  check_gone "$home/.qlot"
}

case_uninstall_linked_source() {
  make_checkout "$dir/checkout"
  mkdir "$home/.qlot"
  ln -s "$dir/checkout" "$home/.qlot/qlot"
  uninstall_user
  check_gone "$home/.qlot"
  check_checkout "$dir/checkout"
}

case_uninstall_linked_home() {
  make_checkout "$dir/checkout"
  ln -s "$dir/checkout" "$dir/link"
  uninstall_user QLOT_HOME="$dir/link"
  check_gone "$dir/link"
  check_checkout "$dir/checkout"
}

case_uninstall_linked_home_with_slash() {
  make_checkout "$dir/checkout"
  ln -s "$dir/checkout" "$dir/link"
  uninstall_user QLOT_HOME="$dir/link/"
  check_gone "$dir/link"
  check_checkout "$dir/checkout"
}

#
# Real installation

case_real() {
  version=$(sed -n 's/^ *:version "\([^"]*\)".*/\1/p' "$ROOT/qlot.asd")
  [ -n "$version" ] || fail "no version is found in qlot.asd"
  mkdir "$dir/qlot"
  tar cf "$dir/checkout.tar" --exclude .git --exclude .qlot --exclude .bundle-libs --exclude .claude -C "$ROOT" .
  tar xf "$dir/checkout.tar" -C "$dir/qlot"
  tar czf "$dir/qlot.tar.gz" -C "$dir" qlot
  sh "$ROOT/scripts/make-installer.sh" real "file://$dir/qlot.tar.gz" > "$dir/installer.sh"
  for time in first second; do
    echo "$time installation"
    run 1000 PATH="$STUBS:$PATH" sh "$dir/installer.sh" || {
      find "$home/.qlot/logs" -type f -exec tail -n 50 {} \;
      fail "the $time installation failed"
    }
    [ ! -L "$home/.qlot/qlot" ] || fail "$home/.qlot/qlot is a link"
    check_gone "$home/.qlot/qlot/from-first"
    # `qlot2 --version` exits with non-zero even when it works. Only what it prints counts.
    run 1000 PATH="$STUBS:$PATH" "$home/.qlot/bin/qlot2" --version || :
    grep -Fq -- "$version" "$dir/out" || fail "qlot2 --version does not print $version"
    # The next installation must replace the directory
    touch "$home/.qlot/qlot/from-first"
  done
}

#
# Main

failed=0
count=0

run_case() {
  count=$((count + 1))
  dir="$WORK/$1"
  home="$dir/home"
  tmp="$dir/tmp"
  mkdir "$dir" "$home" "$tmp"
  # Not in a condition: it would turn off `set -e` inside.
  (set -e; "case_$1") > "$WORK/log" 2>&1
  status=$?
  if [ "$status" -eq 0 ]; then
    echo "ok   $1"
  else
    failed=$((failed + 1))
    echo "FAIL $1"
    sed 's/^/     | /' "$WORK/log"
  fi
}

make_stubs

case "${1:-stub}" in
  stub)
    # `real` uses the sbcl on PATH
    printf '#!/bin/sh\necho stub\n' > "$STUBS/sbcl"
    chmod +x "$STUBS/sbcl"
    make_release v1
    make_release v2
    for name in make_installer clean second_installation plain_directory link_to_directory \
      link_with_trailing_slashes link_to_nothing plain_file leftover_in_tmp bad_archive \
      xdg_data_home qlot_home_is_link dot_qlot_is_link root root_link_to_directory \
      root_link_to_nothing root_plain_file root_checkout_in_tmpdir uninstall \
      uninstall_linked_source uninstall_linked_home uninstall_linked_home_with_slash
    do
      run_case "$name"
    done
    ;;
  real)
    run_case real
    ;;
  *)
    echo "Usage: sh $0 [real]" >&2
    exit 2
    ;;
esac

echo "$((count - failed)) of $count passed"
[ "$failed" -eq 0 ]
