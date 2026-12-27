#!/bin/sh

# Tests of scripts/qlot-installer.sh and scripts/qlot-uninstaller.sh.
#
#   sh tests/installer.sh        Try each case with a small stub archive (no network)
#   sh tests/installer.sh real   Install this checkout twice (needs the network and sbcl)
#
# Every case runs in a throwaway HOME with a clean environment. `id -u` is always a stub, so that
# the result is the same for any user.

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

# The files that tell a Qlot source tree
make_source_tree() {
  mkdir -p "$1/scripts" "$1/bin" "$1/src"
  echo '(defsystem "qlot"' > "$1/qlot.asd"
  touch "$1/scripts/qlot-installer.sh" "$1/.gitignore"
}

# An archive with a file "src/version" that holds $1, and the installer that downloads it
make_release() {
  release="$WORK/release-$1"
  make_source_tree "$release/qlot"
  echo "$1" > "$release/qlot/src/version"
  printf '#!/bin/sh\necho "qlot2 %s"\n' "$1" > "$release/qlot/bin/qlot2"
  chmod +x "$release/qlot/bin/qlot2"
  cat > "$release/qlot/scripts/setup.sh" <<'STUB'
#!/bin/sh
mkdir -p .qlot
touch src/setup-done .qlot/setup.lisp
pwd -P > .qlot/qlot.conf
case ${SETUP_RESULT:-} in
  fail) exit 42 ;;
  HUP|INT|TERM) kill -s "$SETUP_RESULT" "$PPID"; exit 42 ;;
esac
STUB
  cp "$ROOT/scripts/install.sh" "$release/qlot/scripts/install.sh"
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
install_root() { install_as 0 "$@" QLOT2_BASE="$dir/base"; }
uninstall_user() { run 1000 "$@" sh "$ROOT/scripts/qlot-uninstaller.sh"; }
uninstall_root() {
  run 0 QLOT2_BASE="$dir/base" sh "$ROOT/scripts/qlot-uninstaller.sh"
}

#
# Checks

fail() {
  echo "NG: $*"
  exit 1
}

check_installed() {
  [ ! -L "$1" ] || fail "$1 is a link"
  [ -d "$1" ] || fail "$1 is not a directory"
  [ "$(cat "$1/src/version")" = "$2" ] || fail "$1 does not hold version $2"
  [ -f "$1/src/setup-done" ] || fail "$1 is not set up"
  check_gone "$1/.qlot/qlot.conf"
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

# Everything under the given directories: names, links and contents
snapshot() {
  find "$@" -exec ls -ld {} + | awk '{ $2 = $5 = $6 = $7 = $8 = ""; print }' | sort
  find "$@" -type f -exec cksum {} + | sort
}

check_unchanged() {
  snapshot "$1" > "$dir/after"
  diff "$dir/before" "$dir/after" || fail "$1 is changed"
}

make_own_files() {
  mkdir -p "$1/tmp/qlot-notes" "$1/tmp/extract.abcdef" "$1/logs" "$1/bin" "$1/my dir"
  for file in notes .hidden "my dir/a b" tmp/notes tmp/.hidden tmp/qlot-notes/a \
    tmp/extract.abcdef/a logs/install-notes.log logs/other bin/other; do
    echo "own $file" > "$1/$file"
  done
}

check_own_files() {
  for file in notes .hidden "my dir/a b" tmp/notes tmp/.hidden tmp/qlot-notes/a \
    tmp/extract.abcdef/a logs/install-notes.log logs/other bin/other; do
    [ "$(cat "$1/$file")" = "own $file" ] || fail "$1/$file is changed"
  done
}

# The files of an installer 1.8.0 to 1.8.8 that stopped during extraction
make_interrupted_tmp() {
  mkdir -p "$1/qlot-1.8.7/scripts" "$1/extract.Ab12Cd/qlot/src"
  (
    cd "$dir"
    make_source_tree qlot-1.8.7
    make_source_tree qlot
    echo v0 > qlot/src/version
    tar czf "$1/qlot.tar.gz" qlot-1.8.7 qlot
    rm -r qlot-1.8.7 qlot
  )
  touch "$1/qlot-1.8.7/scripts/qlot-installer.sh"
  echo v > "$1/extract.Ab12Cd/qlot/src/version"
}

check_no_temporary_files() {
  [ -z "$(find "$tmp" -name 'qlot-installer.*')" ] || fail "a temporary directory is left"
}

#
# Cases: installation

make_1x() {
  make_source_tree "$home/.qlot/qlot"
  mkdir -p "$home/.qlot/bin" "$home/.local/share/common-lisp/systems"
  echo released > "$home/.qlot/qlot/bin/qlot"
  ln -s "$home/.qlot/qlot/bin/qlot" "$home/.qlot/bin/qlot"
  ln -s "$home/.qlot/qlot/qlot.asd" "$home/.local/share/common-lisp/systems/qlot.asd"
  snapshot "$home/.qlot" "$home/.local/share" > "$dir/before"
}

check_1x() {
  snapshot "$home/.qlot" "$home/.local/share" > "$dir/after"
  diff "$dir/before" "$dir/after"
}

case_install_sh_keeps_qlot() {
  make_1x
  mkdir -p "$dir/tree/scripts" "$dir/tree/bin" "$dir/tree/.qlot" "$dir/bin"
  cp "$ROOT/scripts/install.sh" "$dir/tree/scripts/"
  touch "$dir/tree/.qlot/setup.lisp"
  printf '#!/bin/sh\necho qlot2-fixture\n' > "$dir/tree/bin/qlot2"
  chmod +x "$dir/tree/bin/qlot2"
  echo released > "$dir/bin/qlot"
  for registry in present absent dangling; do
    link="$home/.local/share/common-lisp/systems/qlot.asd"
    case "$registry" in
      absent) rm "$link" ;;
      dangling) ln -s "$dir/missing" "$link" ;;
    esac
    snapshot "$home/.local/share" > "$dir/registry-before"
    run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"
    run 1000 "$dir/bin/qlot2"
    [ "$(cat "$dir/out")" = qlot2-fixture ]
    [ "$(cat "$dir/bin/qlot")" = released ]
    snapshot "$home/.local/share" > "$dir/registry-after"
    diff "$dir/registry-before" "$dir/registry-after"
  done
  rm "$dir/bin/qlot2"
  printf '#!/bin/sh\necho personal-wrapper\n' > "$dir/bin/qlot2"
  chmod +x "$dir/bin/qlot2"
  if run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"; then
    fail "direct installation accepted a personal wrapper"
  fi
  [ ! -L "$dir/bin/qlot2" ]
  run 1000 "$dir/bin/qlot2"
  [ "$(cat "$dir/out")" = personal-wrapper ]
  mv "$dir/bin/qlot2" "$dir/personal"
  for target in "$dir/personal" ../personal "$dir/missing" "$dir/tree"; do
    ln -s "$target" "$dir/bin/qlot2"
    if run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"; then
      fail "direct installation accepted a personal link"
    fi
    [ "$(readlink "$dir/bin/qlot2")" = "$target" ]
    if [ -f "$dir/bin/qlot2" ]; then
      run 1000 "$dir/bin/qlot2"
      [ "$(cat "$dir/out")" = personal-wrapper ]
    fi
    rm "$dir/bin/qlot2"
  done
  mkdir -p "$dir/delegate/scripts"
  cat > "$dir/delegate/scripts/run.sh" <<'STUB'
#!/bin/sh
echo "personal-$PERSONAL_SETTING"
STUB
  chmod +x "$dir/delegate/scripts/run.sh"
  for delegate in "$dir/delegate" "$dir/tree"; do
    printf '#!/bin/sh\nexport PERSONAL_SETTING=custom\nexec %s/scripts/run.sh "$@"\n' "$delegate" > "$dir/bin/qlot2"
    cp "$dir/bin/qlot2" "$dir/command-before"
    if run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"; then
      fail "direct installation accepted a customized wrapper"
    fi
    [ ! -L "$dir/bin/qlot2" ]
    cmp "$dir/command-before" "$dir/bin/qlot2"
    rm "$dir/bin/qlot2"
  done
  printf '#!/bin/sh\nexec %s/scripts/run.sh "$@"\n' "$dir/delegate" > "$dir/bin/qlot2"
  cp "$dir/bin/qlot2" "$dir/command-before"
  if run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"; then
    fail "direct installation accepted an unrelated launcher"
  fi
  [ ! -L "$dir/bin/qlot2" ]
  cmp "$dir/command-before" "$dir/bin/qlot2"
  rm "$dir/bin/qlot2"
  printf '#!/bin/sh\nexport QLOT_SETUP_FILE=%s/.qlot/setup.lisp\nexec %s/scripts/run.sh "$@"\n' "$dir/tree" "$dir/tree" > "$dir/bin/qlot2"
  run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"
  [ -L "$dir/bin/qlot2" ]
  rm "$dir/bin/qlot2"
  ln -s ../tree/bin/qlot2 "$dir/bin/qlot2"
  run 1000 QLOT2_BIN_DIR="$dir/bin" sh "$dir/tree/scripts/install.sh"
  run 1000 "$dir/bin/qlot2"
  [ "$(cat "$dir/out")" = qlot2-fixture ]
  run 1000 QLOT2_HOME="$dir/custom" QLOT_HOME="$home/.qlot" sh "$dir/tree/scripts/install.sh"
  run 1000 "$dir/custom/bin/qlot2"
  [ "$(cat "$dir/out")" = qlot2-fixture ]
}

case_keeps_1x() {
  make_1x
  install_user v1
  check_1x
  check_installed "$home/.qlot2/qlot2" v1
  install_user v2 QLOT_HOME="$home/.qlot"
  check_1x
  check_installed "$home/.qlot2/qlot2" v2
}

case_uninstall_keeps_1x() {
  make_1x
  install_user v1
  uninstall_user QLOT_HOME="$home/.qlot"
  check_1x
  check_gone "$home/.qlot2"
  uninstall_user
  check_1x
}

case_default_version_is_next() {
  mkdir "$dir/stubs"
  cat > "$dir/stubs/curl" <<'STUB'
#!/bin/sh
[ "$2" = https://github.com/fukamachi/qlot/archive/refs/heads/next.tar.gz ] || exit 1
cp "$ARCHIVE" "$4"
STUB
  chmod +x "$dir/stubs/curl"
  run 1000 PATH="$dir/stubs:$STUBS:/usr/bin:/bin" ARCHIVE="$WORK/v1.tar.gz" sh "$ROOT/scripts/qlot-installer.sh"
  check_installed "$home/.qlot2/qlot2" v1
}

case_old_archive() {
  install_user v1
  cp -R "$WORK/release-v2" "$dir/old"
  mv "$dir/old/qlot/bin/qlot2" "$dir/old/qlot/bin/qlot"
  printf '#!/bin/sh\nexit 0\n' > "$dir/old/qlot/scripts/install.sh"
  tar czf "$dir/old.tar.gz" -C "$dir/old" qlot
  mkdir "$dir/stubs"
  cat > "$dir/stubs/curl" <<'STUB'
#!/bin/sh
[ "$2" = https://github.com/fukamachi/qlot/archive/refs/tags/1.8.8.tar.gz ] || exit 1
cp "$ARCHIVE" "$4"
touch "$DOWNLOADED"
STUB
  chmod +x "$dir/stubs/curl"
  if run 1000 PATH="$dir/stubs:$STUBS:/usr/bin:/bin" VERSION=tags/1.8.8 ARCHIVE="$dir/old.tar.gz" DOWNLOADED="$dir/downloaded" sh "$ROOT/scripts/qlot-installer.sh"; then
    fail "the installer accepted the old archive"
  fi
  [ -f "$dir/downloaded" ]
  check_installed "$home/.qlot2/qlot2" v1
}

case_make_installer() {
  printf '%s\n' '#!/bin/sh' '' 'set -eu' '' 'VERSION=refs/tags/1.8.7' \
    'QLOT2_ARCHIVE=https://github.com/fukamachi/qlot/releases/download/1.8.7/qlot-1.8.7.tar.gz' '' \
    > "$dir/expected"
  tail -n +7 "$ROOT/scripts/qlot-installer.sh" >> "$dir/expected"
  sh "$ROOT/scripts/make-installer.sh" 1.8.7 > "$dir/actual"
  diff "$dir/expected" "$dir/actual"
}

case_clean() {
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_gone "$home/.qlot2/tmp"
  if grep -rF "$home/.qlot2/tmp/" "$home/.qlot2/qlot2"; then
    fail "temporary path in installed tree"
  fi
}

case_failed_setup_keeps_installation() {
  for uid in 1000 0; do
    tree="$home/.qlot2/qlot2"
    command="$home/.qlot2/bin/qlot2"
    [ "$uid" -ne 0 ] || { tree="$dir/base/lib/qlot2"; command="$dir/base/bin/qlot2"; }
    install_as "$uid" v1 QLOT2_BASE="$dir/base"
    snapshot "$tree" "$command" > "$dir/before"
    for result in fail TERM HUP INT; do
      if install_as "$uid" v2 QLOT2_BASE="$dir/base" SETUP_RESULT="$result"; then
        fail "setup $result succeeded"
      fi
      snapshot "$tree" "$command" > "$dir/after"
      diff "$dir/before" "$dir/after" || fail "installation changed after $result"
      [ "$("$command")" = "qlot2 v1" ] || fail "installed command failed after $result"
      find "$home" "$tmp" -type f -name 'install-*.log' > "$dir/logs"
      grep -Fq -f "$dir/logs" "$dir/out" || fail "no log named after $result"
      [ -z "$(find "$home" "$tmp" -type d -name 'extract.*')" ] || fail "extracted tree left after $result"
    done
  done
}

case_refuse_unwritable_bin() {
  install_user v1
  mkdir "$dir/stubs"
  cat > "$dir/stubs/curl" <<'STUB'
#!/bin/sh
touch "$TMPDIR/downloaded"
exit 1
STUB
  chmod +x "$dir/stubs/curl"
  touch "$dir/file"
  mkdir "$dir/readonly"
  chmod a-w "$dir/readonly"
  snapshot "$home/.qlot2/qlot2" > "$dir/before"
  for bin in "$dir/file/bin" "$dir/file" "$dir/readonly"; do
    if [ "$bin" = "$dir/readonly" ] && [ -w "$bin" ]; then continue; fi
    if install_user v2 QLOT2_BIN_DIR="$bin" PATH="$dir/stubs:$STUBS:/usr/bin:/bin"; then
      fail "installation with bin $bin succeeded"
    fi
    grep -Fq "$bin" "$dir/out" || fail "bin directory not named"
    check_gone "$tmp/downloaded"
    check_unchanged "$home/.qlot2/qlot2"
  done
  chmod u+w "$dir/readonly"
}

case_refuse_1x_source() {
  tree="$dir/own/legacy"
  make_source_tree "$tree"
  printf '  :version "1.8.8"\n' >> "$tree/qlot.asd"
  check_refused QLOT2_SOURCE_DIR="$tree"
  grep -Fq "$tree" "$dir/out" || fail "legacy directory not named"
  mkdir "$home/.qlot2"
  snapshot "$tree" > "$dir/before"
  uninstall_user QLOT2_SOURCE_DIR="$tree"
  check_unchanged "$tree"
}

case_uninstall_without_local_bin_in_path() {
  mkdir -p "$home/.local/bin" "$dir/target"
  for location in "$home/.qlot2" "$dir/link"; do
    if [ "$location" = "$dir/link" ]; then ln -s "$dir/target" "$location"; fi
    install_user v1 QLOT2_HOME="$location" PATH="$home/.local/bin:$STUBS:/usr/bin:/bin"
    uninstall_user QLOT2_HOME="$location"
    check_gone "$home/.local/bin/qlot2"
  done
  install_user v1
  make_checkout "$dir/other"
  ln -s "$dir/other/bin/qlot2" "$home/.local/bin/qlot2"
  uninstall_user
  [ "$(readlink "$home/.local/bin/qlot2")" = "$dir/other/bin/qlot2" ] || fail "unrelated link removed"
  rm "$home/.local/bin/qlot2"
  echo own > "$home/.local/bin/qlot2"
  install_user v1
  uninstall_user
  [ "$(cat "$home/.local/bin/qlot2")" = own ] || fail "unrelated file removed"
}

case_second_installation() {
  install_user v1
  install_user v2
  check_installed "$home/.qlot2/qlot2" v2
}

case_plain_directory() {
  make_source_tree "$home/.qlot2/qlot2"
  touch "$home/.qlot2/qlot2/old"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_gone "$home/.qlot2/qlot2/old"
}

case_link_to_directory() {
  make_checkout "$dir/checkout"
  mkdir "$home/.qlot2"
  ln -s "$dir/checkout" "$home/.qlot2/qlot2"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_checkout "$dir/checkout"
  check_link_target_shown "$dir/checkout"
}

case_link_with_trailing_slashes() {
  make_checkout "$dir/checkout"
  ln -s "$dir/checkout" "$dir/link"
  install_user v1 QLOT2_SOURCE_DIR="$dir/link//"
  check_installed "$dir/link" v1
  check_checkout "$dir/checkout"
}

case_link_to_nothing() {
  mkdir "$home/.qlot2"
  ln -s "$dir/nothing" "$home/.qlot2/qlot2"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_gone "$dir/nothing"
  check_link_target_shown "$dir/nothing"
}

case_plain_file() {
  mkdir "$home/.qlot2"
  echo file > "$home/.qlot2/qlot2"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
}

case_leftover_in_tmp() {
  mkdir -p "$home/.qlot2/tmp/qlot-old"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_gone "$home/.qlot2/tmp"
}

# The old installation stays when the download is broken or holds no Qlot.
case_bad_archive() {
  make_checkout "$dir/checkout"
  mkdir "$home/.qlot2" "$dir/other"
  ln -s "$dir/checkout" "$home/.qlot2/qlot2"
  echo broken > "$dir/broken.tar.gz"
  tar czf "$dir/other.tar.gz" -C "$dir" other
  for name in broken other missing; do
    sh "$ROOT/scripts/make-installer.sh" v1 "file://$dir/$name.tar.gz" > "$dir/installer.sh"
    if run 1000 sh "$dir/installer.sh"; then
      fail "the installer succeeded with the $name archive"
    fi
    [ -L "$home/.qlot2/qlot2" ] || fail "the link is removed with the $name archive"
    check_checkout "$dir/checkout"
  done
}

case_xdg_data_home() {
  install_user v1 XDG_DATA_HOME="$dir/data"
  check_installed "$dir/data/qlot2/qlot2" v1
  check_gone "$home/.qlot2"
}

case_qlot_home_is_link() {
  mkdir "$dir/target"
  echo precious > "$dir/target/canary"
  ln -s "$dir/target" "$dir/link"
  install_user v1 QLOT2_HOME="$dir/link"
  check_installed "$dir/target/qlot2" v1
  [ -L "$dir/link" ] || fail "the link is removed"
  [ "$(cat "$dir/target/canary")" = precious ] || fail "canary is changed"

  uninstall_user QLOT2_HOME="$dir/link"
  check_gone "$dir/link"
  check_gone "$dir/target/bin/qlot2"
  check_installed "$dir/target/qlot2" v1
}

case_dot_qlot_is_link() {
  mkdir "$dir/target"
  echo precious > "$dir/target/canary"
  ln -s "$dir/target" "$home/.qlot2"
  install_user v1
  install_user v2
  check_installed "$dir/target/qlot2" v2
  [ -L "$home/.qlot2" ] || fail "the link is removed"
  [ "$(cat "$dir/target/canary")" = precious ] || fail "canary is changed"
}

case_root() {
  install_root v1
  check_installed "$dir/base/lib/qlot2" v1
  install_root v2
  check_installed "$dir/base/lib/qlot2" v2
  check_no_temporary_files
  if grep -rF "$tmp/qlot-installer." "$dir/base/lib/qlot2"; then
    fail "temporary path in installed tree"
  fi
}

case_root_link_to_directory() {
  make_checkout "$dir/checkout"
  mkdir -p "$dir/base/lib"
  ln -s "$dir/checkout" "$dir/base/lib/qlot2"
  install_root v1
  check_installed "$dir/base/lib/qlot2" v1
  check_checkout "$dir/checkout"
  check_link_target_shown "$dir/checkout"
}

case_root_link_to_nothing() {
  mkdir -p "$dir/base/lib"
  ln -s "$dir/nothing" "$dir/base/lib/qlot2"
  install_root v1
  check_installed "$dir/base/lib/qlot2" v1
  check_gone "$dir/nothing"
}

case_root_plain_file() {
  mkdir -p "$dir/base/lib"
  echo file > "$dir/base/lib/qlot2"
  install_root v1
  check_installed "$dir/base/lib/qlot2" v1
}

case_root_checkout_in_tmpdir() {
  make_checkout "$tmp/qlot"
  install_root v1
  check_installed "$dir/base/lib/qlot2" v1
  check_checkout "$tmp/qlot"
  check_no_temporary_files
}

case_own_files() {
  make_own_files "$home/.qlot2"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_own_files "$home/.qlot2"
  install_user v2
  check_installed "$home/.qlot2/qlot2" v2
  check_own_files "$home/.qlot2"
  [ "$(find "$home/.qlot2/tmp" -type f | wc -l)" -eq 4 ] || fail "the installer left files in tmp"

  uninstall_user
  check_own_files "$home/.qlot2"
  grep -Fq -- "$home/.qlot2/notes" "$dir/out" || fail "the output does not say what is left"
  [ "$(find "$home/.qlot2" -type f | wc -l)" -eq 10 ] || fail "files of Qlot are left"
  check_gone "$home/.qlot2/qlot2"
  check_gone "$home/.qlot2/bin/qlot2"
}

# check_refused [NAME=VALUE...]: the installer stops and changes nothing under $home and $dir/own
check_refused() {
  mkdir -p "$dir/own"
  snapshot "$home" "$dir/own" "$tmp" > "$dir/before"
  if install_user v1 "$@"; then
    fail "the installer succeeded"
  fi
  snapshot "$home" "$dir/own" "$tmp" > "$dir/after"
  diff "$dir/before" "$dir/after" || fail "the installer changed something"
}

case_refuse_other_directory() {
  make_checkout "$dir/own/checkout"
  check_refused QLOT2_SOURCE_DIR="$dir/own/checkout"
  check_refused QLOT2_SOURCE_DIR="$dir/own/checkout//"
  mkdir "$dir/own/hidden"
  touch "$dir/own/hidden/.file"
  check_refused QLOT2_SOURCE_DIR="$dir/own/hidden"
  # One file with the name of a Qlot file does not make a source tree
  echo '(defsystem "qlot"' > "$dir/own/hidden/qlot.asd"
  check_refused QLOT2_SOURCE_DIR="$dir/own/hidden"
  make_checkout "$home/.qlot2/qlot2"
  check_refused
}

# Nothing Qlot installed is a Git repository
case_refuse_git_checkout() {
  make_source_tree "$home/.qlot2/qlot2"
  mkdir "$home/.qlot2/qlot2/.git"
  check_refused
  uninstall_user
  [ -d "$home/.qlot2/qlot2/.git" ] || fail "the checkout is removed"
}

case_refuse_source_over_home() {
  make_source_tree "$dir/own/tree"
  echo own > "$dir/own/tree/notes"
  check_refused QLOT2_HOME="$dir/own/tree" QLOT2_SOURCE_DIR="$dir/own/tree"
  check_refused QLOT2_HOME="$dir/own/tree/home" QLOT2_SOURCE_DIR="$dir/own/tree"
}

case_refuse_own_command() {
  mkdir "$dir/own"
  echo "own script" > "$dir/own/qlot2"
  check_refused QLOT2_BIN_DIR="$dir/own"
}

case_source_dir() {
  mkdir "$dir/empty"
  install_user v1 QLOT2_SOURCE_DIR="$dir/empty"
  check_installed "$dir/empty" v1
  install_user v2 QLOT2_SOURCE_DIR="$dir/empty"
  check_installed "$dir/empty" v2
  install_user v1 QLOT2_SOURCE_DIR="$dir/new"
  check_installed "$dir/new" v1
  uninstall_user QLOT2_SOURCE_DIR="$dir/new"
  check_gone "$dir/new"
  check_gone "$home/.qlot2"
}

case_interrupted_installation() {
  mkdir -p "$home/.qlot2/tmp"
  make_interrupted_tmp "$home/.qlot2/tmp"
  install_user v1
  check_installed "$home/.qlot2/qlot2" v1
  check_gone "$home/.qlot2/tmp"

  mkdir "$home/.qlot2/tmp"
  make_interrupted_tmp "$home/.qlot2/tmp"
  uninstall_user
  check_gone "$home/.qlot2"
}

# Killed at the first or the second entry that it moves into the source tree
case_interrupted_replacement() {
  mkdir "$dir/stubs"
  cat > "$dir/stubs/mv" <<'STUB'
#!/bin/sh
echo >> "$TMPDIR/moves"
[ "$(wc -l < "$TMPDIR/moves")" -lt "$KILL_AT" ] || kill -9 "$PPID"
exec /bin/mv "$@"
STUB
  chmod +x "$dir/stubs/mv"
  for uid in 1000 0; do
    source_dir="$home/.qlot2/qlot2"
    [ "$uid" -ne 0 ] || source_dir="$dir/base/lib/qlot2"
    for kill_at in 1 2 1 2; do
      rm -f "$tmp/moves"
      if install_as "$uid" v1 QLOT2_BASE="$dir/base" KILL_AT="$kill_at" PATH="$dir/stubs:$STUBS:/usr/bin:/bin"; then
        fail "the installer was not killed"
      fi
      install_as "$uid" v2 QLOT2_BASE="$dir/base"
      check_installed "$source_dir" v2
      [ "$(find "$source_dir" -maxdepth 1 -name '.qlot-*' | wc -l)" -eq 0 ] || fail "a marker is left"
    done
  done
}

case_interrupted_download() {
  mkdir -p "$home/.qlot2/tmp"
  echo broken > "$home/.qlot2/tmp/qlot.tar.gz"
  uninstall_user
  check_gone "$home/.qlot2"
}

case_root_own_files() {
  install_root v1
  echo own > "$dir/base/lib/qlot2/notes"
  install_root v2
  check_installed "$dir/base/lib/qlot2" v2
  [ "$(cat "$dir/base/lib/qlot2/notes")" = own ] || fail "notes is changed"
  uninstall_root
  [ "$(find "$dir/base/lib/qlot2" | wc -l)" -eq 2 ] || fail "other files than notes are left"
  [ "$(cat "$dir/base/lib/qlot2/notes")" = own ] || fail "notes is changed"
}

LEGACY_FILES='.gitmodules .travis.yml add.lisp bundle.lisp cli.lisp color.lisp distify.lisp
  errors.lisp fetch.lisp http.lisp install.lisp logger.lisp main.lisp parser.lisp proxy.lisp
  secure-downloader.lisp server.lisp source.lisp utils.lisp'
LEGACY_DIRS='distify install quicklisp source utils'

make_legacy_root() {
  tree="$dir/base/lib/qlot2"
  mkdir -p "$tree/scripts" "$dir/base/bin"
  printf '(defsystem "qlot"\n  :version "%s")\n' "$1" > "$tree/qlot.asd"
  touch "$tree/scripts/qlot-installer.sh"
  for file in $LEGACY_FILES; do
    echo legacy > "$tree/$file"
  done
  for folder in $LEGACY_DIRS; do
    mkdir "$tree/$folder"
    touch "$tree/$folder/legacy"
  done
  printf '#!/bin/sh\nexec %s/scripts/run.sh "$@"\n' "$tree" > "$dir/base/bin/qlot2"
  echo own > "$tree/notes"
  mkdir "$tree/tmp"
  tar czf "$tree/tmp/qlot.tar.gz" -C "$tree" qlot.asd
}

check_legacy_gone() {
  for entry in $LEGACY_FILES $LEGACY_DIRS; do
    check_gone "$dir/base/lib/qlot2/$entry"
  done
}

case_root_legacy_upgrade() {
  make_legacy_root 1.3.3
  install_root v1
  check_installed "$dir/base/lib/qlot2" v1
  check_legacy_gone
  check_gone "$dir/base/lib/qlot2/tmp"
  [ "$(cat "$dir/base/lib/qlot2/notes")" = own ] || fail "notes is changed"
  uninstall_root
  [ "$(find "$dir/base/lib/qlot2" | wc -l)" -eq 2 ] || fail "other files than notes are left"
  [ "$(cat "$dir/base/lib/qlot2/notes")" = own ] || fail "notes is changed"
}

case_root_legacy_uninstall() {
  make_legacy_root 1.3.3
  uninstall_root
  check_legacy_gone
  [ "$(find "$dir/base/lib/qlot2" | wc -l)" -eq 2 ] || fail "other files than notes are left"
  [ "$(cat "$dir/base/lib/qlot2/notes")" = own ] || fail "notes is changed"
  check_gone "$dir/base/bin/qlot2"
  snapshot "$dir/base" > "$dir/before"
  if install_root v1; then
    fail "the installer succeeded with notes left"
  fi
  check_unchanged "$dir/base"
  rm "$dir/base/lib/qlot2/notes"
  for version in 1.2.9 1.2.10 1.2.16 1.3.0 1.3.2; do
    make_legacy_root "$version"
    rm "$dir/base/lib/qlot2/notes"
    uninstall_root
    check_gone "$dir/base/lib/qlot2"
    install_root v1
    check_installed "$dir/base/lib/qlot2" v1
    uninstall_root
    check_gone "$dir/base/lib/qlot2"
  done
}

case_root_modern_old_names() {
  install_root v1
  echo own > "$dir/base/lib/qlot2/utils.lisp"
  echo own > "$dir/base/lib/qlot2/main.lisp"
  install_root v2
  check_installed "$dir/base/lib/qlot2" v2
  for file in utils.lisp main.lisp; do
    [ "$(cat "$dir/base/lib/qlot2/$file")" = own ] || fail "$file is changed"
  done
  uninstall_root
  for file in utils.lisp main.lisp; do
    [ "$(cat "$dir/base/lib/qlot2/$file")" = own ] || fail "$file is changed"
  done
  [ "$(find "$dir/base/lib/qlot2" | wc -l)" -eq 3 ] || fail "files of Qlot are left"
}

case_root_refuse_other_directory() {
  make_checkout "$dir/base/lib/qlot2"
  snapshot "$dir/base" > "$dir/before"
  if install_root v1; then
    fail "the installer succeeded"
  fi
  check_unchanged "$dir/base"
  check_no_temporary_files
  uninstall_root
  check_unchanged "$dir/base"
}

case_source_entries() {
  make_release all-entries
  archive_tree="$WORK/release-all-entries/qlot"
  git -c safe.directory="$ROOT" -C "$ROOT" ls-tree --name-only HEAD > "$dir/entries"
  while IFS= read -r entry; do
    if [ ! -e "$archive_tree/$entry" ]; then
      if [ -d "$ROOT/$entry" ]; then
        mkdir "$archive_tree/$entry"
        touch "$archive_tree/$entry/from-release"
      else
        touch "$archive_tree/$entry"
      fi
    fi
  done < "$dir/entries"
  tar czf "$WORK/all-entries.tar.gz" -C "$WORK/release-all-entries" qlot

  tree="$dir/base/lib/qlot2"
  install_root all-entries
  check_installed "$tree" all-entries
  while IFS= read -r entry; do
    [ -e "$tree/$entry" ] || fail "$entry was not installed"
  done < "$dir/entries"
  echo own > "$tree/notes"
  install_root v2
  check_installed "$tree" v2
  while IFS= read -r entry; do
    if [ ! -e "$WORK/release-v2/qlot/$entry" ]; then
      check_gone "$tree/$entry"
    fi
  done < "$dir/entries"
  [ "$(cat "$tree/notes")" = own ] || fail "notes is changed"

  install_root all-entries
  uninstall_root
  while IFS= read -r entry; do
    check_gone "$tree/$entry"
  done < "$dir/entries"
  [ "$(cat "$tree/notes")" = own ] || fail "notes is changed"
}

#
# Cases: uninstallation

case_uninstall() {
  install_user v1
  uninstall_user
  check_gone "$home/.qlot2"
}

case_uninstall_root() {
  install_root v1
  uninstall_root
  check_gone "$dir/base/lib/qlot2"
  check_gone "$dir/base/bin/qlot2"
}

case_uninstall_other_directory() {
  make_checkout "$dir/other"
  make_checkout "$dir/other/qlot2"
  mkdir -p "$home/.local/share/common-lisp/systems"
  echo own > "$home/.local/share/common-lisp/systems/qlot.asd"
  snapshot "$dir/other" "$home" > "$dir/before"
  uninstall_user QLOT2_HOME="$dir/other"
  snapshot "$dir/other" "$home" > "$dir/after"
  diff "$dir/before" "$dir/after" || fail "the uninstaller changed something"
}

# Up to 1.7.2 the command was a script
case_uninstall_script_command() {
  install_user v1
  rm "$home/.qlot2/bin/qlot2"
  printf '#!/bin/sh\nexec %s/scripts/run.sh "$@"\n' "$home/.qlot2/qlot2" > "$home/.qlot2/bin/qlot2"
  install_user v2
  [ -L "$home/.qlot2/bin/qlot2" ] || fail "the command is not replaced"
  rm "$home/.qlot2/bin/qlot2"
  printf '#!/bin/sh\nexec %s/scripts/run.sh "$@"\n' "$home/.qlot2/qlot2" > "$home/.qlot2/bin/qlot2"
  uninstall_user
  check_gone "$home/.qlot2"
}

case_uninstall_linked_source() {
  make_checkout "$dir/checkout"
  mkdir "$home/.qlot2"
  ln -s "$dir/checkout" "$home/.qlot2/qlot2"
  uninstall_user
  check_gone "$home/.qlot2"
  check_checkout "$dir/checkout"
}

case_uninstall_linked_home() {
  make_checkout "$dir/checkout"
  ln -s "$dir/checkout" "$dir/link"
  uninstall_user QLOT2_HOME="$dir/link"
  check_gone "$dir/link"
  check_checkout "$dir/checkout"
}

case_uninstall_linked_home_independent_source() {
  mkdir "$dir/target"
  echo precious > "$dir/target/canary"
  ln -s "$dir/target" "$dir/link"
  install_user v1 QLOT2_HOME="$dir/link" QLOT2_SOURCE_DIR="$dir/source"
  uninstall_user QLOT2_HOME="$dir/link" QLOT2_SOURCE_DIR="$dir/source"
  check_gone "$dir/source"
  check_gone "$dir/link"
  [ "$(cat "$dir/target/canary")" = precious ]
  uninstall_user QLOT2_HOME="$dir/link" QLOT2_SOURCE_DIR="$dir/source"
  make_source_tree "$dir/source"
  ln -s "$dir/missing" "$dir/link"
  uninstall_user QLOT2_HOME="$dir/link" QLOT2_SOURCE_DIR="$dir/source"
  check_gone "$dir/source"
  check_gone "$dir/link"
  make_source_tree "$dir/source"
  uninstall_user QLOT2_HOME="$dir/link" QLOT2_SOURCE_DIR="$dir/source"
  check_gone "$dir/source"
  make_source_tree "$dir/target/source"
  ln -s "$dir/target" "$dir/link"
  uninstall_user QLOT2_HOME="$dir/link" QLOT2_SOURCE_DIR="$dir/target/source"
  [ -f "$dir/target/source/qlot.asd" ]
}

case_uninstall_linked_home_with_slash() {
  make_checkout "$dir/checkout"
  ln -s "$dir/checkout" "$dir/link"
  uninstall_user QLOT2_HOME="$dir/link/"
  check_gone "$dir/link"
  check_checkout "$dir/checkout"
}

#
# Real installation

case_real() {
  version=$(sed -n 's/^ *:version "\([^"]*\)".*/\1/p' "$ROOT/qlot.asd")
  [ -n "$version" ] || fail "no version is found in qlot.asd"
  mkdir "$dir/qlot"
  git -c safe.directory="$ROOT" -C "$ROOT" ls-files -z | tar cf "$dir/checkout.tar" -C "$ROOT" --null -T -
  tar xf "$dir/checkout.tar" -C "$dir/qlot"
  tar czf "$dir/qlot.tar.gz" -C "$dir" qlot
  sh "$ROOT/scripts/make-installer.sh" real "file://$dir/qlot.tar.gz" > "$dir/installer.sh"
  for time in first second; do
    echo "$time installation"
    run 1000 PATH="$STUBS:$PATH" sh "$dir/installer.sh" || {
      find "$home/.qlot2/logs" -type f -exec tail -n 50 {} \;
      fail "the $time installation failed"
    }
    [ ! -L "$home/.qlot2/qlot2" ] || fail "$home/.qlot2/qlot2 is a link"
    check_gone "$home/.qlot2/qlot2/from-first"
    if grep -rF "$home/.qlot2/tmp/" "$home/.qlot2/qlot2"; then
      fail "temporary path in installed tree"
    fi
    # `qlot2 --version` exits with non-zero even when it works. Only what it prints counts.
    run 1000 PATH="$STUBS:$PATH" "$home/.qlot2/bin/qlot2" --version || :
    grep -Fq -- "$version" "$dir/out" || fail "qlot2 --version does not print $version"
    # The next installation must replace the directory
    touch "$home/.qlot2/qlot2/from-first"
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
    for name in install_sh_keeps_qlot keeps_1x uninstall_keeps_1x default_version_is_next \
      old_archive make_installer clean failed_setup_keeps_installation refuse_unwritable_bin refuse_1x_source \
      uninstall_without_local_bin_in_path second_installation plain_directory link_to_directory \
      link_with_trailing_slashes link_to_nothing plain_file leftover_in_tmp bad_archive \
      xdg_data_home qlot_home_is_link dot_qlot_is_link root root_link_to_directory \
      root_link_to_nothing root_plain_file root_checkout_in_tmpdir \
      own_files refuse_other_directory refuse_git_checkout refuse_source_over_home \
      refuse_own_command source_dir interrupted_installation interrupted_replacement \
      interrupted_download \
      root_own_files root_legacy_upgrade root_legacy_uninstall root_modern_old_names \
      root_refuse_other_directory source_entries \
      uninstall uninstall_root uninstall_other_directory uninstall_script_command \
      uninstall_linked_source uninstall_linked_home uninstall_linked_home_with_slash \
      uninstall_linked_home_independent_source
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
