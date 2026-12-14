#!/bin/sh

set -eu

CDPATH='' cd -P "$(dirname "$0")/.."

scripts/setup.sh
scripts/run.sh install
scripts/run.sh bundle --exclude qlot-tests --exclude "qlot-tests/*"

software=.bundle-libs/software
check_cl_ssl() {
  if [ -d "$software" ]; then
    find "$software" -type f -name 'cl+ssl.asd' -exec sh -c '
      for asd do
        if grep -Fsq ASN1_STRING_get0_data "${asd%/*}/src/ffi.lisp"; then
          printf fixed
        else
          printf old
        fi
      done
    ' sh {} +
  fi
}

if ! releases=$(check_cl_ssl); then
  echo "Error: could not inspect cl+ssl under $software." >&2
  exit 1
fi

case $releases in
  fixed) ;;
  old)
    echo "Error: bundled cl+ssl must provide ASN1_STRING_get0_data in src/ffi.lisp." >&2
    exit 1
    ;;
  *)
    echo "Error: expected exactly one cl+ssl.asd under $software." >&2
    exit 1
    ;;
esac
