#!/bin/sh

# Print the installer to publish for a release.
# Usage: scripts/make-installer.sh TAG [ARCHIVE_URL]

set -eu

if [ $# -lt 1 ] || [ $# -gt 2 ] || [ -z "$1" ]; then
  echo "Usage: $0 TAG [ARCHIVE_URL]" >&2
  exit 2
fi

tag=$1
archive_url=${2:-https://github.com/fukamachi/qlot/releases/download/$tag/qlot-$tag.tar.gz}

# This header stands in for the first 6 lines of qlot-installer.sh.
printf '#!/bin/sh\n\nset -eu\n\nVERSION=%s\nQLOT2_ARCHIVE=%s\n\n' "refs/tags/$tag" "$archive_url"
tail -n +7 "$(dirname -- "$0")/qlot-installer.sh"
