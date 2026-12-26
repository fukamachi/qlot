#!/bin/sh

# docker build -t docker-qlot-test tests
# docker run --rm -it -v $PWD:/app docker-qlot-test tests/run-tests.sh

cat scripts/qlot-installer.sh | sh

[ -d /usr/local/lib/qlot2 ] && [ -f /usr/local/bin/qlot2 ] || exit 1
