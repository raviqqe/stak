#!/bin/sh

set -ex

cd $(dirname $0)/..

cargo build --release
export PATH=$PWD/target/release:$PATH

stak-profile --version | grep stak-profile

mkdir -p tmp
cat <<EOF >tmp/main.scm
(import (scheme base) (scheme process-context) (scheme write))

(define (foo x)
  (write x))

(foo (command-line))
EOF

cat prelude.scm tmp/main.scm | stak-compile --debug >tmp/main.bc
output=$(stak-profile run --profile tmp/profile.txt tmp/main.bc foo)
[ "$output" = '("tmp/main.bc" "foo")' ]
file --mime-type tmp/profile.txt | grep text/plain
stak-profile analyze duration <tmp/profile.txt |
  stak-profile analyze stack-collapse |
  stak-profile analyze stack-reverse |
  stak-profile analyze flamegraph >tmp/flamegraph.txt
