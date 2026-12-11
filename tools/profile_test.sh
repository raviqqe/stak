#!/bin/sh

set -ex

cd $(dirname $0)/..

cargo build --release
export PATH=$PWD/target/release:$PATH

test_version() (
  stak-profile --version | grep stak-profile
)

test_profile() (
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
)

test_exit_code() (
  cat <<EOF >tmp/exit.scm
(import (scheme process-context))

(exit 42)
EOF

  cat prelude.scm tmp/exit.scm | stak-compile >tmp/exit.bc
  stak-profile run --profile tmp/exit_profile.txt tmp/exit.bc && exit 1 || [ $? -eq 42 ]
)

mkdir -p tmp

test_version
test_profile
test_exit_code
