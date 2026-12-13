#!/bin/sh

set -e

. $(dirname $0)/utility.sh

decode() (
  file=$1

  echo FILE $file

  base=snapshots/${file%.scm}

  mkdir -p $(dirname $base)
  cat prelude.scm $file | stak-compile >$base.bc
  stak-decode <$base.bc >$base.txt
)

test_snapshot() (
  list_scheme_files | parallel decode
  git diff --exit-code
)

test_truncated_bytecode() (
  (
    printf '\105\000\002\050'
    head -c 62 /dev/zero
    printf '\200'
  ) | stak-decode 2>&1 >/dev/null | grep 'unexpected end of bytecode'
  (
    printf '\105\000\000\000\000\000\000\002\050'
    head -c 57 /dev/zero
    printf '\200'
  ) | stak-decode 2>&1 >/dev/null | grep 'unexpected end of bytecode'
)

cd $(dirname $0)/..

cargo build --profile release_test

export PATH=$PWD/target/release_test:$PATH

test_snapshot
test_truncated_bytecode
