#!/bin/sh

set -e

. $(dirname $0)/utility.sh

cd $(dirname $0)/..

cargo build --profile release_test

export PATH=$PWD/target/release_test:$PATH

decode() (
  file=$1

  echo FILE $file

  base=snapshots/${file%.scm}

  mkdir -p $(dirname $base)
  cat prelude.scm $file | stak-compile >$base.bc
  stak-decode <$base.bc >$base.txt
)

list_scheme_files | parallel decode

git diff --exit-code

printf '\016' | stak-decode 2>&1 >/dev/null | grep 'unexpected end of bytecode'
printf '\066' | stak-decode 2>&1 >/dev/null | grep 'unexpected end of bytecode'
