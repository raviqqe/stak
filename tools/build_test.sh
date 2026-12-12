#!/bin/sh

set -ex

test_no_change() (
  cargo build -p embedded-script
  cargo build -v -p embedded-script 2>&1 | grep 'Fresh embedded-script'
)

test_new_file() (
  file=examples/embedded-script/src/new.scm
  bytecode_pattern='*/embedded-script/*/out/src/new.scm'

  trap "rm -f $file" EXIT
  rm -f $file

  cargo build -p embedded-script
  find target -path "$bytecode_pattern" -delete

  echo '(import (scheme base))' >$file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" | grep .
)

cd $(dirname $0)/..

test_no_change
test_new_file
