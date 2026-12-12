#!/bin/sh

set -e

test_new_file() (
  file=examples/embedded-script/src/new.scm
  bytecode_file='*/embedded-script/*/out/src/new.scm'

  trap "rm -f $file" EXIT

  cargo build -p embedded-script
  find target -path "$bytecode_file" -delete

  echo '(import (scheme base))' >$file
  cargo build -p embedded-script

  find target -path "$bytecode_file" | grep .
)

cd $(dirname $0)/..

test_new_file
