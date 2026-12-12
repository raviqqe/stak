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

test_modified_rust_file() (
  file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'
  timestamp_file=$(mktemp)

  trap "rm -f $timestamp_file" EXIT

  touch $file
  cargo build -p embedded-script
  touch $timestamp_file $file
  cargo build -vv -p embedded-script 2>&1 | grep '^\[embedded-script '

  [ -z "$(find target -path "$bytecode_pattern" -newer $timestamp_file)" ]
)

test_modified_file() (
  file=examples/embedded-script/src/fight.scm
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'
  timestamp_file=$(mktemp)

  trap "rm -f $timestamp_file" EXIT

  cargo build -p embedded-script
  touch $timestamp_file $file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" -newer $timestamp_file | grep .
)

test_modified_other_file() (
  file=root/src/hello.scm
  bytecode_pattern='*/stak/*/out/src/fibonacci.scm'
  timestamp_file=$(mktemp)

  trap "rm -f $timestamp_file" EXIT

  cargo build -p stak
  touch $timestamp_file $file
  cargo build -p stak

  find target -path "$bytecode_pattern" -newer $timestamp_file | grep .
)

test_new_compiler() (
  file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'
  directory=$(mktemp -d)

  trap "rm -rf $directory" EXIT

  cat >$directory/stak-compile <<EOF
#!/bin/sh
cat >/dev/null
EOF
  chmod +x $directory/stak-compile

  cargo build -p embedded-script
  touch $file
  PATH=$directory:$PATH cargo build -p embedded-script
  find target -path "$bytecode_pattern" -empty | grep .

  touch $file
  cargo build -p embedded-script
  [ -z "$(find target -path "$bytecode_pattern" -empty)" ]
)

test_missing_fingerprint() (
  file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'
  timestamp_file=$(mktemp)

  trap "rm -f $timestamp_file" EXIT

  cargo build -p embedded-script
  find target -path '*/embedded-script/*/out/.fingerprint' -delete
  touch $timestamp_file $file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" -newer $timestamp_file | grep .
)

cd $(dirname $0)/..

test_no_change
test_new_file
test_modified_rust_file
test_modified_file
test_modified_other_file
test_new_compiler
test_missing_fingerprint
