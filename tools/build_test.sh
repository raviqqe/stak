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

test_modified_file() (
  file=examples/embedded-script/src/fight.scm
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'

  cargo build -p embedded-script
  touch tmp/timestamp $file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" -newer tmp/timestamp | grep .
)

test_modified_other_file() (
  file=examples/custom-vm/src/foo.scm
  bytecode_pattern='*/custom-vm/*/out/src/bar.scm'

  cargo build -p custom-vm
  touch tmp/timestamp $file
  cargo build -p custom-vm

  find target -path "$bytecode_pattern" -newer tmp/timestamp | grep .
)

test_modified_file_content() (
  file=examples/embedded-script/src/new.scm
  rust_file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/new.scm'

  trap "rm -f $file" EXIT
  rm -f $file

  echo '(import (scheme base))' >$file
  touch -t 202001010000 $file
  touch $rust_file
  cargo build -p embedded-script

  echo '(import (scheme write))' >$file
  touch -t 202001010000 $file
  touch tmp/timestamp $rust_file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" -newer tmp/timestamp | grep .
)

test_modified_rust_file() (
  file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'

  touch $file
  cargo build -p embedded-script
  touch tmp/timestamp $file
  cargo build -vv -p embedded-script >tmp/build.log 2>&1

  grep '^\[embedded-script ' tmp/build.log
  [ -z "$(find target -path "$bytecode_pattern" -newer tmp/timestamp)" ]
)

test_modified_build_script() (
  file=examples/embedded-script/build.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'

  cargo build -p embedded-script
  touch tmp/timestamp $file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" -newer tmp/timestamp | grep .
)

test_new_compiler() (
  file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'

  mkdir -p tmp/bin
  cat <<EOF >tmp/bin/stak-compile
#!/bin/sh
cat >/dev/null
EOF
  chmod +x tmp/bin/stak-compile

  cargo build -p embedded-script
  touch $file
  PATH=$PWD/tmp/bin:$PATH cargo build -p embedded-script

  find target -path "$bytecode_pattern" -empty | grep .

  touch $file
  cargo build -p embedded-script

  [ -z "$(find target -path "$bytecode_pattern" -empty)" ]
)

test_missing_fingerprint() (
  file=examples/embedded-script/src/main.rs
  bytecode_pattern='*/embedded-script/*/out/src/fight.scm'

  cargo build -p embedded-script
  find target -path '*/embedded-script/*/out/.stak/fingerprint' -delete
  touch tmp/timestamp $file
  cargo build -p embedded-script

  find target -path "$bytecode_pattern" -newer tmp/timestamp | grep .
)

cd $(dirname $0)/..

mkdir -p tmp

test_no_change
test_new_file
test_modified_file
test_modified_other_file
test_modified_file_content
test_modified_rust_file
test_modified_build_script
test_new_compiler
test_missing_fingerprint
