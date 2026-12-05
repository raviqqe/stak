#!/bin/sh

set -e

. $(dirname $0)/utility.sh

filter_existent_paths() (
  for path in "$@"; do
    if [ -r $path ]; then
      readlink -f $path
    fi
  done
)

list_dynamic_libraries() (
  case $(uname) in
  Darwin)
    # cspell: disable-next-line
    if otool -hv $1 | grep -q DYLDLINK; then
      otool -L $1 | tail -n +2 | grep -o '.*\.dylib'
    fi
    ;;
  *)
    if file $1 | grep -q 'dynamically linked'; then
      ldd $1 | grep -o '/lib/[^ ]*'
    fi
    ;;
  esac
)

build_chibi() (
  git_clone https://github.com/ashinn/chibi-scheme tmp/chibi-scheme

  cd tmp/chibi-scheme

  # spell-checker: disable-next-line
  make CFLAGS='-Os -DSEXP_USE_FLONUMS=1 -DSEXP_USE_NO_FEATURES=1' chibi-scheme-static
)

build_stak() (
  target=$1

  if [ -n "$target" ]; then
    rustup target add $target
    options="--target $target"
  fi

  build() (
    cargo build --release -p $1 $options
  )

  build_std() (
    # TODO Remove the `--no-default-features` option when the `origin` crate is
    # removed. It breaks unwinding and backtraces with both features enabled.
    cargo build --release --target-dir target/std -p $1 --no-default-features --features float,std $options
    cp target/std/$target/release/$1 tmp/$1-std
  )

  build stak
  build stak-interpret

  build_std stak
  build_std stak-interpret
)

cd $(dirname $0)/..
mkdir -p tmp

if [ $(uname) = Linux ]; then
  target=$(uname -m)-unknown-linux-musl

  export CC=musl-gcc
  export CFLAGS=-static
fi

build_chibi
build_tr7
build_stak $target

binaries="target/$target/release/stak tmp/stak-std target/$target/release/stak-interpret tmp/stak-interpret-std tmp/chibi-scheme/chibi-scheme-static tmp/tr7/tr7i"

strip $binaries

uname -a

for binary in $binaries; do
  libraries=$(list_dynamic_libraries $binary)

  echo $binary '=>' $libraries

  for file in $(filter_existent_paths $libraries); do
    wc -c $file
  done
done

for binary in $binaries; do
  echo $(basename $binary) $(wc -c <$binary)
done | tee tmp/binary_size.txt
