#!/bin/sh

set -e

rustup component add llvm-tools

cargo install --locked cargo-llvm-cov

# Threads in the same process slow each other down by updating the same coverage counters.
export RUST_TEST_THREADS=1
export TOKIO_WORKER_THREADS=1

# TODO Remove this when Rust 1.102 is released.
# Rust 1.101 does not use the fast atomic instructions on AArch64 Linux by default.
# https://github.com/rust-lang/rust/issues/166418
export CARGO_TARGET_AARCH64_UNKNOWN_LINUX_GNU_RUSTFLAGS='-C target-feature=+lse'

cargo llvm-cov --workspace --profile release --lcov --output-path lcov.info
