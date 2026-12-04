#!/bin/sh

set -e

cargo clippy --all-targets "$@"
cargo clippy --workspace --all-targets --all-features "$@"
# The development dependencies of the `stak` package enable the `std` features of
# its dependencies.
cargo clippy -p stak "$@"
cargo clippy -p stak-interpret --all-targets "$@"
