---
title: Install
description: How to install Stak Scheme as libraries and command line tools
---

This page explains how to install Stak Scheme as command line tools or libraries. By reading this page, you will learn:

- How to install Stak Scheme as command line tools.
- How to install Stak Scheme as libraries in Rust crates.

## Command line tools

### Interpreters

To install the Stak Scheme interpreter, run the following command in your terminal.

```sh
cargo install stak
```

Now, you can run programs written in [R7RS Scheme][r7rs] with the `stak` command as follows.

```sh
stak hello.scm
```

The content of the `hello.scm` would look like:

```scheme
(import (scheme base))

(write-string "Hello, world!\n")
```

The interpreter is based on libc by default, which works only on Unix. To install the interpreter based on the Rust standard library instead, for example on Windows, run the following command in your terminal.

```sh
cargo install stak --no-default-features --features float,std
```

### Development tools

To install development tools of Stak Scheme, run the following command in your terminal:

```sh
cargo install stak-compile stak-interpret
```

The `stak-compile` command is a Scheme-to-bytecode compiler. The `stak-interpret` command is a bytecode interpreter that ingests and runs bytecode files built by the `stak-compile` command. Like the interpreter, the `stak-interpret` command is based on libc by default.

## Libraries

To install Stak Scheme as a library in your Rust crate, run the following commands in your terminal.

```sh
cargo add stak --no-default-features --features float,std
cargo add --build stak-build
cargo install stak-compile
```

The crates have different roles:

- The `stak` crate provides scripting engines, virtual machines, and utilities to run Scheme programs embedded in Rust.
- The `stak-build` crate compiles Scheme programs in `build.rs` build scripts in Rust crates.
- The `stak-compile` crate is a Stak Scheme compiler to compile Scheme programs into bytecode.

[r7rs]: https://r7rs.org/
