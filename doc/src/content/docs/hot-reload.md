---
title: Hot reloading of Scheme scripts in Rust
description: How to reload Scheme scripts dynamically while Rust programs keep running
---

This page explains [hot reloading][hot-reload] of Stak Scheme scripts to change behavior of Rust programs dynamically. By reading this page, you will learn:

- How to enable [hot reloading][hot-reload] of Scheme scripts in Rust projects.
- How to keep updating Scheme scripts in Rust programs during hot reloading.

The full source codes used in this guide is available at the [`examples/hot-reload` directory on GitHub][source].

## Installing dependencies

First, follow [the install instruction](/stak/install#libraries) to add Stak Scheme as dependencies in your Rust crate.

In addition, install [the `axum` crate](https://crates.io/crates/axum) and [the `tokio` crate](https://crates.io/crates/tokio) to build an HTTP server in this guide by running the following commands.

```sh
cargo add axum
cargo add tokio --features rt-multi-thread
```

## Enabling hot reloading

To enable hot reloading, add a [feature](https://doc.rust-lang.org/cargo/reference/features.html) named `hot-reload` to your crate's `Cargo.toml` file which enables the feature of the same name in the `stak` crate. The feature is enabled by default here so that you can disable hot reloading later when you distribute your program.

```toml
[features]
default = ["hot-reload"]
hot-reload = ["stak/hot-reload"]
```

## Preparing a Scheme script

First, prepare a Scheme script named `src/handler.scm` as follows. The script reads a list of numbers from standard input and writes their sum to standard output.

```scheme
(import
  (scheme base)
  (scheme read)
  (scheme write))

(write (apply + (read)))
```

## Adding a build script

Then, add a build script at `build.rs` to build the Scheme source file into bytecode.

```rust
use stak_build::{BuildError, build_r7rs};

fn main() -> Result<(), BuildError> {
    build_r7rs()
}
```

The build script compiles Scheme source files into bytecode files in [the `target` directory](https://doc.rust-lang.org/cargo/reference/build-cache.html) every time you change them and build your crate.

## Running a Scheme script in an HTTP server

Now, you can run the Scheme script in an HTTP server written in Rust.

First, define a `run` function which runs bytecode on a virtual machine with in-memory standard input, output, and error.

```rust
use stak::{
    device::ReadWriteDevice,
    file::VoidFileSystem,
    process_context::VoidProcessContext,
    r7rs::{SmallError, SmallPrimitiveSet},
    time::VoidClock,
    vm::Vm,
};

const HEAP_SIZE: usize = 1 << 16;

fn run(
    bytecode: &[u8],
    input: &[u8],
    output: &mut Vec<u8>,
    error: &mut Vec<u8>,
) -> Result<(), SmallError> {
    let mut heap = [Default::default(); HEAP_SIZE];
    let mut vm = Vm::new(
        &mut heap,
        SmallPrimitiveSet::new(
            ReadWriteDevice::new(input, output, error),
            VoidFileSystem::new(),
            VoidProcessContext::new(),
            VoidClock::new(),
        ),
    )?;

    vm.run(bytecode.iter().copied())
}
```

Secondly, define a `calculate` function which handles HTTP requests by running the Scheme script.

```rust
use axum::{http::StatusCode, response};
use stak::{include_module, module::Module};

async fn calculate(input: String) -> response::Result<(StatusCode, String)> {
    let mut output = vec![];
    let mut error = vec![];

    run(
        // Load the latest bytecode of the Scheme script on every request.
        &include_module!("handler.scm").bytecode(),
        input.as_bytes(),
        &mut output,
        &mut error,
    )
    .map_err(|error| error.to_string())?;

    let error = decode_buffer(error)?;

    Ok(if error.is_empty() {
        (StatusCode::OK, decode_buffer(output)?)
    } else {
        (StatusCode::BAD_REQUEST, error)
    })
}

fn decode_buffer(buffer: Vec<u8>) -> response::Result<String> {
    Ok(String::from_utf8(buffer).map_err(|error| error.to_string())?)
}
```

The main parts for hot reloading are the `include_module!` macro and the `bytecode` method of the module it returns. With the `hot-reload` feature, the macro does not embed bytecode into your program. Instead, the `bytecode` method loads bytecode from the file in the `target` directory and reloads it whenever the file changes. Therefore, call the method every time you run the Scheme script because bytecode returned by the method never changes even after the file changes.

Finally, define a `main` function which starts an HTTP server with the `calculate` function as a handler at the `/calculate` path.

```rust
use axum::{Router, routing::post, serve};
use core::error::Error;

#[tokio::main]
async fn main() -> Result<(), Box<dyn Error>> {
    serve(
        tokio::net::TcpListener::bind("0.0.0.0:3000").await?,
        Router::new().route("/calculate", post(calculate)),
    )
    .await?;

    Ok(())
}
```

## Updating a Scheme script during hot reloading

First, start the HTTP server by running the following command.

```sh
cargo run
```

Then, send an HTTP request to the server in another terminal. The server responds with a sum of the numbers in the request.

```sh
curl -f -X POST --data '(1 2 3 4 5)' http://localhost:3000/calculate # -> 15
```

Now, modify the Scheme script at `src/handler.scm` to calculate a product of the numbers instead.

```scheme
(import
  (scheme base)
  (scheme read)
  (scheme write))

(write (apply * (read)))
```

Then, build your crate again while the server keeps running.

```sh
cargo build
```

When you send the same request again, the server responds with the new result without restarting.

```sh
curl -f -X POST --data '(1 2 3 4 5)' http://localhost:3000/calculate # -> 120
```

You can keep updating the Scheme script and building your crate in the same way while the server is running. Note that you need to build your crate with the same options as the running program, such as `--release`, because bytecode files are stored in different directories for different [profiles](https://doc.rust-lang.org/cargo/reference/profiles.html) and features.

## Disabling hot reloading

Programs with hot reloading read bytecode files in the `target` directory at run time. Therefore, you should disable hot reloading when you distribute your programs by building them with the `--no-default-features` option as follows. Then, the `include_module!` macro embeds bytecode into your programs.

```sh
cargo build --release --no-default-features
```

## References

- [`examples/hot-reload` directory on GitHub][source]

[hot-reload]: https://en.wikipedia.org/wiki/Hot_swapping#Software_development
[source]: https://github.com/raviqqe/stak/tree/main/examples/hot-reload
