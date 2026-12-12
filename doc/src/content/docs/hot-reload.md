---
title: Hot reloading of Scheme scripts in Rust
description: How to reload Scheme scripts dynamically while Rust programs keep running
---

This page explains [hot reloading][hot-reload] of Stak Scheme scripts to change behavior of Rust programs dynamically. By reading this page, you will learn:

- How to enable [hot reloading][hot-reload] of Scheme scripts in Rust projects.
- How to keep updating Scheme scripts in Rust programs during hot reloading.

This guide builds an HTTP server that runs a Scheme script on every request. The [`examples/hot-reload` directory on GitHub][source] contains the full source code used in this guide.

## Installing dependencies

To add Stak Scheme to your Rust crate, follow [the install instruction](/stak/install#libraries).

The HTTP server in this guide uses [the `axum` crate](https://crates.io/crates/axum) and [the `tokio` crate](https://crates.io/crates/tokio). To install them, run the following commands:

```sh
cargo add axum
cargo add tokio --features macros,net,rt-multi-thread
```

## Enabling hot reloading

The `stak` crate provides hot reloading as its `hot-reload` [feature](https://doc.rust-lang.org/cargo/reference/features.html). To turn hot reloading on and off without changing your code, define a feature of the same name in your crate that enables the feature of the `stak` crate. Add the following lines to the `Cargo.toml` file of your crate:

```toml
[features]
default = ["hot-reload"]
hot-reload = ["stak/hot-reload"]
```

The `default` entry enables hot reloading by default so that you do not need any options for `cargo run` and `cargo build` during development. The [Disabling hot reloading](#disabling-hot-reloading) section explains how to disable it and when not to enable it by default.

## Preparing a Scheme script

The Scheme script in this guide reads a list of numbers from standard input and writes their sum to standard output. Create a file at `src/handler.scm` with the following content:

```scheme
(import
  (scheme base)
  (scheme read)
  (scheme write))

(write (apply + (read)))
```

## Adding a build script

Stak Scheme virtual machines run bytecode compiled from Scheme scripts rather than the scripts themselves. To compile Scheme scripts into bytecode files when you build your crate, add the following build script at `build.rs`:

```rust
use stak_build::{BuildError, build_r7rs};

fn main() -> Result<(), BuildError> {
    build_r7rs()
}
```

The `build_r7rs` function compiles every Scheme script in your crate into a bytecode file in [the `target` directory](https://doc.rust-lang.org/cargo/reference/build-cache.html). Cargo runs the build script again whenever you change a Scheme script and build your crate.

## Running a Scheme script in an HTTP server

The HTTP server runs the Scheme script whenever it receives a `POST` request at the `/calculate` path. Write the server in the `src/main.rs` file in the following three steps.

First, define a `run` function that runs bytecode on a virtual machine. The function passes its input to the Scheme script as standard input and collects standard output and standard error of the script into buffers:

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
    // Prepare a heap memory for the virtual machine.
    let mut heap = [Default::default(); HEAP_SIZE];
    let mut vm = Vm::new(
        &mut heap,
        SmallPrimitiveSet::new(
            // Use in-memory buffers as standard input, output, and error.
            ReadWriteDevice::new(input, output, error),
            // Disable the other primitives that the script does not need.
            VoidFileSystem::new(),
            VoidProcessContext::new(),
            VoidClock::new(),
        ),
    )?;

    vm.run(bytecode.iter().copied())
}
```

Next, define a `calculate` function that handles requests at the `/calculate` path. The function runs the Scheme script with the request body as standard input and responds with standard output of the script or an error message:

```rust
use axum::{http::StatusCode, response};
use stak::{include_module, module::Module};

async fn calculate(input: String) -> response::Result<(StatusCode, String)> {
    let mut output = vec![];
    let mut error = vec![];

    let result = run(
        // Get the bytecode per request to pick up changes in the bytecode file.
        &include_module!("handler.scm").bytecode(),
        input.as_bytes(),
        &mut output,
        &mut error,
    );
    let error = decode_buffer(error)?;

    Ok(if !error.is_empty() {
        // The script writes an error message to standard error when it fails.
        (StatusCode::BAD_REQUEST, error)
    } else if let Err(error) = result {
        // Any other failure of the virtual machine is a server error.
        (StatusCode::INTERNAL_SERVER_ERROR, error.to_string())
    } else {
        (StatusCode::OK, decode_buffer(output)?)
    })
}

fn decode_buffer(buffer: Vec<u8>) -> response::Result<String> {
    Ok(String::from_utf8(buffer).map_err(|error| error.to_string())?)
}
```

Hot reloading in the `calculate` function relies on the `include_module!` macro and the `bytecode` method. With the `hot-reload` feature, the `include_module!` macro does not embed bytecode into your program. Instead, the macro refers to the bytecode file in the `target` directory, and the `bytecode` method reloads the bytecode file after the file changes. Each value that the method returns keeps the same bytecode, even after the file changes. Therefore, call the `bytecode` method every time you run the Scheme script.

Finally, define a `main` function that starts the HTTP server on port 3000 and routes `POST` requests at the `/calculate` path to the `calculate` function:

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

With hot reloading, you rebuild your crate to apply changes in the Scheme script to the running HTTP server. The build script writes bytecode files into a different directory for each [profile](https://doc.rust-lang.org/cargo/reference/profiles.html) and set of features, and the server reads only the files built with its own profile and features. Therefore, if you start the server with options such as `--release`, build your crate with the same options.

To update the Scheme script without restarting the server, follow these steps:

1. Start the HTTP server:

   ```sh
   cargo run
   ```

2. From another terminal, send an HTTP request to the server:

   ```sh
   curl -f -X POST --data '(1 2 3 4 5)' http://localhost:3000/calculate # -> 15
   ```

   The server responds with `15`, the sum of the numbers in the request.

3. Change the Scheme script at `src/handler.scm` to calculate the product of the numbers instead of their sum:

   ```scheme
   (import
     (scheme base)
     (scheme read)
     (scheme write))

   (write (apply * (read)))
   ```

4. Build your crate:

   ```sh
   cargo build
   ```

   The build script compiles the changed Scheme script into the bytecode file that the server reads.

5. Send the same request again:

   ```sh
   curl -f -X POST --data '(1 2 3 4 5)' http://localhost:3000/calculate # -> 120
   ```

   The server responds with `120`, the product of the numbers, without restarting.

To keep updating the Scheme script, repeat steps 3 to 5 while the server keeps running.

## Disabling hot reloading

Programs with hot reloading read bytecode files in the `target` directory at run time, so they fail on machines without the directory. When you distribute your program, disable hot reloading by building it with the `--no-default-features` option:

```sh
cargo build --release --no-default-features
```

The `--no-default-features` option disables the `hot-reload` feature of your crate, which is its only default feature in this guide. Without the feature, the `include_module!` macro embeds bytecode into your program, and the program no longer needs the `target` directory.

If you publish your crate to a registry such as crates.io, do not enable the `hot-reload` feature by default. Unless you specify a target directory, the `cargo install` command builds a crate from a registry in a temporary directory and deletes the directory after installation. As a result, programs installed with hot reloading fail to find their bytecode files.

## References

- [`examples/hot-reload` directory on GitHub][source]

[hot-reload]: https://en.wikipedia.org/wiki/Hot_swapping#Software_development
[source]: https://github.com/raviqqe/stak/tree/main/examples/hot-reload
