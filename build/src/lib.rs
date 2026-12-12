//! Build scripts for Stak Scheme.
//!
//! See the [`stak`](https://docs.rs/stak) crate's documentation for full examples.
//!
//! # Examples
//!
//! To build all R7RS Scheme files into bytecode, add [the following `build.rs` build script](https://doc.rust-lang.org/cargo/reference/build-scripts.html)
//! in your crate. Then, you can include them into source files in Rust
//! using the [`stak::include_module`][include_module] macro.
//!
//! ```rust no_run
//! use stak_build::{build_r7rs, BuildError};
//!
//! fn main() -> Result<(), BuildError> {
//!     build_r7rs()
//! }
//! ```
//!
//! [include_module]: https://docs.rs/stak/latest/stak/macro.include_module.html

extern crate alloc;

mod error;

use alloc::sync::Arc;
use core::{
    hash::{Hash, Hasher},
    iter,
};
pub use error::BuildError;
use glob::{Paths, glob};
use stak_compiler::compile_r7rs;
use std::{
    env,
    ffi::OsStr,
    hash::DefaultHasher,
    path::{Path, PathBuf},
    process::Stdio,
};
use tokio::{
    fs::{canonicalize, create_dir_all, metadata, read, read_to_string, write},
    io::AsyncWriteExt,
    process::Command,
    runtime::Runtime,
    spawn,
};
use which::which;

const SOURCE_DIRECTORY: &str = "src";

/// Builds R7RS Scheme source files into bytecode files.
///
/// This function builds all Scheme source files with the `.scm` file extension
/// under the `src` directory. The resulting bytecode files are stored under the
/// `target` directory.
///
/// Cargo reruns the build script whenever files under the `src` directory are
/// added, removed, or modified. This function compiles the source files again
/// only if any of them, the compiler, or the build script has changed since its
/// last run. It does not track other files that the source files include or
/// import, and Cargo does not rerun the build script when you switch
/// `stak-compile` versions. In those cases, update the modification time of one
/// of the source files or run `cargo clean -p <package>`.
pub fn build_r7rs() -> Result<(), BuildError> {
    let runtime = Runtime::new()?;
    let _ = runtime.enter();

    runtime.block_on(build(glob("**/*.scm")?))?;

    Ok(())
}

async fn build(paths: Paths) -> Result<(), BuildError> {
    let compiler = which("stak-compile").ok().map(Arc::new);

    if compiler.is_none() {
        println!("cargo::warning={}",
            [
                "Using an internal compiler for Stak Scheme.",
                "It can be very slow unless you modify `profile.<profile>.build-override` in your `Cargo.toml` file to set `opt-level = 3`.",
                "For more information, see https://doc.rust-lang.org/cargo/reference/profiles.html#build-dependencies.",
                "Also, consider installing the external compiler by running `cargo install stak-compile`.",
            ].join(" ")
        );
    }

    let out_directory_variable = env::var("OUT_DIR")?;
    let out_directory = Path::new(&out_directory_variable);

    // Watch the source directory as well as source files so that Cargo reruns
    // the build script when source files are added.
    if Path::new(SOURCE_DIRECTORY).is_dir() {
        println!("cargo::rerun-if-changed={SOURCE_DIRECTORY}");
    }

    let mut hasher = DefaultHasher::new();

    // The build script embeds the prelude and the internal compiler.
    for path in iter::once(env::current_exe()?).chain(compiler.as_deref().cloned()) {
        let path = canonicalize(path).await?;
        let metadata = metadata(&path).await?;

        (path, metadata.len(), metadata.modified()?).hash(&mut hasher);
    }

    let mut futures = vec![];

    for path in paths {
        let path = path?;

        if path
            .iter()
            .any(|component| component == OsStr::new("target"))
        {
            continue;
        }

        println!("cargo::rerun-if-changed={}", path.display());

        // Hash modification times as well as contents because the files might
        // change between hashing and compilation.
        path.hash(&mut hasher);
        metadata(&path).await?.modified()?.hash(&mut hasher);
        read(&path).await?.hash(&mut hasher);

        let out_path = out_directory.join(&path);
        futures.push(compile(path, out_path, compiler.clone()))
    }

    let fingerprint_path = out_directory.join(".fingerprint");
    let fingerprint = hasher.finish().to_string();

    if read_to_string(&fingerprint_path)
        .await
        .is_ok_and(|content| content == fingerprint)
    {
        return Ok(());
    }

    // Invalidate the old fingerprint first so that a failed or interrupted
    // build never looks up to date.
    write(&fingerprint_path, "").await?;

    // Spawn all compilations before waiting for any of them.
    for handle in futures.into_iter().map(spawn).collect::<Vec<_>>() {
        handle.await??;
    }

    write(fingerprint_path, fingerprint).await?;

    Ok(())
}

async fn compile(
    src_path: PathBuf,
    out_path: PathBuf,
    compiler: Option<Arc<PathBuf>>,
) -> Result<(), BuildError> {
    let buffer = if let Some(path) = compiler {
        let mut command = Command::new(&*path)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()?;
        let mut stdin = command.stdin.take().expect("stdin");
        let input = spawn(async move {
            stdin
                .write_all(include_str!("prelude.scm").as_bytes())
                .await?;
            stdin.write_all(&read(src_path).await?).await
        });
        let output = command.wait_with_output().await?;

        if !output.status.success() {
            return Err(BuildError::ExternalCompiler(output.status));
        }

        input.await??;

        output.stdout
    } else {
        let mut buffer = vec![];

        compile_r7rs(&*read(&src_path).await?, &mut buffer)?;

        buffer
    };

    if let Some(path) = out_path.parent() {
        create_dir_all(path).await?;
    }

    write(out_path, &buffer).await?;

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::time::Duration;
    use tempfile::tempdir;
    use tokio::{fs::try_exists, time::timeout};

    async fn compile_with_cat(source: &[u8]) -> Vec<u8> {
        let directory = tempdir().unwrap();
        let src_path = directory.path().join("foo.scm");
        let out_path = directory.path().join("foo.bc");
        write(&src_path, source).await.unwrap();

        timeout(
            Duration::from_secs(60),
            compile(src_path, out_path.clone(), Some(Arc::new("cat".into()))),
        )
        .await
        .unwrap()
        .unwrap();

        read(out_path).await.unwrap()
    }

    #[tokio::test]
    async fn compile_with_external_compiler() {
        assert_eq!(
            compile_with_cat(b"(foo)").await,
            [include_bytes!("prelude.scm").as_slice(), b"(foo)"].concat()
        );
    }

    #[tokio::test]
    async fn compile_large_source_with_external_compiler() {
        let source = vec![b'a'; 1 << 22];

        assert_eq!(
            compile_with_cat(&source).await,
            [include_bytes!("prelude.scm").as_slice(), &source].concat()
        );
    }

    #[tokio::test]
    async fn fail_to_compile_with_external_compiler() {
        let directory = tempdir().unwrap();
        let src_path = directory.path().join("foo.scm");
        let out_path = directory.path().join("foo.bc");
        write(&src_path, b"(foo)").await.unwrap();

        assert!(matches!(
            compile(src_path, out_path.clone(), Some(Arc::new("false".into()))).await,
            Err(BuildError::ExternalCompiler(status)) if status.code() == Some(1)
        ));
        assert!(!try_exists(out_path).await.unwrap());
    }
}
