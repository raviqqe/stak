//! A Stak Scheme interpreter in WASM.

#![cfg_attr(all(doc, not(doctest)), feature(doc_cfg))]

#[cfg(feature = "compile")]
mod compile;
#[cfg(feature = "interpret")]
mod interpret;
#[cfg(feature = "repl")]
mod repl;
#[cfg(feature = "run")]
mod run;

#[cfg(feature = "compile")]
pub use compile::compile;
#[cfg(feature = "interpret")]
pub use interpret::interpret;
#[cfg(feature = "repl")]
pub use repl::repl;
#[cfg(feature = "run")]
pub use run::run;

// The `async` feature enables the crate although only the REPL uses it.
#[cfg(all(feature = "async", not(feature = "repl")))]
use wasm_bindgen_futures as _;
