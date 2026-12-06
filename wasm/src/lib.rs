//! A Stak Scheme interpreter in WASM.

#![cfg_attr(all(doc, not(doctest)), feature(doc_cfg))]

#[cfg(feature = "compile")]
mod compile;
#[cfg(feature = "repl")]
mod repl;
#[cfg(feature = "run")]
mod run;
#[cfg(feature = "run_vm")]
mod run_vm;

#[cfg(feature = "compile")]
pub use compile::compile;
#[cfg(feature = "repl")]
pub use repl::repl;
#[cfg(feature = "run")]
pub use run::run;
#[cfg(feature = "run_vm")]
pub use run_vm::run_vm;

// A dependency of the asynchronous REPL is unused without the REPL.
#[cfg(all(feature = "async", not(feature = "repl")))]
use wasm_bindgen_futures as _;
