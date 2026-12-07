#[cfg(all(feature = "libc", unix))]
mod libc;
#[cfg(feature = "std")]
mod os;

#[cfg(all(feature = "libc", unix))]
pub use libc::run_libc;
#[cfg(feature = "std")]
pub use os::run;
