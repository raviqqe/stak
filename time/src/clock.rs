#[cfg(all(feature = "libc", unix))]
mod libc;
#[cfg(feature = "std")]
mod os;
mod void;

use core::error::Error;
#[cfg(all(feature = "libc", unix))]
pub use libc::LibcClock;
#[cfg(feature = "std")]
pub use os::OsClock;
pub use void::VoidClock;

/// A clock.
pub trait Clock {
    /// An error.
    type Error: Error;

    /// Returns a current jiffy.
    fn current_jiffy(&self) -> Result<u64, Self::Error>;

    /// Returns jiffies per second.
    fn jiffies_per_second(&self) -> u64;
}
