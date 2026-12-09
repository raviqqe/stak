//! A command to run a bytecode file on a virtual machine.
//!
//! # Usage
//!
//! ```sh
//! stak-vm foo.bc
//! ```

#![cfg_attr(not(feature = "std"), no_std)]
#![cfg_attr(all(not(feature = "std"), not(test)), no_main)]

#[cfg(all(not(feature = "std"), test))]
extern crate alloc;
#[cfg(all(not(feature = "std"), test))]
extern crate std;

mod options;

// The dependency of the libc backend is unused when both backends are enabled.
#[cfg(all(feature = "libc", feature = "std"))]
use stak_libc as _;

cfg_select! {
    feature = "std" => {
        mod os;

        use os::main;
    }
    _ => {
        mod libc;

        use libc::main;
    }
}

#[cfg(test)]
mod tests {
    use std::panic::catch_unwind;

    #[test]
    fn catch_panic() {
        assert!(catch_unwind(|| panic!()).is_err());
    }
}
