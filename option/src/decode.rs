use core::{ffi::CStr, slice};

/// Decodes command line arguments in C.
///
/// Arguments in invalid UTF-8 are decoded into empty strings.
///
/// # Safety
///
/// The `argc` and `argv` arguments should be the ones passed down as
/// arguments to the `main` function in C. The strings in `argv` should not be
/// modified while the decoded arguments are alive.
pub unsafe fn decode_arguments(
    argc: isize,
    argv: *const *const i8,
) -> impl Iterator<Item = &'static str> {
    // SAFETY: Operating systems guarantee the length of `argv` to be `argc`.
    unsafe { slice::from_raw_parts(argv, argc as _) }
        .iter()
        .map(|&argument| {
            // SAFETY: Operating systems guarantee elements in `argv` to be C
            // strings that live until the process exits.
            unsafe { CStr::from_ptr(argument as _) }
                .to_str()
                .unwrap_or_default()
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::vec::Vec;

    fn decode<const N: usize>(arguments: [&'static CStr; N]) -> Vec<&'static str> {
        let arguments = arguments.map(|argument| argument.as_ptr().cast());

        // SAFETY: The arguments are an array of static C strings.
        unsafe { decode_arguments(N as _, arguments.as_ptr()) }.collect()
    }

    #[test]
    fn decode_nothing() {
        assert_eq!(decode([]), [""; 0]);
    }

    #[test]
    fn decode_command_name() {
        assert_eq!(decode([c"stak"]), ["stak"]);
    }

    #[test]
    fn decode_option_and_argument() {
        assert_eq!(
            decode([c"stak", c"--foo", c"bar"]),
            ["stak", "--foo", "bar"]
        );
    }

    #[test]
    fn decode_empty_argument() {
        assert_eq!(decode([c"stak", c""]), ["stak", ""]);
    }

    #[test]
    fn decode_unicode_argument() {
        assert_eq!(decode([c"stak", c"λ"]), ["stak", "λ"]);
    }

    #[test]
    fn decode_invalid_utf8_argument() {
        assert_eq!(decode([c"stak", c"\xff", c"foo"]), ["stak", "", "foo"]);
        assert_eq!(decode([c"\xff", c"foo"]), ["", "foo"]);
    }
}
