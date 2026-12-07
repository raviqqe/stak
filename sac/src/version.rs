use core::fmt::Write;

/// Prints a version message.
///
/// A package name is used if a binary name is not available. Errors on writes
/// are ignored.
// TODO Take `core::io::Write` instead when it is stabilized.
#[inline(always)]
pub fn print_version(mut writer: impl Write, binary: Option<&str>, package: &str, version: &str) {
    // Formatting the message at runtime costs more code.
    for string in [binary.unwrap_or(package), " ", version, "\n"] {
        let _ = writer.write_str(string);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::string::String;
    use core::fmt;

    #[derive(Default)]
    struct FailingWriter {
        count: usize,
    }

    impl Write for FailingWriter {
        fn write_str(&mut self, _: &str) -> fmt::Result {
            self.count += 1;

            Err(fmt::Error)
        }
    }

    #[test]
    fn print_binary_name() {
        let mut string = String::new();

        print_version(&mut string, Some("foo"), "bar", "1.2.3");

        assert_eq!(string, "foo 1.2.3\n");
    }

    #[test]
    fn fall_back_to_package_name() {
        let mut string = String::new();

        print_version(&mut string, None, "bar", "1.2.3");

        assert_eq!(string, "bar 1.2.3\n");
    }

    #[test]
    fn ignore_write_error() {
        let mut writer = FailingWriter::default();

        print_version(&mut writer, Some("foo"), "bar", "1.2.3");

        assert_eq!(writer.count, 4);
    }
}
