use crate::ProcessContext;
use alloc::{string::String, vec::Vec};
use core::ops::Range;
use std::{
    env::{args, vars},
    sync::LazyLock,
};

static ARGUMENTS: LazyLock<Vec<String>> = LazyLock::new(|| args().collect());
static ENVIRONMENT_VARIABLES: LazyLock<Vec<(String, String)>> = LazyLock::new(|| vars().collect());

/// A process context provided by an operating system.
pub struct OsProcessContext {
    argument_skip: Range<usize>,
}

impl OsProcessContext {
    /// Creates a process context.
    pub const fn new() -> Self {
        Self {
            argument_skip: 0..0,
        }
    }

    /// Sets a range of arguments to skip.
    pub const fn with_argument_skip(self, skip: Range<usize>) -> Self {
        Self {
            argument_skip: skip,
        }
    }
}

impl ProcessContext for OsProcessContext {
    fn command_line_rev(&self) -> impl IntoIterator<Item = &str> {
        skip_arguments(&ARGUMENTS, self.argument_skip.clone())
            .map(AsRef::as_ref)
            .rev()
    }

    fn environment_variables(&self) -> impl IntoIterator<Item = (&str, &str)> {
        ENVIRONMENT_VARIABLES
            .iter()
            .map(|(key, value)| (key.as_ref(), value.as_ref()))
    }
}

impl Default for OsProcessContext {
    fn default() -> Self {
        Self::new()
    }
}

fn skip_arguments<T>(arguments: &[T], skip: Range<usize>) -> impl DoubleEndedIterator<Item = &T> {
    let end = skip.end.min(arguments.len());

    arguments[..skip.start.min(end)]
        .iter()
        .chain(&arguments[end..])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_line_rev() {
        assert_eq!(
            OsProcessContext::new()
                .command_line_rev()
                .into_iter()
                .collect::<Vec<_>>(),
            args().rev().collect::<Vec<_>>()
        );
    }

    #[test]
    fn environment_variables() {
        assert_eq!(
            OsProcessContext::new()
                .environment_variables()
                .into_iter()
                .collect::<Vec<_>>(),
            vars()
                .collect::<Vec<_>>()
                .iter()
                .map(|(key, value)| (key.as_str(), value.as_str()))
                .collect::<Vec<_>>()
        );
    }

    mod with_argument_skip {
        use super::*;

        fn skip(range: Range<usize>) -> Vec<&'static str> {
            skip_arguments(&["foo", "bar", "baz", "qux"], range)
                .copied()
                .collect()
        }

        #[test]
        fn skip_first_arguments() {
            assert_eq!(skip(0..2), ["baz", "qux"]);
        }

        #[test]
        fn skip_middle_arguments() {
            assert_eq!(skip(1..3), ["foo", "qux"]);
        }

        #[test]
        fn skip_last_arguments() {
            assert_eq!(skip(2..4), ["foo", "bar"]);
        }

        #[test]
        fn skip_empty_range() {
            assert_eq!(skip(2..2), ["foo", "bar", "baz", "qux"]);
        }

        #[test]
        #[expect(clippy::reversed_empty_ranges)]
        fn skip_inverted_range() {
            assert_eq!(skip(3..1), ["foo", "bar", "baz", "qux"]);
        }

        #[test]
        fn skip_range_across_end() {
            assert_eq!(skip(2..6), ["foo", "bar"]);
        }

        #[test]
        fn skip_range_after_end() {
            assert_eq!(skip(5..7), ["foo", "bar", "baz", "qux"]);
        }

        #[test]
        fn skip_command_name() {
            assert_eq!(
                OsProcessContext::new()
                    .with_argument_skip(0..1)
                    .command_line_rev()
                    .into_iter()
                    .collect::<Vec<_>>(),
                args().skip(1).rev().collect::<Vec<_>>()
            );
        }
    }
}
