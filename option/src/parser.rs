use core::iter::Peekable;

/// A command line option parser.
///
/// It skips a command name. As an iterator, it consumes arguments whether they
/// are options, values of options, or other arguments.
///
/// # Examples
///
/// ```rust
/// use stak_option::Parser;
///
/// let mut parser = Parser::new(["stak", "--version", "--", "foo.scm"]);
/// let mut version = false;
///
/// while let Some(option) = parser.peek_option() {
///     match option {
///         "--version" => {
///             parser.next();
///             version = true;
///         }
///         _ => break,
///     }
/// }
///
/// assert!(version);
/// assert_eq!(parser.index(), 3);
/// assert_eq!(parser.next(), Some("foo.scm"));
/// ```
pub struct Parser<I: Iterator<Item: AsRef<str>>> {
    arguments: Peekable<I>,
    index: usize,
    delimited: bool,
}

impl<I: Iterator<Item: AsRef<str>>> Parser<I> {
    /// Creates a parser.
    pub fn new(arguments: impl IntoIterator<IntoIter = I>) -> Self {
        let mut arguments = arguments.into_iter();

        // Skipping a command name here costs less code than a skip adapter.
        arguments.next();

        Self {
            arguments: arguments.peekable(),
            index: 1,
            delimited: false,
        }
    }

    /// Returns the next argument as an option without consuming it.
    ///
    /// A delimiter of `--` ends options and is consumed. Nothing is returned
    /// after options end.
    pub fn peek_option(&mut self) -> Option<&str> {
        if !self.delimited
            && self
                .arguments
                .peek()
                .is_some_and(|argument| argument.as_ref() == "--")
        {
            self.next();
            self.delimited = true;
        }

        if self.delimited {
            None
        } else {
            self.arguments.peek().map(AsRef::as_ref)
        }
    }

    /// Returns an index of the next argument.
    pub const fn index(&self) -> usize {
        self.index
    }
}

impl<I: Iterator<Item: AsRef<str>>> Iterator for Parser<I> {
    type Item = I::Item;

    fn next(&mut self) -> Option<Self::Item> {
        self.arguments.next().inspect(|_| self.index += 1)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::{string::String, vec::Vec};

    #[test]
    fn parse_nothing() {
        let mut parser = Parser::new([""; 0]);

        assert_eq!(parser.peek_option(), None);
        assert_eq!(parser.index(), 1);
        assert_eq!(parser.next(), None);
        assert_eq!(parser.index(), 1);
    }

    #[test]
    fn parse_command_name() {
        let mut parser = Parser::new(["stak"]);

        assert_eq!(parser.peek_option(), None);
        assert_eq!(parser.index(), 1);
        assert_eq!(parser.next(), None);
        assert_eq!(parser.index(), 1);
    }

    #[test]
    fn parse_arguments() {
        let mut parser = Parser::new(["stak", "foo", "bar"]);

        assert_eq!(parser.next(), Some("foo"));
        assert_eq!(parser.next(), Some("bar"));
        assert_eq!(parser.next(), None);
        assert_eq!(parser.index(), 3);
    }

    #[test]
    fn parse_options() {
        let mut parser = Parser::new(["stak", "--foo", "-b", "42", "--", "--baz"]);

        assert_eq!(parser.peek_option(), Some("--foo"));
        assert_eq!(parser.next(), Some("--foo"));
        assert_eq!(parser.peek_option(), Some("-b"));
        assert_eq!(parser.next(), Some("-b"));
        assert_eq!(parser.next(), Some("42"));
        assert_eq!(parser.peek_option(), None);
        assert_eq!(parser.index(), 5);
        assert_eq!(parser.next(), Some("--baz"));
        assert_eq!(parser.next(), None);
    }

    #[test]
    fn parse_owned_arguments() {
        let mut parser = Parser::new(["stak", "--foo", "bar"].map(String::from));

        assert_eq!(parser.peek_option(), Some("--foo"));
        assert_eq!(parser.next(), Some("--foo".into()));
        assert_eq!(parser.next(), Some("bar".into()));
    }

    mod peek_option {
        use super::*;

        #[test]
        fn peek_first_option() {
            let mut parser = Parser::new(["stak", "--foo"]);

            assert_eq!(parser.peek_option(), Some("--foo"));
            assert_eq!(parser.index(), 1);
        }

        #[test]
        fn peek_option_repeatedly() {
            let mut parser = Parser::new(["stak", "--foo", "--bar"]);

            assert_eq!(parser.peek_option(), Some("--foo"));
            assert_eq!(parser.peek_option(), Some("--foo"));
            assert_eq!(parser.index(), 1);
        }

        #[test]
        fn peek_option_after_option() {
            let mut parser = Parser::new(["stak", "--foo", "--bar"]);

            parser.next();

            assert_eq!(parser.peek_option(), Some("--bar"));
            assert_eq!(parser.index(), 2);
        }

        #[test]
        fn peek_other_argument() {
            assert_eq!(Parser::new(["stak", "foo"]).peek_option(), Some("foo"));
            assert_eq!(Parser::new(["stak", "42"]).peek_option(), Some("42"));
            assert_eq!(Parser::new(["stak", "-"]).peek_option(), Some("-"));
            assert_eq!(Parser::new(["stak", ""]).peek_option(), Some(""));
        }

        #[test]
        fn peek_option_with_attached_value() {
            assert_eq!(
                Parser::new(["stak", "--foo=42"]).peek_option(),
                Some("--foo=42")
            );
            assert_eq!(Parser::new(["stak", "-f42"]).peek_option(), Some("-f42"));
        }

        #[test]
        fn peek_option_after_delimiter_as_value() {
            let mut parser = Parser::new(["stak", "--foo", "--", "--bar"]);

            parser.next();

            assert_eq!(parser.next(), Some("--"));
            assert_eq!(parser.peek_option(), Some("--bar"));
        }

        #[test]
        fn peek_nothing_after_options() {
            let mut parser = Parser::new(["stak", "--foo"]);

            parser.next();

            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.index(), 2);
        }

        #[test]
        fn consume_delimiter() {
            let mut parser = Parser::new(["stak", "--", "foo"]);

            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.index(), 2);
            assert_eq!(parser.next(), Some("foo"));
        }

        #[test]
        fn consume_delimiter_without_argument() {
            let mut parser = Parser::new(["stak", "--"]);

            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.index(), 2);
            assert_eq!(parser.next(), None);
        }

        #[test]
        fn consume_delimiter_after_option() {
            let mut parser = Parser::new(["stak", "--foo", "--", "--bar"]);

            parser.next();

            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.index(), 3);
            assert_eq!(parser.next(), Some("--bar"));
        }

        #[test]
        fn ignore_option_after_delimiter() {
            let mut parser = Parser::new(["stak", "--", "--foo"]);

            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.index(), 2);
            assert_eq!(parser.next(), Some("--foo"));
        }

        #[test]
        fn ignore_delimiter_after_delimiter() {
            let mut parser = Parser::new(["stak", "--", "--", "foo"]);

            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.index(), 2);
            assert_eq!(parser.next(), Some("--"));
            assert_eq!(parser.peek_option(), None);
            assert_eq!(parser.next(), Some("foo"));
        }

        #[test]
        fn ignore_command_name() {
            assert_eq!(Parser::new(["--foo"]).peek_option(), None);
            assert_eq!(Parser::new(["--", "--foo"]).peek_option(), Some("--foo"));
        }
    }

    mod next {
        use super::*;

        #[test]
        fn consume_argument_after_peek() {
            let mut parser = Parser::new(["stak", "--foo", "bar"]);

            assert_eq!(parser.peek_option(), Some("--foo"));
            assert_eq!(parser.next(), Some("--foo"));
            assert_eq!(parser.index(), 2);
        }

        #[test]
        fn consume_delimiter_as_argument() {
            let mut parser = Parser::new(["stak", "--", "--foo"]);

            assert_eq!(parser.next(), Some("--"));
            assert_eq!(parser.index(), 2);
            assert_eq!(parser.peek_option(), Some("--foo"));
        }

        #[test]
        fn collect_rest_arguments() {
            let mut parser = Parser::new(["stak", "--foo", "--", "bar", "--baz"]);

            parser.next();
            parser.peek_option();

            assert_eq!(parser.collect::<Vec<_>>(), ["bar", "--baz"]);
        }
    }

    mod index {
        use super::*;

        #[test]
        fn count_consumed_arguments() {
            let mut parser = Parser::new(["stak", "foo", "bar", "baz"]);

            for index in 1..4 {
                assert_eq!(parser.index(), index);
                parser.next();
            }

            assert_eq!(parser.index(), 4);
            parser.next();
            assert_eq!(parser.index(), 4);
        }

        #[test]
        fn keep_index_on_peek() {
            let mut parser = Parser::new(["stak", "--foo"]);

            parser.peek_option();
            parser.peek_option();

            assert_eq!(parser.index(), 1);
        }
    }
}
