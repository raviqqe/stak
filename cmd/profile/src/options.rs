mod error;

use error::OptionError;

#[derive(Debug, Eq, PartialEq)]
pub enum Command<T> {
    Version,
    Run {
        profile_file: T,
        heap_size: Option<usize>,
        bytecode_file: T,
        bytecode_file_index: usize,
    },
    Analyze(Analysis),
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Analysis {
    Duration,
    StackCollapse,
    StackReverse,
    Flamegraph,
}

impl<T: AsRef<str>> Command<T> {
    pub fn parse(arguments: impl IntoIterator<Item = T>) -> Result<Self, OptionError> {
        let mut arguments = arguments.into_iter().enumerate().skip(1);

        match arguments
            .next()
            .as_ref()
            .map(|(_, argument)| argument.as_ref())
        {
            Some("--version") => Ok(Self::Version),
            Some("run") => Self::parse_run(arguments),
            Some("analyze") => Self::parse_analyze(arguments.map(|(_, argument)| argument)),
            _ => Err(OptionError::Command),
        }
    }

    fn parse_run(mut arguments: impl Iterator<Item = (usize, T)>) -> Result<Self, OptionError> {
        let mut profile_file = None;
        let mut heap_size = None;

        let (bytecode_file_index, bytecode_file) = loop {
            let (index, argument) = arguments.next().ok_or(OptionError::MissingBytecodeFile)?;

            match argument.as_ref() {
                "-p" | "--profile" => {
                    profile_file = Some(
                        arguments
                            .next()
                            .map(|(_, file)| file)
                            .ok_or(OptionError::MissingProfileFile)?,
                    );
                }
                "-s" | "--heap-size" => {
                    heap_size = Some(
                        arguments
                            .next()
                            .and_then(|(_, size)| size.as_ref().parse().ok())
                            .ok_or(OptionError::HeapSize)?,
                    );
                }
                "--" => break arguments.next().ok_or(OptionError::MissingBytecodeFile)?,
                _ => break (index, argument),
            }
        };

        Ok(Self::Run {
            profile_file: profile_file.ok_or(OptionError::MissingProfileFile)?,
            heap_size,
            bytecode_file,
            bytecode_file_index,
        })
    }

    fn parse_analyze(mut arguments: impl Iterator<Item = T>) -> Result<Self, OptionError> {
        let analysis = match arguments.next().as_ref().map(AsRef::as_ref) {
            Some("duration") => Analysis::Duration,
            Some("stack-collapse") => Analysis::StackCollapse,
            Some("stack-reverse") => Analysis::StackReverse,
            Some("flamegraph") => Analysis::Flamegraph,
            _ => return Err(OptionError::Analysis),
        };

        if arguments.next().is_some() {
            return Err(OptionError::Argument);
        }

        Ok(Self::Analyze(analysis))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_owned_arguments() {
        assert_eq!(
            Command::parse(
                ["stak-profile", "run", "-p", "profile.txt", "foo.bc"].map(String::from)
            ),
            Ok(Command::Run {
                profile_file: "profile.txt".into(),
                heap_size: None,
                bytecode_file: "foo.bc".into(),
                bytecode_file_index: 4,
            })
        );
    }

    #[test]
    fn reject_nothing() {
        assert_eq!(Command::parse([""; 0]), Err(OptionError::Command));
    }

    mod command {
        use super::*;

        #[test]
        fn reject_missing_command() {
            assert_eq!(Command::parse(["stak-profile"]), Err(OptionError::Command));
        }

        #[test]
        fn reject_unknown_command() {
            assert_eq!(
                Command::parse(["stak-profile", "foo"]),
                Err(OptionError::Command)
            );
            assert_eq!(
                Command::parse(["stak-profile", ""]),
                Err(OptionError::Command)
            );
            assert_eq!(
                Command::parse(["stak-profile", "--help"]),
                Err(OptionError::Command)
            );
        }

        #[test]
        fn reject_option_before_command() {
            assert_eq!(
                Command::parse(["stak-profile", "-p", "profile.txt", "run", "foo.bc"]),
                Err(OptionError::Command)
            );
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "-s",
                    "42",
                    "run",
                    "-p",
                    "profile.txt",
                    "foo.bc"
                ]),
                Err(OptionError::Command)
            );
        }

        #[test]
        fn reject_delimiter_before_command() {
            assert_eq!(
                Command::parse(["stak-profile", "--", "run", "-p", "profile.txt", "foo.bc"]),
                Err(OptionError::Command)
            );
        }
    }

    mod version {
        use super::*;

        #[test]
        fn parse_option() {
            assert_eq!(
                Command::parse(["stak-profile", "--version"]),
                Ok(Command::Version)
            );
        }

        #[test]
        fn parse_option_before_command() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "--version",
                    "run",
                    "-p",
                    "profile.txt",
                    "foo.bc"
                ]),
                Ok(Command::Version)
            );
        }

        #[test]
        fn parse_option_before_unknown_command() {
            assert_eq!(
                Command::parse(["stak-profile", "--version", "foo"]),
                Ok(Command::Version)
            );
        }

        #[test]
        fn parse_repeated_option() {
            assert_eq!(
                Command::parse(["stak-profile", "--version", "--version"]),
                Ok(Command::Version)
            );
        }

        #[test]
        fn ignore_option_after_file() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "foo.bc",
                    "--version"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn reject_option_as_command_name() {
            assert_eq!(Command::parse(["--version"]), Err(OptionError::Command));
        }

        #[test]
        fn reject_unknown_option() {
            assert_eq!(
                Command::parse(["stak-profile", "-V"]),
                Err(OptionError::Command)
            );
            assert_eq!(
                Command::parse(["stak-profile", "--versions"]),
                Err(OptionError::Command)
            );
        }

        #[test]
        fn reject_option_after_analyze_command() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "--version"]),
                Err(OptionError::Analysis)
            );
        }
    }

    mod profile_file {
        use super::*;

        #[test]
        fn parse_short_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "foo.bc"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_long_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "--profile", "profile.txt", "foo.bc"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_last_option() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "foo.txt",
                    "--profile",
                    "bar.txt",
                    "foo.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "bar.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 6,
                })
            );
        }

        #[test]
        fn parse_empty_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "", "foo.bc"]),
                Ok(Command::Run {
                    profile_file: "",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_option_as_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "-p", "foo.bc"]),
                Ok(Command::Run {
                    profile_file: "-p",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "-s", "42"]),
                Ok(Command::Run {
                    profile_file: "-s",
                    heap_size: None,
                    bytecode_file: "42",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_delimiter_as_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "--", "foo.bc"]),
                Ok(Command::Run {
                    profile_file: "--",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn reject_missing_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
        }

        #[test]
        fn reject_missing_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p"]),
                Err(OptionError::MissingProfileFile)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "--profile"]),
                Err(OptionError::MissingProfileFile)
            );
        }

        #[test]
        fn reject_missing_value_after_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "--profile"]),
                Err(OptionError::MissingProfileFile)
            );
        }

        #[test]
        fn reject_unknown_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-P", "profile.txt", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "--profiles", "profile.txt", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
        }

        #[test]
        fn reject_option_with_attached_value() {
            assert_eq!(
                // spell-checker: disable-next-line
                Command::parse(["stak-profile", "run", "-pprofile.txt", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p=profile.txt", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "--profile=profile.txt", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
        }

        #[test]
        fn reject_option_after_file() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "foo.bc", "-p", "profile.txt"]),
                Err(OptionError::MissingProfileFile)
            );
        }

        #[test]
        fn reject_option_after_delimiter() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "--", "-p", "profile.txt", "foo.bc"]),
                Err(OptionError::MissingProfileFile)
            );
        }
    }

    mod heap_size {
        use super::*;

        #[test]
        fn parse_short_option() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "-s",
                    "42",
                    "foo.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: Some(42),
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 6,
                })
            );
        }

        #[test]
        fn parse_long_option() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "--heap-size",
                    "42",
                    "foo.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: Some(42),
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 6,
                })
            );
        }

        #[test]
        fn parse_option_before_profile_option() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-s",
                    "42",
                    "-p",
                    "profile.txt",
                    "foo.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: Some(42),
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 6,
                })
            );
        }

        #[test]
        fn parse_option_before_delimiter() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "-s",
                    "42",
                    "--",
                    "foo.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: Some(42),
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 7,
                })
            );
        }

        #[test]
        fn parse_last_option() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "-s",
                    "1",
                    "--heap-size",
                    "2",
                    "foo.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: Some(2),
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 8,
                })
            );
        }

        #[test]
        fn ignore_unknown_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "-S", "42"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "-S",
                    bytecode_file_index: 4,
                })
            );
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "--heap-sizes",
                    "42"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "--heap-sizes",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn ignore_option_with_attached_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "-s42"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "-s42",
                    bytecode_file_index: 4,
                })
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "-s=42"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "-s=42",
                    bytecode_file_index: 4,
                })
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "--heap-size=42"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "--heap-size=42",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn ignore_option_after_file() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "foo.bc",
                    "-s",
                    "42"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn ignore_missing_value_after_file() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "foo.bc", "-s"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn ignore_option_after_delimiter() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "--", "-s", "42"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "-s",
                    bytecode_file_index: 5,
                })
            );
        }

        #[test]
        fn reject_missing_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s"]),
                Err(OptionError::HeapSize)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "--heap-size"]),
                Err(OptionError::HeapSize)
            );
        }

        #[test]
        fn reject_invalid_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "foo"]),
                Err(OptionError::HeapSize)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "-1"]),
                Err(OptionError::HeapSize)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "4.2"]),
                Err(OptionError::HeapSize)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "18446744073709551616"]),
                Err(OptionError::HeapSize)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", ""]),
                Err(OptionError::HeapSize)
            );
        }

        #[test]
        fn reject_option_as_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "-p", "profile.txt", "foo.bc"]),
                Err(OptionError::HeapSize)
            );
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "-s", "42"]),
                Err(OptionError::HeapSize)
            );
        }

        #[test]
        fn reject_delimiter_as_value() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "--", "42"]),
                Err(OptionError::HeapSize)
            );
        }

        #[test]
        fn reject_missing_value_after_profile_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "-s"]),
                Err(OptionError::HeapSize)
            );
        }

        #[test]
        fn reject_invalid_value_after_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-s", "42", "--heap-size", "foo"]),
                Err(OptionError::HeapSize)
            );
        }
    }

    mod bytecode_file {
        use super::*;

        #[test]
        fn parse_first_file() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "foo.bc",
                    "bar.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_empty_file() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", ""]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_number_as_file() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "42"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "42",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_number_as_file_after_heap_size_option() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "-s", "42", "43"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: Some(42),
                    bytecode_file: "43",
                    bytecode_file_index: 6,
                })
            );
        }

        #[test]
        fn parse_unknown_option_as_file() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "--foo",
                    "bar.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "--foo",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_file_after_delimiter() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "--", "foo.bc"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 5,
                })
            );
        }

        #[test]
        fn parse_file_before_delimiter() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "foo.bc",
                    "--",
                    "bar.bc"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "foo.bc",
                    bytecode_file_index: 4,
                })
            );
        }

        #[test]
        fn parse_option_as_file_after_delimiter() {
            assert_eq!(
                Command::parse([
                    "stak-profile",
                    "run",
                    "-p",
                    "profile.txt",
                    "--",
                    "--version"
                ]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "--version",
                    bytecode_file_index: 5,
                })
            );
        }

        #[test]
        fn parse_delimiter_as_file_after_delimiter() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "--", "--"]),
                Ok(Command::Run {
                    profile_file: "profile.txt",
                    heap_size: None,
                    bytecode_file: "--",
                    bytecode_file_index: 5,
                })
            );
        }

        #[test]
        fn reject_missing_file() {
            assert_eq!(
                Command::parse(["stak-profile", "run"]),
                Err(OptionError::MissingBytecodeFile)
            );
        }

        #[test]
        fn reject_missing_file_after_options() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "-s", "42"]),
                Err(OptionError::MissingBytecodeFile)
            );
        }

        #[test]
        fn reject_missing_file_after_delimiter() {
            assert_eq!(
                Command::parse(["stak-profile", "run", "-p", "profile.txt", "--"]),
                Err(OptionError::MissingBytecodeFile)
            );
        }
    }

    mod analysis {
        use super::*;

        #[test]
        fn parse_duration() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "duration"]),
                Ok(Command::Analyze(Analysis::Duration))
            );
        }

        #[test]
        fn parse_stack_collapse() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "stack-collapse"]),
                Ok(Command::Analyze(Analysis::StackCollapse))
            );
        }

        #[test]
        fn parse_stack_reverse() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "stack-reverse"]),
                Ok(Command::Analyze(Analysis::StackReverse))
            );
        }

        #[test]
        fn parse_flamegraph() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "flamegraph"]),
                Ok(Command::Analyze(Analysis::Flamegraph))
            );
        }

        #[test]
        fn reject_missing_analysis() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze"]),
                Err(OptionError::Analysis)
            );
        }

        #[test]
        fn reject_unknown_analysis() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "foo"]),
                Err(OptionError::Analysis)
            );
            assert_eq!(
                Command::parse(["stak-profile", "analyze", ""]),
                Err(OptionError::Analysis)
            );
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "stack_collapse"]),
                Err(OptionError::Analysis)
            );
        }

        #[test]
        fn reject_delimiter_before_analysis() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "--", "duration"]),
                Err(OptionError::Analysis)
            );
        }

        #[test]
        fn reject_argument_after_analysis() {
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "duration", "foo"]),
                Err(OptionError::Argument)
            );
            assert_eq!(
                Command::parse(["stak-profile", "analyze", "duration", ""]),
                Err(OptionError::Argument)
            );
        }
    }
}
