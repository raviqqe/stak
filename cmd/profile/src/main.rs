//! A command to profile a bytecode file.
//!
//! # Usage
//!
//! ```sh
//! stak-profile run --profile profile.txt foo.bc
//! ```

mod options;

use main_error::MainError;
use options::{Analysis, Command};
use stak_configuration::DEFAULT_HEAP_SIZE;
use stak_device::StdioDevice;
use stak_file::OsFileSystem;
use stak_process_context::OsProcessContext;
use stak_profiler::{
    DurationRecord, ProcedureRecord, StackProfiler, calculate_durations, calculate_flamegraph,
    collapse_stacks, read_records, reverse_stacks, write_records,
};
use stak_r7rs::{SmallError, SmallPrimitiveSet};
use stak_time::OsClock;
use stak_vm::Vm;
use std::{
    env::args,
    fs::{OpenOptions, read},
    io::{BufWriter, Write, stdin, stdout},
    process::ExitCode,
};

fn main() -> Result<ExitCode, MainError> {
    match Command::parse(args())? {
        Command::Version => writeln!(
            stdout(),
            "{} {}",
            env!("CARGO_BIN_NAME"),
            env!("CARGO_PKG_VERSION")
        )?,
        Command::Run {
            profile_file,
            heap_size,
            bytecode_file,
            bytecode_file_index,
        } => {
            let bytecode = read(bytecode_file)?;
            let mut profiler = StackProfiler::new(BufWriter::new(
                OpenOptions::new()
                    .write(true)
                    .create(true)
                    .truncate(true)
                    .open(profile_file)?,
            ));

            match Vm::new(
                vec![Default::default(); heap_size.unwrap_or(DEFAULT_HEAP_SIZE)],
                SmallPrimitiveSet::new(
                    StdioDevice::new(),
                    OsFileSystem::new(),
                    OsProcessContext::new().with_argument_skip(0..bytecode_file_index),
                    OsClock::new(),
                ),
            )?
            .with_profiler(&mut profiler)
            .run(bytecode)
            {
                Ok(()) => {}
                Err(SmallError::Halt(code)) => return Ok(code.into()),
                Err(error) => return Err(error.into()),
            }
        }
        Command::Analyze(analysis) => {
            let reader = stdin().lock();
            let writer = BufWriter::new(stdout().lock());

            match analysis {
                Analysis::Duration => write_records(
                    calculate_durations(read_records::<ProcedureRecord>(reader)),
                    writer,
                )?,
                Analysis::StackCollapse => write_records(
                    collapse_stacks(read_records::<DurationRecord>(reader)),
                    writer,
                )?,
                Analysis::StackReverse => write_records(
                    reverse_stacks(read_records::<DurationRecord>(reader)),
                    writer,
                )?,
                Analysis::Flamegraph => calculate_flamegraph(read_records(reader), writer)?,
            }
        }
    }

    Ok(ExitCode::SUCCESS)
}
