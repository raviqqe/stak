//! A Huffman decompressor for bytecode.

use clap::Parser;
use core::error::Error;
use stak_compress::Huffman;
use std::io::{Read, Write, stdin, stdout};

#[derive(clap::Parser)]
#[command(about, name = env!("CARGO_BIN_NAME"), version)]
struct Arguments {
    #[command(subcommand)]
    command: Command,
}

#[derive(clap::Subcommand)]
enum Command {
    /// Decompresses data.
    Decompress,
}

fn main() -> Result<(), Box<dyn Error>> {
    match Arguments::parse().command {
        Command::Decompress => {
            let mut data = vec![];

            stdin().read_to_end(&mut data)?;
            stdout().write_all(&data.decompress().collect::<Vec<_>>())?;
        }
    }

    Ok(())
}
