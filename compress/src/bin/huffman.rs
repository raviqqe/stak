//! A Huffman decoder for bytecode.

use clap::Parser;
use core::error::Error;
use stak_compress::Lzss;
use std::io::{Read, Write, stdin, stdout};

#[derive(clap::Parser)]
#[command(about, name = env!("CARGO_BIN_NAME"), version)]
struct Arguments {
    #[command(subcommand)]
    command: Command,
}

#[derive(clap::Subcommand)]
enum Command {
    /// Decodes Huffman codes in data.
    Decode,
}

fn main() -> Result<(), Box<dyn Error>> {
    match Arguments::parse().command {
        Command::Decode => {
            let mut data = vec![];

            stdin().read_to_end(&mut data)?;
            stdout().write_all(&data.decode_huffman().collect::<Vec<_>>())?;
        }
    }

    Ok(())
}
