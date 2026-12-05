use core::str;
use stak_device::ReadWriteDevice;
use stak_file::MemoryFileSystem;
use stak_module::{Module, include_module};
use stak_process_context::MemoryProcessContext;
use stak_r7rs::SmallPrimitiveSet;
use stak_time::VoidClock;
use stak_vm::Vm;
use wasm_bindgen::prelude::*;

/// Runs a Scheme script with standard input and returns its standard output.
#[wasm_bindgen]
pub fn run(source: &str, input: &[u8], heap_size: usize) -> Result<Vec<u8>, JsError> {
    const MAIN_FILE: &str = "main.scm";

    let mut output = vec![];
    let mut error = vec![];
    let files = [(MAIN_FILE.as_bytes(), source.as_bytes())];
    let mut file_entries = [Default::default(); 1];

    Vm::new(
        vec![Default::default(); heap_size],
        SmallPrimitiveSet::new(
            ReadWriteDevice::new(input, &mut output, &mut error),
            MemoryFileSystem::new(&files, &mut file_entries),
            MemoryProcessContext::new(&["scheme", MAIN_FILE], &[]),
            VoidClock::new(),
        ),
    )?
    .run(include_module!("run.scm").bytecode().iter().copied())
    .map_err(|vm_error| match str::from_utf8(&error) {
        Ok(error) if !error.is_empty() => JsError::new(error),
        Ok(_) => JsError::from(vm_error),
        Err(error) => JsError::from(error),
    })?;

    Ok(output)
}
