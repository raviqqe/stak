use stak_device::ReadWriteDevice;
use stak_file::VoidFileSystem;
use stak_process_context::VoidProcessContext;
use stak_r7rs::SmallPrimitiveSet;
use stak_time::VoidClock;
use stak_vm::Vm;
use wasm_bindgen::prelude::*;

/// Runs bytecode on a virtual machine with standard input and returns its
/// standard output.
#[wasm_bindgen]
pub fn run_vm(bytecode: &[u8], input: &[u8], heap_size: usize) -> Result<Vec<u8>, JsError> {
    let mut output = vec![];
    let mut error = vec![];

    Vm::new(
        vec![Default::default(); heap_size],
        SmallPrimitiveSet::new(
            ReadWriteDevice::new(input, &mut output, &mut error),
            VoidFileSystem::new(),
            VoidProcessContext::new(),
            VoidClock::new(),
        ),
    )?
    .run(bytecode.iter().copied())?;

    Ok(output)
}
