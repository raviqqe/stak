use stak_compiler::compile_r7rs;
use wasm_bindgen::prelude::*;

/// Compiles source codes in Scheme.
#[wasm_bindgen]
pub fn compile(source: &str) -> Result<Vec<u8>, JsError> {
    let mut target = vec![];
    compile_r7rs(source.as_bytes(), &mut target)?;
    Ok(target)
}
