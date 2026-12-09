//! wasm-eval — rust-eager's sequential hash-consed tree-calculus reducer, plus a native
//! `wasm_exec` intercept and the Wasm-0/1 toolchain behind it.
//!
//! Module map: [`arena`] (nodes, hash-cons table, scopes, the snapshot's frozen tier) ·
//! [`reduce`] (eager + lazy reducers, the `tree_eq` / `m_advance` / `wasm_exec` intercepts) ·
//! [`memo`] (the growing direct-mapped apply cache) · [`codec`] (ternary) · [`machine`]
//! (native `m_advance`) · [`profile`] (cost centres) · [`snapshot`] (persistent reduction
//! cache) · [`wasm`] (the Wasm-0/1 ISA: tree codec, graded interpreter, lowering, `.wasm`
//! emitter, Cranelift JIT) · `native` (the N-API `WasmSession`).
#![allow(dead_code)]

mod arena;
mod codec;
pub mod io;
mod machine;
mod memo;
mod profile;
mod reduce;
mod snapshot;
pub mod wasm;
#[cfg(feature = "napi")]
mod native;
#[cfg(test)]
mod tests;

/// Decode a `WFunc` tree given in preorder ternary (leaf `0`, stem `1`, fork `2`).
pub fn decode_ternary_func(ternary: &[u8]) -> Option<wasm::WFunc> {
    let mut a = arena::Arena::new();
    let mut i = 0usize;
    let h = a.parse(ternary, &mut i);
    a.decode_func(h)
}

/// The preorder ternary of `f`'s tree encoding (the inverse of [`decode_ternary_func`]).
pub fn encode_ternary_func(f: &wasm::WFunc) -> String {
    let mut a = arena::Arena::new();
    let h = a.encode_func(f);
    let mut out = Vec::new();
    let mut budget = i64::MAX;
    let _ = a.dump_emit(h, &mut out, &mut budget);
    String::from_utf8(out).unwrap_or_default()
}
