//! `disp-boot`: minimal, zero-Cranelift, zero-Wasm, zero-`egg`, zero-N-API Rust bootstrap
//! and straight-eval audit host for Disp.
//!
//! Dependencies: ONLY `hashbrown` + `rustc-hash`.
//! Provides:
//! - Hash-consed tree-calculus `Arena` & eager/lazy reducer (`arena`, `reduce`, `memo`, `codec`, `machine`, `profile`, `snapshot`)
//! - Native x86-64 & AArch64 W^X runners, tree-ABI bridge, and hardware timing harnesses (`x86`, `aarch64`, `tree_ctx`, `morphism`)
//! - Cross-platform capability-guarded & record/replay `Eff` IO executor (`io`)
//! - Pure Rust FIPS 180-4 SHA-256 + canonical Merkle tree hasher (`sha256`)
//! - Fast Stage-0 Disp compiler (`stage0`) — zero binary seeds committed to git
//! - Compact delta-LEB128 `DISPDAGB` / `DISP_DAG_V1` DAG image codec & `DISPB001` embedder.
#![allow(dead_code)]

#[cfg(not(target_arch = "wasm32"))]
pub mod aarch64;
pub(crate) mod arena;
mod codec;
#[cfg(target_arch = "wasm32")]
mod ffi;
#[cfg(not(target_arch = "wasm32"))]
pub mod io;
mod machine;
mod memo;
#[cfg(not(target_arch = "wasm32"))]
mod morphism;
mod profile;
mod reduce;
#[cfg(not(target_arch = "wasm32"))]
pub mod sha256;
mod snapshot;
#[cfg(not(target_arch = "wasm32"))]
pub mod stage0;
#[cfg(not(target_arch = "wasm32"))]
mod tree_ctx;
#[cfg(not(target_arch = "wasm32"))]
pub mod x86;

#[cfg(target_arch = "wasm32")]
thread_local! {
    /// Single per-WASM-instance session arena (one WebAssembly.Instance = one session).
    static ARENA: std::cell::RefCell<arena::Arena> = std::cell::RefCell::new(arena::Arena::new());
}

#[cfg(target_arch = "wasm32")]
#[inline]
pub(crate) fn with<T>(f: impl FnOnce(&mut arena::Arena) -> T) -> T {
    ARENA.with(|a| f(&mut a.borrow_mut()))
}

#[cfg(not(target_arch = "wasm32"))]
mod native_host {
use crate::{arena, io, sha256, stage0};
use std::path::Path;

/// Magic trailer at EOF of a self-contained packed Disp binary (`[stub][payload][u64 LE len][DISPB001]`).
pub const EMBED_MAGIC: &[u8; 8] = b"DISPB001";
/// Magic header for compact delta-LEB128 binary DAG images (`DISP_DAG_B1`).
const DAG_BIN_MAGIC: &[u8; 8] = b"DISPDAGB";

fn write_uleb128(out: &mut Vec<u8>, mut v: u64) {
    loop {
        let mut b = (v & 0x7f) as u8;
        v >>= 7;
        if v != 0 {
            b |= 0x80;
        }
        out.push(b);
        if v == 0 {
            break;
        }
    }
}

fn read_uleb128(bytes: &[u8], pos: &mut usize) -> Result<u64, String> {
    let mut out = 0u64;
    let mut shift = 0u32;
    loop {
        let &b = bytes.get(*pos).ok_or_else(|| "unexpected EOF in varint".to_string())?;
        *pos += 1;
        if shift >= 64 {
            return Err("varint overflow".into());
        }
        out |= ((b & 0x7f) as u64) << shift;
        if (b & 0x80) == 0 {
            return Ok(out);
        }
        shift += 7;
    }
}

struct DagSnapshot {
    nodes: Vec<(u8, usize, usize)>,
    root_idx: usize,
    tree_eq_idx: Option<usize>,
    machine_idx: Option<usize>,
}

fn collect_disp_dag(a: &mut arena::Arena, root: u32) -> DagSnapshot {
    use rustc_hash::FxHashMap;
    let (tree_eq_id, machine_id) = (a.tree_eq_id, a.machine_id);
    let mut map: FxHashMap<u32, usize> = FxHashMap::default();
    let mut nodes: Vec<(u8, usize, usize)> = Vec::new();

    let mut visit = |start: u32| -> usize {
        if let Some(&idx) = map.get(&start) {
            return idx;
        }
        let mut stack: Vec<(u32, bool)> = vec![(start, false)];
        while let Some((h, expanded)) = stack.pop() {
            if map.contains_key(&h) {
                continue;
            }
            let mut b = i64::MAX;
            let nf = a.whnf(h, &mut b).unwrap_or(h);
            match a.node(nf) {
                arena::Node::Leaf => {
                    let idx = nodes.len();
                    nodes.push((0, 0, 0));
                    map.insert(h, idx);
                    map.insert(nf, idx);
                }
                arena::Node::Stem(c) => {
                    if expanded {
                        let ci = map[&c];
                        let idx = nodes.len();
                        nodes.push((1, ci, 0));
                        map.insert(h, idx);
                        map.insert(nf, idx);
                    } else {
                        stack.push((h, true));
                        if !map.contains_key(&c) {
                            stack.push((c, false));
                        }
                    }
                }
                arena::Node::Fork(l, r) => {
                    if expanded {
                        let li = map[&l];
                        let ri = map[&r];
                        let idx = nodes.len();
                        nodes.push((2, li, ri));
                        map.insert(h, idx);
                        map.insert(nf, idx);
                    } else {
                        stack.push((h, true));
                        if !map.contains_key(&r) {
                            stack.push((r, false));
                        }
                        if !map.contains_key(&l) {
                            stack.push((l, false));
                        }
                    }
                }
                arena::Node::Susp(..) => {
                    let idx = nodes.len();
                    nodes.push((0, 0, 0));
                    map.insert(h, idx);
                }
            }
        }
        map[&start]
    };

    let root_idx = visit(root);
    let tree_eq_idx = if tree_eq_id != 0 { Some(visit(tree_eq_id)) } else { None };
    let machine_idx = if machine_id != 0 { Some(visit(machine_id)) } else { None };
    DagSnapshot { nodes, root_idx, tree_eq_idx, machine_idx }
}

pub(crate) fn dump_disp_dag_image(a: &mut arena::Arena, root: u32) -> String {
    let snap = collect_disp_dag(a, root);
    let mut out = String::with_capacity(snap.nodes.len() * 12 + 128);
    out.push_str(&format!("DISP_DAG_V1 {} {}\n", snap.nodes.len(), snap.root_idx));
    for (tag, a0, a1) in &snap.nodes {
        match tag {
            0 => out.push_str("0\n"),
            1 => out.push_str(&format!("1 {a0}\n")),
            _ => out.push_str(&format!("2 {a0} {a1}\n")),
        }
    }
    if let Some(i) = snap.tree_eq_idx {
        out.push_str(&format!("NATIVE tree_eq {i}\n"));
    }
    if let Some(i) = snap.machine_idx {
        out.push_str(&format!("NATIVE m_advance {i}\n"));
    }
    out
}

pub(crate) fn dump_disp_dag_bytes(a: &mut arena::Arena, root: u32) -> Vec<u8> {
    let snap = collect_disp_dag(a, root);
    let mut out = Vec::with_capacity(snap.nodes.len() * 3 + 64);
    out.extend_from_slice(DAG_BIN_MAGIC);
    write_uleb128(&mut out, snap.nodes.len() as u64);
    write_uleb128(&mut out, snap.root_idx as u64);
    for (idx, &(tag, a0, a1)) in snap.nodes.iter().enumerate() {
        out.push(tag);
        match tag {
            0 => {}
            1 => write_uleb128(&mut out, (idx - a0) as u64),
            _ => {
                write_uleb128(&mut out, (idx - a0) as u64);
                write_uleb128(&mut out, (idx - a1) as u64);
            }
        }
    }
    if let Some(i) = snap.tree_eq_idx {
        out.push(0x10);
        out.push(0);
        write_uleb128(&mut out, i as u64);
    }
    if let Some(i) = snap.machine_idx {
        out.push(0x10);
        out.push(1);
        write_uleb128(&mut out, i as u64);
    }
    out.push(0x00);
    out
}

pub(crate) fn load_disp_dag_image(a: &mut arena::Arena, text: &str) -> Result<u32, String> {
    let trimmed = text.trim();
    if !trimmed.starts_with("DISP_DAG_V1 ") {
        let bytes: Vec<u8> = trimmed.bytes().filter(|b| !b.is_ascii_whitespace()).collect();
        let mut i = 0usize;
        return Ok(a.parse(&bytes, &mut i));
    }
    let mut lines = trimmed.lines();
    let hdr = lines.next().ok_or("empty DAG image")?;
    let parts: Vec<&str> = hdr.split_whitespace().collect();
    if parts.len() != 3 || parts[0] != "DISP_DAG_V1" {
        return Err("bad DISP_DAG_V1 header".into());
    }
    let n: usize = parts[1].parse().map_err(|_| "bad node count")?;
    let root_idx: usize = parts[2].parse().map_err(|_| "bad root index")?;
    let mut handles = Vec::with_capacity(n);
    for idx in 0..n {
        let line = lines.next().ok_or_else(|| format!("unexpected EOF at node {idx}"))?;
        let toks: Vec<&str> = line.split_whitespace().collect();
        let h = match toks.first().copied() {
            Some("0") => arena::LEAF_ID,
            Some("1") => {
                let c: usize = toks.get(1).ok_or("missing stem child")?.parse().map_err(|_| "bad stem")?;
                a.stem(*handles.get(c).ok_or("stem child out of range")?)
            }
            Some("2") => {
                let l: usize = toks.get(1).ok_or("missing fork left")?.parse().map_err(|_| "bad left")?;
                let r: usize = toks.get(2).ok_or("missing fork right")?.parse().map_err(|_| "bad right")?;
                a.fork(
                    *handles.get(l).ok_or("fork left out of range")?,
                    *handles.get(r).ok_or("fork right out of range")?,
                )
            }
            _ => return Err(format!("invalid node line {idx}: {line:?}")),
        };
        handles.push(h);
    }
    for meta in lines {
        let toks: Vec<&str> = meta.split_whitespace().collect();
        if toks.first().copied() == Some("NATIVE") {
            let name = toks.get(1).copied().unwrap_or("");
            let idx: usize = toks.get(2).ok_or("missing native idx")?.parse().map_err(|_| "bad idx")?;
            let h = *handles.get(idx).ok_or("native idx out of range")?;
            match name {
                "tree_eq" => a.tree_eq_id = h,
                "m_advance" => a.recognize_machine(h),
                _ => {}
            }
        }
    }
    handles.get(root_idx).copied().ok_or_else(|| "root index out of range".into())
}

pub(crate) fn load_disp_dag_bytes(a: &mut arena::Arena, bytes: &[u8]) -> Result<u32, String> {
    if !bytes.starts_with(DAG_BIN_MAGIC) {
        let text = std::str::from_utf8(bytes).map_err(|_| "invalid UTF-8 in text DAG image")?;
        return load_disp_dag_image(a, text);
    }
    let mut pos = DAG_BIN_MAGIC.len();
    let n = read_uleb128(bytes, &mut pos)? as usize;
    let root_idx = read_uleb128(bytes, &mut pos)? as usize;
    let mut handles = Vec::with_capacity(n);
    for idx in 0..n {
        let &tag = bytes.get(pos).ok_or_else(|| format!("EOF at binary node {idx}"))?;
        pos += 1;
        let h = match tag {
            0 => arena::LEAF_ID,
            1 => {
                let d = read_uleb128(bytes, &mut pos)? as usize;
                let c = idx.checked_sub(d).ok_or("binary stem delta out of range")?;
                a.stem(*handles.get(c).ok_or("binary stem child out of range")?)
            }
            2 => {
                let dl = read_uleb128(bytes, &mut pos)? as usize;
                let dr = read_uleb128(bytes, &mut pos)? as usize;
                let l = idx.checked_sub(dl).ok_or("binary fork left delta out of range")?;
                let r = idx.checked_sub(dr).ok_or("binary fork right delta out of range")?;
                a.fork(
                    *handles.get(l).ok_or("binary fork left out of range")?,
                    *handles.get(r).ok_or("binary fork right out of range")?,
                )
            }
            _ => return Err(format!("invalid binary node tag {tag} at {idx}")),
        };
        handles.push(h);
    }
    while pos < bytes.len() {
        let rec = bytes[pos];
        pos += 1;
        match rec {
            0x00 => break,
            0x10 => {
                let &kind = bytes.get(pos).ok_or("EOF in native kind")?;
                pos += 1;
                let idx = read_uleb128(bytes, &mut pos)? as usize;
                let h = *handles.get(idx).ok_or("binary native idx out of range")?;
                match kind {
                    0 => a.tree_eq_id = h,
                    1 => a.recognize_machine(h),
                    _ => {}
                }
            }
            0x20 => {
                let _ = read_uleb128(bytes, &mut pos)?;
                let _ = read_uleb128(bytes, &mut pos)?;
                pos = (pos + 2).min(bytes.len());
            }
            _ => return Err(format!("unknown binary DAG metadata tag {rec:#x}")),
        }
    }
    handles.get(root_idx).copied().ok_or_else(|| "binary root index out of range".into())
}

pub fn strip_embedded_stub_bytes(exe_bytes: &[u8]) -> &[u8] {
    if exe_bytes.len() < 16 {
        return exe_bytes;
    }
    let tail = &exe_bytes[exe_bytes.len() - 16..];
    if &tail[8..16] != EMBED_MAGIC {
        return exe_bytes;
    }
    let payload_len = u64::from_le_bytes(tail[0..8].try_into().unwrap()) as usize;
    if payload_len + 16 > exe_bytes.len() {
        return exe_bytes;
    }
    &exe_bytes[..exe_bytes.len() - 16 - payload_len]
}

pub fn pack_embedded_binary(stub_bytes: &[u8], directives: &[String], dag_bytes: &[u8]) -> Vec<u8> {
    let clean_stub = strip_embedded_stub_bytes(stub_bytes);
    let mut header = String::from("DISP_EMBED_V1\n");
    for d in directives {
        header.push_str(d);
        header.push('\n');
    }
    header.push_str("---\n");
    let payload_len = header.len() + dag_bytes.len();
    let mut out = Vec::with_capacity(clean_stub.len() + payload_len + 16);
    out.extend_from_slice(clean_stub);
    out.extend_from_slice(header.as_bytes());
    out.extend_from_slice(dag_bytes);
    out.extend_from_slice(&(payload_len as u64).to_le_bytes());
    out.extend_from_slice(EMBED_MAGIC);
    out
}

pub fn parse_embedded_payload(payload: &[u8]) -> Result<(Vec<String>, &[u8]), String> {
    const PREFIX: &[u8] = b"DISP_EMBED_V1\n";
    if !payload.starts_with(PREFIX) {
        return Err("corrupt embedded Disp binary header".into());
    }
    let mut pos = PREFIX.len();
    let mut directives = Vec::new();
    while pos < payload.len() {
        let rel_nl = payload[pos..].iter().position(|&b| b == b'\n').ok_or("missing embedded separator")?;
        let line = std::str::from_utf8(&payload[pos..pos + rel_nl]).map_err(|_| "non-UTF-8 directive")?;
        pos += rel_nl + 1;
        if line == "---" {
            return Ok((directives, &payload[pos..]));
        }
        if !line.is_empty() {
            directives.push(line.to_string());
        }
    }
    Err("corrupt embedded Disp binary payload separator".into())
}

pub fn run_disp_io_image_bytes<H: io::IoHost>(
    image_bytes: &[u8],
    host: &mut H,
    max_ops: u64,
    step_budget: i64,
    strict_kernel: bool,
) -> Result<io::DispIoExecResult, String> {
    let mut a = arena::Arena::new();
    let root = load_disp_dag_bytes(&mut a, image_bytes)?;
    if strict_kernel {
        a.disable_morphisms();
    }
    a.exec_disp_io(root, host, max_ops, step_budget).map_err(|e| e.to_string())
}

/// Compile a `.disp` file via Stage-0 and execute an exported `Eff` entry directly in Rust.
pub fn run_disp_file_entry<H: io::IoHost>(
    path: &Path,
    is_raw: bool,
    entry: &str,
    host: &mut H,
    max_ops: u64,
    step_budget: i64,
) -> Result<io::DispIoExecResult, String> {
    let mut a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let m = compiler.compile_file(&mut a, path, is_raw, Vec::new())?;
    let root = m
        .get_export(entry)
        .ok_or_else(|| format!("{}: missing export '{entry}'", path.display()))?;
    a.exec_disp_io(root, host, max_ops, step_budget).map_err(|e| e.to_string())
}

/// Compile a `.disp` file via Stage-0 and check all inline `test` equations.
/// Returns `(passed, failed, exports_count)`.
pub fn check_disp_file_tests(path: &Path, is_raw: bool) -> Result<(usize, usize, usize), String> {
    let mut a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let m = compiler.compile_file(&mut a, path, is_raw, Vec::new())?;
    let mut passed = 0usize;
    let mut failed = 0usize;
    for &(l, r) in &m.tests {
        if l == r {
            passed += 1;
        } else {
            failed += 1;
        }
    }
    Ok((passed, failed, m.exports.len()))
}

/// Compile a `.disp` file via Stage-0 and compute canonical Merkle SHA-256 of an exported definition.
pub fn hash_disp_export(path: &Path, is_raw: bool, export_name: &str) -> Result<String, String> {
    let mut a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let m = compiler.compile_file(&mut a, path, is_raw, Vec::new())?;
    let root = m
        .get_export(export_name)
        .ok_or_else(|| format!("{}: missing export '{export_name}'", path.display()))?;
    Ok(sha256::merkle_hash_tree(&mut a, root))
}

/// Compile a `.disp` file via Stage-0 and dump an exported entry as compact `DISPDAGB` bytes.
pub fn compile_disp_to_dag_bytes(path: &Path, is_raw: bool, entry: &str) -> Result<Vec<u8>, String> {
    let mut a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let m = compiler.compile_file(&mut a, path, is_raw, Vec::new())?;
    let root = m
        .get_export(entry)
        .ok_or_else(|| format!("{}: missing export '{entry}'", path.display()))?;
    Ok(dump_disp_dag_bytes(&mut a, root))
}

/// O(N) packed DAG serializer matching `lib/x86/elf64.disp:elf64_pack_trees_dag` bit-for-bit.
/// Returns `(dag_bytes_le, root_ids, node_count)` where `1 = Leaf`, `2 = Stem(Leaf)`, `3 + idx` for all other nodes.
pub(crate) fn pack_trees_dag_fast(a: &mut arena::Arena, roots: &[u32]) -> (Vec<u8>, Vec<u64>, u64) {
    use rustc_hash::FxHashMap;
    let mut memo: FxHashMap<u32, u64> = FxHashMap::default();
    // Distinct arena handles can have equal children after forcing suspensions.
    // Match the native packer by interning the word built from packed child IDs.
    let mut packed = FxHashMap::default();
    let mut words: Vec<u64> = Vec::new();
    let mut root_ids: Vec<u64> = Vec::with_capacity(roots.len());
    let mut stk_phase: Vec<u8> = Vec::new();
    let mut stk_handle: Vec<u32> = Vec::new();
    let mut val_stack: Vec<u64> = Vec::new();

    for &root in roots {
        stk_phase.push(0);
        stk_handle.push(root);
        while let Some(phase) = stk_phase.pop() {
            let h = stk_handle.pop().unwrap();
            if phase == 0 {
                if let Some(&id) = memo.get(&h) {
                    val_stack.push(id);
                    continue;
                }
                let mut b = i64::MAX;
                let nf = a.whnf(h, &mut b).unwrap_or(h);
                if let Some(&id) = memo.get(&nf) {
                    memo.insert(h, id);
                    val_stack.push(id);
                    continue;
                }
                match a.node(nf) {
                    arena::Node::Leaf | arena::Node::Susp(..) => {
                        memo.insert(h, 1);
                        memo.insert(nf, 1);
                        val_stack.push(1);
                    }
                    arena::Node::Stem(c) => {
                        let cnf = a.whnf(c, &mut b).unwrap_or(c);
                        if matches!(a.node(cnf), arena::Node::Leaf) {
                            memo.insert(h, 2);
                            memo.insert(nf, 2);
                            val_stack.push(2);
                        } else {
                            stk_phase.push(1);
                            stk_handle.push(nf);
                            stk_phase.push(0);
                            stk_handle.push(cnf);
                        }
                    }
                    arena::Node::Fork(l, r) => {
                        stk_phase.push(2);
                        stk_handle.push(nf);
                        stk_phase.push(0);
                        stk_handle.push(r);
                        stk_phase.push(0);
                        stk_handle.push(l);
                    }
                }
            } else {
                let last = val_stack.pop().unwrap();
                let word = if phase == 1 {
                    (last << 2) | 1
                } else {
                    let left = val_stack.pop().unwrap();
                    (last << 33) | (left << 2) | 2
                };
                let id = *packed.entry(word).or_insert_with(|| {
                    let id = 3 + words.len() as u64;
                    words.push(word);
                    id
                });
                memo.insert(h, id);
                val_stack.push(id);
            }
        }
        root_ids.push(val_stack.pop().unwrap_or(1));
    }

    let mut dag_bytes = Vec::with_capacity(words.len() * 8);
    for w in &words {
        dag_bytes.extend_from_slice(&w.to_le_bytes());
    }
    (dag_bytes, root_ids, words.len() as u64)
}

fn extract_fo_mod_arity(a: &arena::Arena, fo_mod: u32) -> Option<u64> {
    // FoMod = Fork("FoMod", Fork(fns_list, entry_idx_nat))
    let arena::Node::Fork(_, pay) = a.node(fo_mod) else { return None };
    let arena::Node::Fork(mut cur, idx_h) = a.node(pay) else { return None };
    let idx = a.decode_disp_nat(idx_h) as usize;
    for _ in 0..idx {
        let arena::Node::Fork(_, tl) = a.node(cur) else { return None };
        cur = tl;
    }
    let arena::Node::Fork(fn_h, _) = a.node(cur) else { return None };
    // FoFn = Fork("FoFn", Fork(Fork(arity, num_loc), body))
    let arena::Node::Fork(_, fn_pay) = a.node(fn_h) else { return None };
    let arena::Node::Fork(meta, _) = a.node(fn_pay) else { return None };
    let arena::Node::Fork(ar_h, _) = a.node(meta) else { return None };
    Some(a.decode_disp_nat(ar_h))
}

fn compile_target_to_x86(
    a: &mut arena::Arena,
    extract_fn: u32,
    prelude_h: u32,
    cm_disp: u32,
    emit_fn: u32,
    fn_val: u32,
    cir_disp: u32,
    validate: u32,
    budget: &mut i64,
) -> Result<(u64, Vec<u32>, Vec<u8>), String> {
    a.begin_scope();
    let none_tag = a.encode_disp_string("None");
    let none_opt = a.fork(none_tag, arena::LEAF_ID);
    let r1 = a.reduce(extract_fn, prelude_h, budget).map_err(|_| "core_extract apply 1")?;
    let r2 = a.reduce(r1, cm_disp, budget).map_err(|_| "core_extract apply 2")?;
    let r3 = a.reduce(r2, fn_val, budget).map_err(|_| "core_extract apply 3")?;
    let r4 = a.reduce(r3, cir_disp, budget).map_err(|_| "core_extract apply 4")?;
    let ext_res = a.reduce(r4, none_opt, budget).map_err(|_| "core_extract apply 5")?;
    let arena::Node::Fork(tag_h, pay_h) = a.node(ext_res) else {
        a.end_scope(&[]);
        return Err("core_extract returned non-fork".into());
    };
    if a.decode_disp_string(tag_h).as_deref() != Some("Ok") {
        let msg = a.decode_disp_string(pay_h).unwrap_or_else(|| "unknown error".into());
        a.end_scope(&[]);
        return Err(msg);
    }
    // Ok(pair(raw_fo_mod, pair(opt_fo_mod, prov)))
    let arena::Node::Fork(_, rest) = a.node(pay_h) else {
        a.end_scope(&[]);
        return Err("bad core_extract Ok payload".into());
    };
    let arena::Node::Fork(opt_fo_mod, _) = a.node(rest) else {
        a.end_scope(&[]);
        return Err("bad core_extract opt_fo_mod".into());
    };
    let arity = match extract_fo_mod_arity(a, opt_fo_mod) {
        Some(ar) => ar,
        None => {
            a.end_scope(&[]);
            return Err("cannot decode FoMod arity".into());
        }
    };
    let check = a.reduce(validate, fn_val, budget).map_err(|_| "view validation failed")?;
    let checked = a.reduce(check, pay_h, budget).map_err(|_| "view validation failed")?;
    let arena::Node::Fork(tag, fo_emit) = a.node(checked) else {
        a.end_scope(&[]);
        return Err("invalid compiler view result".into());
    };
    if a.decode_disp_string(tag).as_deref() != Some("Ok") {
        let msg = a.decode_disp_string(fo_emit).unwrap_or_else(|| "unverified compiler binding".into());
        a.end_scope(&[]);
        return Err(msg);
    }
    a.end_scope(&[fo_emit]);
    let em_res = a.reduce(emit_fn, fo_emit, budget).map_err(|_| "x86_emit_fo_mod failed")?;
    let arena::Node::Fork(code_h, tc_h) = a.node(em_res) else {
        return Err("x86_emit_fo_mod did not return pair(code, tconsts)".into());
    };
    let code_bytes = a.decode_disp_bytes(code_h).ok_or("bad x86 code bytes")?;
    let tconsts: Vec<u32> = a
        .decode_x86_handle_list(tc_h)
        .ok_or("bad x86 tconsts")?
        .into_iter()
        .map(|h| h as u32)
        .collect();
    Ok((arity, tconsts, code_bytes))
}

/// Build the first standalone compiler using the view list and emitter from Disp.
pub fn bootstrap_elf64_disp(repo_root: &Path, out_path: &Path) -> Result<usize, String> {
    let mut a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let cli_p = repo_root.join("lib/frontend/cli.disp");
    let ce_p = repo_root.join("lib/legacy_compiler/flywheel/core_extract.disp");
    let fo_p = repo_root.join("lib/legacy_compiler/fo_x86.disp");
    let elf_p = repo_root.join("lib/x86/elf64.disp");

    let cli_mod = compiler.compile_file(&mut a, &cli_p, true, Vec::new())?;
    let cli_main = cli_mod
        .get_export("cli_main")
        .ok_or("lib/frontend/cli.disp missing export 'cli_main'")?;
    let ce_mod = compiler.compile_file(&mut a, &ce_p, true, Vec::new())?;
    let extract_fn = ce_mod
        .get_export("core_extract_fo_mod")
        .ok_or("lib/legacy_compiler/flywheel/core_extract.disp missing 'core_extract_fo_mod'")?;
    let prelude_h = ce_mod
        .get_export("fo_default_prelude")
        .ok_or("lib/legacy_compiler/flywheel/core_extract.disp missing 'fo_default_prelude'")?;
    let fo_mod = compiler.compile_file(&mut a, &fo_p, true, Vec::new())?;
    let emit_x86_fn = fo_mod
        .get_export("x86_emit_fo_mod")
        .ok_or("lib/legacy_compiler/fo_x86.disp missing 'x86_emit_fo_mod'")?;
    let elf_mod = compiler.compile_file(&mut a, &elf_p, true, Vec::new())?;
    let emit_split = elf_mod
        .get_export("x86_emit_elf64_io_jit_split")
        .ok_or("lib/x86/elf64.disp missing export 'x86_emit_elf64_io_jit_split'")?;

    let checked_view = cli_mod.get_export("cli_checked_view_fo").ok_or("missing compiler view validator")?;
    let mut budget = 60_000_000_000i64;
    let mut compile = |a: &mut arena::Arena, name: &str, module: &stage0::CompiledModule, core: u32| {
        let t0 = std::time::Instant::now();
        let value = module.get_binding(name).ok_or_else(|| format!("unknown compiler view: {name}"))?;
        let expr = module
            .export_cirs
            .iter()
            .rev()
            .find(|(k, _)| k == name)
            .map(|(_, c)| c)
            .filter(|c| !matches!(c, stage0::Cir::Lit(h) if *h == value))
            .or_else(|| module.core_map.iter().find(|(h, _)| *h == value).map(|(_, c)| c));
        let cir = stage0::encode_cir_to_precir(a, expr.unwrap_or(&stage0::Cir::Lit(value)));
        a.begin_scope();
        let label = a.encode_disp_string(name);
        let validate = a.reduce(checked_view, label, &mut budget).map_err(|_| "invalid view name")?;
        let (arity, constants, code) = compile_target_to_x86(
            a, extract_fn, prelude_h, core, emit_x86_fn, value, cir, validate, &mut budget,
        )
        .map_err(|err| format!("cannot compile {name}: {err}"))?;
        a.end_scope(&constants);
        if !(1..=6).contains(&arity) {
            return Err(format!("unsupported arity for {name}: {arity}"));
        }
        eprintln!("disp-boot: compiled {name} ({} bytes, {:.1}s)", code.len(), t0.elapsed().as_secs_f64());
        Ok((value, arity, constants, code))
    };

    // Bootstrap the expensive inner loops before compiling the full extractor and emitter.
    // Only the views requested by the Disp CLI belong in the resulting executable.
    let fo = stage0::encode_core_map_disp(&mut a, &fo_mod.core_map);
    let ce = stage0::encode_core_map_disp(&mut a, &ce_mod.core_map);
    let mut ready = rustc_hash::FxHashMap::default();
    for (name, module, core) in [
        ("ce_subst", &ce_mod, ce),
        ("fx_resolve_byte_chunks", &fo_mod, fo),
        ("fx_collect_lbls_u64", &fo_mod, fo),
        ("fx_emit_pseudos_bytes", &fo_mod, fo),
        ("x86_emit_instr", &fo_mod, fo),
        ("ce_simp_fns", &ce_mod, ce),
        ("ce_scratch_mod_fns", &ce_mod, ce),
        ("ce_lower_top", &ce_mod, ce),
        ("x86_emit_fo_mod", &fo_mod, fo),
        ("core_extract_fo_mod", &ce_mod, ce),
    ] {
        let view = compile(&mut a, name, module, core)?;
        let (value, arity, constants, code) = &view;
        let handles: Vec<_> = constants.iter().copied().map(u64::from).collect();
        a.register_x86_morphism_bytes(
            *value,
            code,
            &handles,
            *arity as u32,
            true,
            crate::morphism::DEFAULT_TREE_MEM_WORDS,
            false,
        );
        ready.insert(name, view);
    }

    let requested = cli_mod.get_export("CLI_SELF_JIT_TARGETS").ok_or("missing compiler view list")?;
    let targets = a.decode_x86_handle_list(requested).ok_or("invalid compiler view list")?;
    let core = stage0::encode_core_map_disp(&mut a, &cli_mod.core_map);
    if cli_mod.get_binding("certify_extraction").is_some() {
        let view = compile(&mut a, "certify_extraction", &cli_mod, core)?;
        let (value, arity, constants, code) = &view;
        let handles: Vec<_> = constants.iter().copied().map(u64::from).collect();
        a.register_x86_morphism_bytes(
            *value,
            code,
            &handles,
            *arity as u32,
            true,
            crate::morphism::DEFAULT_TREE_MEM_WORDS,
            false,
        );
        ready.insert("certify_extraction", view);
    }
    let mut compiled_jits = Vec::with_capacity(targets.len());
    for target in targets {
        let name = a.decode_disp_string(target as u32).ok_or("invalid compiler view name")?;
        let view = match ready.remove(name.as_str()) {
            Some(view) if cli_mod.get_binding(&name) == Some(view.0) => view,
            _ => compile(&mut a, &name, &cli_mod, core)?,
        };
        compiled_jits.push(view);
    }

    // O(N) DAG packing of `[cli_main, fn_0, tc_0..., fn_1, tc_1..., ...]`
    let mut all_roots: Vec<u32> = Vec::with_capacity(1 + compiled_jits.len() * 8);
    all_roots.push(cli_main);
    for (fn_val, _, tcs, _) in &compiled_jits {
        all_roots.push(*fn_val);
        all_roots.extend_from_slice(tcs);
    }
    let (dag_bytes, root_ids, node_count) = pack_trees_dag_fast(&mut a, &all_roots);
    let arg_id_u64 = a.encode_u64_word(root_ids[0], 6);
    let arg_ids_list = a.fork(arg_id_u64, arena::LEAF_ID);
    let k_u64 = a.encode_u64_word(node_count, 6);

    // Build `jit_packed` list: List(pair(fn_id_u64, pair(arity_nat, pair(tc_ids_u64, code_len_u64))))
    let mut jit_entries_h: Vec<u32> = Vec::with_capacity(compiled_jits.len());
    let mut rid_pos = 1usize;
    let mut jit_blobs: Vec<u8> = Vec::new();
    for (_, arity, tcs, code_bytes) in &compiled_jits {
        let fn_id_u64 = a.encode_u64_word(root_ids[rid_pos], 6);
        rid_pos += 1;
        let mut tc_ids_list = arena::LEAF_ID;
        for j in (0..tcs.len()).rev() {
            let tc_u64 = a.encode_u64_word(root_ids[rid_pos + j], 6);
            tc_ids_list = a.fork(tc_u64, tc_ids_list);
        }
        rid_pos += tcs.len();
        let len_u64 = a.encode_u64_word(code_bytes.len() as u64, 6);
        let ar_nat = a.encode_disp_nat(*arity);
        let p3 = a.fork(tc_ids_list, len_u64);
        let p2 = a.fork(ar_nat, p3);
        let p1 = a.fork(fn_id_u64, p2);
        jit_entries_h.push(p1);
        jit_blobs.extend_from_slice(code_bytes);
    }
    let jit_packed_list = a.encode_disp_list(&jit_entries_h);

    // 4-byte identity tree thunk: `mov rax, [rsi]; ret` = [72, 139, 6, 195]
    let id_bytes = {
        let mut cur = arena::LEAF_ID;
        for &b in [72u64, 139, 6, 195].iter().rev() {
            let n = a.encode_disp_nat(b);
            cur = a.fork(n, cur);
        }
        cur
    };

    let r1 = a.reduce(emit_split, id_bytes, &mut budget).map_err(|_| "elf64 split apply 1 failed")?;
    let r2 = a.reduce(r1, arena::LEAF_ID, &mut budget).map_err(|_| "elf64 split apply 2 failed")?;
    let r3 = a.reduce(r2, arg_ids_list, &mut budget).map_err(|_| "elf64 split apply 3 failed")?;
    let r4 = a.reduce(r3, jit_packed_list, &mut budget).map_err(|_| "elf64 split apply 4 failed")?;
    let res_pair = a.reduce(r4, k_u64, &mut budget).map_err(|_| "elf64 split apply 5 failed")?;
    let arena::Node::Fork(prefix_h, mid_h) = a.node(res_pair) else {
        return Err("x86_emit_elf64_io_jit_split did not return pair(prefix, mid_suffix)".into());
    };
    let prefix = a.decode_disp_bytes(prefix_h).ok_or("bad prefix byte list")?;
    let mid_suffix = a.decode_disp_bytes(mid_h).ok_or("bad mid_suffix byte list")?;

    let mut elf_bytes =
        Vec::with_capacity(prefix.len() + jit_blobs.len() + mid_suffix.len() + dag_bytes.len());
    elf_bytes.extend_from_slice(&prefix);
    elf_bytes.extend_from_slice(&jit_blobs);
    elf_bytes.extend_from_slice(&mid_suffix);
    elf_bytes.extend_from_slice(&dag_bytes);

    if elf_bytes.len() < 64 || &elf_bytes[0..4] != b"\x7fELF" {
        return Err(format!("invalid ELF64 output ({} bytes)", elf_bytes.len()));
    }
    if let Some(parent) = out_path.parent() {
        if !parent.as_os_str().is_empty() {
            std::fs::create_dir_all(parent).map_err(|e| format!("mkdir: {e}"))?;
        }
    }
    std::fs::write(out_path, &elf_bytes).map_err(|e| format!("write {}: {e}", out_path.display()))?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(out_path, std::fs::Permissions::from_mode(0o755))
            .map_err(|e| format!("chmod: {e}"))?;
    }
    Ok(elf_bytes.len())
}

/// Measure cold-arena reduction throughput on the standard `Nat.add(200,200)`,
/// `Nat.mul(25,25)`, and `List.reverse(list 40)` workloads and emit JSON.
pub fn bench_eval_std(repo_root: &Path, samples: usize) -> Result<String, String> {
    let samples = samples.max(1);
    let mut build_a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let nat_mod = compiler.compile_file(&mut build_a, &repo_root.join("lib/nat.disp"), true, Vec::new())?;
    let list_mod = compiler.compile_file(&mut build_a, &repo_root.join("lib/list.disp"), true, Vec::new())?;
    let add_h = nat_mod.get_export("Nat.add").ok_or("lib/nat.disp missing export 'Nat.add'")?;
    let mul_h = nat_mod.get_export("Nat.mul").ok_or("lib/nat.disp missing export 'Nat.mul'")?;
    let rev_h = list_mod.get_export("reverse").ok_or("lib/list.disp missing export 'reverse'")?;

    let mut dump_b = i64::MAX;
    let mut add_tern = Vec::new();
    let mut mul_tern = Vec::new();
    let mut rev_tern = Vec::new();
    build_a.dump_emit(add_h, &mut add_tern, &mut dump_b).map_err(|_| "dump Nat.add failed")?;
    build_a.dump_emit(mul_h, &mut mul_tern, &mut dump_b).map_err(|_| "dump Nat.mul failed")?;
    build_a.dump_emit(rev_h, &mut rev_tern, &mut dump_b).map_err(|_| "dump reverse failed")?;
    let add_hash = sha256::sha256_hex(&add_tern);
    let mul_hash = sha256::sha256_hex(&mul_tern);
    let rev_hash = sha256::sha256_hex(&rev_tern);

    let mk_nat = |a: &mut arena::Arena, n: usize| {
        let mut c = arena::LEAF_ID;
        for _ in 0..n {
            c = a.fork(arena::LEAF_ID, c);
        }
        c
    };
    let mk_list = |a: &mut arena::Arena, n: usize| {
        let mut c = arena::LEAF_ID;
        for i in 0..n {
            let v = mk_nat(a, i % 5);
            c = a.fork(v, c);
        }
        c
    };
    let run_once = || -> Result<(f64, f64, f64, u64), String> {
        let mut a = arena::Arena::new();
        let mut i0 = 0usize;
        let f_add = a.parse(&add_tern, &mut i0);
        let mut i1 = 0usize;
        let f_mul = a.parse(&mul_tern, &mut i1);
        let mut i2 = 0usize;
        let f_rev = a.parse(&rev_tern, &mut i2);
        let mut budget = 100_000_000i64;

        let t0 = std::time::Instant::now();
        let n200a = mk_nat(&mut a, 200);
        let n200b = mk_nat(&mut a, 200);
        let p_add = a.reduce(f_add, n200a, &mut budget).map_err(|_| "Nat.add apply 1 failed")?;
        let r_add = a.reduce(p_add, n200b, &mut budget).map_err(|_| "Nat.add apply 2 failed")?;
        let add_ms = t0.elapsed().as_secs_f64() * 1000.0;

        let t1 = std::time::Instant::now();
        let n25a = mk_nat(&mut a, 25);
        let n25b = mk_nat(&mut a, 25);
        let p_mul = a.reduce(f_mul, n25a, &mut budget).map_err(|_| "Nat.mul apply 1 failed")?;
        let r_mul = a.reduce(p_mul, n25b, &mut budget).map_err(|_| "Nat.mul apply 2 failed")?;
        let mul_ms = t1.elapsed().as_secs_f64() * 1000.0;

        let t2 = std::time::Instant::now();
        let l40 = mk_list(&mut a, 40);
        let r_rev = a.reduce(f_rev, l40, &mut budget).map_err(|_| "reverse apply failed")?;
        let rev_ms = t2.elapsed().as_secs_f64() * 1000.0;

        let steps = a.interactions;

        let got_add = a.decode_disp_nat(r_add);
        if got_add != 400 {
            return Err(format!("Nat.add(200,200) expected 400, got {got_add}"));
        }
        let got_mul = a.decode_disp_nat(r_mul);
        if got_mul != 625 {
            return Err(format!("Nat.mul(25,25) expected 625, got {got_mul}"));
        }
        let mut cur = r_rev;
        for idx in 0..40usize {
            let arena::Node::Fork(hd, tl) = a.node(cur) else {
                return Err(format!("reverse(40) ended early at index {idx}"));
            };
            let got = a.decode_disp_nat(hd);
            if got != (idx % 5) as u64 {
                return Err(format!("reverse(40)[{idx}] expected {}, got {got}", idx % 5));
            }
            cur = tl;
        }
        if cur != arena::LEAF_ID {
            return Err("reverse(40) did not end in nil".into());
        }
        Ok((add_ms, mul_ms, rev_ms, steps))
    };

    let (_, _, _, warm_steps) = run_once()?;
    let mut add_runs = Vec::with_capacity(samples);
    let mut mul_runs = Vec::with_capacity(samples);
    let mut rev_runs = Vec::with_capacity(samples);
    for _ in 0..samples {
        let (am, mm, rm, st) = run_once()?;
        if st != warm_steps {
            return Err(format!("non-deterministic step count: {st} != {warm_steps}"));
        }
        add_runs.push(am);
        mul_runs.push(mm);
        rev_runs.push(rm);
    }
    let median = |v: &mut Vec<f64>| -> f64 {
        v.sort_by(|a, b| a.total_cmp(b));
        let mid = v.len() / 2;
        if v.len() % 2 == 1 {
            v[mid]
        } else {
            (v[mid - 1] + v[mid]) * 0.5
        }
    };
    let add_med = median(&mut add_runs);
    let mul_med = median(&mut mul_runs);
    let rev_med = median(&mut rev_runs);
    Ok(format!(
        "{{\"backend\":\"disp-boot-native\",\"samples\":{samples},\"add200Ms\":{add_med:.3},\"mul25Ms\":{mul_med:.3},\"rev40Ms\":{rev_med:.3},\"totalSteps\":{warm_steps},\"addHash\":\"{add_hash}\",\"mulHash\":\"{mul_hash}\",\"revHash\":\"{rev_hash}\"}}"
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{memo, x86};
    use crate::io::{CapabilityGuardedHost, IoCapabilities, IoError, IoHost, MemoryIoHost};
    use std::path::PathBuf;

    fn repo_root() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .unwrap()
            .parent()
            .unwrap()
            .to_path_buf()
    }

    #[test]
    fn sha256_matches_fips_and_kernel_lock() {
        assert_eq!(
            sha256::sha256_hex(b""),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            sha256::sha256_hex(b"abc"),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        let mut a = arena::Arena::new();
        assert_eq!(
            sha256::merkle_hash_tree(&mut a, arena::LEAF_ID),
            "72dfcfb0c470ac255cde83fb8fe38de8a128188e03ea5ba5b2a93adbea1062fa"
        );
        let ff = a.stem(arena::LEAF_ID);
        assert_eq!(
            sha256::merkle_hash_tree(&mut a, ff),
            "6f7d78be1d7e6e8a26070785618b2e1d6c4b7b6ac28d372e70411c7b106c539e"
        );
    }

    #[test]
    fn pack_shares_nodes_after_forcing_children() {
        let mut a = arena::Arena::new();
        let leaf = arena::LEAF_ID;
        let stem = a.stem(leaf);
        let delayed = a.susp(leaf, leaf);
        let left = a.fork(stem, leaf);
        let right = a.fork(delayed, leaf);
        let root = a.stem(right);
        let same = a.stem(left);
        let (bytes, ids, count) = pack_trees_dag_fast(&mut a, &[left, right, root, same]);
        assert_eq!(ids, [3, 3, 4, 4]);
        assert_eq!(count, 2);
        assert_eq!(bytes.len(), 16);
    }

    #[test]
    fn arena_reduce_and_scopes() {
        let mut a = arena::Arena::new();
        let l = arena::LEAF_ID;
        let k = a.stem(l);
        let ll = a.fork(l, l);
        let i_fn = a.fork(ll, l);
        let mut budget = 10_000;
        // K x y -> x
        let sl = a.stem(l);
        let x = a.fork(l, sl);
        let y = a.stem(sl);
        let kx = a.reduce(k, x, &mut budget).unwrap();
        let kxy = a.reduce(kx, y, &mut budget).unwrap();
        assert_eq!(kxy, x);
        // I x -> x
        let ix = a.reduce(i_fn, x, &mut budget).unwrap();
        assert_eq!(ix, x);
        // Scoped reclamation keeps surviving root
        a.begin_scope();
        let tmp = a.fork(x, y);
        let keep = a.stem(x);
        a.end_scope(&[keep]);
        assert_ne!(tmp, 0);
        assert_eq!(a.node(keep), arena::Node::Stem(x));
    }

    #[test]
    fn x86_exec_and_cycle_bench() {
        if !x86::x86_supported() {
            return;
        }
        // `lea rax, [rdi + rsi]; ret` -> 48 8d 04 37 c3
        let code = [0x48u8, 0x8d, 0x04, 0x37, 0xc3];
        let res = x86::exec_x86_64(&code, &[17, 25], &[], 1).unwrap();
        assert_eq!(res.value, 42);
        let opts = x86::X86BenchOpts {
            warmup: 8,
            samples: 11,
            inner_reps: 16,
            align_offsets: vec![0, 16],
            pin_core: None,
            sandbox_timeout_ms: Some(1000),
        };
        let b = x86::bench_x86_cycles(&code, &[100, 23], &[], &opts).unwrap();
        assert_eq!(b.value, 123);
        assert!(b.median_cycles > 0.0);
    }

    #[test]
    fn x86_sandbox_timeout_kills_infinite_loop() {
        if !x86::x86_supported() {
            return;
        }
        // `eb fe` = jmp -2 (infinite loop)
        let loop_code = [0xebu8, 0xfe];
        let opts = x86::X86BenchOpts {
            warmup: 1,
            samples: 1,
            inner_reps: 1,
            align_offsets: vec![0],
            pin_core: None,
            sandbox_timeout_ms: Some(80),
        };
        let res = x86::bench_x86_cycles(&loop_code, &[], &[], &opts);
        assert!(res.is_err());
    }

    #[test]
    fn io_capability_guard_enforces_fs_jail() {
        let mut mem = MemoryIoHost::default();
        mem.write_file("/allowed/hello.txt", "ok").unwrap();
        mem.write_file("/secret/key.txt", "nope").unwrap();
        let mut caps = IoCapabilities::default_stdio();
        caps.fs_read_roots.push("/allowed".into());
        let mut guarded = CapabilityGuardedHost::new(mem, caps, "/");
        assert_eq!(guarded.read_file("/allowed/hello.txt").unwrap(), "ok");
        assert!(matches!(
            guarded.read_file("/secret/key.txt"),
            Err(IoError::CapabilityDenied { .. })
        ));
        assert!(matches!(
            guarded.read_file("/allowed/../secret/key.txt"),
            Err(IoError::CapabilityDenied { .. })
        ));
    }

    #[test]
    fn stage0_core_kernel_matches_cryptographic_lockfile() {
        let kernel_p = repo_root().join("core/kernel.disp");
        let lock_txt = std::fs::read_to_string(repo_root().join("core/kernel.lock.json")).unwrap();
        let mut a = arena::Arena::new();
        let mut compiler = stage0::Stage0Compiler::default();
        let m = compiler.compile_file(&mut a, &kernel_p, true, Vec::new()).unwrap();
        let mut diffs = Vec::new();
        for line in lock_txt.lines() {
            let trimmed = line.trim();
            if let Some(rest) = trimmed.strip_prefix('"') {
                if let Some((nm, after)) = rest.split_once("\": \"") {
                    let expected = after.trim_end_matches(',').trim_end_matches('"');
                    if expected.len() == 64 && expected.chars().all(|c| c.is_ascii_hexdigit()) {
                        if let Some(h) = m.get_export(nm) {
                            let got = sha256::merkle_hash_tree(&mut a, h);
                            if got != expected {
                                diffs.push(format!("{nm}: got={got} exp={expected}"));
                            }
                        }
                    }
                }
            }
        }
        assert!(
            diffs.is_empty(),
            "stage0 core/kernel.disp lockfile diffs ({} total):\n{}",
            diffs.len(),
            diffs.iter().take(15).cloned().collect::<Vec<_>>().join("\n")
        );
        let got = sha256::merkle_hash_tree(&mut a, m.get_export("check_cert").unwrap());
        assert_eq!(
            got,
            "0c23f6e0e42fb24e84f028c3ac196ce69830d1063a4504b5916a1484833afb78",
            "stage0 compiled core/kernel.disp:check_cert must match core/kernel.lock.json bit-for-bit"
        );
    }

    // Compare equal judgments under both profiles. Recheck every certificate before
    // reporting the cold evaluator work and the size of the shared proof DAG.
    #[test]
    fn recursor_profiles() {
        proof_profiles("recursor_cases", &[]);
    }

    #[test]
    fn refinement_profiles() {
        proof_profiles("refinement_cases", &["presheaf_case", "per_case", "reader_case", "skip_case", "vdc_store_case"]);
    }

    fn proof_profiles(module: &str, fixtures: &[&str]) {
        use arena::Node::{Fork, Stem};
        let mut a = arena::Arena::new();
        let path = repo_root().join(format!("lib/prover/{module}.disp"));
        let m = stage0::Stage0Compiler::default().compile_file(&mut a, &path, false, vec![]).unwrap();
        let measure = |a: &mut arena::Arena, case| {
            a.memo = memo::Memo::new();
            let mut budget = 100_000_000;
            let start = a.interactions;
            let result = a.reduce(m.get_export("search_case").unwrap(), case, &mut budget).unwrap();
            let Stem(proofs) = a.node(result) else { panic!("proof search failed") };
            let search = a.interactions - start;
            let words = pack_trees_dag_fast(a, &[proofs]).2;
            a.memo = memo::Memo::new();
            let mut budget = 100_000_000;
            let start = a.interactions;
            let clock = std::time::Instant::now();
            let replay = a.reduce(m.get_export("replay_case").unwrap(), case, &mut budget).unwrap();
            assert_eq!(a.reduce(replay, proofs, &mut budget).unwrap(), arena::LEAF_ID);
            (search, words, a.interactions - start, clock.elapsed())
        };
        eprintln!("(search interactions, DAG words, cold replay interactions, replay time)");
        if !fixtures.is_empty() {
            for name in fixtures {
                eprintln!("{name} {:?}", measure(&mut a, m.get_export(name).unwrap()));
            }
            return;
        }
        let mut cases = m.get_export("comparisons").unwrap();
        for name in ["add", "mul", "append", "ack", "lookup"] {
            let Fork(pair, tail) = a.node(cases) else { panic!("missing {name}") };
            let Fork(elim, fix) = a.node(pair) else { panic!("missing comparison") };
            eprintln!("{name} elim {:?} fix {:?}", measure(&mut a, elim), measure(&mut a, fix));
            cases = tail;
        }
        assert_eq!(cases, arena::LEAF_ID);
        eprintln!("w_to_nat elim {:?}", measure(&mut a, m.get_export("w_case").unwrap()));
        eprintln!("swap {:?}", measure(&mut a, m.get_export("swap_case").unwrap()));
    }

    #[test]
    fn checked_diamond_shares_closed_dependencies_until_eviction() {
        let mut a = arena::Arena::new();
        let mut compiler = stage0::Stage0Compiler::default();
        let m = compiler.compile_file(&mut a, &repo_root().join("core/kernel.disp"), true, vec![]).unwrap();
        let check = m.get_export("check_cert").unwrap();
        let nil = arena::LEAF_ID;
        let mut budget = 1_000_000;
        // Each certificate proves the same closed claim with a distinct dependency list or row.
        let one = a.fork(nil, nil);
        let proof = a.reduce(m.get_export("ProofOp.Pure_Check").unwrap(), one, &mut budget).unwrap();
        let witness = a.fork(nil, proof);
        let claim = a.fork(m.get_export("Any").unwrap(), witness);
        let base = a.fork(nil, claim);
        let dep = a.fork(nil, base);
        let deps = a.fork(dep, nil);
        let body = a.fork(deps, claim);
        let left = a.fork(nil, body);
        let right = a.fork(m.get_export("ROW_FULL").unwrap(), body);
        for importer in [left, right] {
            assert_eq!(a.reduce(check, importer, &mut budget).unwrap(), nil);
            let before = a.interactions;
            assert_eq!(a.reduce(check, dep, &mut budget).unwrap(), nil);
            assert_eq!(a.interactions, before);
        }
        a.memo.set_limit(1024);
        let before = a.interactions;
        assert_eq!(a.reduce(check, dep, &mut budget).unwrap(), nil);
        assert!(a.interactions > before);
    }

    #[test]
    fn stage0_power_kernels_matches_cryptographic_lockfile() {
        let ext_p = repo_root().join("core/power_kernels.disp");
        let lock_txt = std::fs::read_to_string(repo_root().join("core/power_kernels.lock.json")).unwrap();
        let mut a = arena::Arena::new();
        let mut compiler = stage0::Stage0Compiler::default();
        let m = compiler.compile_file(&mut a, &ext_p, true, Vec::new()).unwrap();
        let root_h = sha256::merkle_hash_tree(&mut a, m.get_export("check_power_cert").unwrap());
        assert_eq!(
            root_h,
            "260961a0e3096ada6b14c868e0947bcec4dc65779f3dca5ebc0af16b7c1752c4",
            "stage0 compiled core/power_kernels.disp:check_power_cert must match core/power_kernels.lock.json"
        );
        for name in [
            "check_power",
            "dispatch_tier",
            "H_SUPER", "H_MAHLO", "H_PI3", "H_IMPRED", "H_CLASSICAL",
            "H_TG", "H_LC_MAHLO", "H_MEAS", "H_WOODIN", "H_VOPENKA",
        ] {
            let h = sha256::merkle_hash_tree(&mut a, m.get_export(name).unwrap());
            assert!(
                lock_txt.contains(&h),
                "power_kernels.lock.json missing hash for {name}: live={h}"
            );
        }
    }

    #[test]
    fn stage0_parses_cli_import_graph() {
        let count = stage0::parse_file_graph(&repo_root().join("lib/frontend/cli.disp")).unwrap();
        assert!(count >= 40, "expected >= 40 compiler files parsed, got {count}");
    }

    #[test]
    fn stage0_compiles_sha256_and_wasm_emit_tests() {
        let root = repo_root();
        let (p1, f1, _) = check_disp_file_tests(&root.join("lib/crypto/sha256.test.disp"), false).unwrap();
        assert_eq!(f1, 0);
        assert!(p1 >= 7);
        let (p2, f2, _) = check_disp_file_tests(&root.join("lib/wasm/emit.test.disp"), false).unwrap();
        assert_eq!(f2, 0);
        assert!(p2 >= 8);
    }

    #[test]
    fn bench_eval_std_verifies_outputs_and_reports_json() {
        let json = bench_eval_std(&repo_root(), 1).unwrap();
        assert!(json.contains("\"backend\":\"disp-boot-native\""));
        assert!(json.contains("\"samples\":1"));
        assert!(json.contains("\"totalSteps\":"));
    }

    /// Build a one-shot `Op((eff, op), (arg, K_Pure))` Eff tree returning the op's response in `exit_tree`.
    fn make_single_op_eff(a: &mut arena::Arena, eff: &str, op: &str, arg: u32) -> u32 {
        let str_op = a.encode_disp_string("Op");
        let str_pure = a.encode_disp_string("Pure");
        let eff_h = a.encode_disp_string(eff);
        let op_h = a.encode_disp_string(op);
        let op_pair = a.fork(eff_h, op_h);
        // `k = stem(str_pure)` so `apply(k, resp) = fork(str_pure, resp) = Pure(resp)`!
        let k_pure = a.stem(str_pure);
        let rest = a.fork(arg, k_pure);
        let payload = a.fork(op_pair, rest);
        a.fork(str_op, payload)
    }

    fn temp_test_dir(tag: &str) -> PathBuf {
        let nanos = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let dir = std::env::temp_dir().join(format!(
            "disp-boot-{tag}-{}-{nanos}",
            std::process::id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[test]
    fn fs_file_region_and_read_file_sha_contracts() {
        let dir = temp_test_dir("cache-io");
        let bin_path = dir.join("blob.bin");
        let mut raw = Vec::with_capacity(256);
        for b in 0u8..=255 {
            raw.push(b);
        }
        std::fs::write(&bin_path, &raw).unwrap();
        let bin_s = bin_path.to_string_lossy().into_owned();

        let meta_path = dir.join("entry.meta");
        let body = "\nDISP_MOD_CACHE_V2\nE\tabc\nEND\t0\t0\n";
        let hdr_prefix = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
        assert_eq!(hdr_prefix.len(), 64);
        let meta_bytes = format!("{hdr_prefix}{body}").into_bytes();
        std::fs::write(&meta_path, &meta_bytes).unwrap();
        let meta_s = meta_path.to_string_lossy().into_owned();

        let mut host = crate::io::OsIoHost::new(Some(dir.clone()), true, None);
        let mut a = arena::Arena::new();

        // 1. FS/file_region(blob, 0, 0) -> Ok(("", sha256(raw)))
        let p_h = a.encode_disp_string(&bin_s);
        let z = a.encode_u64_word(0, 6);
        let r0 = a.fork(z, z);
        let arg0 = a.fork(p_h, r0);
        let prog0 = make_single_op_eff(&mut a, "FS", "file_region", arg0);
        let res0 = a.exec_disp_io(prog0, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(tag0, pay0) = a.node(res0.exit_tree) else { panic!("expected Fork") };
        assert_eq!(a.decode_disp_string(tag0).as_deref(), Some("Ok"));
        let arena::Node::Fork(slice0, dig0) = a.node(pay0) else { panic!("expected Pair") };
        assert_eq!(slice0, arena::LEAF_ID);
        assert_eq!(a.decode_disp_bytes(dig0).unwrap(), sha256::sha256_bytes(&raw));

        // 2. FS/file_region(blob, 10, 32) -> Ok((raw[10..42], sha256(raw with 10..42 zeroed)))
        let s10 = a.encode_u64_word(10, 6);
        let c32 = a.encode_u64_word(32, 6);
        let r1 = a.fork(s10, c32);
        let arg1 = a.fork(p_h, r1);
        let prog1 = make_single_op_eff(&mut a, "FS", "file_region", arg1);
        let res1 = a.exec_disp_io(prog1, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(tag1, pay1) = a.node(res1.exit_tree) else { panic!("expected Fork") };
        assert_eq!(a.decode_disp_string(tag1).as_deref(), Some("Ok"));
        let arena::Node::Fork(slice1, dig1) = a.node(pay1) else { panic!("expected Pair") };
        assert_eq!(a.decode_disp_bytes(slice1).unwrap(), &raw[10..42]);
        let mut expected_zeroed = raw.clone();
        expected_zeroed[10..42].fill(0);
        assert_eq!(a.decode_disp_bytes(dig1).unwrap(), sha256::sha256_bytes(&expected_zeroed));

        // 3. FS/file_region at exact EOF (len, 0) succeeds; out-of-bounds & overflow return Err
        let s256 = a.encode_u64_word(256, 6);
        let r_eof = a.fork(s256, z);
        let arg_eof = a.fork(p_h, r_eof);
        let prog_eof = make_single_op_eff(&mut a, "FS", "file_region", arg_eof);
        let res_eof = a.exec_disp_io(prog_eof, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(tag_eof, _) = a.node(res_eof.exit_tree) else { panic!("expected Fork") };
        assert_eq!(a.decode_disp_string(tag_eof).as_deref(), Some("Ok"));

        for (st, cnt) in [(257u64, 0u64), (200, 57), (10, u64::MAX)] {
            let sh = a.encode_u64_word(st, 6);
            let ch = a.encode_u64_word(cnt, 6);
            let rh = a.fork(sh, ch);
            let ah = a.fork(p_h, rh);
            let pr = make_single_op_eff(&mut a, "FS", "file_region", ah);
            let rr = a.exec_disp_io(pr, &mut host, 16, 1_000_000).unwrap();
            let arena::Node::Fork(tg, _) = a.node(rr.exit_tree) else { panic!("expected Fork") };
            assert_eq!(a.decode_disp_string(tg).as_deref(), Some("Err"));
        }

        // 4. FS/read_file_sha(meta, 64) -> Ok((full unmodified meta, sha256(0..64 zeroed)))
        let mp_h = a.encode_disp_string(&meta_s);
        let z64 = a.encode_u64_word(64, 6);
        let arg_m = a.fork(mp_h, z64);
        let prog_m = make_single_op_eff(&mut a, "FS", "read_file_sha", arg_m);
        let res_m = a.exec_disp_io(prog_m, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(tag_m, pay_m) = a.node(res_m.exit_tree) else { panic!("expected Fork") };
        assert_eq!(a.decode_disp_string(tag_m).as_deref(), Some("Ok"));
        let arena::Node::Fork(txt_m, dig_m) = a.node(pay_m) else { panic!("expected Pair") };
        assert_eq!(a.decode_disp_bytes(txt_m).unwrap(), meta_bytes);
        let mut meta_zeroed = meta_bytes.clone();
        meta_zeroed[..64].fill(0);
        assert_eq!(a.decode_disp_bytes(dig_m).unwrap(), sha256::sha256_bytes(&meta_zeroed));

        // 5. FS/read_file_sha with zero_pfx > file_len returns Err
        let z999 = a.encode_u64_word(999, 6);
        let arg_big = a.fork(mp_h, z999);
        let prog_big = make_single_op_eff(&mut a, "FS", "read_file_sha", arg_big);
        let res_big = a.exec_disp_io(prog_big, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(tag_big, _) = a.node(res_big.exit_tree) else { panic!("expected Fork") };
        assert_eq!(a.decode_disp_string(tag_big).as_deref(), Some("Err"));

        // 6. Capability denial propagates as IoError::CapabilityDenied
        let caps = IoCapabilities::default_stdio();
        let mut guarded = CapabilityGuardedHost::new(host, caps, dir.to_string_lossy().into_owned());
        let prog_deny = make_single_op_eff(&mut a, "FS", "read_file_sha", arg_m);
        assert!(matches!(
            a.exec_disp_io(prog_deny, &mut guarded, 16, 1_000_000),
            Err(IoError::CapabilityDenied { .. })
        ));

        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn runtime_load_elf_dag_sha_valid_empty_and_malformed() {
        let dir = temp_test_dir("dag-sha");
        let mut host = crate::io::OsIoHost::new(Some(dir.clone()), true, None);
        let mut a = arena::Arena::new();

        // Build a non-trivial shared DAG and pack it.
        let s1 = a.stem(arena::LEAF_ID);
        let f1 = a.fork(s1, arena::LEAF_ID);
        let s2 = a.stem(f1);
        let root_tree = a.fork(s2, f1);
        let (dag_bytes, root_ids, k_words) = pack_trees_dag_fast(&mut a, &[root_tree]);
        let dag_path = dir.join("good.dag");
        std::fs::write(&dag_path, &dag_bytes).unwrap();
        let dag_s = dag_path.to_string_lossy().into_owned();

        // 1. Valid load_elf_dag_sha into a fresh Arena
        let mut b = arena::Arena::new();
        let p_h = b.encode_disp_string(&dag_s);
        let rid_h = b.encode_u64_word(root_ids[0], 6);
        let k_h = b.encode_u64_word(k_words, 6);
        let meta = b.fork(rid_h, k_h);
        let arg = b.fork(p_h, meta);
        let prog = make_single_op_eff(&mut b, "Runtime", "load_elf_dag_sha", arg);
        let res = b.exec_disp_io(prog, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(tag, pay) = b.node(res.exit_tree) else { panic!("expected Fork") };
        assert_eq!(b.decode_disp_string(tag).as_deref(), Some("Ok"));
        let arena::Node::Fork(loaded_tree, dig_h) = b.node(pay) else { panic!("expected Pair") };
        assert_eq!(b.decode_disp_bytes(dig_h).unwrap(), sha256::sha256_bytes(&dag_bytes));
        // Rebuild the expected tree in `b` and confirm exact hash-cons equality!
        let bs1 = b.stem(arena::LEAF_ID);
        let bf1 = b.fork(bs1, arena::LEAF_ID);
        let bs2 = b.stem(bf1);
        let expected_tree = b.fork(bs2, bf1);
        assert_eq!(loaded_tree, expected_tree);

        // 2. Valid 0-word DAG (root_id = 1 Leaf, root_id = 2 Stem(Leaf))
        let empty_path = dir.join("empty.dag");
        std::fs::write(&empty_path, &[]).unwrap();
        let empty_s = empty_path.to_string_lossy().into_owned();
        for (rid, exp_node) in [(1u64, arena::LEAF_ID), (2u64, bs1)] {
            let ep_h = b.encode_disp_string(&empty_s);
            let er_h = b.encode_u64_word(rid, 6);
            let ek_h = b.encode_u64_word(0, 6);
            let em = b.fork(er_h, ek_h);
            let ea = b.fork(ep_h, em);
            let eprog = make_single_op_eff(&mut b, "Runtime", "load_elf_dag_sha", ea);
            let eres = b.exec_disp_io(eprog, &mut host, 16, 1_000_000).unwrap();
            let arena::Node::Fork(et, ep) = b.node(eres.exit_tree) else { panic!("expected Fork") };
            assert_eq!(b.decode_disp_string(et).as_deref(), Some("Ok"));
            let arena::Node::Fork(etree, edig) = b.node(ep) else { panic!("expected Pair") };
            assert_eq!(etree, exp_node);
            assert_eq!(b.decode_disp_bytes(edig).unwrap(), sha256::sha256_bytes(&[]));
        }

        // 3. Malformed / truncated / bad-bounds cases must all return Err
        let bad_cases: Vec<(&str, Vec<u8>, u64, u64)> = vec![
            ("truncated", dag_bytes[..dag_bytes.len() - 3].to_vec(), root_ids[0], k_words),
            ("wrong_k", dag_bytes.clone(), root_ids[0], k_words + 1),
            ("zero_root", dag_bytes.clone(), 0, k_words),
            ("oob_root", dag_bytes.clone(), 3 + k_words, k_words),
            ("bad_tag_0", 0u64.to_le_bytes().to_vec(), 3, 1),
            ("bad_tag_3", ((1u64 << 2) | 3).to_le_bytes().to_vec(), 3, 1),
            ("stem_zero_child", 1u64.to_le_bytes().to_vec(), 3, 1),
            ("stem_self_cycle", ((3u64 << 2) | 1).to_le_bytes().to_vec(), 3, 1),
            ("stem_dirty_hi", ((1u64 << 33) | (1u64 << 2) | 1).to_le_bytes().to_vec(), 3, 1),
            ("fork_zero_left", ((1u64 << 33) | 2).to_le_bytes().to_vec(), 3, 1),
            ("fork_oob_right", ((3u64 << 33) | (1u64 << 2) | 2).to_le_bytes().to_vec(), 3, 1),
            ("want_k_too_large", Vec::new(), 1, (8 << 20) + 1),
        ];
        for (name, bytes, rid, wk) in bad_cases {
            let p = dir.join(format!("{name}.dag"));
            std::fs::write(&p, &bytes).unwrap();
            let ph = b.encode_disp_string(&p.to_string_lossy());
            let rh = b.encode_u64_word(rid, 6);
            let kh = b.encode_u64_word(wk, 6);
            let m = b.fork(rh, kh);
            let a_h = b.fork(ph, m);
            let pr = make_single_op_eff(&mut b, "Runtime", "load_elf_dag_sha", a_h);
            let rr = b.exec_disp_io(pr, &mut host, 16, 1_000_000).unwrap();
            let arena::Node::Fork(tg, _) = b.node(rr.exit_tree) else { panic!("{name}: expected Fork") };
            assert_eq!(b.decode_disp_string(tg).as_deref(), Some("Err"), "case {name} must fail");
        }

        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn gc_compact_preserves_live_roots_hashcons_and_memo() {
        let mut a = arena::Arena::new();
        let l = arena::LEAF_ID;
        let k_comb = a.stem(l);
        let ll = a.fork(l, l);
        let i_comb = a.fork(ll, l);
        let wm = a.node_count();

        // Allocate unreachable junk above watermark.
        let mut junk = l;
        for _ in 0..2000 {
            junk = a.fork(junk, k_comb);
        }
        let junk_id = junk;

        // Allocate live DAG above watermark, plus a memoized reduction over it.
        let live_leaf_pair = a.fork(i_comb, k_comb);
        let live_tree = a.stem(live_leaf_pair);
        // Expensive root memo entry for `(live_fn, live_tree) -> live_res` and dead entry for junk.
        let mut budget = 100_000;
        let live_res = a.reduce(i_comb, live_tree, &mut budget).unwrap();
        assert_eq!(live_res, live_tree);
        a.memo.insert(i_comb, live_tree, live_res, 100_000, 0, 0);
        a.memo.insert(i_comb, junk_id, junk_id, 100_000, 0, 0);

        let before = a.node_count();
        assert!(before > wm + 2000);
        let mut roots = [live_tree];
        let reclaimed = a.gc_compact(wm, &mut roots);
        let live_after = roots[0];
        assert!(reclaimed >= 2000);
        assert!(a.node_count() < wm + 10);

        // Live structure & hash-consing uniqueness preserved after compaction.
        let rebuilt_pair = a.fork(i_comb, k_comb);
        let rebuilt_tree = a.stem(rebuilt_pair);
        assert_eq!(rebuilt_tree, live_after);

        // Surviving memo entry was remapped and hits with zero new interactions; dead entry dropped.
        assert_eq!(a.memo.get(i_comb, live_after), Some(live_after));
        assert_eq!(a.memo.get(i_comb, junk_id), None);
        let steps_before = a.interactions;
        assert_eq!(a.reduce(i_comb, live_after, &mut budget).unwrap(), live_after);
        assert_eq!(a.interactions, steps_before);
    }

    #[test]
    fn runtime_gc_tick_reclaims_garbage_and_preserves_continuation_roots() {
        let mut a = arena::Arena::new();
        let l = arena::LEAF_ID;
        let str_op = a.encode_disp_string("Op");
        let str_pure = a.encode_disp_string("Pure");
        let str_rt = a.encode_disp_string("Runtime");
        let str_gc = a.encode_disp_string("gc_tick");
        let gc_label = a.fork(str_rt, str_gc);
        let str_fs = a.encode_disp_string("FS");
        let str_rf = a.encode_disp_string("read_file");
        let rf_label = a.fork(str_fs, str_rf);
        let unit = a.fork(l, l);
        let junk_path = a.encode_disp_string("/junk.txt");
        let keep_path = a.encode_disp_string("/keep.txt");

        // Combinator composition: `comp(f, g) x = S (K f) g x = f (g x)`.
        let comp = |a: &mut arena::Arena, f: u32, g: u32| -> u32 {
            let kf = a.fork(l, f);
            let skf = a.stem(kf);
            a.fork(skf, g)
        };

        // Build continuation `k_keep(keep_resp)`:
        //   read("/junk.txt") >> gc_tick >> Pure(keep_resp)
        // Here `keep_resp` is allocated ABOVE `perm_watermark` (during IO step 1),
        // then 4000+ garbage nodes are allocated (IO step 2), and `gc_tick` (IO step 3)
        // must move & preserve `keep_resp` inside `k` while reclaiming the 4000+ junk nodes!
        let wrap_pure = a.stem(str_pure);
        let wrap_k = a.stem(l);
        let wrap_gc_rest = a.stem(unit);
        let wrap_gc_pay = a.stem(gc_label);
        let wrap_op = a.stem(str_op);
        let wrap_rf_rest = a.stem(junk_path);
        let wrap_rf_pay = a.stem(rf_label);

        // Chain 5x (read_junk >> gc_tick) after capturing `keep_resp`!
        let mut k_chain = wrap_pure;
        for _ in 0..5 {
            k_chain = comp(&mut a, wrap_k, k_chain);
            k_chain = comp(&mut a, wrap_gc_rest, k_chain);
            k_chain = comp(&mut a, wrap_gc_pay, k_chain);
            k_chain = comp(&mut a, wrap_op, k_chain);
            k_chain = comp(&mut a, wrap_k, k_chain);
            k_chain = comp(&mut a, wrap_rf_rest, k_chain);
            k_chain = comp(&mut a, wrap_rf_pay, k_chain);
            k_chain = comp(&mut a, wrap_op, k_chain);
        }

        // Start with `FS/read_file("/keep.txt", k_chain)` (allocating `keep_resp` above `perm_watermark`).
        let first_rest = a.fork(keep_path, k_chain);
        let first_pay = a.fork(rf_label, first_rest);
        let prog = a.fork(str_op, first_pay);

        let mut host = MemoryIoHost::default();
        host.write_file("/keep.txt", "live-moved-above-watermark").unwrap();
        host.write_file("/junk.txt", &"x".repeat(4000)).unwrap();

        let before_exec = a.node_count();
        let res = a.exec_disp_io_with_gc(prog, &mut host, 100, 50_000_000, 0).unwrap();
        assert_eq!(res.performed, 11); // 1 keep read + 5*(junk read + gc_tick)
        let arena::Node::Fork(tag, body) = a.node(res.exit_tree) else {
            panic!("expected Ok(keep_text)");
        };
        assert_eq!(a.decode_disp_string(tag).as_deref(), Some("Ok"));
        assert_eq!(
            a.decode_disp_string(body).as_deref(),
            Some("live-moved-above-watermark")
        );
        // Without GC, 5 reads of 4000 bytes would leave >4000 nodes above `before_exec`.
        // With `gc_tick` compaction, the final `gc_tick` reclaims all junk nodes while keeping `keep_resp`.
        assert!(
            a.node_count() <= before_exec + 300,
            "expected gc_tick to reclaim temporary file nodes: before={before_exec}, after={}",
            a.node_count()
        );
    }

    #[test]
    fn runtime_host_arch_returns_env_consts_arch() {
        let mut a = arena::Arena::new();
        let unit = a.fork(arena::LEAF_ID, arena::LEAF_ID);
        let prog = make_single_op_eff(&mut a, "Runtime", "host_arch", unit);
        let mut host = MemoryIoHost::default();
        let res = a.exec_disp_io(prog, &mut host, 16, 1_000_000).unwrap();
        assert_eq!(
            a.decode_disp_string(res.exit_tree).as_deref(),
            Some(std::env::consts::ARCH)
        );
    }

    #[test]
    fn runtime_install_and_bench_aarch64_tree_end_to_end() {
        // Real AArch64 `rt_mk_fork(ctx, args[0], args[1])` with a short 2,000-iteration spin
        // so `cntvct_el0` ticks are strictly positive even on 10-24 MHz ARM64 timers:
        //   stp x29, x30, [sp, #-16]!
        //   movz x10, #2000
        // 1: subs x10, x10, #1
        //   b.ne 1b
        //   ldr x9, [x0, #56]
        //   ldr x2, [x1, #8]
        //   ldr x1, [x1, #0]
        //   blr x9
        //   ldp x29, x30, [sp], #16
        //   ret
        let insns: [u32; 10] = [
            0xa9bf_7bfd,
            0xd280_fa0a, // movz x10, #2000
            0xf100_054a, // subs x10, x10, #1
            0x54ff_ffe1, // b.ne -4
            0xf940_1c09,
            0xf940_0422,
            0xf940_0021,
            0xd63f_0120,
            0xa8c1_7bfd,
            0xd65f_03c0,
        ];
        let mut code = Vec::with_capacity(insns.len() * 4);
        for w in insns {
            code.extend_from_slice(&w.to_le_bytes());
        }

        let mut a = arena::Arena::new();
        let s = a.stem(arena::LEAF_ID);
        let code_h = a.encode_disp_bytes(&code);
        let tc_h = arena::LEAF_ID;
        let args_h = a.encode_disp_list(&[arena::LEAF_ID, s]);
        let bench_rest = a.fork(tc_h, args_h);
        let bench_arg = a.fork(code_h, bench_rest);
        let bench_prog = make_single_op_eff(&mut a, "Runtime", "bench_aarch64_tree", bench_arg);
        let mut host = MemoryIoHost::default();
        let bench_res = a.exec_disp_io(bench_prog, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(btag, bpay) = a.node(bench_res.exit_tree) else {
            panic!("expected Fork result from bench_aarch64_tree");
        };

        let spec = a.fork(arena::LEAF_ID, s);
        let arity_h = a.encode_disp_nat(2);
        let cert_h = a.encode_disp_string("kernel-certified");
        let p4 = a.fork(arity_h, cert_h);
        let p3 = a.fork(tc_h, p4);
        let p2 = a.fork(code_h, p3);
        let inst_arg = a.fork(spec, p2);
        let inst_prog = make_single_op_eff(&mut a, "Runtime", "install_aarch64", inst_arg);
        let inst_res = a.exec_disp_io(inst_prog, &mut host, 16, 1_000_000).unwrap();
        let arena::Node::Fork(itag, _) = a.node(inst_res.exit_tree) else {
            panic!("expected Fork result from install_aarch64");
        };

        if crate::aarch64::aarch64_supported() {
            assert_eq!(a.decode_disp_string(btag).as_deref(), Some("Ok"));
            let arena::Node::Fork(val_h, ticks_h) = a.node(bpay) else {
                panic!("expected pair(value_handle, median_ticks_u64)");
            };
            assert!(matches!(a.node(val_h), arena::Node::Fork(l, r) if l == arena::LEAF_ID && r == s));
            let ticks = a.decode_u64_word(ticks_h, 6).expect("median_ticks u64");
            assert!(ticks > 0, "expected positive cntvct_el0 ticks, got {ticks}");

            assert_eq!(a.decode_disp_string(itag).as_deref(), Some("Ok"));
            let mut budget = 1000i64;
            let partial = a.reduce(spec, arena::LEAF_ID, &mut budget).ok().unwrap();
            let hits0 = a.morphisms.hits;
            let out = a.reduce(partial, s, &mut budget).ok().unwrap();
            assert_eq!(a.morphisms.hits, hits0 + 1);
            assert!(matches!(a.node(out), arena::Node::Fork(l, r) if l == arena::LEAF_ID && r == s));

            // Trapping code in bench_aarch64_tree returns Err("trap")
            let trap_insns: [u32; 4] = [0xd280_0029, 0xf900_3409, 0xd280_0020, 0xd65f_03c0];
            let mut trap_code = Vec::with_capacity(16);
            for w in trap_insns {
                trap_code.extend_from_slice(&w.to_le_bytes());
            }
            let tcode_h = a.encode_disp_bytes(&trap_code);
            let tre = a.fork(tc_h, args_h);
            let targ = a.fork(tcode_h, tre);
            let tprog = make_single_op_eff(&mut a, "Runtime", "bench_aarch64_tree", targ);
            let tres = a.exec_disp_io(tprog, &mut host, 16, 1_000_000).unwrap();
            let arena::Node::Fork(ttag, tmsg) = a.node(tres.exit_tree) else {
                panic!("expected Fork from trapping bench_aarch64_tree");
            };
            assert_eq!(a.decode_disp_string(ttag).as_deref(), Some("Err"));
            assert_eq!(a.decode_disp_string(tmsg).as_deref(), Some("trap"));

            // Strict-kernel disabled morphisms rejects both install_aarch64 and bench_aarch64_tree
            a.disable_morphisms();
            let inst_prog2 = make_single_op_eff(&mut a, "Runtime", "install_aarch64", inst_arg);
            let inst_res2 = a.exec_disp_io(inst_prog2, &mut host, 16, 1_000_000).unwrap();
            let arena::Node::Fork(itag2, _) = a.node(inst_res2.exit_tree) else {
                panic!("expected Fork result from disabled install_aarch64");
            };
            assert_eq!(a.decode_disp_string(itag2).as_deref(), Some("Err"));

            let bench_prog2 = make_single_op_eff(&mut a, "Runtime", "bench_aarch64_tree", bench_arg);
            let bench_res2 = a.exec_disp_io(bench_prog2, &mut host, 16, 1_000_000).unwrap();
            let arena::Node::Fork(btag2, _) = a.node(bench_res2.exit_tree) else {
                panic!("expected Fork result from disabled bench_aarch64_tree");
            };
            assert_eq!(a.decode_disp_string(btag2).as_deref(), Some("Err"));
        } else {
            assert_eq!(a.decode_disp_string(btag).as_deref(), Some("Err"));
            assert_eq!(a.decode_disp_string(itag).as_deref(), Some("Err"));
        }
    }
}
} // mod native_host

#[cfg(not(target_arch = "wasm32"))]
pub use native_host::*;
