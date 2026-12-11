//! `disp-boot`: minimal, zero-Cranelift, zero-Wasm, zero-`egg`, zero-N-API Rust bootstrap
//! and straight-eval audit host for Disp.
//!
//! Dependencies: ONLY `hashbrown` + `rustc-hash`.
//! Provides:
//! - Hash-consed tree-calculus `Arena` & eager/lazy reducer (`arena`, `reduce`, `memo`, `codec`, `machine`, `profile`, `snapshot`)
//! - Native x86-64 W^X runner, tree-ABI bridge, and `RDPRU`/`RDTSCP` cycle-accurate harness (`x86`, `tree_ctx`, `morphism`)
//! - Cross-platform capability-guarded & record/replay `Eff` IO executor (`io`)
//! - Pure Rust FIPS 180-4 SHA-256 + canonical Merkle tree hasher (`sha256`)
//! - Fast Stage-0 Disp compiler (`stage0`) — zero binary seeds committed to git
//! - Compact delta-LEB128 `DISPDAGB` / `DISP_DAG_V1` DAG image codec & `DISPB001` embedder.
#![allow(dead_code)]

pub(crate) mod arena;
mod codec;
pub mod io;
mod machine;
mod memo;
mod morphism;
mod profile;
mod reduce;
pub mod sha256;
mod snapshot;
pub mod stage0;
mod tree_ctx;
pub mod x86;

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
        a.clear_morphisms();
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
            } else if phase == 1 {
                let id_c = val_stack.pop().unwrap();
                if let Some(&existing) = memo.get(&h) {
                    val_stack.push(existing);
                } else {
                    let nid = 3 + words.len() as u64;
                    words.push((id_c << 2) | 1);
                    memo.insert(h, nid);
                    val_stack.push(nid);
                }
            } else {
                let id_r = val_stack.pop().unwrap();
                let id_l = val_stack.pop().unwrap();
                if let Some(&existing) = memo.get(&h) {
                    val_stack.push(existing);
                } else {
                    let nid = 3 + words.len() as u64;
                    words.push((id_r << 33) | (id_l << 2) | 2);
                    memo.insert(h, nid);
                    val_stack.push(nid);
                }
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

/// Ordered list of 15 hot pure-Disp compiler + frontend + tool functions compiled to native `@x86`
/// and embedded into standalone ELF64 `disp`. Matches `lib/frontend/cli.disp:CLI_SELF_JIT_TARGETS` verbatim.
/// The first 3 (`x86_emit_instr`, `x86_emit_fo_mod`, `core_extract_fo_mod`) are compiled first using
/// their focused module `core_map`s, immediately installed into `disp-boot`'s arena for self-acceleration,
/// AND embedded directly into the emitted ELF64 binary so `disp self-build` runs 100% natively in seconds!
pub const SELF_JIT_TARGETS: &[&str] = &[
    "x86_emit_instr",
    "x86_emit_fo_mod",
    "core_extract_fo_mod",
    "disp_lex",
    "parse_disp_surface_tokens",
    "desugar_front_items",
    "front_step",
    "front_supply_module",
    "sha256_hex",
    "merkle_hash_step",
    "core_export_check_hashes",
    "wasm_emit_bytes",
    "dl_use_edges_toks",
    "doc_lint_source_toks",
    "lint_source_body",
];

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
    budget: &mut i64,
) -> Result<(u64, Vec<u32>, Vec<u8>), String> {
    let none_tag = a.encode_disp_string("None");
    let none_opt = a.fork(none_tag, arena::LEAF_ID);
    let r1 = a.reduce(extract_fn, prelude_h, budget).map_err(|_| "core_extract apply 1")?;
    let r2 = a.reduce(r1, cm_disp, budget).map_err(|_| "core_extract apply 2")?;
    let r3 = a.reduce(r2, fn_val, budget).map_err(|_| "core_extract apply 3")?;
    let r4 = a.reduce(r3, cir_disp, budget).map_err(|_| "core_extract apply 4")?;
    let ext_res = a.reduce(r4, none_opt, budget).map_err(|_| "core_extract apply 5")?;
    let arena::Node::Fork(tag_h, pay_h) = a.node(ext_res) else {
        return Err("core_extract returned non-fork".into());
    };
    if a.decode_disp_string(tag_h).as_deref() != Some("Ok") {
        let msg = a.decode_disp_string(pay_h).unwrap_or_else(|| "unknown error".into());
        return Err(msg);
    }
    // Ok(pair(raw_fo_mod, pair(opt_fo_mod, prov)))
    let arena::Node::Fork(_, rest) = a.node(pay_h) else {
        return Err("bad core_extract Ok payload".into());
    };
    let arena::Node::Fork(opt_fo_mod, _) = a.node(rest) else {
        return Err("bad core_extract opt_fo_mod".into());
    };
    let arity = extract_fo_mod_arity(a, opt_fo_mod).ok_or("cannot decode FoMod arity")?;
    let em_res = a.reduce(emit_fn, opt_fo_mod, budget).map_err(|_| "x86_emit_fo_mod failed")?;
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

/// Bootstrap standalone zero-libc Linux x86-64 ELF64 `disp` binary from `lib/frontend/cli.disp`,
/// compiling and embedding native `@x86` JIT views (`SELF_JIT_TARGETS`) via pure-Disp
/// `core_extract.disp` + `fo_x86.disp` + `elf64.disp:x86_emit_elf64_io_jit_split` (O(N) DAG pack).
pub fn bootstrap_elf64_disp(repo_root: &Path, out_path: &Path) -> Result<usize, String> {
    let mut a = arena::Arena::new();
    let mut compiler = stage0::Stage0Compiler::default();
    let cli_p = repo_root.join("lib/frontend/cli.disp");
    let ce_p = repo_root.join("lib/flywheel/core_extract.disp");
    let fo_p = repo_root.join("lib/x86/fo_x86.disp");
    let elf_p = repo_root.join("lib/x86/elf64.disp");

    let cli_mod = compiler.compile_file(&mut a, &cli_p, true, Vec::new())?;
    let cli_main = cli_mod
        .get_export("cli_main")
        .ok_or("lib/frontend/cli.disp missing export 'cli_main'")?;
    let ce_mod = compiler.compile_file(&mut a, &ce_p, true, Vec::new())?;
    let extract_fn = ce_mod
        .get_export("core_extract_fo_mod")
        .ok_or("lib/flywheel/core_extract.disp missing 'core_extract_fo_mod'")?;
    let prelude_h = ce_mod
        .get_export("fo_default_prelude")
        .ok_or("lib/flywheel/core_extract.disp missing 'fo_default_prelude'")?;
    let fo_mod = compiler.compile_file(&mut a, &fo_p, true, Vec::new())?;
    let emit_x86_fn = fo_mod
        .get_export("x86_emit_fo_mod")
        .ok_or("lib/x86/fo_x86.disp missing 'x86_emit_fo_mod'")?;
    let elf_mod = compiler.compile_file(&mut a, &elf_p, true, Vec::new())?;
    let emit_split = elf_mod
        .get_export("x86_emit_elf64_io_jit_split")
        .ok_or("lib/x86/elf64.disp missing export 'x86_emit_elf64_io_jit_split'")?;

    // Self-accelerate compiler pipeline (`x86_emit_instr` -> `x86_emit_fo_mod` -> `core_extract_fo_mod`)
    // inside disp-boot's arena AND include them directly as the first 3 embedded `@x86` views in ELF64!
    let mut budget = 60_000_000_000i64;
    let fo_cm_disp = stage0::encode_core_map_disp(&mut a, &fo_mod.core_map);
    let ce_cm_disp = stage0::encode_core_map_disp(&mut a, &ce_mod.core_map);
    let mut compiled_jits: Vec<(u32, u64, Vec<u32>, Vec<u8>)> = Vec::with_capacity(SELF_JIT_TARGETS.len());
    let self_accel: [(&str, &stage0::CompiledModule, u32); 3] = [
        ("x86_emit_instr", &fo_mod, fo_cm_disp),
        ("x86_emit_fo_mod", &fo_mod, fo_cm_disp),
        ("core_extract_fo_mod", &ce_mod, ce_cm_disp),
    ];
    for (nm, src_mod, src_cm_disp) in self_accel {
        if let Some(fn_val) = src_mod.get_binding(nm) {
            let fn_cir = src_mod
                .export_cirs
                .iter()
                .rev()
                .find(|(k, _)| k == nm)
                .map(|(_, c)| c)
                .filter(|c| !matches!(c, stage0::Cir::Lit(h) if *h == fn_val))
                .or_else(|| src_mod.core_map.iter().find(|(h, _)| *h == fn_val).map(|(_, c)| c))
                .map(|c| stage0::encode_cir_to_precir(&mut a, c))
                .unwrap_or_else(|| {
                    let tag = a.encode_disp_string("CLit");
                    a.fork(tag, fn_val)
                });
            a.begin_scope();
            match compile_target_to_x86(
                &mut a,
                extract_fn,
                prelude_h,
                src_cm_disp,
                emit_x86_fn,
                fn_val,
                fn_cir,
                &mut budget,
            ) {
                Ok((ar, tcs, code)) => {
                    a.end_scope(&tcs);
                    let tcs_u64: Vec<u64> = tcs.iter().map(|&h| h as u64).collect();
                    if a.register_x86_morphism_bytes(fn_val, &code, &tcs_u64, ar as u32, true, 256, false) {
                        eprintln!(
                            "disp-boot: self-accelerated & embedded {nm} (arity={ar}, code={}B, tconsts={})",
                            code.len(),
                            tcs.len()
                        );
                    }
                    if ar >= 1 && ar <= 6 {
                        compiled_jits.push((fn_val, ar, tcs, code));
                    }
                }
                Err(e) => {
                    a.end_scope(&[]);
                    eprintln!("disp-boot: self-accel skip {nm}: {e}");
                }
            }
        }
    }

    // Build lookup maps for cli_mod
    let cm_disp = stage0::encode_core_map_disp(&mut a, &cli_mod.core_map);
    let cm_by_handle: rustc_hash::FxHashMap<u32, &stage0::Cir> =
        cli_mod.core_map.iter().map(|(h, c)| (*h, c)).collect();
    let exp_cir_by_name: rustc_hash::FxHashMap<&str, &stage0::Cir> =
        cli_mod.export_cirs.iter().map(|(k, c)| (k.as_str(), c)).collect();

    // Compile remaining hot targets in SELF_JIT_TARGETS[3..] (first 3 already compiled & embedded above!)
    for &nm in &SELF_JIT_TARGETS[3..] {
        let Some(fn_val) = cli_mod.get_binding(nm) else {
            eprintln!("disp-boot: bootstrap skip '{nm}' (not in cli.disp scope)");
            continue;
        };
        let cir_opt = exp_cir_by_name
            .get(nm)
            .copied()
            .filter(|c| !matches!(c, stage0::Cir::Lit(h) if *h == fn_val))
            .or_else(|| cm_by_handle.get(&fn_val).copied());
        let cir_disp = match cir_opt {
            Some(c) => stage0::encode_cir_to_precir(&mut a, c),
            None => {
                let tag = a.encode_disp_string("CLit");
                a.fork(tag, fn_val)
            }
        };
        a.begin_scope();
        match compile_target_to_x86(&mut a, extract_fn, prelude_h, cm_disp, emit_x86_fn, fn_val, cir_disp, &mut budget) {
            Ok((arity, tconsts, code_bytes)) => {
                a.end_scope(&tconsts);
                if arity >= 1 && arity <= 6 {
                    eprintln!(
                        "disp-boot: @x86 compiled {nm} (arity={arity}, code={}B, tconsts={})",
                        code_bytes.len(),
                        tconsts.len()
                    );
                    compiled_jits.push((fn_val, arity, tconsts, code_bytes));
                }
            }
            Err(e) => {
                a.end_scope(&[]);
                eprintln!("disp-boot: @x86 skip {nm}: {e}");
            }
        }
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

#[cfg(test)]
mod tests {
    use super::*;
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
        let m = compiler.compile_file(&mut a, &kernel_p, false, Vec::new()).unwrap();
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
        let got = sha256::merkle_hash_tree(&mut a, m.get_export("check_module_eff").unwrap());
        assert_eq!(
            got,
            "acba3143ea911901491fee0a1cfe6603777e6f12595718a8d008303fe7019a82",
            "stage0 compiled core/kernel.disp:check_module_eff must match core/kernel.lock.json bit-for-bit"
        );
    }

    #[test]
    fn stage0_power_kernels_matches_cryptographic_lockfile() {
        let ext_p = repo_root().join("core/power_kernels.disp");
        let lock_txt = std::fs::read_to_string(repo_root().join("core/power_kernels.lock.json")).unwrap();
        let mut a = arena::Arena::new();
        let mut compiler = stage0::Stage0Compiler::default();
        let m = compiler.compile_file(&mut a, &ext_p, false, Vec::new()).unwrap();
        let root_h = sha256::merkle_hash_tree(&mut a, m.get_export("check_power").unwrap());
        assert_eq!(
            root_h,
            "fbaedc1875a2d38605ad0e0f5197938c4e476e3c45f7bbad32820b27ca56a9a7",
            "stage0 compiled core/power_kernels.disp:check_power must match core/power_kernels.lock.json"
        );
        for name in [
            "h_super", "h_mahlo", "h_pi3", "h_impred", "h_classical",
            "h_tg", "h_lc_mahlo", "h_meas", "h_woodin", "h_vopenka",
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
    fn stage0_compiles_sha256_and_wasm_emit_tests() {
        let root = repo_root();
        let (p1, f1, _) = check_disp_file_tests(&root.join("lib/crypto/sha256.test.disp"), false).unwrap();
        assert_eq!(f1, 0);
        assert!(p1 >= 7);
        let (p2, f2, _) = check_disp_file_tests(&root.join("lib/wasm/emit.test.disp"), false).unwrap();
        assert_eq!(f2, 0);
        assert!(p2 >= 8);
    }
}
