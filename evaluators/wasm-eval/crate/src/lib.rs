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
pub mod x86;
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

/// Shared collector for `DISP_DAG_V1` (text) and `DISP_DAG_B1` (compact delta-LEB128 binary).
struct DagSnapshot {
    nodes: Vec<(u8, usize, usize)>,
    root_idx: usize,
    tree_eq_idx: Option<usize>,
    machine_idx: Option<usize>,
    wasm_exec_idx: Option<usize>,
    morphisms: Vec<(usize, usize, u8, bool)>,
}

fn collect_disp_dag(
    a: &mut arena::Arena,
    root: u32,
    morphisms: &[(u32, u32, u8, bool)],
    only_reachable_morphisms: bool,
) -> DagSnapshot {
    use rustc_hash::FxHashMap;
    let (tree_eq_id, machine_id, wasm_exec_id) = (a.tree_eq_id, a.machine_id, a.wasm_exec_id);
    let mut map: FxHashMap<u32, usize> = FxHashMap::default();
    let mut nodes: Vec<(u8, usize, usize)> = Vec::new();

    // Iterative post-order traversal to deduplicate shared subtrees in O(|unique nodes|).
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
    let wasm_exec_idx = if wasm_exec_id != 0 { Some(visit(wasm_exec_id)) } else { None };
    let selected: Vec<(u32, u32, u8, bool)> = if only_reachable_morphisms {
        drop(visit);
        morphisms.iter().copied().filter(|&(spec, _, _, _)| map.contains_key(&spec)).collect()
    } else {
        drop(visit);
        morphisms.to_vec()
    };
    let mut visit2 = |start: u32| -> usize {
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
    let mut morph_indices = Vec::with_capacity(selected.len());
    for (spec, prog, arity, certified) in selected {
        morph_indices.push((visit2(spec), visit2(prog), arity, certified));
    }
    DagSnapshot {
        nodes,
        root_idx,
        tree_eq_idx,
        machine_idx,
        wasm_exec_idx,
        morphisms: morph_indices,
    }
}

/// Dump a live DAG-shared Disp program image (`DISP_DAG_V1` ASCII) in O(|unique nodes|) space,
/// preserving native recognizers (`tree_eq`, `m_advance`, `wasm_exec`) and compiled morphisms
/// so standalone `wasm-cli disp-io` runs it with zero Node.js / TypeScript.
pub(crate) fn dump_disp_dag_image(
    a: &mut arena::Arena,
    root: u32,
    morphisms: &[(u32, u32, u8)],
) -> String {
    let ms: Vec<(u32, u32, u8, bool)> = morphisms.iter().map(|&(s, p, ar)| (s, p, ar, false)).collect();
    let snap = collect_disp_dag(a, root, &ms, false);

    let mut out = String::with_capacity(snap.nodes.len() * 12 + 128);
    out.push_str(&format!("DISP_DAG_V1 {} {}\n", snap.nodes.len(), snap.root_idx));
    for (tag, a0, a1) in &snap.nodes {
        match tag {
            0 => out.push_str("0\n"),
            1 => out.push_str(&format!("1 {a0}\n")),
            _ => out.push_str(&format!("2 {a0} {a1}\n")),
        }
    }
    if let Some(i) = snap.tree_eq_idx { out.push_str(&format!("NATIVE tree_eq {i}\n")); }
    if let Some(i) = snap.machine_idx { out.push_str(&format!("NATIVE m_advance {i}\n")); }
    if let Some(i) = snap.wasm_exec_idx { out.push_str(&format!("NATIVE wasm_exec {i}\n")); }
    for (si, pi, arity, certified) in snap.morphisms {
        if certified {
            out.push_str(&format!("MORPHISM {si} {pi} {arity} certified\n"));
        } else {
            out.push_str(&format!("MORPHISM {si} {pi} {arity}\n"));
        }
    }
    out
}

/// Dump a compact delta-LEB128 binary DAG image (`DISPDAGB`), ~4-6x smaller and ~10x faster to
/// parse than ASCII `DISP_DAG_V1`. When `include_reachable_active_morphisms` is true, any active
/// arena morphisms whose spec node is reachable from `root` are carried along automatically.
pub(crate) fn dump_disp_dag_bytes(
    a: &mut arena::Arena,
    root: u32,
    extra_morphisms: &[(u32, u32, u8, bool)],
    include_reachable_active_morphisms: bool,
) -> Vec<u8> {
    let mut ms: Vec<(u32, u32, u8, bool)> = extra_morphisms.to_vec();
    if include_reachable_active_morphisms {
        for (s, p, ar) in a.morphisms.entries() {
            if !ms.iter().any(|&(es, _, _, _)| es == s) {
                ms.push((s, p, ar, false));
            }
        }
    }
    let snap = collect_disp_dag(a, root, &ms, include_reachable_active_morphisms && extra_morphisms.is_empty());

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
    if let Some(i) = snap.wasm_exec_idx {
        out.push(0x10);
        out.push(2);
        write_uleb128(&mut out, i as u64);
    }
    for (si, pi, arity, certified) in snap.morphisms {
        out.push(0x20);
        write_uleb128(&mut out, si as u64);
        write_uleb128(&mut out, pi as u64);
        out.push(arity);
        out.push(u8::from(certified));
    }
    out.push(0x00);
    out
}

/// Load a `DISP_DAG_V1` ASCII image (or preorder ternary fallback) into an [`Arena`].
/// When `strict_kernel` is true, uncertified `MORPHISM` entries are skipped (pure tree fallback).
pub(crate) fn load_disp_dag_image_strict(
    a: &mut arena::Arena,
    text: &str,
    strict_kernel: bool,
) -> Result<u32, String> {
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
                let c: usize = toks.get(1).ok_or("missing stem child")?.parse().map_err(|_| "bad stem child")?;
                a.stem(*handles.get(c).ok_or("stem child out of range")?)
            }
            Some("2") => {
                let l: usize = toks.get(1).ok_or("missing fork left")?.parse().map_err(|_| "bad fork left")?;
                let r: usize = toks.get(2).ok_or("missing fork right")?.parse().map_err(|_| "bad fork right")?;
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
        match toks.first().copied() {
            Some("NATIVE") => {
                let name = toks.get(1).copied().unwrap_or("");
                let idx: usize = toks.get(2).ok_or("missing native idx")?.parse().map_err(|_| "bad native idx")?;
                let h = *handles.get(idx).ok_or("native idx out of range")?;
                match name {
                    "tree_eq" => a.tree_eq_id = h,
                    "m_advance" => a.recognize_machine(h),
                    "wasm_exec" => a.recognize_wasm_exec(h),
                    _ => {}
                }
            }
            Some("MORPHISM") => {
                let si: usize = toks.get(1).ok_or("missing morphism spec")?.parse().map_err(|_| "bad spec")?;
                let pi: usize = toks.get(2).ok_or("missing morphism prog")?.parse().map_err(|_| "bad prog")?;
                let arity: u8 = toks.get(3).ok_or("missing morphism arity")?.parse().map_err(|_| "bad arity")?;
                let certified = toks.get(4).copied() == Some("certified");
                if strict_kernel && !certified {
                    continue;
                }
                let sh = *handles.get(si).ok_or("spec out of range")?;
                let ph = *handles.get(pi).ok_or("prog out of range")?;
                let _ = a.register_wasm_morphism(sh, ph, arity as u32);
            }
            _ => {}
        }
    }
    handles.get(root_idx).copied().ok_or_else(|| "root index out of range".into())
}

/// Load either a compact binary `DISPDAGB` image OR an ASCII `DISP_DAG_V1` / ternary image into `a`.
pub(crate) fn load_disp_dag_bytes(
    a: &mut arena::Arena,
    bytes: &[u8],
    strict_kernel: bool,
) -> Result<u32, String> {
    if !bytes.starts_with(DAG_BIN_MAGIC) {
        let text = std::str::from_utf8(bytes).map_err(|_| "invalid UTF-8 in text DAG image")?;
        return load_disp_dag_image_strict(a, text, strict_kernel);
    }
    let mut pos = DAG_BIN_MAGIC.len();
    let n = read_uleb128(bytes, &mut pos)? as usize;
    let root_idx = read_uleb128(bytes, &mut pos)? as usize;
    let mut handles = Vec::with_capacity(n);
    for idx in 0..n {
        let &tag = bytes.get(pos).ok_or_else(|| format!("unexpected EOF at binary node {idx}"))?;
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
                    2 => a.recognize_wasm_exec(h),
                    _ => {}
                }
            }
            0x20 => {
                let si = read_uleb128(bytes, &mut pos)? as usize;
                let pi = read_uleb128(bytes, &mut pos)? as usize;
                let &arity = bytes.get(pos).ok_or("EOF in morphism arity")?;
                pos += 1;
                let &cert = bytes.get(pos).ok_or("EOF in morphism cert")?;
                pos += 1;
                if strict_kernel && cert == 0 {
                    continue;
                }
                let sh = *handles.get(si).ok_or("binary morphism spec out of range")?;
                let ph = *handles.get(pi).ok_or("binary morphism prog out of range")?;
                let _ = a.register_wasm_morphism(sh, ph, arity as u32);
            }
            _ => return Err(format!("unknown binary DAG metadata tag {rec:#x}")),
        }
    }
    handles.get(root_idx).copied().ok_or_else(|| "binary root index out of range".into())
}

/// Convert any `DISP_DAG_V1` text image into compact binary `DISPDAGB` bytes (or pass `DISPDAGB` through).
pub fn compress_disp_dag_bytes(raw: &[u8], strict_kernel: bool) -> Result<Vec<u8>, String> {
    if raw.starts_with(DAG_BIN_MAGIC) && !strict_kernel {
        return Ok(raw.to_vec());
    }
    let mut a = arena::Arena::new();
    let root = load_disp_dag_bytes(&mut a, raw, strict_kernel)?;
    Ok(dump_disp_dag_bytes(&mut a, root, &[], true))
}

/// Strip an existing `DISPB001` embedded payload from a stub executable if present.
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

/// Pack a clean stub binary + capability directives + DAG bytes (binary or text) into a
/// self-contained executable byte buffer ending with the `DISPB001` trailer.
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

/// Split an embedded payload buffer back into `(directives, dag_bytes)`.
pub fn parse_embedded_payload(payload: &[u8]) -> Result<(Vec<String>, &[u8]), String> {
    const PREFIX: &[u8] = b"DISP_EMBED_V1\n";
    if !payload.starts_with(PREFIX) {
        return Err("corrupt embedded Disp binary header".into());
    }
    let mut pos = PREFIX.len();
    let mut directives = Vec::new();
    while pos < payload.len() {
        let rel_nl = payload[pos..].iter().position(|&b| b == b'\n').ok_or("missing embedded separator")?;
        let line = std::str::from_utf8(&payload[pos..pos + rel_nl]).map_err(|_| "non-UTF-8 embedded directive")?;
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

/// Execute a standalone `DISPDAGB` binary, `DISP_DAG_V1` ASCII, or ternary Disp `Eff` image directly
/// inside a fresh Rust [`Arena`] against any [`io::IoHost`].
pub fn run_disp_io_image_bytes<H: io::IoHost>(
    image_bytes: &[u8],
    host: &mut H,
    max_ops: u64,
    step_budget: i64,
    strict_kernel: bool,
) -> Result<io::DispIoExecResult, String> {
    let mut a = arena::Arena::new();
    let root = load_disp_dag_bytes(&mut a, image_bytes, strict_kernel)?;
    a.exec_disp_io(root, host, max_ops, step_budget).map_err(|e| e.to_string())
}

/// Backwards-compatible wrapper executing a text `DISP_DAG_V1` image with `strict_kernel = false`.
pub fn run_disp_io_image<H: io::IoHost>(
    image_text: &str,
    host: &mut H,
    max_ops: u64,
    step_budget: i64,
) -> Result<io::DispIoExecResult, String> {
    run_disp_io_image_bytes(image_text.as_bytes(), host, max_ops, step_budget, false)
}
