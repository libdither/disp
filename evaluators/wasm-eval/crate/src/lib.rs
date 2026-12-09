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

/// Dump a live DAG-shared Disp program image (`DISP_DAG_V1`) in O(|unique nodes|) space,
/// preserving native recognizers (`tree_eq`, `m_advance`, `wasm_exec`) and compiled morphisms
/// so standalone `wasm-cli disp-io` runs it with zero Node.js / TypeScript.
pub(crate) fn dump_disp_dag_image(
    a: &mut arena::Arena,
    root: u32,
    morphisms: &[(u32, u32, u8)],
) -> String {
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
    let mut morph_indices = Vec::with_capacity(morphisms.len());
    for &(spec, prog, arity) in morphisms {
        morph_indices.push((visit(spec), visit(prog), arity));
    }

    let mut out = String::with_capacity(nodes.len() * 12 + 128);
    out.push_str(&format!("DISP_DAG_V1 {} {}\n", nodes.len(), root_idx));
    for (tag, a0, a1) in &nodes {
        match tag {
            0 => out.push_str("0\n"),
            1 => out.push_str(&format!("1 {a0}\n")),
            _ => out.push_str(&format!("2 {a0} {a1}\n")),
        }
    }
    if let Some(i) = tree_eq_idx { out.push_str(&format!("NATIVE tree_eq {i}\n")); }
    if let Some(i) = machine_idx { out.push_str(&format!("NATIVE m_advance {i}\n")); }
    if let Some(i) = wasm_exec_idx { out.push_str(&format!("NATIVE wasm_exec {i}\n")); }
    for (si, pi, arity) in morph_indices {
        out.push_str(&format!("MORPHISM {si} {pi} {arity}\n"));
    }
    out
}

/// Load a `DISP_DAG_V1` image (or plain preorder ternary fallback) into an [`Arena`],
/// re-registering any embedded native intercepts and compiled Wasm morphisms.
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
                let sh = *handles.get(si).ok_or("spec out of range")?;
                let ph = *handles.get(pi).ok_or("prog out of range")?;
                let _ = a.register_wasm_morphism(sh, ph, arity as u32);
            }
            _ => {}
        }
    }
    handles.get(root_idx).copied().ok_or_else(|| "root index out of range".into())
}

/// Execute a standalone `DISP_DAG_V1` (or ternary) Disp `Eff` program image directly inside a
/// fresh Rust [`Arena`] against any [`io::IoHost`].
pub fn run_disp_io_image<H: io::IoHost>(
    image_text: &str,
    host: &mut H,
    max_ops: u64,
    step_budget: i64,
) -> Result<io::DispIoExecResult, String> {
    let mut a = arena::Arena::new();
    let root = load_disp_dag_image(&mut a, image_text)?;
    a.exec_disp_io(root, host, max_ops, step_budget).map_err(|e| e.to_string())
}
