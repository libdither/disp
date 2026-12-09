//! Trees ⇄ Wasm-0/1 values, in the lib's encodings: `Nat` 0 = leaf, succ n = fork(leaf, n);
//! `List` nil = leaf, cons = fork(head, tail); a string a list of char-code Nats; every
//! instruction `pair(tag, payload)` (the tree ops' payload is `t`); a function
//! `pair("WFunc", pair(pair(arity, num_locals), pair(mem_words, body)))`, or the same under
//! `"WTFunc"` for a tree function.
//!
//! `wasm_exec`'s input is `pair(pair(args, mem_init), fuel)` and its result
//! `pair(status, pair(result, pair(mem_out, pair(ops, misses))))`. A `WFunc`'s arguments,
//! memory and result are U64 trees; a `WTFunc`'s are the trees themselves.
//!
//! Decoding is strict about shape (a suspension or a stray node is `None`, so the caller runs
//! the disp definition instead) and lenient where lib/wasm/eval.disp is: payloads it ignores
//! (`Drop`'s `t`), and a pair with any other tag, which it runs as `Trap`.

use super::{AtomicRmwOp, BinOp, GResult, UnaryOp, VBinOp, VUnOp, WFunc, WInstr, WModule, WResult, WVal, NUM_VREGS};
use crate::arena::{Arena, Node, LEAF_ID};
use rustc_hash::FxHashMap;

/// Deepest `Block`/`Loop`/`If` nesting decoded; deeper programs run the disp definition.
pub const MAX_NEST: usize = 256;
/// Largest arity or local count decoded.
pub const MAX_LOCALS: u64 = 1 << 16;
/// Largest memory decoded, in words (8 MiB).
pub const MAX_MEM_WORDS: u64 = 1 << 20;

impl Arena {
    /// The Nat at `h`, if it is one no larger than `max`.
    pub(crate) fn decode_nat(&self, mut h: u32, max: u64) -> Option<u64> {
        let mut n = 0u64;
        loop {
            match self.node(h) {
                Node::Leaf => return Some(n),
                Node::Fork(l, r) if l == LEAF_ID => {
                    n += 1;
                    if n > max {
                        return None;
                    }
                    h = r;
                }
                _ => return None,
            }
        }
    }

    pub(crate) fn encode_nat(&mut self, n: u64) -> u32 {
        let mut h = LEAF_ID;
        for _ in 0..n {
            h = self.fork(LEAF_ID, h);
        }
        h
    }

    /// The elements of the list at `h`.
    pub(crate) fn decode_list(&self, mut h: u32) -> Option<Vec<u32>> {
        let mut out = Vec::new();
        loop {
            match self.node(h) {
                Node::Leaf => return Some(out),
                Node::Fork(x, rest) => {
                    out.push(x);
                    h = rest;
                }
                _ => return None,
            }
        }
    }

    pub(crate) fn encode_list(&mut self, items: &[u32]) -> u32 {
        items.iter().rev().fold(LEAF_ID, |tl, &x| self.fork(x, tl))
    }

    /// The ASCII string at `h`.
    pub(crate) fn decode_str(&self, h: u32) -> Option<String> {
        self.decode_list(h)?.into_iter().map(|c| self.decode_nat(c, 127).map(|n| n as u8 as char)).collect()
    }

    pub(crate) fn decode_u64_list(&mut self, h: u32) -> Option<Vec<u64>> {
        let items = self.decode_list(h)?;
        items.into_iter().map(|x| self.decode_u64(x)).collect()
    }

    pub(crate) fn encode_u64_list(&mut self, v: &[u64]) -> u32 {
        let items: Vec<u32> = v.iter().map(|&w| self.encode_u64(w)).collect();
        self.encode_list(&items)
    }

    fn fork_parts(&self, h: u32) -> Option<(u32, u32)> {
        match self.node(h) {
            Node::Fork(l, r) => Some((l, r)),
            _ => None,
        }
    }

    /// True when `h` has top-level tag `"WModule"` or `"WTModule"`.
    pub(crate) fn is_module_tag(&self, h: u32) -> bool {
        self.fork_parts(h)
            .and_then(|(tag, _)| self.decode_str(tag))
            .is_some_and(|s| s == "WModule" || s == "WTModule")
    }

    /// The `WFunc`, `WTFunc`, `WModule`, or `WTModule` at `h`, lifted to a [`WModule`].
    pub(crate) fn decode_module(&mut self, h: u32) -> Option<WModule> {
        let (tag, rest) = self.fork_parts(h)?;
        let tag_str = self.decode_str(tag)?;
        match tag_str.as_str() {
            "WFunc" | "WTFunc" => self.decode_func(h).map(WModule::single),
            "WModule" | "WTModule" => {
                let is_tree = tag_str == "WTModule";
                let (fns_h, entry_h) = self.fork_parts(rest)?;
                let items = self.decode_list(fns_h)?;
                if items.is_empty() {
                    return None;
                }
                let fns: Vec<WFunc> = items.into_iter().map(|fh| self.decode_func(fh)).collect::<Option<_>>()?;
                let entry = self.decode_nat(entry_h, fns.len() as u64)? as u32;
                if (entry as usize) >= fns.len() || fns[entry as usize].is_tree != is_tree {
                    return None;
                }
                Some(WModule { fns, entry, is_tree })
            }
            _ => None,
        }
    }

    /// The tree of `m` (`w_module` or `wt_module` in `lib/wasm/isa.disp`).
    pub(crate) fn encode_module(&mut self, m: &WModule) -> u32 {
        let tag = self.string_tree(if m.is_tree { "WTModule" } else { "WModule" });
        let fn_handles: Vec<u32> = m.fns.iter().map(|f| self.encode_func(f)).collect();
        let fns = self.encode_list(&fn_handles);
        let entry = self.encode_nat(m.entry as u64);
        let inner = self.fork(fns, entry);
        self.fork(tag, inner)
    }

    /// The `WFunc` or `WTFunc` at `h`.
    pub(crate) fn decode_func(&mut self, h: u32) -> Option<WFunc> {
        let (tag, rest) = self.fork_parts(h)?;
        let is_tree = match self.decode_str(tag)?.as_str() {
            "WFunc" => false,
            "WTFunc" => true,
            _ => return None,
        };
        let (sizes, rest) = self.fork_parts(rest)?;
        let (arity, num_locals) = self.fork_parts(sizes)?;
        let (mem_words, body) = self.fork_parts(rest)?;
        let arity = self.decode_nat(arity, MAX_LOCALS)? as u32;
        let num_locals = self.decode_nat(num_locals, MAX_LOCALS)? as u32;
        let mem_words = self.decode_nat(mem_words, MAX_MEM_WORDS)? as u32;
        let mut tags = FxHashMap::default();
        let body = self.decode_body(body, 0, &mut tags)?;
        Some(WFunc { arity, num_locals, mem_words, body, is_tree })
    }

    fn decode_body(&mut self, h: u32, depth: usize, tags: &mut FxHashMap<u32, Option<String>>) -> Option<Vec<WInstr>> {
        if depth > MAX_NEST {
            return None;
        }
        let items = self.decode_list(h)?;
        items.into_iter().map(|i| self.decode_instr(i, depth, tags)).collect()
    }

    fn decode_instr(&mut self, h: u32, depth: usize, tags: &mut FxHashMap<u32, Option<String>>) -> Option<WInstr> {
        let (tag, p) = self.fork_parts(h)?;
        let name = match tags.get(&tag) {
            Some(n) => n.clone(),
            None => {
                let n = self.decode_str(tag);
                tags.insert(tag, n.clone());
                n
            }
        }
        .unwrap_or_default();
        let nat = |a: &Self| a.decode_nat(p, u64::MAX);
        Some(match name.as_str() {
            "Const" => WInstr::Const(self.decode_u64(p)?),
            "LGet" => WInstr::LGet(nat(self)?),
            "LSet" => WInstr::LSet(nat(self)?),
            "LTee" => WInstr::LTee(nat(self)?),
            "Drop" => WInstr::Drop,
            "Load" => WInstr::Load(nat(self)?),
            "Store" => WInstr::Store(nat(self)?),
            "Load8U" => WInstr::Load8U(nat(self)?),
            "Store8" => WInstr::Store8(nat(self)?),
            "AtomicLoad" => WInstr::AtomicLoad(nat(self)?),
            "AtomicStore" => WInstr::AtomicStore(nat(self)?),
            "AtomicCmpxchg" => WInstr::AtomicCmpxchg(nat(self)?),
            "AtomicFence" => WInstr::AtomicFence,
            "VLoad" => {
                let (r, o) = self.fork_parts(p)?;
                WInstr::VLoad { reg: self.decode_nat(r, (NUM_VREGS - 1) as u64)? as u8, off: self.decode_nat(o, u64::MAX)? }
            }
            "VStore" => {
                let (r, o) = self.fork_parts(p)?;
                WInstr::VStore { reg: self.decode_nat(r, (NUM_VREGS - 1) as u64)? as u8, off: self.decode_nat(o, u64::MAX)? }
            }
            "VSplatF64" => WInstr::VSplatF64(self.decode_nat(p, (NUM_VREGS - 1) as u64)? as u8),
            "VExtractF64" => {
                let (r, l) = self.fork_parts(p)?;
                WInstr::VExtractF64 { reg: self.decode_nat(r, (NUM_VREGS - 1) as u64)? as u8, lane: self.decode_nat(l, 1)? as u8 }
            }
            "VReplaceF64" => {
                let (r, l) = self.fork_parts(p)?;
                WInstr::VReplaceF64 { reg: self.decode_nat(r, (NUM_VREGS - 1) as u64)? as u8, lane: self.decode_nat(l, 1)? as u8 }
            }
            "VSplatI64" => WInstr::VSplatI64(self.decode_nat(p, (NUM_VREGS - 1) as u64)? as u8),
            "VExtractI64" => {
                let (r, l) = self.fork_parts(p)?;
                WInstr::VExtractI64 { reg: self.decode_nat(r, (NUM_VREGS - 1) as u64)? as u8, lane: self.decode_nat(l, 1)? as u8 }
            }
            "VReplaceI64" => {
                let (r, l) = self.fork_parts(p)?;
                WInstr::VReplaceI64 { reg: self.decode_nat(r, (NUM_VREGS - 1) as u64)? as u8, lane: self.decode_nat(l, 1)? as u8 }
            }
            "VBitmaskI64" => WInstr::VBitmask { wide: false, reg: self.decode_nat(p, (NUM_VREGS - 1) as u64)? as u8 },
            "VBitmaskI8" => WInstr::VBitmask { wide: true, reg: self.decode_nat(p, (NUM_VREGS - 1) as u64)? as u8 },
            "Block" => WInstr::Block(self.decode_body(p, depth + 1, tags)?),
            "Loop" => WInstr::Loop(self.decode_body(p, depth + 1, tags)?),
            "If" => {
                let (t, e) = self.fork_parts(p)?;
                WInstr::If(self.decode_body(t, depth + 1, tags)?, self.decode_body(e, depth + 1, tags)?)
            }
            "Br" => WInstr::Br(nat(self)?),
            "BrIf" => WInstr::BrIf(nat(self)?),
            "Ret" => WInstr::Ret,
            "Trap" => WInstr::Trap,
            "Call" => WInstr::Call(nat(self)?),
            "TConst" => WInstr::TConst(p),
            other => {
                if let Some(op) = BinOp::from_tag(other) {
                    WInstr::Bin(op)
                } else if let Some(op) = UnaryOp::from_tag(other) {
                    WInstr::Un(op)
                } else if let Some(op) = VBinOp::from_tag(other) {
                    let (d, ab) = self.fork_parts(p)?;
                    let (a, b) = self.fork_parts(ab)?;
                    WInstr::VBin {
                        op,
                        dst: self.decode_nat(d, (NUM_VREGS - 1) as u64)? as u8,
                        a: self.decode_nat(a, (NUM_VREGS - 1) as u64)? as u8,
                        b: self.decode_nat(b, (NUM_VREGS - 1) as u64)? as u8,
                    }
                } else if let Some(op) = VUnOp::from_tag(other) {
                    let (d, s) = self.fork_parts(p)?;
                    WInstr::VUn {
                        op,
                        dst: self.decode_nat(d, (NUM_VREGS - 1) as u64)? as u8,
                        src: self.decode_nat(s, (NUM_VREGS - 1) as u64)? as u8,
                    }
                } else if let Some(op) = AtomicRmwOp::from_tag(other) {
                    WInstr::AtomicRmw { op, off: nat(self)? }
                } else {
                    WInstr::tree_from_tag(other).unwrap_or(WInstr::Trap)
                }
            }
        })
    }

    /// The tree of `f` (what lib/wasm/isa.disp's constructors build).
    pub(crate) fn encode_func(&mut self, f: &WFunc) -> u32 {
        let tag = self.string_tree(if f.is_tree { "WTFunc" } else { "WFunc" });
        let arity = self.encode_nat(f.arity as u64);
        let nl = self.encode_nat(f.num_locals as u64);
        let mw = self.encode_nat(f.mem_words as u64);
        let body = self.encode_body(&f.body);
        let sizes = self.fork(arity, nl);
        let rest = self.fork(mw, body);
        let inner = self.fork(sizes, rest);
        self.fork(tag, inner)
    }

    fn encode_body(&mut self, body: &[WInstr]) -> u32 {
        let items: Vec<u32> = body.iter().map(|i| self.encode_instr(i)).collect();
        self.encode_list(&items)
    }

    fn encode_instr(&mut self, i: &WInstr) -> u32 {
        let (tag, payload) = match i {
            WInstr::Const(v) => ("Const", self.encode_u64(*v)),
            WInstr::LGet(n) => ("LGet", self.encode_nat(*n)),
            WInstr::LSet(n) => ("LSet", self.encode_nat(*n)),
            WInstr::LTee(n) => ("LTee", self.encode_nat(*n)),
            WInstr::Drop => ("Drop", LEAF_ID),
            WInstr::Bin(op) => (op.tag(), LEAF_ID),
            WInstr::Un(op) => (op.tag(), LEAF_ID),
            WInstr::Load(n) => ("Load", self.encode_nat(*n)),
            WInstr::Store(n) => ("Store", self.encode_nat(*n)),
            WInstr::Load8U(n) => ("Load8U", self.encode_nat(*n)),
            WInstr::Store8(n) => ("Store8", self.encode_nat(*n)),
            WInstr::AtomicLoad(n) => ("AtomicLoad", self.encode_nat(*n)),
            WInstr::AtomicStore(n) => ("AtomicStore", self.encode_nat(*n)),
            WInstr::AtomicRmw { op, off } => (op.tag(), self.encode_nat(*off)),
            WInstr::AtomicCmpxchg(n) => ("AtomicCmpxchg", self.encode_nat(*n)),
            WInstr::AtomicFence => ("AtomicFence", LEAF_ID),
            WInstr::VLoad { reg, off } => {
                let r = self.encode_nat(*reg as u64);
                let o = self.encode_nat(*off);
                ("VLoad", self.fork(r, o))
            }
            WInstr::VStore { reg, off } => {
                let r = self.encode_nat(*reg as u64);
                let o = self.encode_nat(*off);
                ("VStore", self.fork(r, o))
            }
            WInstr::VSplatF64(r) => ("VSplatF64", self.encode_nat(*r as u64)),
            WInstr::VExtractF64 { reg, lane } => {
                let r = self.encode_nat(*reg as u64);
                let l = self.encode_nat(*lane as u64);
                ("VExtractF64", self.fork(r, l))
            }
            WInstr::VReplaceF64 { reg, lane } => {
                let r = self.encode_nat(*reg as u64);
                let l = self.encode_nat(*lane as u64);
                ("VReplaceF64", self.fork(r, l))
            }
            WInstr::VSplatI64(r) => ("VSplatI64", self.encode_nat(*r as u64)),
            WInstr::VExtractI64 { reg, lane } => {
                let r = self.encode_nat(*reg as u64);
                let l = self.encode_nat(*lane as u64);
                ("VExtractI64", self.fork(r, l))
            }
            WInstr::VReplaceI64 { reg, lane } => {
                let r = self.encode_nat(*reg as u64);
                let l = self.encode_nat(*lane as u64);
                ("VReplaceI64", self.fork(r, l))
            }
            WInstr::VBin { op, dst, a, b } => {
                let d = self.encode_nat(*dst as u64);
                let va = self.encode_nat(*a as u64);
                let vb = self.encode_nat(*b as u64);
                let ab = self.fork(va, vb);
                (op.tag(), self.fork(d, ab))
            }
            WInstr::VUn { op, dst, src } => {
                let d = self.encode_nat(*dst as u64);
                let s = self.encode_nat(*src as u64);
                (op.tag(), self.fork(d, s))
            }
            WInstr::VBitmask { wide, reg } => (if *wide { "VBitmaskI8" } else { "VBitmaskI64" }, self.encode_nat(*reg as u64)),
            WInstr::Block(b) => ("Block", self.encode_body(b)),
            WInstr::Loop(b) => ("Loop", self.encode_body(b)),
            WInstr::If(t, e) => {
                let t = self.encode_body(t);
                let e = self.encode_body(e);
                ("If", self.fork(t, e))
            }
            WInstr::Br(n) => ("Br", self.encode_nat(*n)),
            WInstr::BrIf(n) => ("BrIf", self.encode_nat(*n)),
            WInstr::Ret => ("Ret", LEAF_ID),
            WInstr::Trap => ("Trap", LEAF_ID),
            WInstr::Call(n) => ("Call", self.encode_nat(*n)),
            WInstr::TConst(h) => ("TConst", *h),
            t => (t.tree_tag().expect("every other instruction is a tree op"), LEAF_ID),
        };
        let tag = self.string_tree(tag);
        self.fork(tag, payload)
    }

    /// `wasm_exec`'s input for `f`: a `WTFunc` takes the listed trees as they are, a `WFunc`
    /// their U64 words.
    pub(crate) fn decode_input_for(&mut self, f: &WFunc, h: u32) -> Option<(Vec<WVal>, Vec<WVal>, u64)> {
        let (am, fuel) = self.fork_parts(h)?;
        let (args, mem) = self.fork_parts(am)?;
        let args = self.decode_vals(f, args)?;
        let mem = self.decode_vals(f, mem)?;
        let fuel = self.decode_nat(fuel, u64::MAX)?;
        Some((args, mem, fuel))
    }

    /// A list of `f`'s values: raw trees for a `WTFunc`, U64 words for a `WFunc`.
    pub(crate) fn decode_vals(&mut self, f: &WFunc, list: u32) -> Option<Vec<WVal>> {
        if f.is_tree {
            Some(self.decode_list(list)?.into_iter().map(WVal::Tree).collect())
        } else {
            Some(self.decode_u64_list(list)?.into_iter().map(WVal::U64).collect())
        }
    }

    /// The tree a value stands for: a handle as it is, a word as its U64 tree.
    pub(crate) fn val_tree(&mut self, v: WVal) -> u32 {
        match v {
            WVal::Tree(h) => h,
            WVal::U64(w) => self.encode_u64(w),
        }
    }

    /// The word a value stands for (`None`: a tree that is no U64).
    pub(crate) fn val_word(&mut self, v: WVal) -> Option<u64> {
        match v {
            WVal::U64(w) => Some(w),
            WVal::Tree(h) => self.decode_u64(h),
        }
    }

    /// A graded run of an arena program as its result tree.
    pub(crate) fn encode_gresult(&mut self, r: &GResult<WVal>) -> u32 {
        let status = self.string_tree(r.status.name());
        let value = self.val_tree(r.value);
        let items: Vec<u32> = r.mem.iter().map(|&v| self.val_tree(v)).collect();
        let mem = self.encode_list(&items);
        let ops = self.encode_nat(r.ops);
        let misses = self.encode_nat(r.misses);
        let grade = self.fork(ops, misses);
        let tail = self.fork(mem, grade);
        let tail = self.fork(value, tail);
        self.fork(status, tail)
    }

    /// `pair(pair(args, mem_init), fuel)` → `(args, mem_init, fuel)`.
    pub(crate) fn decode_input(&mut self, h: u32) -> Option<(Vec<u64>, Vec<u64>, u64)> {
        let (am, fuel) = self.fork_parts(h)?;
        let (args, mem) = self.fork_parts(am)?;
        let args = self.decode_u64_list(args)?;
        let mem = self.decode_u64_list(mem)?;
        let fuel = self.decode_nat(fuel, u64::MAX)?;
        Some((args, mem, fuel))
    }

    pub(crate) fn encode_input(&mut self, args: &[u64], mem: &[u64], fuel: u64) -> u32 {
        let a = self.encode_u64_list(args);
        let m = self.encode_u64_list(mem);
        let f = self.encode_nat(fuel);
        let am = self.fork(a, m);
        self.fork(am, f)
    }

    /// `pair(status, pair(result, pair(mem_out, pair(ops, misses))))`.
    pub(crate) fn encode_result(&mut self, r: &WResult) -> u32 {
        let status = self.string_tree(r.status.name());
        let value = self.encode_u64(r.value);
        let mem = self.encode_u64_list(&r.mem);
        let ops = self.encode_nat(r.ops);
        let misses = self.encode_nat(r.misses);
        let grade = self.fork(ops, misses);
        let tail = self.fork(mem, grade);
        let tail = self.fork(value, tail);
        self.fork(status, tail)
    }

    /// The inverse of `encode_result` (tests and `wasm-cli` read results back with it).
    pub(crate) fn decode_result(&mut self, h: u32) -> Option<WResult> {
        let (status, rest) = self.fork_parts(h)?;
        let (value, rest) = self.fork_parts(rest)?;
        let (mem, grade) = self.fork_parts(rest)?;
        let (ops, misses) = self.fork_parts(grade)?;
        let name = self.decode_str(status)?;
        let status = super::WStatus::ALL.into_iter().find(|s| s.name() == name)?;
        Some(WResult {
            status,
            value: self.decode_u64(value)?,
            mem: self.decode_u64_list(mem)?,
            ops: self.decode_nat(ops, u64::MAX)?,
            misses: self.decode_nat(misses, u64::MAX)?,
        })
    }
}
