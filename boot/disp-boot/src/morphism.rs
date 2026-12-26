//! Native x86-64 morphisms: side table mapping a Disp definition's arena handle (`spec`)
//! to certified x86-64 machine code (`MappedX86` + `tconsts`) emitted by `lib/x86/fo_x86.disp`.
//!
//! Zero Cranelift, zero Wasm. Reflection (`triage`, `tree_eq`, `dump`) never sees
//! this table; `--strict-kernel` clears/disables all morphisms for straight-eval audit.

use crate::arena::{Arena, Node, LEAF_ID};
use crate::x86::{x86_supported, MappedX86};
use rustc_hash::FxHashMap;
use std::rc::Rc;

pub const MAX_ARITY: u32 = 8;

#[derive(Clone)]
pub(crate) struct X86Morphism {
    pub(crate) mapped: Rc<MappedX86>,
    pub(crate) tconsts: Rc<Vec<u64>>,
    pub(crate) use_memo: bool,
}

#[derive(Clone)]
pub(crate) struct MorphismEntry {
    pub(crate) arity: u8,
    pub(crate) is_tree: bool,
    pub(crate) mem_words: u32,
    pub(crate) x86: X86Morphism,
}

#[derive(Default)]
pub(crate) struct Morphisms {
    map: FxHashMap<u32, MorphismEntry>,
    pub(crate) hits: u64,
    pub(crate) fallbacks: u64,
}

impl Morphisms {
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.map.is_empty()
    }

    pub(crate) fn len(&self) -> usize {
        self.map.len()
    }

    pub(crate) fn clear(&mut self) {
        self.map.clear();
    }

    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        self.map.retain(|&spec, e| {
            live(spec) && e.x86.tconsts.iter().all(|&h| live(h as u32))
        });
    }

    pub(crate) fn for_each_root(&self, mut f: impl FnMut(u32)) {
        for (&spec, e) in &self.map {
            f(spec);
            for &tc in e.x86.tconsts.iter() {
                f(tc as u32);
            }
        }
    }

    pub(crate) fn remap(&mut self, map: impl Fn(u32) -> Option<u32>) {
        if self.map.is_empty() {
            return;
        }
        let old = std::mem::take(&mut self.map);
        for (spec, mut e) in old {
            if let Some(new_spec) = map(spec) {
                let new_tcs: Option<Vec<u64>> = e
                    .x86
                    .tconsts
                    .iter()
                    .map(|&h| map(h as u32).map(u64::from))
                    .collect();
                if let Some(tcs) = new_tcs {
                    e.x86.tconsts = Rc::new(tcs);
                    self.map.insert(new_spec, e);
                }
            }
        }
    }
}

impl Arena {
    pub(crate) fn register_x86_morphism_bytes(
        &mut self,
        spec: u32,
        code: &[u8],
        tconsts: &[u64],
        arity: u32,
        is_tree: bool,
        mem_words: u32,
        use_memo: bool,
    ) -> bool {
        if !x86_supported() || spec == 0 || spec >= self.node_count() || !(1..=MAX_ARITY).contains(&arity) {
            return false;
        }
        if !is_tree && arity > 4 {
            return false;
        }
        let n = self.node_count() as u64;
        if tconsts.iter().any(|&h| h == 0 || h >= n) {
            return false;
        }
        let Ok(mapped) = MappedX86::new(code) else {
            return false;
        };
        let e = MorphismEntry {
            arity: arity as u8,
            is_tree,
            mem_words,
            x86: X86Morphism {
                mapped: Rc::new(mapped),
                tconsts: Rc::new(tconsts.to_vec()),
                use_memo,
            },
        };
        self.morphisms.map.insert(spec, e);
        true
    }

    pub(crate) fn register_x86_morphism_disp(
        &mut self,
        spec: u32,
        bytes_handle: u32,
        tconsts_handle: u32,
        arity: u32,
        use_memo: bool,
    ) -> bool {
        let Some(code) = self.decode_x86_byte_list(bytes_handle) else {
            return false;
        };
        let Some(tconsts) = self.decode_x86_handle_list(tconsts_handle) else {
            return false;
        };
        self.register_x86_morphism_bytes(spec, &code, &tconsts, arity, true, 0, use_memo)
    }

    pub(crate) fn clear_morphisms(&mut self) {
        self.morphisms.clear();
    }

    /// Decode a depth-`depth` bit-tree `U64` (`depth=6` for 64-bit word; bit 1 = `true = Leaf`, bit 0 = `false = Stem(Leaf)`).
    pub(crate) fn decode_u64_word(&self, h: u32, depth: u32) -> Option<u64> {
        if depth == 0 {
            return match self.node(h) {
                Node::Leaf => Some(1),
                Node::Stem(LEAF_ID) => Some(0),
                _ => None,
            };
        }
        let Node::Fork(lo, hi) = self.node(h) else { return None };
        let half = 1u32 << (depth - 1);
        let a = self.decode_u64_word(lo, depth - 1)?;
        let b = self.decode_u64_word(hi, depth - 1)?;
        Some(a | (b << half))
    }

    /// Encode a 64-bit word as a depth-`depth` bit-tree (`depth=6` for U64; bit 1 = `true = Leaf`, bit 0 = `false = Stem(Leaf)`).
    pub(crate) fn encode_u64_word(&mut self, v: u64, depth: u32) -> u32 {
        if depth == 0 {
            return if (v & 1) != 0 { LEAF_ID } else { self.stem(LEAF_ID) };
        }
        let half = 1u32 << (depth - 1);
        let mask = if half >= 64 { u64::MAX } else { (1u64 << half) - 1 };
        let lo = self.encode_u64_word(v & mask, depth - 1);
        let hi = self.encode_u64_word(v >> half, depth - 1);
        self.fork(lo, hi)
    }

    /// `apply(f, x)` when `f` is a registered x86 morphism: partial application (`Susp`),
    /// saturated native execution (with apply-memo caching), or `None` (not registered / fallback).
    #[inline]
    pub(crate) fn morphism_head(&mut self, f: u32, x: u32) -> Option<u32> {
        if self.morphisms.is_empty() {
            return None;
        }
        let e = self.morphisms.map.get(&f)?.clone();
        if e.arity > 1 {
            return Some(self.susp(f, x));
        }
        if let Some(r) = self.memo_lookup(f, x) {
            self.counters.memo_hits += 1;
            self.morphisms.hits += 1;
            return Some(r);
        }
        let r = self.morphism_call(&e, &[x])?;
        let (pf, px) = self.open_memo.last().copied().unwrap_or((0, 0));
        self.counters.memo_writes += 1;
        self.memo.insert(f, x, r, 1, pf, px);
        Some(r)
    }

    /// `apply(op, x)` when `op` is a suspension of a registered x86 morphism.
    pub(crate) fn morphism_susp(&mut self, op: u32, x: u32) -> Option<u32> {
        if self.morphisms.is_empty() {
            return None;
        }
        let mut args = [0u32; MAX_ARITY as usize];
        let mut k = 0usize;
        let mut f = op;
        while let Node::Susp(g, a) = self.node(f) {
            if k + 1 >= MAX_ARITY as usize {
                return None;
            }
            args[k] = a;
            k += 1;
            f = g;
        }
        let e = self.morphisms.map.get(&f)?.clone();
        let n = e.arity as usize;
        if k + 1 < n {
            return Some(self.susp(op, x));
        }
        if k + 1 > n {
            return None;
        }
        if let Some(r) = self.memo_lookup(op, x) {
            self.counters.memo_hits += 1;
            self.morphisms.hits += 1;
            return Some(r);
        }
        args[..k].reverse();
        args[k] = x;
        let r = self.morphism_call(&e, &args[..n])?;
        let (pf, px) = self.open_memo.last().copied().unwrap_or((0, 0));
        self.counters.memo_writes += 1;
        self.memo.insert(op, x, r, 1, pf, px);
        Some(r)
    }

    fn morphism_call(&mut self, e: &MorphismEntry, args: &[u32]) -> Option<u32> {
        let mut words = [0u64; MAX_ARITY as usize];
        for (w, &h) in words.iter_mut().zip(args) {
            *w = if e.is_tree { h as u64 } else { self.decode_u64_word(h, 6)? };
        }
        let default_w = if e.is_tree { LEAF_ID as u64 } else { 0 };
        let mut mem = vec![default_w; e.mem_words as usize];
        let res = if e.is_tree {
            let xm = e.x86.clone();
            let (status, h) = xm
                .mapped
                .call_tree(self, &xm.tconsts, &words[..args.len()], &mut mem, xm.use_memo)
                .ok()?;
            if status != 0 { None } else { Some(h) }
        } else {
            let v = e.x86.mapped.call_word(&words[..args.len()], &mut mem).ok()?;
            Some(self.encode_u64_word(v, 6))
        };
        if res.is_some() {
            self.morphisms.hits += 1;
        } else {
            self.morphisms.fallbacks += 1;
        }
        res
    }
}
