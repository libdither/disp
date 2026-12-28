//! Native x86-64 & AArch64 morphisms: side table mapping a Disp definition's arena handle (`spec`)
//! to certified native machine code (`MappedX86` / `MappedAarch64` + `tconsts`) emitted by
//! `lib/legacy_compiler/fo_x86.disp` or `lib/legacy_compiler/fo_aarch64.disp`.
//!
//! Zero Cranelift, zero Wasm. Reflection (`triage`, `tree_eq`, `dump`) never sees
//! this table; `--strict-kernel` clears/disables all morphisms for straight-eval audit.

use crate::aarch64::{aarch64_supported, MappedAarch64};
use crate::arena::{Arena, Node, LEAF_ID};
use crate::x86::{x86_supported, MappedX86};
use rustc_hash::FxHashMap;
use std::rc::Rc;

pub const MAX_ARITY: u32 = 8;

#[derive(Clone)]
pub(crate) enum NativeCode {
    X86(Rc<MappedX86>),
    Aarch64(Rc<MappedAarch64>),
}

impl NativeCode {
    #[inline]
    fn call_tree(
        &self,
        arena: &mut Arena,
        tconsts: &[u64],
        args: &[u64],
        mem: &mut [u64],
        use_memo: bool,
    ) -> Result<(u64, u32), String> {
        match self {
            NativeCode::X86(m) => m.call_tree(arena, tconsts, args, mem, use_memo),
            NativeCode::Aarch64(m) => m.call_tree(arena, tconsts, args, mem, use_memo),
        }
    }

    #[inline]
    fn call_word(&self, args: &[u64], mem: &mut [u64]) -> Result<u64, String> {
        match self {
            NativeCode::X86(m) => m.call_word(args, mem),
            NativeCode::Aarch64(m) => m.call_word(args, mem),
        }
    }
}

#[derive(Clone)]
pub(crate) struct NativeMorphism {
    pub(crate) code: NativeCode,
    pub(crate) tconsts: Rc<Vec<u64>>,
    pub(crate) use_memo: bool,
}

#[derive(Clone)]
pub(crate) struct MorphismEntry {
    pub(crate) arity: u8,
    pub(crate) is_tree: bool,
    pub(crate) mem_words: u32,
    pub(crate) native: NativeMorphism,
}

#[derive(Default)]
pub(crate) struct Morphisms {
    map: FxHashMap<u32, MorphismEntry>,
    mem_pool: Vec<Vec<u64>>,
    pub(crate) hits: u64,
    pub(crate) fallbacks: u64,
    pub(crate) disabled: bool,
}

/// Default scratch/linear-memory words for tree-ABI native morphisms (32 MB virtual, demand-paged).
pub(crate) const DEFAULT_TREE_MEM_WORDS: u32 = 4 * 1024 * 1024;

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

    pub(crate) fn disable(&mut self) {
        self.disabled = true;
        self.map.clear();
    }

    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        self.map.retain(|&spec, e| {
            live(spec) && e.native.tconsts.iter().all(|&h| live(h as u32))
        });
    }

    pub(crate) fn for_each_root(&self, mut f: impl FnMut(u32)) {
        for (&spec, e) in &self.map {
            f(spec);
            for &tc in e.native.tconsts.iter() {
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
                    .native
                    .tconsts
                    .iter()
                    .map(|&h| map(h as u32).map(u64::from))
                    .collect();
                if let Some(tcs) = new_tcs {
                    e.native.tconsts = Rc::new(tcs);
                    self.map.insert(new_spec, e);
                }
            }
        }
    }
}

impl Arena {
    fn validate_morphism_registration(
        &self,
        spec: u32,
        tconsts: &[u64],
        arity: u32,
        is_tree: bool,
    ) -> bool {
        if self.morphisms.disabled
            || spec == 0
            || spec >= self.node_count()
            || !(1..=MAX_ARITY).contains(&arity)
        {
            return false;
        }
        if !is_tree && arity > 4 {
            return false;
        }
        let n = self.node_count() as u64;
        !tconsts.iter().any(|&h| h == 0 || h >= n)
    }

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
        if !x86_supported() || !self.validate_morphism_registration(spec, tconsts, arity, is_tree) {
            return false;
        }
        let Ok(mapped) = MappedX86::new(code) else {
            return false;
        };
        let e = MorphismEntry {
            arity: arity as u8,
            is_tree,
            mem_words,
            native: NativeMorphism {
                code: NativeCode::X86(Rc::new(mapped)),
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
        self.register_x86_morphism_bytes(
            spec,
            &code,
            &tconsts,
            arity,
            true,
            DEFAULT_TREE_MEM_WORDS,
            use_memo,
        )
    }

    pub(crate) fn register_aarch64_morphism_bytes(
        &mut self,
        spec: u32,
        code: &[u8],
        tconsts: &[u64],
        arity: u32,
        is_tree: bool,
        mem_words: u32,
        use_memo: bool,
    ) -> bool {
        if !aarch64_supported()
            || !self.validate_morphism_registration(spec, tconsts, arity, is_tree)
        {
            return false;
        }
        let Ok(mapped) = MappedAarch64::new(code) else {
            return false;
        };
        let e = MorphismEntry {
            arity: arity as u8,
            is_tree,
            mem_words,
            native: NativeMorphism {
                code: NativeCode::Aarch64(Rc::new(mapped)),
                tconsts: Rc::new(tconsts.to_vec()),
                use_memo,
            },
        };
        self.morphisms.map.insert(spec, e);
        true
    }

    pub(crate) fn register_aarch64_morphism_disp(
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
        self.register_aarch64_morphism_bytes(spec, &code, &tconsts, arity, true, 0, use_memo)
    }

    pub(crate) fn clear_morphisms(&mut self) {
        self.morphisms.clear();
    }

    pub(crate) fn disable_morphisms(&mut self) {
        self.morphisms.disable();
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

    /// `apply(f, x)` when `f` is a registered native morphism: partial application (`Susp`),
    /// saturated native execution (with apply-memo caching), or `None` (not registered / fallback).
    #[inline]
    pub(crate) fn morphism_head(&mut self, f: u32, x: u32) -> Option<u32> {
        if self.morphisms.disabled || self.morphisms.is_empty() {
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

    /// `apply(op, x)` when `op` is a suspension of a registered native morphism.
    pub(crate) fn morphism_susp(&mut self, op: u32, x: u32) -> Option<u32> {
        if self.morphisms.disabled || self.morphisms.is_empty() {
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
        let need = e.mem_words as usize;
        let mut mem = if need == 0 {
            Vec::new()
        } else if e.mem_words == DEFAULT_TREE_MEM_WORDS {
            self.morphisms
                .mem_pool
                .pop()
                .unwrap_or_else(|| vec![0u64; need])
        } else {
            vec![0u64; need]
        };
        let res = if e.is_tree {
            let nm = e.native.clone();
            match nm
                .code
                .call_tree(self, &nm.tconsts, &words[..args.len()], &mut mem, nm.use_memo)
            {
                Ok((0, h)) => Some(h),
                Ok(_) | Err(_) => None,
            }
        } else {
            match e.native.code.call_word(&words[..args.len()], &mut mem) {
                Ok(v) => Some(self.encode_u64_word(v, 6)),
                Err(_) => None,
            }
        };
        if e.mem_words == DEFAULT_TREE_MEM_WORDS && self.morphisms.mem_pool.len() < 8 {
            let clear_len = (mem[0] as usize).saturating_add(2).max(256).min(mem.len());
            mem[..clear_len].fill(0);
            self.morphisms.mem_pool.push(mem);
        }
        if res.is_some() {
            self.morphisms.hits += 1;
        } else {
            self.morphisms.fallbacks += 1;
        }
        res
    }
}
