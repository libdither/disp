//! Verified morphisms: a side table from a definition's handle (`spec`) to a Wasm-0/1 program
//! that computes the same function, so the eager reducer answers `spec a₁ … aₙ` natively.
//!
//! Reflection never sees the table: `spec`'s own node is untouched, so `triage`, `tree_eq`,
//! `classify` and `dumpTernary` read the same tree as before registration. A partial
//! application `spec a₁ … aₖ` (k < n) is the suspension `Susp(…Susp(spec, a₁)…, aₖ)`; anything
//! that inspects it forces it through `spec`'s ordinary reduction. The saturating argument
//! runs the program; a non-`Done` run (a trap, an overflow, an argument outside a `WFunc`'s
//! U64 encoding) is answered by reducing `spec` as if nothing were registered.
//!
//! Registration trusts the caller (the flywheel registers only what it has proved).

use super::grade::run_module_in_arena;
use super::jit::{self, CallMemo, FnInfo, TreeCtx};
use super::{initial_memory_with, WFunc, WModule, WStatus, WVal};
use crate::arena::{Arena, Node, LEAF_ID};
use rustc_hash::FxHashMap;
use std::rc::Rc;

/// Largest arity a morphism may have.
pub const MAX_ARITY: u32 = 8;
/// Fuel for a morphism whose program the JIT declined (it then runs graded).
const GRADED_FUEL: u64 = 1 << 26;

/// How a morphism's program runs.
#[derive(Clone)]
pub(crate) enum Run {
    Jit(FnInfo),
    /// The JIT declined it (non-static heights or slot types): the graded interpreter.
    Graded(Rc<WModule>),
}

#[derive(Clone)]
pub(crate) struct MorphismEntry {
    pub(crate) prog: u32,
    pub(crate) arity: u8,
    pub(crate) is_tree: bool,
    pub(crate) mem_words: u32,
    /// Pure recursive tree-walking module (`mem_words == 0 && has_calls`): memoize recursive `Call`s per invocation.
    pub(crate) memoize_calls: bool,
    pub(crate) run: Run,
}

#[derive(Default)]
pub(crate) struct Morphisms {
    map: FxHashMap<u32, MorphismEntry>,
    /// Saturated applications answered natively.
    pub(crate) hits: u64,
    /// Saturated applications whose run did not finish, so `spec` was reduced instead.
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

    pub(crate) fn entries(&self) -> Vec<(u32, u32, u8)> {
        let mut out: Vec<(u32, u32, u8)> = self.map.iter().map(|(&spec, e)| (spec, e.prog, e.arity)).collect();
        out.sort_unstable_by_key(|&(spec, _, _)| spec);
        out
    }

    /// Drop entries whose definition or program was freed.
    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        self.map.retain(|&spec, e| live(spec) && live(e.prog));
    }
}

impl Arena {
    /// Register `prog` (a `WFunc`, `WTFunc`, `WModule`, or `WTModule` of `arity` 1..=8) as
    /// `spec`'s morphism. `false` when it is not one or when Cranelift declines to compile it
    /// (refusing to silently install a slow graded-interpreter fallback).
    pub(crate) fn register_wasm_morphism(&mut self, spec: u32, prog: u32, arity: u32) -> bool {
        if spec == 0 || spec >= self.node_count() || !(1..=MAX_ARITY).contains(&arity) {
            return false;
        }
        let Some(m) = self.wasm_module(prog) else { return false };
        let f = m.entry_fn();
        if f.arity != arity {
            return false;
        }
        let Ok((_, id)) = self.wasm_compiled(prog) else {
            return false;
        };
        let run = Run::Jit(self.jit_info(id));
        let memoize_calls = m.is_tree && f.mem_words == 0 && m.has_calls();
        let e = MorphismEntry { prog, arity: arity as u8, is_tree: m.is_tree, mem_words: f.mem_words, memoize_calls, run };
        self.morphisms.map.insert(spec, e);
        true
    }

    pub(crate) fn clear_wasm_morphisms(&mut self) {
        self.morphisms.clear();
    }

    /// `apply(f, x)` when `f` is a registered definition: its partial application, its native
    /// answer (consults/populates the apply memo table), or `None` (not one, or the run fell back).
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

    /// `apply(op, x)` when `op` is a suspension: a registered definition's partial application
    /// takes one more argument, and the saturating one runs the program (with apply-memo caching).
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

    /// Run `e` on `args`; `None` when it did not finish (or an argument is no U64 word).
    fn morphism_call(&mut self, e: &MorphismEntry, args: &[u32]) -> Option<u32> {
        let r = self.morphism_run(e, args);
        if r.is_some() {
            self.morphisms.hits += 1;
        } else {
            self.morphisms.fallbacks += 1;
        }
        r
    }

    fn morphism_run(&mut self, e: &MorphismEntry, args: &[u32]) -> Option<u32> {
        match &e.run {
            Run::Jit(info) => {
                let mut words = [0u64; MAX_ARITY as usize];
                for (w, &h) in words.iter_mut().zip(args) {
                    *w = if e.is_tree { h as u64 } else { self.decode_u64(h)? };
                }
                let mut mem = vec![info.default_word(); e.mem_words as usize];
                let (s, v) = if e.memoize_calls {
                    self.jit_call_memo(*info, &words[..args.len()], &mut mem)
                } else {
                    self.jit_call(*info, &words[..args.len()], &mut mem)
                };
                if s != WStatus::Done {
                    return None;
                }
                Some(if e.is_tree { v as u32 } else { self.encode_u64(v) })
            }
            Run::Graded(m) => {
                let m = m.clone();
                let vals: Vec<WVal> = if e.is_tree {
                    args.iter().map(|&h| WVal::Tree(h)).collect()
                } else {
                    args.iter().map(|&h| self.decode_u64(h).map(WVal::U64)).collect::<Option<_>>()?
                };
                let r = run_module_in_arena(self, &m, &vals, &[], GRADED_FUEL);
                if r.status != WStatus::Done {
                    return None;
                }
                Some(self.val_tree(r.value))
            }
        }
    }

    /// Run compiled code over this arena (its tree ops read and build nodes here).
    pub(crate) fn jit_call(&mut self, info: FnInfo, args: &[u64], mem: &mut [u64]) -> (WStatus, u64) {
        let ap: *mut Arena = self;
        // SAFETY: the code reaches the arena only through `ctx` while it runs, and this frame
        // does not touch `self` until it returns; every handle in `args`/`mem` is live here.
        unsafe {
            let mut ctx = TreeCtx::new(ap);
            jit::call(info, args, mem, &mut ctx)
        }
    }

    /// Run compiled code over this arena with a per-call recursive `Call` memo map.
    pub(crate) fn jit_call_memo(&mut self, info: FnInfo, args: &[u64], mem: &mut [u64]) -> (WStatus, u64) {
        let ap: *mut Arena = self;
        let mut call_memo: CallMemo = FxHashMap::default();
        // SAFETY: `call_memo` lives on this stack frame for the entire duration of `jit::call`.
        unsafe {
            let mut ctx = TreeCtx::new_with_memo(ap, &mut call_memo);
            jit::call(info, args, mem, &mut ctx)
        }
    }

    /// `f`'s memory image for tree handles (`WTFunc`) or words, padded with its default.
    pub(crate) fn initial_words(f: &WFunc, init: &[u64]) -> Vec<u64> {
        initial_memory_with(f, init, if f.is_tree { LEAF_ID as u64 } else { 0 })
    }
}
