//! The graded interpreter: Wasm-0/1 exactly as lib/wasm/eval.disp runs it, with its cost.
//!
//! - One operand stack for the whole run; a branch never unwinds it.
//! - Before each instruction: no fuel left ⇒ `Fuel`; otherwise one fuel is spent and one op
//!   counted (entering `Block`/`Loop`/`If` is one op; a `Br` back to a `Loop` re-enters it free).
//! - `Br d` leaves `d + 1` labels; past every open label it returns the top of the stack, like
//!   `Ret` and like falling off the body (`Underflow` when the stack is empty).
//! - Every in-bounds `Load`/`Store` at word `idx` touches cache line `idx >> 3` in a 16-slot
//!   direct-mapped cache (`slot = line & 15`); a line not already in its slot is a miss.
//! - Tree ops force a suspended operand to WHNF; a word used as a tree is its U64 tree, and a
//!   tree used as a word must be a U64 tree (anything else is `Trap`, as is a stuck force).
//!
//! One machine, two value types: `u64` for word programs (no arena, the same code as before
//! the tree ops) and `WVal` for programs that need the session's arena.

use super::{initial_memory_with, GResult, WFunc, WInstr, WModule, WResult, WStatus, WVal};
use crate::arena::{Arena, Node, LEAF_ID};

/// Lines in the simulated cache.
pub const CACHE_LINES: usize = 16;
/// log2 of the words per cache line (8 words = 64 bytes).
pub const LINE_SHIFT: u32 = 3;
/// Maximum nested `Call` frames before trapping (shared with the JIT and `.wasm` emitter).
pub const MAX_CALL_DEPTH: u32 = 512;
/// Reduction budget for forcing one suspended tree-op operand.
const FORCE_BUDGET: i64 = 1 << 32;

type Step<T> = Result<T, WStatus>;

/// A value slot of the machine.
pub(crate) trait Val: Copy {
    fn word(w: u64) -> Self;
    fn tree(h: u32) -> Self;
    fn default_for(is_tree: bool) -> Self;
    fn as_word(self, a: &mut Option<&mut Arena>) -> Step<u64>;
    fn as_tree(self, a: &mut Option<&mut Arena>) -> Step<u32>;
}

impl Val for u64 {
    #[inline]
    fn word(w: u64) -> Self {
        w
    }
    fn tree(_: u32) -> Self {
        unreachable!("a word program has no tree ops")
    }
    #[inline]
    fn default_for(_is_tree: bool) -> Self {
        0
    }
    #[inline]
    fn as_word(self, _: &mut Option<&mut Arena>) -> Step<u64> {
        Ok(self)
    }
    fn as_tree(self, _: &mut Option<&mut Arena>) -> Step<u32> {
        Err(WStatus::Trap)
    }
}

impl Val for WVal {
    #[inline]
    fn word(w: u64) -> Self {
        WVal::U64(w)
    }
    #[inline]
    fn tree(h: u32) -> Self {
        WVal::Tree(h)
    }
    #[inline]
    fn default_for(is_tree: bool) -> Self {
        if is_tree { WVal::Tree(LEAF_ID) } else { WVal::U64(0) }
    }
    #[inline]
    fn as_word(self, a: &mut Option<&mut Arena>) -> Step<u64> {
        match self {
            WVal::U64(w) => Ok(w),
            WVal::Tree(h) => a.as_deref_mut().and_then(|a| a.decode_u64(h)).ok_or(WStatus::Trap),
        }
    }
    #[inline]
    fn as_tree(self, a: &mut Option<&mut Arena>) -> Step<u32> {
        match self {
            WVal::Tree(h) => Ok(h),
            WVal::U64(w) => Ok(a.as_deref_mut().ok_or(WStatus::Trap)?.encode_u64(w)),
        }
    }
}

enum Flow<V> {
    Next,
    Br(u64),
    Ret(V),
}

struct Machine<'a, V> {
    fns: &'a [WFunc],
    mem_words: u32,
    depth: u32,
    arena: Option<&'a mut Arena>,
    locals: Vec<V>,
    stack: Vec<V>,
    mem: Vec<V>,
    fuel: u64,
    ops: u64,
    misses: u64,
    cache: [Option<u64>; CACHE_LINES],
}

impl<V: Val> Machine<'_, V> {
    #[inline]
    fn pop(&mut self) -> Step<V> {
        self.stack.pop().ok_or(WStatus::Underflow)
    }

    #[inline]
    fn pop_word(&mut self) -> Step<u64> {
        let v = self.pop()?;
        v.as_word(&mut self.arena)
    }

    #[inline]
    fn pop_tree(&mut self) -> Step<u32> {
        let v = self.pop()?;
        v.as_tree(&mut self.arena)
    }

    fn arena(&mut self) -> Step<&mut Arena> {
        self.arena.as_deref_mut().ok_or(WStatus::Trap)
    }

    /// The WHNF node of `h` (forcing a suspension).
    fn whnf_node(&mut self, h: u32) -> Step<Node> {
        let a = self.arena()?;
        let mut budget = FORCE_BUDGET;
        let w = a.whnf(h, &mut budget).map_err(|_| WStatus::Trap)?;
        Ok(a.node(w))
    }

    #[inline]
    fn local(&mut self, i: u64) -> Step<&mut V> {
        usize::try_from(i).ok().and_then(|i| self.locals.get_mut(i)).ok_or(WStatus::BadLocal)
    }

    /// The word index `addr + off` touches, after the bounds check and the cache grade.
    #[inline]
    fn access(&mut self, addr: u64, off: u64) -> Step<usize> {
        let idx = addr.checked_add(off).filter(|&i| i < self.mem_words as u64).ok_or(WStatus::Oob)?;
        let line = idx >> LINE_SHIFT;
        let slot = (line as usize) & (CACHE_LINES - 1);
        if self.cache[slot] != Some(line) {
            self.misses += 1;
            self.cache[slot] = Some(line);
        }
        Ok(idx as usize)
    }

    /// A labelled body (`Block`, `If`): a branch to it lands after it.
    fn labelled(&mut self, body: &[WInstr]) -> Step<Flow<V>> {
        Ok(match self.exec(body)? {
            Flow::Next | Flow::Br(0) => Flow::Next,
            Flow::Br(d) => Flow::Br(d - 1),
            r @ Flow::Ret(_) => r,
        })
    }

    fn exec(&mut self, body: &[WInstr]) -> Step<Flow<V>> {
        for ins in body {
            if self.fuel == 0 {
                return Err(WStatus::Fuel);
            }
            self.fuel -= 1;
            self.ops += 1;
            match ins {
                WInstr::Const(v) => self.stack.push(V::word(*v)),
                WInstr::LGet(i) => {
                    let v = *self.local(*i)?;
                    self.stack.push(v);
                }
                WInstr::LSet(i) => {
                    let v = self.pop()?;
                    *self.local(*i)? = v;
                }
                WInstr::LTee(i) => {
                    let v = *self.stack.last().ok_or(WStatus::Underflow)?;
                    *self.local(*i)? = v;
                }
                WInstr::Drop => {
                    self.pop()?;
                }
                WInstr::Bin(op) => {
                    let b = self.pop_word()?;
                    let a = self.pop_word()?;
                    self.stack.push(V::word(op.eval(a, b).ok_or(WStatus::DivZero)?));
                }
                WInstr::Load(off) => {
                    let addr = self.pop_word()?;
                    let i = self.access(addr, *off)?;
                    self.stack.push(self.mem[i]);
                }
                WInstr::Store(off) => {
                    let v = self.pop()?;
                    let addr = self.pop_word()?;
                    let i = self.access(addr, *off)?;
                    self.mem[i] = v;
                }
                WInstr::Block(b) => match self.labelled(b)? {
                    Flow::Next => {}
                    r => return Ok(r),
                },
                WInstr::Loop(b) => loop {
                    match self.exec(b)? {
                        Flow::Next => break,
                        Flow::Br(0) => continue,
                        Flow::Br(d) => return Ok(Flow::Br(d - 1)),
                        r @ Flow::Ret(_) => return Ok(r),
                    }
                },
                WInstr::If(t, e) => {
                    let c = self.pop_word()?;
                    match self.labelled(if c != 0 { t } else { e })? {
                        Flow::Next => {}
                        r => return Ok(r),
                    }
                }
                WInstr::Br(d) => return Ok(Flow::Br(*d)),
                WInstr::BrIf(d) => {
                    if self.pop_word()? != 0 {
                        return Ok(Flow::Br(*d));
                    }
                }
                WInstr::Ret => return Ok(Flow::Ret(self.pop()?)),
                WInstr::Trap => return Err(WStatus::Trap),
                WInstr::Call(idx) => {
                    let callee = usize::try_from(*idx).ok().and_then(|i| self.fns.get(i)).ok_or(WStatus::Trap)?;
                    if self.depth + 1 >= MAX_CALL_DEPTH {
                        return Err(WStatus::Trap);
                    }
                    let arity = callee.arity as usize;
                    if self.stack.len() < arity {
                        return Err(WStatus::Underflow);
                    }
                    let pad = V::default_for(callee.is_tree);
                    let mut callee_locals = vec![pad; callee.local_count() as usize];
                    let start = self.stack.len() - arity;
                    callee_locals[..arity].copy_from_slice(&self.stack[start..]);
                    self.stack.truncate(start);
                    let saved_locals = std::mem::replace(&mut self.locals, callee_locals);
                    let saved_stack = std::mem::replace(&mut self.stack, Vec::with_capacity(16));
                    self.depth += 1;
                    let res = match self.exec(&callee.body) {
                        Ok(Flow::Next) | Ok(Flow::Br(_)) => self.stack.pop().ok_or(WStatus::Underflow),
                        Ok(Flow::Ret(v)) => Ok(v),
                        Err(s) => Err(s),
                    };
                    self.depth -= 1;
                    self.locals = saved_locals;
                    self.stack = saved_stack;
                    let v = res?;
                    self.stack.push(v);
                }
                WInstr::TLeaf => {
                    self.arena()?;
                    self.stack.push(V::tree(LEAF_ID));
                }
                WInstr::TConst(h) => {
                    self.arena()?;
                    self.stack.push(V::tree(*h));
                }
                WInstr::TTag => {
                    let h = self.pop_tree()?;
                    let tag = match self.whnf_node(h)? {
                        Node::Leaf => 0,
                        Node::Stem(_) => 1,
                        _ => 2,
                    };
                    self.stack.push(V::word(tag));
                }
                WInstr::TChild0 | WInstr::TChild1 => {
                    let h = self.pop_tree()?;
                    let c = match (self.whnf_node(h)?, ins) {
                        (Node::Stem(c), WInstr::TChild0) | (Node::Fork(c, _), WInstr::TChild0) => c,
                        (Node::Fork(_, c), WInstr::TChild1) => c,
                        _ => LEAF_ID,
                    };
                    self.stack.push(V::tree(c));
                }
                WInstr::TMkStem => {
                    let c = self.pop_tree()?;
                    let h = self.arena()?.stem(c);
                    self.stack.push(V::tree(h));
                }
                WInstr::TMkFork => {
                    let r = self.pop_tree()?;
                    let l = self.pop_tree()?;
                    let h = self.arena()?.fork(l, r);
                    self.stack.push(V::tree(h));
                }
                WInstr::TEq => {
                    let b = self.pop_tree()?;
                    let a = self.pop_tree()?;
                    let mut budget = FORCE_BUDGET;
                    let eq = a == b || self.arena()?.equal(a, b, &mut budget).map_err(|_| WStatus::Trap)?;
                    self.stack.push(V::word(eq as u64));
                }
                WInstr::TApply => {
                    let x = self.pop_tree()?;
                    let f = self.pop_tree()?;
                    let mut budget = FORCE_BUDGET;
                    let h = self.arena()?.reduce(f, x, &mut budget).map_err(|_| WStatus::Trap)?;
                    self.stack.push(V::tree(h));
                }
            }
        }
        Ok(Flow::Next)
    }
}

/// Run `fns[entry]` from `locals` (arguments then declared locals) over `mem` with `fuel` to
/// spend; `err` is the result a non-`Done` run reports.
fn run<V: Val>(fns: &[WFunc], entry: usize, arena: Option<&mut Arena>, locals: Vec<V>, mem: Vec<V>, fuel: u64, err: V) -> GResult<V> {
    let f = &fns[entry];
    let mut m = Machine {
        fns,
        mem_words: f.mem_words,
        depth: 0,
        arena,
        locals,
        stack: Vec::with_capacity(16),
        mem,
        fuel,
        ops: 0,
        misses: 0,
        cache: [None; CACHE_LINES],
    };
    let out = match m.exec(&f.body) {
        Ok(Flow::Next) | Ok(Flow::Br(_)) => m.stack.pop().ok_or(WStatus::Underflow),
        Ok(Flow::Ret(v)) => Ok(v),
        Err(s) => Err(s),
    };
    let (status, value) = match out {
        Ok(v) => (WStatus::Done, v),
        Err(s) => (s, err),
    };
    GResult { status, value, mem: m.mem, ops: m.ops, misses: m.misses }
}

/// Locals for `args` (missing ones are `pad`, extra ones ignored) then the declared ones.
fn locals_for<V: Copy>(f: &WFunc, args: &[V], pad: V) -> Vec<V> {
    let mut locals = vec![pad; f.local_count() as usize];
    let n = args.len().min(f.arity as usize);
    locals[..n].copy_from_slice(&args[..n]);
    locals
}

/// Run word module `m` on `args` over `mem_init` with `fuel` instructions to spend.
pub fn run_module_graded(m: &WModule, args: &[u64], mem_init: &[u64], fuel: u64) -> WResult {
    let f = m.entry_fn();
    run(&m.fns, m.entry as usize, None, locals_for(f, args, 0), initial_memory_with(f, mem_init, 0), fuel, 0)
}

/// Run word program `f` on `args` (missing ones are 0, extra ones ignored) over memory
/// `mem_init` (cut or zero-padded to `f.mem_words`) with `fuel` instructions to spend. Its tree
/// ops, if any, have no arena here and trap: run those through [`run_in_arena`].
pub fn run_graded(f: &WFunc, args: &[u64], mem_init: &[u64], fuel: u64) -> WResult {
    run(std::slice::from_ref(f), 0, None, locals_for(f, args, 0), initial_memory_with(f, mem_init, 0), fuel, 0)
}

/// The leaf for a `WTFunc`, the word 0 for a `WFunc`: missing arguments, extra locals, unset
/// memory and a failed run's result.
pub fn default_val(f: &WFunc) -> WVal {
    if f.is_tree {
        WVal::Tree(LEAF_ID)
    } else {
        WVal::U64(0)
    }
}

/// Run any module over the session's arena.
pub(crate) fn run_module_in_arena(arena: &mut Arena, m: &WModule, args: &[WVal], mem_init: &[WVal], fuel: u64) -> GResult<WVal> {
    let f = m.entry_fn();
    let d = default_val(f);
    run(&m.fns, m.entry as usize, Some(arena), locals_for(f, args, d), initial_memory_with(f, mem_init, d), fuel, d)
}

/// Run any program over the session's arena: `args` and `mem_init` as `WVal`s, padded with
/// [`default_val`]. Declared locals start as that default too.
pub(crate) fn run_in_arena(arena: &mut Arena, f: &WFunc, args: &[WVal], mem_init: &[WVal], fuel: u64) -> GResult<WVal> {
    let d = default_val(f);
    run(std::slice::from_ref(f), 0, Some(arena), locals_for(f, args, d), initial_memory_with(f, mem_init, d), fuel, d)
}
