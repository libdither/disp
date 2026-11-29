//! The reference IR evaluator: runs `IrFunc`s over the arena. It is the oracle Phase 2's
//! native code is checked against, and the `JitMode::Ir` tier.
//!
//! Calls between lifted functions push frames on a heap `Vec`, never the native stack, so
//! deep recursion costs memory, not stack. Dynamic calls on handles without code go to the
//! interpreter (`apply_nested`). Budget: one unit per block entered (loop iterations
//! included). A `TailSelfLoop` back to identical parameters is a certain loop (`Halt::Loop`),
//! caught with the interpreter's power-of-two checkpoint (Brent).

use super::{Compiled, IrFunc, IrOp, IrTerm, JitMode, MAX_NEST};
use crate::arena::{Arena, Halt, Node, LEAF_ID, R};
use std::rc::Rc;

struct Frame {
    func: Rc<IrFunc>,
    owner: u32,
    regs: Vec<u32>,
    block: u32,
    pc: usize,
    /// Memo keys this frame's result answers: its own call, then its tail calls'.
    memo_keys: Vec<(u32, u32)>,
    iter: u64,
    checkpoint: Vec<u32>,
}

impl Frame {
    fn new(func: Rc<IrFunc>, owner: u32, args: &[u32], memo_key: Option<(u32, u32)>) -> Frame {
        let mut f = Frame {
            regs: vec![0; func.num_regs as usize],
            block: func.entry.0,
            func,
            owner,
            pc: 0,
            memo_keys: memo_key.into_iter().collect(),
            iter: 0,
            checkpoint: Vec::new(),
        };
        f.regs[..args.len()].copy_from_slice(args);
        f
    }

    /// Become `func(args)` in place (a tail call).
    fn replace(&mut self, func: Rc<IrFunc>, owner: u32, args: &[u32], memo_key: Option<(u32, u32)>) {
        self.regs.clear();
        self.regs.resize(func.num_regs as usize, 0);
        self.regs[..args.len()].copy_from_slice(args);
        self.block = func.entry.0;
        self.func = func;
        self.owner = owner;
        self.pc = 0;
        self.memo_keys.extend(memo_key);
        self.iter = 0;
        self.checkpoint.clear();
    }
}

/// Where a call lands.
enum Target {
    Code(Rc<IrFunc>, u32, Option<(u32, u32)>),
    Value(u32),
}

impl Arena {
    /// The interpreter's hook (`jit_hook`): run `f`'s lifted entry on `x`, lifting `f`
    /// first when its tier-0 heat says so. `None` = no code (the interpreter carries on).
    pub(crate) fn jit_enter(&mut self, f: u32, x: u32, budget: &mut i64) -> Option<R> {
        if self.profile.is_some() || self.jit.depth >= MAX_NEST {
            return None;
        }
        if self.jit.mode == JitMode::Native {
            if !self.native_ok() || !self.native_tier_up(f) {
                return None;
            }
            let entry = self.jit.native_entry(f)?;
            return Some(crate::jit::run_entry(self, f, entry, x, budget));
        }
        let c = match self.jit.code.get(&f) {
            Some(c) => c.clone(),
            None if self.tier_up_due(f) => self.jit_compile(f)?,
            None => return None,
        };
        self.jit.stats.entries += 1;
        self.jit.depth += 1;
        let r = self.eval_ir(c.entry.clone(), f, &[x], budget);
        self.jit.depth -= 1;
        if let Ok(v) = r {
            if c.entry.use_memo && !self.memo.records_costs() {
                self.memo.insert(f, x, v, 0, 0, 0);
            }
        }
        Some(r)
    }

    pub(crate) fn tier_up_due(&self, f: u32) -> bool {
        let t = self.jit.tier_up_calls;
        t > 0 && !self.jit.tried.contains(&f) && self.heat.is_some() && self.heat_calls(f) >= t
    }

    /// `f args…` curried through the interpreter.
    pub(crate) fn apply_chain(&mut self, f: u32, args: &[u32], budget: &mut i64) -> R {
        let mut v = f;
        for &a in args {
            v = self.apply_nested(v, a, budget)?;
        }
        Ok(v)
    }

    /// The compiled function of `c` for exactly `args`, with its memo probe.
    fn enter(&mut self, c: Rc<Compiled>, args: &[u32], budget: &mut i64) -> Result<Target, Halt> {
        let Some(func) = c.with_arity(args.len()).cloned() else {
            return self.apply_chain(c.handle, args, budget).map(Target::Value);
        };
        let mut key = None;
        if args.len() == 1 && func.use_memo {
            if let Some(r) = self.memo_lookup(c.handle, args[0]) {
                self.jit.stats.memo_hits += 1;
                return Ok(Target::Value(r));
            }
            key = Some((c.handle, args[0]));
        }
        Ok(Target::Code(func, c.handle, key))
    }

    fn resolve_direct(&mut self, target: u32, args: &[u32], budget: &mut i64) -> Result<Target, Halt> {
        self.jit.stats.direct_calls += 1;
        match self.jit.code.get(&target).cloned() {
            Some(c) => self.enter(c, args, budget),
            None => self.apply_chain(target, args, budget).map(Target::Value),
        }
    }

    fn resolve_dynamic(&mut self, f: u32, x: u32, budget: &mut i64) -> Result<Target, Halt> {
        self.jit.stats.dynamic_calls += 1;
        match self.jit.code.get(&f).cloned() {
            Some(c) => {
                self.jit.stats.dynamic_compiled += 1;
                self.enter(c, &[x], budget)
            }
            None => self.apply_nested(f, x, budget).map(Target::Value),
        }
    }

    /// The S rule's tail (`IrOp::SApply`), exactly as interp.rs's `SAfterCx` frame.
    pub(crate) fn s_apply(&mut self, cx: u32, b: u32, x: u32, budget: &mut i64) -> R {
        if let Some(w) = self.k_value(cx) {
            return Ok(w);
        }
        if let Some(u) = self.k_value(b) {
            return self.apply_nested(cx, u, budget);
        }
        let bx = self.apply_nested(b, x, budget)?;
        self.apply_nested(cx, bx, budget)
    }

    fn whnf_children(&mut self, h: u32, budget: &mut i64) -> Result<(u32, u32), Halt> {
        let w = self.whnf(h, budget)?;
        Ok(match self.node(w) {
            Node::Stem(c) => (c, LEAF_ID),
            Node::Fork(l, r) => (l, r),
            _ => (LEAF_ID, LEAF_ID),
        })
    }

    /// Run `func` (lifted for handle `owner`) on `args`.
    pub(crate) fn eval_ir(&mut self, func: Rc<IrFunc>, owner: u32, args: &[u32], budget: &mut i64) -> R {
        let mut frames = vec![Frame::new(func, owner, args, None)];
        'frames: loop {
            let top = frames.len() - 1;
            let func = frames[top].func.clone();
            let block = &func.blocks[frames[top].block as usize];
            if frames[top].pc == 0 && func.charges(frames[top].block as usize) {
                if *budget <= 0 {
                    return Err(Halt::Budget);
                }
                *budget -= 1;
                self.jit.stats.blocks_run += 1;
            }
            while frames[top].pc < block.stmts.len() {
                let st = &block.stmts[frames[top].pc];
                let reg = |r: &super::VReg| frames[top].regs[r.0 as usize];
                let v = match &st.op {
                    IrOp::Const(h) => *h,
                    IrOp::Tag(v) => {
                        let w = self.whnf(reg(v), budget)?;
                        match self.node(w) {
                            Node::Leaf => 0,
                            Node::Stem(_) => 1,
                            _ => 2,
                        }
                    }
                    IrOp::Child0(v) => self.whnf_children(reg(v), budget)?.0,
                    IrOp::Child1(v) => self.whnf_children(reg(v), budget)?.1,
                    IrOp::Whnf(v) => self.whnf(reg(v), budget)?,
                    IrOp::MkStem(c) => self.stem(reg(c)),
                    IrOp::MkFork(l, r) => {
                        let (l, r) = (reg(l), reg(r));
                        self.fork(l, r)
                    }
                    IrOp::Eq(a, b) => {
                        let (a, b) = (reg(a), reg(b));
                        if self.equal(a, b, budget)? {
                            self.tt
                        } else {
                            self.ff
                        }
                    }
                    IrOp::SApply { cx, b, x } => {
                        let (cx, b, x) = (reg(cx), reg(b), reg(x));
                        self.s_apply(cx, b, x, budget)?
                    }
                    IrOp::CallDynamic { func: f, arg, .. } => {
                        let (f, x) = (reg(f), reg(arg));
                        match self.resolve_dynamic(f, x, budget)? {
                            Target::Value(v) => v,
                            Target::Code(callee, o, key) => {
                                frames.push(Frame::new(callee, o, &[x], key));
                                continue 'frames;
                            }
                        }
                    }
                    IrOp::CallDirect { target, args } => {
                        let vals: Vec<u32> = args.iter().map(reg).collect();
                        match self.resolve_direct(*target, &vals, budget)? {
                            Target::Value(v) => v,
                            Target::Code(callee, o, key) => {
                                frames.push(Frame::new(callee, o, &vals, key));
                                continue 'frames;
                            }
                        }
                    }
                };
                let fr = &mut frames[top];
                fr.regs[st.dst.0 as usize] = v;
                fr.pc += 1;
            }
            let reg = |r: &super::VReg| frames[top].regs[r.0 as usize];
            let result = match &block.term {
                IrTerm::Return(v) => reg(v),
                IrTerm::TailSelfLoop(args) => {
                    let vals: Vec<u32> = args.iter().map(reg).collect();
                    self.jit.stats.self_loops += 1;
                    let fr = &mut frames[top];
                    fr.iter += 1;
                    if fr.checkpoint == vals {
                        return Err(Halt::Loop);
                    }
                    if fr.iter.is_power_of_two() {
                        fr.checkpoint.clone_from(&vals);
                    }
                    if vals.len() == 1 && fr.func.use_memo {
                        fr.memo_keys.push((fr.owner, vals[0]));
                    }
                    fr.regs[..vals.len()].copy_from_slice(&vals);
                    fr.block = fr.func.entry.0;
                    fr.pc = 0;
                    continue 'frames;
                }
                IrTerm::TailCallDirect { target, args } => {
                    let vals: Vec<u32> = args.iter().map(reg).collect();
                    match self.resolve_direct(*target, &vals, budget)? {
                        Target::Value(v) => v,
                        Target::Code(callee, o, key) => {
                            frames[top].replace(callee, o, &vals, key);
                            continue 'frames;
                        }
                    }
                }
                IrTerm::TailCallDynamic { func: f, arg, .. } => {
                    let (f, x) = (reg(f), reg(arg));
                    match self.resolve_dynamic(f, x, budget)? {
                        Target::Value(v) => v,
                        Target::Code(callee, o, key) => {
                            frames[top].replace(callee, o, &[x], key);
                            continue 'frames;
                        }
                    }
                }
                IrTerm::SwitchTag { val, leaf, stem, fork } => {
                    let w = self.whnf(reg(val), budget)?;
                    let next = match self.node(w) {
                        Node::Leaf => leaf,
                        Node::Stem(_) => stem,
                        _ => fork,
                    };
                    (frames[top].block, frames[top].pc) = (next.0, 0);
                    continue 'frames;
                }
                IrTerm::IfK { val, on_k, on_other } => {
                    let next = if self.k_value(reg(val)).is_some() { on_k } else { on_other };
                    (frames[top].block, frames[top].pc) = (next.0, 0);
                    continue 'frames;
                }
                IrTerm::Jump { target, arg } => {
                    let v = reg(arg);
                    let p = func.blocks[target.0 as usize].param.expect("a join block has a parameter");
                    let fr = &mut frames[top];
                    fr.regs[p.0 as usize] = v;
                    (fr.block, fr.pc) = (target.0, 0);
                    continue 'frames;
                }
                IrTerm::GuardId { val, expect, on_match, on_fail } => {
                    let next = if reg(val) == *expect { on_match } else { on_fail };
                    (frames[top].block, frames[top].pc) = (next.0, 0);
                    continue 'frames;
                }
                IrTerm::GuardConst { val, expect, on_match, on_fail } => {
                    let next = if self.equal(reg(val), *expect, budget)? { on_match } else { on_fail };
                    (frames[top].block, frames[top].pc) = (next.0, 0);
                    continue 'frames;
                }
            };
            // Return `result` to the caller frame (or out).
            let done = frames.pop().expect("a frame is running");
            if !self.memo.records_costs() {
                for (f, x) in done.memo_keys {
                    self.memo.insert(f, x, result, 0, 0, 0);
                }
            }
            let Some(caller) = frames.last_mut() else { return Ok(result) };
            let dst = caller.func.blocks[caller.block as usize].stmts[caller.pc].dst;
            caller.regs[dst.0 as usize] = result;
            caller.pc += 1;
        }
    }
}
