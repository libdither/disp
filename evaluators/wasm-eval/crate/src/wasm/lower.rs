//! Lowering: resolve the operand stack to numbered slots, the form both native backends read.
//!
//! Stack heights are static whenever every way into a point agrees on the height (fallthrough
//! and each `Br` to a `Block`/`If` end; each `Br` back to a `Loop` start). Then stack position
//! `k` is slot `k`, and every runtime status the graded interpreter could reach by a stack or
//! local fault (`Underflow`, `BadLocal`) is known statically and becomes an `Exit`; a branch
//! past every label is a return. Code after an unconditional exit is dead and dropped. A function whose
//! heights disagree is refused (`Err`): the graded interpreter still runs it.
//!
//! A program that needs the arena also gets a static type (word or tree) for every slot and
//! local, which every way into a point must agree on too. Word ops take words, tree ops take
//! trees, memory cells and the result have the function's kind (trees for a `WTFunc`, words
//! for a `WFunc`). The graded interpreter converts between the two; native code does not, so
//! a program that would need a conversion is refused like one with unbalanced heights.
//!
//! The lowered tree keeps the source's labels one for one, so a `Br depth` means the same
//! label in the lowered form and in any backend that opens one label per `Block`/`If`.

use super::{AtomicRmwOp, BinOp, UnaryOp, VBinOp, VUnOp, WFunc, WInstr, WModule, WStatus};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum LInstr {
    Const { dst: u32, v: u64 },
    /// slot ← local
    Get { dst: u32, local: u32 },
    /// local ← slot
    Set { local: u32, src: u32 },
    /// `dst = a op b`
    Bin { op: BinOp, dst: u32, a: u32, b: u32 },
    /// `dst = op src`
    Un { op: UnaryOp, dst: u32, src: u32 },
    Load { dst: u32, addr: u32, off: u64 },
    Store { addr: u32, val: u32, off: u64 },
    Load8U { dst: u32, addr: u32, off: u64 },
    Store8 { addr: u32, val: u32, off: u64 },
    AtomicLoad { dst: u32, addr: u32, off: u64 },
    AtomicStore { addr: u32, val: u32, off: u64 },
    AtomicRmw { op: AtomicRmwOp, dst: u32, addr: u32, val: u32, off: u64 },
    AtomicCmpxchg { dst: u32, addr: u32, expected: u32, replacement: u32, off: u64 },
    AtomicFence,
    VLoad { reg: u8, addr: u32, off: u64 },
    VStore { reg: u8, addr: u32, off: u64 },
    VSplatF64 { reg: u8, src: u32 },
    VExtractF64 { reg: u8, lane: u8, dst: u32 },
    VReplaceF64 { reg: u8, lane: u8, src: u32 },
    VSplatI64 { reg: u8, src: u32 },
    VExtractI64 { reg: u8, lane: u8, dst: u32 },
    VReplaceI64 { reg: u8, lane: u8, src: u32 },
    VBin { op: VBinOp, dst: u8, a: u8, b: u8 },
    VUn { op: VUnOp, dst: u8, src: u8 },
    VBitmask { wide: bool, reg: u8, dst: u32 },
    Block { looping: bool, body: Vec<LInstr> },
    /// Runs `then` when slot `cond` is nonzero; one label, like `Block`.
    If { cond: u32, then: Vec<LInstr>, els: Vec<LInstr> },
    Br { depth: u32 },
    BrIf { cond: u32, depth: u32 },
    Ret { src: u32 },
    /// Direct call to `func_idx` with argument slots `args`, storing return value into `dst`.
    Call { func_idx: u32, args: Vec<u32>, dst: u32 },
    /// Stop with a non-`Done` status.
    Exit { status: WStatus },
    /// slot ← the leaf
    TLeaf { dst: u32 },
    /// slot ← constant arena tree handle
    TConst { dst: u32, handle: u32 },
    /// `dst = shape of tree src` (0 leaf, 1 stem, 2 fork)
    TTag { dst: u32, src: u32 },
    /// `dst = child of tree src` (`right`: a fork's right child, else the first child)
    TChild { dst: u32, src: u32, right: bool },
    TMkStem { dst: u32, src: u32 },
    TMkFork { dst: u32, l: u32, r: u32 },
    /// `dst = (tree a == tree b)` as a word
    TEq { dst: u32, a: u32, b: u32 },
    /// `dst = apply(tree f, tree x)` as a tree
    TApply { dst: u32, f: u32, x: u32 },
}

/// A lowered function: `locals` = arguments then declared locals, `slots` = the deepest stack.
#[derive(Clone, Debug)]
pub struct LFunc {
    pub arity: u32,
    pub locals: u32,
    pub slots: u32,
    pub mem_words: u32,
    pub body: Vec<LInstr>,
    /// A `WTFunc`: arguments, result and memory are tree handles, the defaults the leaf.
    pub is_tree: bool,
    /// Some instruction is a tree op (the backends then need the arena's tree access).
    pub tree_ops: bool,
    /// Some instruction is a 128-bit SIMD op (backends allocate the 16 `v128` registers).
    pub simd_ops: bool,
}

/// A lowered multi-function module.
#[derive(Clone, Debug)]
pub struct LModule {
    pub fns: Vec<LFunc>,
    pub entry: u32,
    pub is_tree: bool,
    pub tree_ops: bool,
    pub has_calls: bool,
}

impl LModule {
    pub fn entry_fn(&self) -> &LFunc {
        &self.fns[self.entry as usize]
    }
}

/// A slot's static type.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Ty {
    Word,
    Tree,
}

/// The static state at a program point. `stack` and `locals` are tracked only for typed
/// programs (else they stay empty and everything is a word).
#[derive(Clone, Debug, PartialEq, Eq)]
struct St {
    h: u32,
    stack: Vec<Ty>,
    locals: Vec<Ty>,
}

struct Label {
    looping: bool,
    entry: St,
    /// State at a `Block`/`If` end, once some path reaches it.
    exit: Option<St>,
}

struct Lower<'a> {
    locals: u64,
    typed: bool,
    /// This function's argument, default-local, and result type.
    kind: Ty,
    /// The module's linear memory cell type.
    mem_kind: Ty,
    /// `(arity, kind)` for each function in the enclosing module.
    fn_sigs: &'a [(u32, Ty)],
    labels: Vec<Label>,
    max: u32,
}

/// State after a list of instructions, or `None` when its end is unreachable.
type Reach = Option<St>;

impl Lower<'_> {
    fn arrive(&mut self, depth: usize, s: &St) -> Result<(), String> {
        let i = self.labels.len() - 1 - depth;
        let l = &mut self.labels[i];
        let want = if l.looping { Some(&l.entry) } else { l.exit.as_ref() };
        match want {
            Some(w) if w.h != s.h => Err(format!("branch to label {depth} at stack height {}, but it expects {}", s.h, w.h)),
            Some(w) if w != s => Err(format!("branch to label {depth} with slot types that differ from its other entries")),
            _ => {
                if !l.looping {
                    l.exit = Some(s.clone());
                }
                Ok(())
            }
        }
    }

    fn join(a: Reach, b: Reach) -> Result<Reach, String> {
        match (&a, &b) {
            (Some(x), Some(y)) if x.h != y.h => Err(format!("paths meet at stack heights {} and {}", x.h, y.h)),
            (Some(x), Some(y)) if x != y => Err("paths meet with different slot types".into()),
            _ => Ok(a.or(b)),
        }
    }

    fn push(&self, s: &mut St, t: Ty) {
        s.h += 1;
        if self.typed {
            s.stack.push(t);
        }
    }

    fn pop(&self, s: &mut St) -> Ty {
        s.h -= 1;
        if self.typed {
            s.stack.pop().expect("height checked")
        } else {
            Ty::Word
        }
    }

    /// Pop a slot that must have type `t`.
    fn pop_as(&self, s: &mut St, t: Ty, what: &str) -> Result<(), String> {
        let got = self.pop(s);
        if got != t {
            return Err(format!("{what} takes a {t:?} but finds a {got:?} (needs a conversion native code does not do)"));
        }
        Ok(())
    }

    fn local_ty(&self, s: &St, i: u64) -> Ty {
        if self.typed {
            s.locals[i as usize]
        } else {
            Ty::Word
        }
    }

    fn list(&mut self, body: &[WInstr], mut s: St, out: &mut Vec<LInstr>) -> Result<Reach, String> {
        use Ty::{Tree, Word};
        macro_rules! exit {
            ($s:expr) => {{
                out.push(LInstr::Exit { status: $s });
                return Ok(None);
            }};
        }
        macro_rules! need {
            ($n:expr) => {
                if s.h < $n {
                    exit!(WStatus::Underflow);
                }
            };
        }
        for ins in body {
            match ins {
                WInstr::Const(v) => {
                    out.push(LInstr::Const { dst: s.h, v: *v });
                    self.push(&mut s, Word);
                }
                WInstr::LGet(i) => {
                    if *i >= self.locals {
                        exit!(WStatus::BadLocal);
                    }
                    out.push(LInstr::Get { dst: s.h, local: *i as u32 });
                    let t = self.local_ty(&s, *i);
                    self.push(&mut s, t);
                }
                WInstr::LSet(i) | WInstr::LTee(i) => {
                    need!(1);
                    if *i >= self.locals {
                        exit!(WStatus::BadLocal);
                    }
                    out.push(LInstr::Set { local: *i as u32, src: s.h - 1 });
                    let t = if matches!(ins, WInstr::LSet(_)) {
                        self.pop(&mut s)
                    } else {
                        s.stack.last().copied().unwrap_or(Word)
                    };
                    if self.typed {
                        s.locals[*i as usize] = t;
                    }
                }
                WInstr::Drop => {
                    need!(1);
                    self.pop(&mut s);
                }
                WInstr::Bin(op) => {
                    need!(2);
                    out.push(LInstr::Bin { op: *op, dst: s.h - 2, a: s.h - 2, b: s.h - 1 });
                    self.pop_as(&mut s, Word, op.tag())?;
                    self.pop_as(&mut s, Word, op.tag())?;
                    self.push(&mut s, Word);
                }
                WInstr::Un(op) => {
                    need!(1);
                    out.push(LInstr::Un { op: *op, dst: s.h - 1, src: s.h - 1 });
                    self.pop_as(&mut s, Word, op.tag())?;
                    self.push(&mut s, Word);
                }
                WInstr::Load(off) => {
                    need!(1);
                    out.push(LInstr::Load { dst: s.h - 1, addr: s.h - 1, off: *off });
                    self.pop_as(&mut s, Word, "Load's address")?;
                    self.push(&mut s, self.mem_kind);
                }
                WInstr::Store(off) => {
                    need!(2);
                    out.push(LInstr::Store { addr: s.h - 2, val: s.h - 1, off: *off });
                    self.pop_as(&mut s, self.mem_kind, "Store's value")?;
                    self.pop_as(&mut s, Word, "Store's address")?;
                }
                WInstr::Load8U(off) => {
                    need!(1);
                    out.push(LInstr::Load8U { dst: s.h - 1, addr: s.h - 1, off: *off });
                    self.pop_as(&mut s, Word, "Load8U's address")?;
                    self.push(&mut s, Word);
                }
                WInstr::Store8(off) => {
                    need!(2);
                    out.push(LInstr::Store8 { addr: s.h - 2, val: s.h - 1, off: *off });
                    self.pop_as(&mut s, Word, "Store8's value")?;
                    self.pop_as(&mut s, Word, "Store8's address")?;
                }
                WInstr::VLoad { reg, off } => {
                    need!(1);
                    out.push(LInstr::VLoad { reg: *reg, addr: s.h - 1, off: *off });
                    self.pop_as(&mut s, Word, "VLoad's address")?;
                }
                WInstr::VStore { reg, off } => {
                    need!(1);
                    out.push(LInstr::VStore { reg: *reg, addr: s.h - 1, off: *off });
                    self.pop_as(&mut s, Word, "VStore's address")?;
                }
                WInstr::VSplatF64(reg) => {
                    need!(1);
                    out.push(LInstr::VSplatF64 { reg: *reg, src: s.h - 1 });
                    self.pop_as(&mut s, Word, "VSplatF64's value")?;
                }
                WInstr::VExtractF64 { reg, lane } => {
                    out.push(LInstr::VExtractF64 { reg: *reg, lane: *lane, dst: s.h });
                    self.push(&mut s, Word);
                }
                WInstr::VReplaceF64 { reg, lane } => {
                    need!(1);
                    out.push(LInstr::VReplaceF64 { reg: *reg, lane: *lane, src: s.h - 1 });
                    self.pop_as(&mut s, Word, "VReplaceF64's value")?;
                }
                WInstr::VSplatI64(reg) => {
                    need!(1);
                    out.push(LInstr::VSplatI64 { reg: *reg, src: s.h - 1 });
                    self.pop_as(&mut s, Word, "VSplatI64's value")?;
                }
                WInstr::VExtractI64 { reg, lane } => {
                    out.push(LInstr::VExtractI64 { reg: *reg, lane: *lane, dst: s.h });
                    self.push(&mut s, Word);
                }
                WInstr::VReplaceI64 { reg, lane } => {
                    need!(1);
                    out.push(LInstr::VReplaceI64 { reg: *reg, lane: *lane, src: s.h - 1 });
                    self.pop_as(&mut s, Word, "VReplaceI64's value")?;
                }
                WInstr::VBin { op, dst, a, b } => {
                    out.push(LInstr::VBin { op: *op, dst: *dst, a: *a, b: *b });
                }
                WInstr::VUn { op, dst, src } => {
                    out.push(LInstr::VUn { op: *op, dst: *dst, src: *src });
                }
                WInstr::AtomicLoad(off) => {
                    need!(1);
                    let addr = s.h - 1;
                    self.pop_as(&mut s, Word, "AtomicLoad's address")?;
                    out.push(LInstr::AtomicLoad { dst: addr, addr, off: *off });
                    self.push(&mut s, Word);
                }
                WInstr::AtomicStore(off) => {
                    need!(2);
                    let val = s.h - 1;
                    let addr = s.h - 2;
                    self.pop_as(&mut s, Word, "AtomicStore's value")?;
                    self.pop_as(&mut s, Word, "AtomicStore's address")?;
                    out.push(LInstr::AtomicStore { addr, val, off: *off });
                }
                WInstr::AtomicRmw { op, off } => {
                    need!(2);
                    let val = s.h - 1;
                    let addr = s.h - 2;
                    self.pop_as(&mut s, Word, "AtomicRmw's value")?;
                    self.pop_as(&mut s, Word, "AtomicRmw's address")?;
                    out.push(LInstr::AtomicRmw { op: *op, dst: addr, addr, val, off: *off });
                    self.push(&mut s, Word);
                }
                WInstr::AtomicCmpxchg(off) => {
                    need!(3);
                    let replacement = s.h - 1;
                    let expected = s.h - 2;
                    let addr = s.h - 3;
                    self.pop_as(&mut s, Word, "AtomicCmpxchg's replacement")?;
                    self.pop_as(&mut s, Word, "AtomicCmpxchg's expected")?;
                    self.pop_as(&mut s, Word, "AtomicCmpxchg's address")?;
                    out.push(LInstr::AtomicCmpxchg { dst: addr, addr, expected, replacement, off: *off });
                    self.push(&mut s, Word);
                }
                WInstr::AtomicFence => {
                    out.push(LInstr::AtomicFence);
                }
                WInstr::VBitmask { wide, reg } => {
                    out.push(LInstr::VBitmask { wide: *wide, reg: *reg, dst: s.h });
                    self.push(&mut s, Word);
                }
                WInstr::Block(b) | WInstr::Loop(b) => {
                    let looping = matches!(ins, WInstr::Loop(_));
                    self.labels.push(Label { looping, entry: s.clone(), exit: None });
                    let mut inner = Vec::new();
                    let end = self.list(b, s, &mut inner);
                    let label = self.labels.pop().expect("pushed above");
                    out.push(LInstr::Block { looping, body: inner });
                    match Self::join(end?, label.exit)? {
                        Some(e) => s = e,
                        None => return Ok(None),
                    }
                }
                WInstr::If(t, e) => {
                    need!(1);
                    self.pop_as(&mut s, Word, "If's condition")?;
                    let cond = s.h;
                    self.labels.push(Label { looping: false, entry: s.clone(), exit: None });
                    let (mut then, mut els) = (Vec::new(), Vec::new());
                    let te = self.list(t, s.clone(), &mut then);
                    let ee = te.and_then(|te| Ok((te, self.list(e, s, &mut els)?)));
                    let label = self.labels.pop().expect("pushed above");
                    let (te, ee) = ee?;
                    out.push(LInstr::If { cond, then, els });
                    match Self::join(Self::join(te, ee)?, label.exit)? {
                        Some(e) => s = e,
                        None => return Ok(None),
                    }
                }
                WInstr::Br(d) => {
                    let n = self.labels.len() as u64;
                    if *d < n {
                        self.arrive(*d as usize, &s)?;
                        out.push(LInstr::Br { depth: *d as u32 });
                    } else {
                        out.push(self.ret(&s)?);
                    }
                    return Ok(None);
                }
                WInstr::BrIf(d) => {
                    need!(1);
                    self.pop_as(&mut s, Word, "BrIf's condition")?;
                    let n = self.labels.len() as u64;
                    if *d < n {
                        self.arrive(*d as usize, &s)?;
                        out.push(LInstr::BrIf { cond: s.h, depth: *d as u32 });
                    } else {
                        out.push(LInstr::If { cond: s.h, then: vec![self.ret(&s)?], els: Vec::new() });
                    }
                }
                WInstr::Ret => {
                    out.push(self.ret(&s)?);
                    return Ok(None);
                }
                WInstr::Trap => exit!(WStatus::Trap),
                WInstr::Call(idx) => {
                    let Some(&(arity, callee_ty)) = usize::try_from(*idx).ok().and_then(|i| self.fn_sigs.get(i)) else {
                        exit!(WStatus::Trap);
                    };
                    need!(arity);
                    let base = s.h - arity;
                    let args: Vec<u32> = (base..s.h).collect();
                    for _ in 0..arity {
                        self.pop_as(&mut s, callee_ty, "Call's argument")?;
                    }
                    out.push(LInstr::Call { func_idx: *idx as u32, args, dst: base });
                    self.push(&mut s, callee_ty);
                }
                WInstr::TLeaf => {
                    out.push(LInstr::TLeaf { dst: s.h });
                    self.push(&mut s, Tree);
                }
                WInstr::TConst(handle) => {
                    out.push(LInstr::TConst { dst: s.h, handle: *handle });
                    self.push(&mut s, Tree);
                }
                WInstr::TTag | WInstr::TChild0 | WInstr::TChild1 | WInstr::TMkStem => {
                    need!(1);
                    let (dst, src) = (s.h - 1, s.h - 1);
                    let tag = ins.tree_tag().unwrap_or_default();
                    self.pop_as(&mut s, Tree, tag)?;
                    let (l, t) = match ins {
                        WInstr::TTag => (LInstr::TTag { dst, src }, Word),
                        WInstr::TChild0 => (LInstr::TChild { dst, src, right: false }, Tree),
                        WInstr::TChild1 => (LInstr::TChild { dst, src, right: true }, Tree),
                        _ => (LInstr::TMkStem { dst, src }, Tree),
                    };
                    out.push(l);
                    self.push(&mut s, t);
                }
                WInstr::TMkFork | WInstr::TEq | WInstr::TApply => {
                    need!(2);
                    let (dst, a, b) = (s.h - 2, s.h - 2, s.h - 1);
                    let tag = ins.tree_tag().unwrap_or_default();
                    self.pop_as(&mut s, Tree, tag)?;
                    self.pop_as(&mut s, Tree, tag)?;
                    match ins {
                        WInstr::TMkFork => {
                            out.push(LInstr::TMkFork { dst, l: a, r: b });
                            self.push(&mut s, Tree);
                        }
                        WInstr::TApply => {
                            out.push(LInstr::TApply { dst, f: a, x: b });
                            self.push(&mut s, Tree);
                        }
                        _ => {
                            out.push(LInstr::TEq { dst, a, b });
                            self.push(&mut s, Word);
                        }
                    }
                }
            }
            self.max = self.max.max(s.h);
        }
        Ok(Some(s))
    }

    /// Return the top of the stack at `s`, which must have the result's type.
    fn ret(&self, s: &St) -> Result<LInstr, String> {
        if s.h == 0 {
            return Ok(LInstr::Exit { status: WStatus::Underflow });
        }
        if self.typed && s.stack[s.h as usize - 1] != self.kind {
            return Err(format!("returns a {:?}, but the function's result is a {:?}", s.stack[s.h as usize - 1], self.kind));
        }
        Ok(LInstr::Ret { src: s.h - 1 })
    }
}

/// Lower every function in `m`, or say why a function's stack heights (or slot types) are not static.
pub fn lower_module(m: &WModule) -> Result<LModule, String> {
    let tree_ops = m.uses_tree_ops();
    let typed = m.needs_arena();
    let has_calls = m.has_calls();
    let mem_kind = if m.is_tree { Ty::Tree } else { Ty::Word };
    let mem_words = m.entry_fn().mem_words;
    let fn_sigs: Vec<(u32, Ty)> =
        m.fns.iter().map(|f| (f.arity, if f.is_tree { Ty::Tree } else { Ty::Word })).collect();

    let mut fns = Vec::with_capacity(m.fns.len());
    for (idx, f) in m.fns.iter().enumerate() {
        let kind = fn_sigs[idx].1;
        let mut l = Lower { locals: f.local_count(), typed, kind, mem_kind, fn_sigs: &fn_sigs, labels: Vec::new(), max: 0 };
        let locals = if typed { vec![kind; f.local_count() as usize] } else { Vec::new() };
        let mut body = Vec::new();
        if let Some(s) = l.list(&f.body, St { h: 0, stack: Vec::new(), locals }, &mut body)
            .map_err(|e| if m.fns.len() > 1 { format!("fn {idx}: {e}") } else { e })?
        {
            body.push(l.ret(&s)?);
        }
        fns.push(LFunc {
            arity: f.arity,
            locals: f.local_count() as u32,
            slots: l.max,
            mem_words,
            body,
            is_tree: f.is_tree,
            tree_ops: f.uses_tree_ops(),
            simd_ops: f.uses_simd(),
        });
    }
    Ok(LModule { fns, entry: m.entry, is_tree: m.is_tree, tree_ops, has_calls })
}

/// Lower `f`, or say why its stack heights (or slot types) are not static.
pub fn lower(f: &WFunc) -> Result<LFunc, String> {
    let mut lm = lower_module(&WModule::single(f.clone()))?;
    Ok(lm.fns.remove(0))
}
