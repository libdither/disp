//! WebAssembly 1.0 binary for a Wasm-0/1 function, so V8 (`WebAssembly.instantiate`) and
//! browsers run the same program natively.
//!
//! The module exports `run(a0: i64, …) -> i64`, `status() -> i32` (the last run's status
//! code, `WStatus::code`, 0 = Done) and, when `mem_words > 0`, `memory` (word `i` at byte
//! `8 i`, little-endian). Like the JIT it is built from the lowered form: stack slots are wasm
//! locals after the function's own, every block is stack-neutral (`blocktype` empty), and a
//! non-`Done` status sets the status global and returns 0 instead of trapping, so a host can
//! compare status, result and memory with the graded run. It has no fuel.
//!
//! A program with tree ops (or a `WTFunc`) also imports, from `"env"`, `t_tag(i64)->i64`,
//! `t_child0`, `t_child1`, `t_mk_stem` (all `(i64)->i64`), `t_mk_fork(i64,i64)->i64` and
//! `t_eq(i64,i64)->i64` over the host's tree handles (`TLeaf` is `i64.const 1`); a `WTFunc`'s
//! arguments, result and memory cells are handles, and a start function fills its memory with
//! the leaf before the host writes it. A word program imports nothing, byte for byte as before.

use super::grade::MAX_CALL_DEPTH;
use super::lower::{lower, lower_module, LInstr};
use super::{BinOp, WFunc, WModule, WStatus};
use crate::arena::LEAF_ID;

const I32: u8 = 0x7f;
const I64: u8 = 0x7e;
const EMPTY: u8 = 0x40;
const PAGE_BYTES: u64 = 65536;

mod op {
    pub const UNREACHABLE: u8 = 0x00;
    pub const BLOCK: u8 = 0x02;
    pub const LOOP: u8 = 0x03;
    pub const IF: u8 = 0x04;
    pub const ELSE: u8 = 0x05;
    pub const END: u8 = 0x0b;
    pub const BR: u8 = 0x0c;
    pub const BR_IF: u8 = 0x0d;
    pub const RETURN: u8 = 0x0f;
    pub const CALL: u8 = 0x10;
    pub const LOCAL_GET: u8 = 0x20;
    pub const LOCAL_SET: u8 = 0x21;
    pub const GLOBAL_GET: u8 = 0x23;
    pub const GLOBAL_SET: u8 = 0x24;
    pub const I64_LOAD: u8 = 0x29;
    pub const I64_STORE: u8 = 0x37;
    pub const I32_CONST: u8 = 0x41;
    pub const I64_CONST: u8 = 0x42;
    pub const I64_EQZ: u8 = 0x50;
    pub const I64_EQ: u8 = 0x51;
    pub const I64_NE: u8 = 0x52;
    pub const I64_LT_U: u8 = 0x54;
    pub const I64_LE_U: u8 = 0x58;
    pub const I64_GE_U: u8 = 0x5a;
    pub const I32_ADD: u8 = 0x6a;
    pub const I32_SUB: u8 = 0x6b;
    pub const I32_GE_U: u8 = 0x4f;
    pub const I32_SHL: u8 = 0x74;
    pub const I64_ADD: u8 = 0x7c;
    pub const I64_SUB: u8 = 0x7d;
    pub const I64_MUL: u8 = 0x7e;
    pub const I64_DIV_U: u8 = 0x80;
    pub const I64_REM_U: u8 = 0x82;
    pub const I64_AND: u8 = 0x83;
    pub const I64_OR: u8 = 0x84;
    pub const I64_XOR: u8 = 0x85;
    pub const I64_SHL: u8 = 0x86;
    pub const I64_SHR_U: u8 = 0x88;
    pub const I32_WRAP_I64: u8 = 0xa7;
    pub const I64_EXTEND_I32_U: u8 = 0xad;
}

fn uleb(out: &mut Vec<u8>, mut v: u64) {
    loop {
        let byte = (v & 0x7f) as u8;
        v >>= 7;
        if v == 0 {
            out.push(byte);
            return;
        }
        out.push(byte | 0x80);
    }
}

fn sleb(out: &mut Vec<u8>, mut v: i64) {
    loop {
        let byte = (v & 0x7f) as u8;
        v >>= 7;
        let done = (v == 0 && byte & 0x40 == 0) || (v == -1 && byte & 0x40 != 0);
        if done {
            out.push(byte);
            return;
        }
        out.push(byte | 0x80);
    }
}

fn name(out: &mut Vec<u8>, s: &str) {
    uleb(out, s.len() as u64);
    out.extend_from_slice(s.as_bytes());
}

fn section(out: &mut Vec<u8>, id: u8, body: &[u8]) {
    out.push(id);
    uleb(out, body.len() as u64);
    out.extend_from_slice(body);
}

/// The host's tree functions, in import order (their indices are 0..7).
const IMPORTS: [(&str, u8); 7] = [
    ("t_tag", 1),
    ("t_child0", 1),
    ("t_child1", 1),
    ("t_mk_stem", 1),
    ("t_mk_fork", 2),
    ("t_eq", 2),
    ("t_apply", 2),
];
const T_TAG: u8 = 0;
const T_CHILD0: u8 = 1;
const T_CHILD1: u8 = 2;
const T_MK_STEM: u8 = 3;
const T_MK_FORK: u8 = 4;
const T_EQ: u8 = 5;
const T_APPLY: u8 = 6;

struct Code {
    out: Vec<u8>,
    /// First wasm local holding a stack slot.
    slot0: u32,
    mem_words: u64,
    /// First defined function index (after any host imports).
    call_base: u32,
    /// Decrement global 1 (call depth) on normal `Ret`.
    track_depth: bool,
}

impl Code {
    fn get(&mut self, local: u32) {
        self.out.push(op::LOCAL_GET);
        uleb(&mut self.out, local as u64);
    }

    fn set(&mut self, local: u32) {
        self.out.push(op::LOCAL_SET);
        uleb(&mut self.out, local as u64);
    }

    fn slot(&self, k: u32) -> u32 {
        self.slot0 + k
    }

    fn exit(&mut self, s: WStatus) {
        self.out.push(op::I32_CONST);
        sleb(&mut self.out, s.code() as i64);
        self.out.extend([op::GLOBAL_SET, 0, op::I64_CONST, 0, op::RETURN]);
    }

    /// Exit with `s` when the i32 on the stack is nonzero.
    fn exit_if(&mut self, s: WStatus) {
        self.out.extend([op::IF, EMPTY]);
        self.exit(s);
        self.out.push(op::END);
    }

    /// Bounds-check slot `addr` + `off`, then push its byte address (i32) for a memarg of
    /// offset `8 off`. Returns false when the access can never be in bounds.
    fn address(&mut self, addr: u32, off: u64) -> bool {
        if off >= self.mem_words {
            self.exit(WStatus::Oob);
            return false;
        }
        self.get(self.slot(addr));
        self.out.push(op::I64_CONST);
        sleb(&mut self.out, (self.mem_words - off) as i64);
        self.out.push(op::I64_GE_U);
        self.exit_if(WStatus::Oob);
        self.get(self.slot(addr));
        self.out.extend([op::I32_WRAP_I64, op::I32_CONST, 3, op::I32_SHL]);
        true
    }

    fn memarg(&mut self, off: u64) {
        self.out.push(3); // align 2^3
        uleb(&mut self.out, off * 8);
    }

    /// `dst = import(slots…)`.
    fn call(&mut self, import: u8, args: &[u32], dst: u32) {
        for &a in args {
            self.get(self.slot(a));
        }
        self.out.extend([op::CALL, import]);
        self.set(self.slot(dst));
    }

    /// Push slot `k` as an i32 condition (`!= 0`).
    fn cond(&mut self, k: u32) {
        self.get(self.slot(k));
        self.out.extend([op::I64_CONST, 0, op::I64_NE]);
    }

    fn list(&mut self, body: &[LInstr]) {
        for ins in body {
            match ins {
                LInstr::Const { dst, v } => {
                    self.out.push(op::I64_CONST);
                    sleb(&mut self.out, *v as i64);
                    self.set(self.slot(*dst));
                }
                LInstr::Get { dst, local } => {
                    self.get(*local);
                    self.set(self.slot(*dst));
                }
                LInstr::Set { local, src } => {
                    self.get(self.slot(*src));
                    self.set(*local);
                }
                LInstr::Bin { op: o, dst, a, b } => {
                    if matches!(o, BinOp::DivU | BinOp::RemU) {
                        self.get(self.slot(*b));
                        self.out.push(op::I64_EQZ);
                        self.exit_if(WStatus::DivZero);
                    }
                    self.get(self.slot(*a));
                    self.get(self.slot(*b));
                    self.out.push(match o {
                        BinOp::Add => op::I64_ADD,
                        BinOp::Sub => op::I64_SUB,
                        BinOp::Mul => op::I64_MUL,
                        BinOp::DivU => op::I64_DIV_U,
                        BinOp::RemU => op::I64_REM_U,
                        BinOp::And => op::I64_AND,
                        BinOp::Or => op::I64_OR,
                        BinOp::Xor => op::I64_XOR,
                        BinOp::Shl => op::I64_SHL,
                        BinOp::ShrU => op::I64_SHR_U,
                        BinOp::Eq => op::I64_EQ,
                        BinOp::LtU => op::I64_LT_U,
                        BinOp::LeU => op::I64_LE_U,
                    });
                    if matches!(o, BinOp::Eq | BinOp::LtU | BinOp::LeU) {
                        self.out.push(op::I64_EXTEND_I32_U);
                    }
                    self.set(self.slot(*dst));
                }
                LInstr::Load { dst, addr, off } => {
                    if self.address(*addr, *off) {
                        self.out.push(op::I64_LOAD);
                        self.memarg(*off);
                        self.set(self.slot(*dst));
                    }
                }
                LInstr::Store { addr, val, off } => {
                    if self.address(*addr, *off) {
                        self.get(self.slot(*val));
                        self.out.push(op::I64_STORE);
                        self.memarg(*off);
                    }
                }
                LInstr::Block { looping, body } => {
                    self.out.extend([if *looping { op::LOOP } else { op::BLOCK }, EMPTY]);
                    self.list(body);
                    self.out.push(op::END);
                }
                LInstr::If { cond, then, els } => {
                    self.cond(*cond);
                    self.out.extend([op::IF, EMPTY]);
                    self.list(then);
                    if !els.is_empty() {
                        self.out.push(op::ELSE);
                        self.list(els);
                    }
                    self.out.push(op::END);
                }
                LInstr::Br { depth } => {
                    self.out.push(op::BR);
                    uleb(&mut self.out, *depth as u64);
                }
                LInstr::BrIf { cond, depth } => {
                    self.cond(*cond);
                    self.out.push(op::BR_IF);
                    uleb(&mut self.out, *depth as u64);
                }
                LInstr::Ret { src } => {
                    if self.track_depth {
                        self.out.extend([op::GLOBAL_GET, 1, op::I32_CONST, 1, op::I32_SUB, op::GLOBAL_SET, 1]);
                    }
                    self.get(self.slot(*src));
                    self.out.push(op::RETURN);
                }
                LInstr::Call { func_idx, args, dst } => {
                    for &a in args {
                        self.get(self.slot(a));
                    }
                    self.out.push(op::CALL);
                    uleb(&mut self.out, self.call_base as u64 + *func_idx as u64);
                    self.set(self.slot(*dst));
                    self.out.extend([op::GLOBAL_GET, 0, op::IF, EMPTY, op::I64_CONST, 0, op::RETURN, op::END]);
                }
                LInstr::Exit { status } => self.exit(*status),
                LInstr::TLeaf { dst } => {
                    self.out.push(op::I64_CONST);
                    sleb(&mut self.out, LEAF_ID as i64);
                    self.set(self.slot(*dst));
                }
                LInstr::TConst { dst, handle } => {
                    self.out.push(op::I64_CONST);
                    sleb(&mut self.out, *handle as i64);
                    self.set(self.slot(*dst));
                }
                LInstr::TTag { dst, src } => self.call(T_TAG, &[*src], *dst),
                LInstr::TChild { dst, src, right } => self.call(if *right { T_CHILD1 } else { T_CHILD0 }, &[*src], *dst),
                LInstr::TMkStem { dst, src } => self.call(T_MK_STEM, &[*src], *dst),
                LInstr::TMkFork { dst, l, r } => self.call(T_MK_FORK, &[*l, *r], *dst),
                LInstr::TEq { dst, a, b } => self.call(T_EQ, &[*a, *b], *dst),
                LInstr::TApply { dst, f, x } => self.call(T_APPLY, &[*f, *x], *dst),
            }
        }
    }
}

/// The `.wasm` module for `f`. `Err` when its stack heights or slot types are not static
/// (see `lower`) or its memory does not fit a 32-bit address space.
pub fn emit_wasm_bytes(f: &WFunc) -> Result<Vec<u8>, String> {
    if f.has_calls() {
        return emit_module_bytes(&WModule::single(f.clone()));
    }
    let lf = lower(f)?;
    let mem_bytes = lf.mem_words as u64 * 8;
    if mem_bytes > u32::MAX as u64 {
        return Err("memory too large for wasm32".into());
    }
    let tree = lf.tree_ops || lf.is_tree;
    // A WTFunc's memory starts as leaves: a start function writes them before the host runs.
    let fill = lf.is_tree && lf.mem_words > 0;
    let n_imports: u8 = if tree { IMPORTS.len() as u8 } else { 0 };
    // Type indices: word modules keep their old layout (run 0, status 1); tree modules put
    // (i64)->i64 and (i64,i64)->i64 first, and the fill function's ()->() last.
    let t0: u8 = if tree { 2 } else { 0 };

    let mut types = Vec::new();
    uleb(&mut types, t0 as u64 + 2 + fill as u64);
    if tree {
        types.extend([0x60, 1, I64, 1, I64]);
        types.extend([0x60, 2, I64, I64, 1, I64]);
    }
    types.push(0x60); // run: (i64 × arity) -> i64
    uleb(&mut types, lf.arity as u64);
    types.extend(std::iter::repeat_n(I64, lf.arity as usize));
    types.extend([1, I64]);
    types.extend([0x60, 0, 1, I32]); // status: () -> i32
    if fill {
        types.extend([0x60, 0, 0]);
    }

    let mut imports = Vec::new();
    if tree {
        uleb(&mut imports, IMPORTS.len() as u64);
        for (nm, arity) in IMPORTS {
            name(&mut imports, "env");
            name(&mut imports, nm);
            imports.extend([0x00, arity - 1]);
        }
    }

    let mut funcs = vec![2 + fill as u8, t0, t0 + 1];
    if fill {
        funcs.push(t0 + 2);
    }
    let (run_idx, status_idx, fill_idx) = (n_imports, n_imports + 1, n_imports + 2);

    let mut memory = Vec::new();
    if lf.mem_words > 0 {
        uleb(&mut memory, 1);
        memory.push(0x00); // limits: min only
        uleb(&mut memory, mem_bytes.div_ceil(PAGE_BYTES));
    }

    let globals = [1u8, I32, 0x01, op::I32_CONST, 0, op::END];

    let mut exports = Vec::new();
    uleb(&mut exports, if lf.mem_words > 0 { 3 } else { 2 });
    name(&mut exports, "run");
    exports.extend([0x00, run_idx]);
    name(&mut exports, "status");
    exports.extend([0x00, status_idx]);
    if lf.mem_words > 0 {
        name(&mut exports, "memory");
        exports.extend([0x02, 0]);
    }

    let mut code = Code { out: Vec::new(), slot0: lf.locals, mem_words: lf.mem_words as u64, call_base: n_imports as u32, track_depth: false };
    let extra = (lf.locals - lf.arity) as u64 + lf.slots as u64;
    if extra > 0 {
        uleb(&mut code.out, 1);
        uleb(&mut code.out, extra);
        code.out.push(I64);
    } else {
        uleb(&mut code.out, 0);
    }
    code.out.extend([op::I32_CONST, 0, op::GLOBAL_SET, 0]);
    if lf.is_tree {
        // declared locals start as the leaf, like missing arguments
        for l in lf.arity..lf.locals {
            code.out.push(op::I64_CONST);
            sleb(&mut code.out, LEAF_ID as i64);
            code.set(l);
        }
    }
    code.list(&lf.body);
    code.out.extend([op::UNREACHABLE, op::END]);

    let mut codes = Vec::new();
    uleb(&mut codes, 2 + fill as u64);
    uleb(&mut codes, code.out.len() as u64);
    codes.extend_from_slice(&code.out);
    let status_body = [0u8, op::GLOBAL_GET, 0, op::END];
    uleb(&mut codes, status_body.len() as u64);
    codes.extend_from_slice(&status_body);
    if fill {
        // (local i32) block loop: i >= bytes ⇒ br 1; mem[i] = 1; i += 8; br 0
        let mut b = vec![1u8, 1, I32, op::BLOCK, EMPTY, op::LOOP, EMPTY, op::LOCAL_GET, 0, op::I32_CONST];
        sleb(&mut b, mem_bytes as i64);
        b.extend([op::I32_GE_U, op::BR_IF, 1, op::LOCAL_GET, 0, op::I64_CONST]);
        sleb(&mut b, LEAF_ID as i64);
        b.extend([op::I64_STORE, 3, 0, op::LOCAL_GET, 0, op::I32_CONST, 8, op::I32_ADD, op::LOCAL_SET, 0, op::BR, 0]);
        b.extend([op::END, op::END, op::END]);
        uleb(&mut codes, b.len() as u64);
        codes.extend_from_slice(&b);
    }

    let mut out = b"\0asm\x01\0\0\0".to_vec();
    section(&mut out, 1, &types);
    if tree {
        section(&mut out, 2, &imports);
    }
    section(&mut out, 3, &funcs);
    if lf.mem_words > 0 {
        section(&mut out, 5, &memory);
    }
    section(&mut out, 6, &globals);
    section(&mut out, 7, &exports);
    if fill {
        section(&mut out, 8, &[fill_idx]);
    }
    section(&mut out, 10, &codes);
    Ok(out)
}

/// The `.wasm` module for a multi-function `WModule` / `WTModule` (or a single `WFunc`/`WTFunc`).
pub fn emit_module_bytes(m: &WModule) -> Result<Vec<u8>, String> {
    if m.fns.len() == 1 && !m.has_calls() {
        return emit_wasm_bytes(&m.fns[0]);
    }
    let lm = lower_module(m)?;
    let ef = lm.entry_fn();
    let mem_words = ef.mem_words;
    let mem_bytes = mem_words as u64 * 8;
    if mem_bytes > u32::MAX as u64 {
        return Err("memory too large for wasm32".into());
    }
    let tree = lm.tree_ops || lm.is_tree;
    let fill = lm.is_tree && mem_words > 0;
    let n_imports: u32 = if tree { IMPORTS.len() as u32 } else { 0 };
    let t0: u32 = if tree { 2 } else { 0 };
    let n_fns = lm.fns.len() as u32;
    let t_status = t0 + n_fns;
    let t_fill = t_status + 1;

    let mut types = Vec::new();
    uleb(&mut types, t0 as u64 + n_fns as u64 + 1 + fill as u64);
    if tree {
        types.extend([0x60, 1, I64, 1, I64]);
        types.extend([0x60, 2, I64, I64, 1, I64]);
    }
    for lf in &lm.fns {
        types.push(0x60);
        uleb(&mut types, lf.arity as u64);
        types.extend(std::iter::repeat_n(I64, lf.arity as usize));
        types.extend([1, I64]);
    }
    types.extend([0x60, 0, 1, I32]); // status: () -> i32
    if fill {
        types.extend([0x60, 0, 0]);
    }

    let mut imports = Vec::new();
    if tree {
        uleb(&mut imports, IMPORTS.len() as u64);
        for (nm, arity) in IMPORTS {
            name(&mut imports, "env");
            name(&mut imports, nm);
            imports.extend([0x00, arity - 1]);
        }
    }

    // Defined functions: fn_0..fn_{n-1}, then exported `run`, `status`, optional `fill`.
    let n_defined = n_fns + 2 + fill as u32;
    let mut funcs = Vec::new();
    uleb(&mut funcs, n_defined as u64);
    for i in 0..n_fns {
        uleb(&mut funcs, (t0 + i) as u64);
    }
    uleb(&mut funcs, (t0 + lm.entry) as u64); // run wrapper
    uleb(&mut funcs, t_status as u64); // status
    if fill {
        uleb(&mut funcs, t_fill as u64);
    }
    let run_idx = n_imports + n_fns;
    let status_idx = run_idx + 1;
    let fill_idx = status_idx + 1;

    let mut memory = Vec::new();
    if mem_words > 0 {
        uleb(&mut memory, 1);
        memory.push(0x00);
        uleb(&mut memory, mem_bytes.div_ceil(PAGE_BYTES));
    }

    // Global 0: status (i32); Global 1: recursion depth (i32).
    let globals = [2u8, I32, 0x01, op::I32_CONST, 0, op::END, I32, 0x01, op::I32_CONST, 0, op::END];

    let mut exports = Vec::new();
    uleb(&mut exports, if mem_words > 0 { 3 } else { 2 });
    name(&mut exports, "run");
    exports.push(0x00);
    uleb(&mut exports, run_idx as u64);
    name(&mut exports, "status");
    exports.push(0x00);
    uleb(&mut exports, status_idx as u64);
    if mem_words > 0 {
        name(&mut exports, "memory");
        exports.extend([0x02, 0]);
    }

    let mut codes = Vec::new();
    uleb(&mut codes, n_defined as u64);
    for lf in &lm.fns {
        let mut code = Code {
            out: Vec::new(),
            slot0: lf.locals,
            mem_words: mem_words as u64,
            call_base: n_imports,
            track_depth: true,
        };
        let extra = (lf.locals - lf.arity) as u64 + lf.slots as u64;
        if extra > 0 {
            uleb(&mut code.out, 1);
            uleb(&mut code.out, extra);
            code.out.push(I64);
        } else {
            uleb(&mut code.out, 0);
        }
        // Recursion guard: depth >= MAX_CALL_DEPTH ⇒ exit(Trap); else depth += 1.
        code.out.extend([op::GLOBAL_GET, 1, op::I32_CONST]);
        sleb(&mut code.out, MAX_CALL_DEPTH as i64);
        code.out.push(op::I32_GE_U);
        code.exit_if(WStatus::Trap);
        code.out.extend([op::GLOBAL_GET, 1, op::I32_CONST, 1, op::I32_ADD, op::GLOBAL_SET, 1]);
        if lf.is_tree {
            for l in lf.arity..lf.locals {
                code.out.push(op::I64_CONST);
                sleb(&mut code.out, LEAF_ID as i64);
                code.set(l);
            }
        }
        code.list(&lf.body);
        code.out.extend([op::UNREACHABLE, op::END]);
        uleb(&mut codes, code.out.len() as u64);
        codes.extend_from_slice(&code.out);
    }

    // Exported `run` wrapper: resets status & depth globals, forwards args to fn_entry.
    let mut run_body = vec![0u8, op::I32_CONST, 0, op::GLOBAL_SET, 0, op::I32_CONST, 0, op::GLOBAL_SET, 1];
    for i in 0..ef.arity {
        run_body.push(op::LOCAL_GET);
        uleb(&mut run_body, i as u64);
    }
    run_body.push(op::CALL);
    uleb(&mut run_body, (n_imports + lm.entry) as u64);
    run_body.push(op::END);
    uleb(&mut codes, run_body.len() as u64);
    codes.extend_from_slice(&run_body);

    let status_body = [0u8, op::GLOBAL_GET, 0, op::END];
    uleb(&mut codes, status_body.len() as u64);
    codes.extend_from_slice(&status_body);

    if fill {
        let mut b = vec![1u8, 1, I32, op::BLOCK, EMPTY, op::LOOP, EMPTY, op::LOCAL_GET, 0, op::I32_CONST];
        sleb(&mut b, mem_bytes as i64);
        b.extend([op::I32_GE_U, op::BR_IF, 1, op::LOCAL_GET, 0, op::I64_CONST]);
        sleb(&mut b, LEAF_ID as i64);
        b.extend([op::I64_STORE, 3, 0, op::LOCAL_GET, 0, op::I32_CONST, 8, op::I32_ADD, op::LOCAL_SET, 0, op::BR, 0]);
        b.extend([op::END, op::END, op::END]);
        uleb(&mut codes, b.len() as u64);
        codes.extend_from_slice(&b);
    }

    let mut out = b"\0asm\x01\0\0\0".to_vec();
    section(&mut out, 1, &types);
    if tree {
        section(&mut out, 2, &imports);
    }
    section(&mut out, 3, &funcs);
    if mem_words > 0 {
        section(&mut out, 5, &memory);
    }
    section(&mut out, 6, &globals);
    section(&mut out, 7, &exports);
    if fill {
        let mut start = Vec::new();
        uleb(&mut start, fill_idx as u64);
        section(&mut out, 8, &start);
    }
    section(&mut out, 10, &codes);
    Ok(out)
}
