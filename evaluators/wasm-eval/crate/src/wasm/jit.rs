//! Cranelift JIT for Wasm-0/1: each lowered function becomes native code
//! `fn(args: *const u64, mem: *mut u64, status: *mut u32, tree: *mut TreeCtx) -> u64`.
//!
//! Locals and stack slots are Cranelift variables (so they live in registers), memory is the
//! caller's `&mut [u64]`, and each non-`Done` status is a shared exit block that stores the
//! status word and returns 0. There is no fuel and no grade: `grade::run_graded` owns those.
//!
//! Tree ops read the arena's packed node words inline (`TTag`, `TChild0`/`TChild1`, the fast
//! cases of `TEq`) through `TreeCtx`; only forcing a suspension, a deep `TEq`, and building a
//! node call back into Rust, after which the tier pointers are reloaded (a build can move
//! `nodes`). A word program never touches its `tree` argument (pass null).

use super::grade::MAX_CALL_DEPTH;
use super::lower::{lower_module, LFunc, LInstr};
use super::{AtomicRmwOp, BinOp, UnaryOp, VBinOp, VUnOp, WFunc, WModule, WStatus, NUM_VREGS};
use crate::arena::{Arena, LEAF_ID};
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::types::{F64, F64X2, I32, I32X4, I64, I64X2, I8X16};
use cranelift_codegen::ir::{AbiParam, AtomicRmwOp as ClAtomicRmwOp, Block, BlockArg, ConstantData, Endianness, FuncRef, InstBuilder, MemFlagsData, SigRef, Signature, Value};
use cranelift_codegen::isa::CallConv;
use cranelift_codegen::settings::{self, Configurable};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Variable};
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::Module;
use rustc_hash::FxHashMap;
use std::mem::ManuallyDrop;

/// Per-call memo table for pure recursive tree-walking `WTModule`s (`(func_idx, arg0, arg1, arg2) -> res`).
pub(crate) type CallMemo = FxHashMap<(u32, u64, u64, u64), u64>;

type Code = unsafe extern "C" fn(*const u64, *mut u64, *mut u32, *mut TreeCtx) -> u64;

const NO: &[BlockArg] = &[];

/// What native tree ops read the arena through. Field offsets are fixed (`#[repr(C)]`); the
/// helpers refresh the tier pointers after anything that may allocate.
#[repr(C)]
pub struct TreeCtx {
    pub(crate) arena: *mut Arena,
    /// Frozen base tier: ids `0..base_len`.
    pub(crate) base_ptr: *const u64,
    /// `nodes` shifted down by `base_len`, so id `h >= base_len` is word `nodes_adj[h]`.
    pub(crate) nodes_adj: *const u64,
    pub(crate) base_len: u64,
    /// Optional per-call memo map for pure recursive `WTModule`s (null when disabled).
    pub(crate) call_memo: *mut CallMemo,
}

const CTX_BASE_PTR: i32 = 8;
const CTX_NODES_ADJ: i32 = 16;
const CTX_BASE_LEN: i32 = 24;
const CTX_CALL_MEMO: i32 = 32;

impl TreeCtx {
    /// A context over `arena`. SAFETY: `arena` stays valid, and is only reached through this
    /// context, while code runs with it.
    pub(crate) unsafe fn new(arena: *mut Arena) -> Self {
        let mut c = TreeCtx {
            arena,
            base_ptr: std::ptr::null(),
            nodes_adj: std::ptr::null(),
            base_len: 0,
            call_memo: std::ptr::null_mut(),
        };
        c.refresh();
        c
    }

    /// A context over `arena` with an attached per-call recursive `Call` memo table.
    pub(crate) unsafe fn new_with_memo(arena: *mut Arena, call_memo: *mut CallMemo) -> Self {
        let mut c = Self::new(arena);
        c.call_memo = call_memo;
        c
    }

    unsafe fn refresh(&mut self) {
        let (bp, na, bl) = (*self.arena).raw_tiers();
        self.base_ptr = bp;
        self.nodes_adj = na;
        self.base_len = bl;
    }
}

/// A packed node word with tag 3: the force did not reach a constructor.
const STUCK: u64 = u64::MAX;

pub(crate) extern "C" fn rt_whnf_word(ctx: *mut TreeCtx, h: u64) -> u64 {
    // SAFETY: the JIT passes the context its caller built (TreeCtx::new).
    unsafe {
        let a = &mut *(*ctx).arena;
        let mut budget = 1i64 << 32;
        let w = match a.whnf(h as u32, &mut budget) {
            Ok(w) => a.raw_word(w),
            Err(_) => STUCK,
        };
        (*ctx).refresh();
        w
    }
}

pub(crate) extern "C" fn rt_mk_stem(ctx: *mut TreeCtx, c: u64) -> u64 {
    // SAFETY: as rt_whnf_word.
    unsafe {
        let h = (*(*ctx).arena).stem(c as u32);
        (*ctx).refresh();
        h as u64
    }
}

pub(crate) extern "C" fn rt_mk_fork(ctx: *mut TreeCtx, l: u64, r: u64) -> u64 {
    // SAFETY: as rt_whnf_word.
    unsafe {
        let h = (*(*ctx).arena).fork(l as u32, r as u32);
        (*ctx).refresh();
        h as u64
    }
}

/// 0 / 1, or 2 when a force got stuck.
pub(crate) extern "C" fn rt_equal(ctx: *mut TreeCtx, a: u64, b: u64) -> u64 {
    // SAFETY: as rt_whnf_word.
    unsafe {
        let mut budget = 1i64 << 32;
        let r = match (*(*ctx).arena).equal(a as u32, b as u32, &mut budget) {
            Ok(e) => e as u64,
            Err(_) => 2,
        };
        (*ctx).refresh();
        r
    }
}

/// Tree-calculus `apply(f, x)`, or `STUCK` on budget/loop error.
pub(crate) extern "C" fn rt_tapply(ctx: *mut TreeCtx, f: u64, x: u64) -> u64 {
    // SAFETY: as rt_whnf_word.
    unsafe {
        let mut budget = 1i64 << 32;
        let r = match (*(*ctx).arena).reduce(f as u32, x as u32, &mut budget) {
            Ok(h) => h as u64,
            Err(_) => STUCK,
        };
        (*ctx).refresh();
        r
    }
}

/// Look up `(func_idx, a0, a1, a2)` in `ctx.call_memo`; returns `STUCK` on miss.
pub(crate) extern "C" fn rt_memo_get(ctx: *mut TreeCtx, func_idx: u64, a0: u64, a1: u64, a2: u64) -> u64 {
    // SAFETY: `call_memo` is either null or points to a live stack-allocated `CallMemo`.
    unsafe {
        let m = (*ctx).call_memo;
        if m.is_null() {
            return STUCK;
        }
        (*m).get(&(func_idx as u32, a0, a1, a2)).copied().unwrap_or(STUCK)
    }
}

/// Insert `(func_idx, a0, a1, a2) -> val` into `ctx.call_memo` and return `val`.
/// Values equal to `STUCK` (`u64::MAX`) are skipped so `rt_memo_get` never confuses a stored word with a miss.
pub(crate) extern "C" fn rt_memo_put(ctx: *mut TreeCtx, func_idx: u64, a0: u64, a1: u64, a2: u64, val: u64) -> u64 {
    // SAFETY: as `rt_memo_get`.
    unsafe {
        let m = (*ctx).call_memo;
        if !m.is_null() && val != STUCK {
            (*m).insert((func_idx as u32, a0, a1, a2), val);
        }
        val
    }
}

/// A compiled function: its entry point and the shape its caller must provide.
#[derive(Clone, Copy, Debug)]
pub struct FnInfo {
    code: Code,
    pub arity: u32,
    pub mem_words: u32,
    pub is_tree: bool,
    /// The code reads the arena: it must be called with a live `TreeCtx`.
    pub tree_ops: bool,
}

impl FnInfo {
    /// Missing arguments and unset memory: the leaf for a `WTFunc`, else 0.
    pub fn default_word(&self) -> u64 {
        if self.is_tree {
            LEAF_ID as u64
        } else {
            0
        }
    }
}

/// Run `f` on `args` (missing ones are its default) over `mem` (exactly `mem_words` long).
/// Returns `(status, value)`; `value` is 0 unless `Done`.
///
/// SAFETY: when `f.tree_ops`, `ctx` comes from `TreeCtx::new` and every tree handle in `args`
/// and `mem` is live in its arena (the code reads node words by handle, unchecked).
pub unsafe fn call(f: FnInfo, args: &[u64], mem: &mut [u64], ctx: *mut TreeCtx) -> (WStatus, u64) {
    assert_eq!(mem.len(), f.mem_words as usize, "memory must be exactly mem_words long");
    assert!(!f.tree_ops || !ctx.is_null(), "tree ops need a TreeCtx");
    let padded;
    let args = if args.len() >= f.arity as usize {
        args
    } else {
        padded = {
            let mut v = args.to_vec();
            v.resize(f.arity as usize, f.default_word());
            v
        };
        &padded
    };
    let mut status = 0u32;
    // SAFETY: `args` holds at least `arity` words and `mem` exactly `mem_words`, the only
    // ranges the code reads or writes (every memory access is bounds-checked against
    // `mem_words`); `status` is a valid u32; `ctx` per this function's contract.
    let v = (f.code)(args.as_ptr(), mem.as_mut_ptr(), &mut status, ctx);
    (WStatus::from_code(status), v)
}

/// Concurrent word-only invocation sharing a raw `*mut u64` linear memory across OS threads.
///
/// SAFETY: `!f.tree_ops`, `mem_ptr` points to `f.mem_words` live `u64` words for the duration of
/// the call, and concurrent accesses from sibling threads either target disjoint indices or use
/// atomic instructions (`AtomicLoad`/`AtomicStore`/`AtomicRmw`/`AtomicCmpxchg`).
pub unsafe fn call_shared_raw(f: FnInfo, args: &[u64], mem_ptr: *mut u64) -> (WStatus, u64) {
    assert!(!f.tree_ops, "parallel shared execution supports word/SIMD/atomic modules only");
    let padded;
    let args = if args.len() >= f.arity as usize {
        args
    } else {
        padded = {
            let mut v = args.to_vec();
            v.resize(f.arity as usize, f.default_word());
            v
        };
        &padded
    };
    let mut status = 0u32;
    let v = (f.code)(args.as_ptr(), mem_ptr, &mut status, std::ptr::null_mut());
    (WStatus::from_code(status), v)
}

/// One JIT module; functions live until it is dropped.
pub struct WasmJit {
    module: ManuallyDrop<JITModule>,
    builder_ctx: FunctionBuilderContext,
    fns: Vec<FnInfo>,
}

fn err(e: impl std::fmt::Display) -> String {
    e.to_string()
}

impl WasmJit {
    pub fn new() -> Result<Self, String> {
        let mut flags = settings::builder();
        flags.set("use_colocated_libcalls", "false").map_err(err)?;
        flags.set("is_pic", "false").map_err(err)?;
        flags.set("opt_level", "speed").map_err(err)?;
        flags.set("enable_verifier", if cfg!(debug_assertions) { "true" } else { "false" }).map_err(err)?;
        let isa = cranelift_native::builder().map_err(err)?.finish(settings::Flags::new(flags)).map_err(err)?;
        let builder = JITBuilder::with_isa(isa, cranelift_module::default_libcall_names());
        Ok(WasmJit { module: ManuallyDrop::new(JITModule::new(builder)), builder_ctx: FunctionBuilderContext::new(), fns: Vec::new() })
    }

    /// Compile `f`; the id runs it with [`WasmJit::run`] (word programs) or [`call`]. `Err`
    /// when its stack heights or slot types are not static (see `lower`) or Cranelift refuses it.
    pub fn compile(&mut self, f: &WFunc) -> Result<usize, String> {
        self.compile_module(&WModule::single(f.clone()))
    }

    /// Compile a multi-function `WModule`/`WTModule` (or a single function lifted via
    /// [`WModule::single`]). Single-function modules without `Call` emit one direct Cranelift
    /// function; modules with `Call` or multiple functions emit direct native calls between
    /// internal functions plus a thin entry trampoline preserving the public `FnInfo` ABI.
    pub fn compile_module(&mut self, m: &WModule) -> Result<usize, String> {
        let lm = lower_module(m)?;
        let target = self.module.target_config();
        let ptr = target.pointer_type();
        let mut pub_sig = self.module.make_signature();
        pub_sig.params.extend([AbiParam::new(ptr); 4]);
        pub_sig.returns.push(AbiParam::new(I64));

        if lm.fns.len() == 1 && !lm.has_calls {
            let lf = &lm.fns[0];
            let id = self.module.declare_anonymous_function(&pub_sig).map_err(err)?;
            let mut ctx = self.module.make_context();
            ctx.func.signature = pub_sig;
            Gen::build(FunctionBuilder::new(&mut ctx.func, &mut self.builder_ctx), lf, target);
            self.module.define_function(id, &mut ctx).map_err(err)?;
            self.module.clear_context(&mut ctx);
            self.module.finalize_definitions().map_err(err)?;
            let code_ptr = self.module.get_finalized_function(id);
            let code = unsafe { std::mem::transmute::<*const u8, Code>(code_ptr) };
            self.fns.push(FnInfo { code, arity: lf.arity, mem_words: lf.mem_words, is_tree: lf.is_tree, tree_ops: lf.tree_ops });
            return Ok(self.fns.len() - 1);
        }

        // Declare all internal functions first so self- and mutual-recursion resolve cleanly.
        let mut isigs = Vec::with_capacity(lm.fns.len());
        let mut func_ids = Vec::with_capacity(lm.fns.len());
        for lf in &lm.fns {
            let mut sig = self.module.make_signature();
            for _ in 0..lf.arity {
                sig.params.push(AbiParam::new(I64));
            }
            sig.params.push(AbiParam::new(ptr)); // mem
            sig.params.push(AbiParam::new(ptr)); // status
            sig.params.push(AbiParam::new(ptr)); // ctx
            sig.params.push(AbiParam::new(I64)); // call depth
            sig.returns.push(AbiParam::new(I64));
            let fid = self.module.declare_anonymous_function(&sig).map_err(err)?;
            isigs.push(sig);
            func_ids.push(fid);
        }

        let mut ctx = self.module.make_context();
        for (idx, lf) in lm.fns.iter().enumerate() {
            ctx.func.signature = isigs[idx].clone();
            let callees: Vec<FuncRef> =
                func_ids.iter().map(|&fid| self.module.declare_func_in_func(fid, &mut ctx.func)).collect();
            Gen::build_internal(
                FunctionBuilder::new(&mut ctx.func, &mut self.builder_ctx),
                lf,
                lm.is_tree,
                &callees,
                target,
            );
            self.module.define_function(func_ids[idx], &mut ctx).map_err(err)?;
            self.module.clear_context(&mut ctx);
        }

        // Public entry trampoline matching `Code`: loads args[0..arity] and calls fn_entry(..., 0).
        let entry_lf = lm.entry_fn();
        let entry_id = self.module.declare_anonymous_function(&pub_sig).map_err(err)?;
        ctx.func.signature = pub_sig;
        let entry_ref = self.module.declare_func_in_func(func_ids[lm.entry as usize], &mut ctx.func);
        {
            let mut b = FunctionBuilder::new(&mut ctx.func, &mut self.builder_ctx);
            let blk = b.create_block();
            b.append_block_params_for_function_params(blk);
            b.switch_to_block(blk);
            let p = b.block_params(blk).to_vec();
            let (args_ptr, mem, status, tree_ctx) = (p[0], p[1], p[2], p[3]);
            let mut call_args = Vec::with_capacity(entry_lf.arity as usize + 4);
            for i in 0..entry_lf.arity {
                call_args.push(b.ins().load(I64, MemFlagsData::trusted(), args_ptr, (8 * i) as i32));
            }
            let zero_depth = b.ins().iconst(I64, 0);
            call_args.extend([mem, status, tree_ctx, zero_depth]);
            let inst = b.ins().call(entry_ref, &call_args);
            let r = b.inst_results(inst)[0];
            b.ins().return_(&[r]);
            b.seal_all_blocks();
            b.finalize(target);
        }
        self.module.define_function(entry_id, &mut ctx).map_err(err)?;
        self.module.clear_context(&mut ctx);
        self.module.finalize_definitions().map_err(err)?;
        let code_ptr = self.module.get_finalized_function(entry_id);
        // SAFETY: finalized just now with `pub_sig` in the platform's default calling convention.
        let code = unsafe { std::mem::transmute::<*const u8, Code>(code_ptr) };
        self.fns.push(FnInfo {
            code,
            arity: entry_lf.arity,
            mem_words: entry_lf.mem_words,
            is_tree: lm.is_tree,
            tree_ops: lm.tree_ops,
        });
        Ok(self.fns.len() - 1)
    }

    /// Compiled function `id`'s entry point; it stays valid while this JIT lives.
    pub fn info(&self, id: usize) -> FnInfo {
        self.fns[id]
    }

    /// Run compiled word program `id` on `args` (missing ones are 0) over `mem`, which must
    /// hold exactly its `mem_words` words. Returns `(status, value)`; `value` is 0 unless `Done`.
    pub fn run(&self, id: usize, args: &[u64], mem: &mut [u64]) -> (WStatus, u64) {
        let f = self.fns[id];
        assert!(!f.tree_ops && !f.is_tree, "a program that reads the arena runs through jit::call");
        // SAFETY: a word program never reads its TreeCtx.
        unsafe { call(f, args, mem, std::ptr::null_mut()) }
    }
}

impl Drop for WasmJit {
    fn drop(&mut self) {
        // A JIT module unmaps its code only on request. SAFETY: `fns` goes with `self`, so no
        // pointer into the module is called again, and `module` is not touched after this.
        unsafe { ManuallyDrop::take(&mut self.module).free_memory() };
    }
}

/// The arena's tier pointers as Cranelift variables (reloaded after each helper call).
struct Tiers {
    base_len: Variable,
    base_ptr: Variable,
    nodes_adj: Variable,
}

struct Gen<'a> {
    b: FunctionBuilder<'a>,
    locals: Vec<Variable>,
    slots: Vec<Variable>,
    vregs: Vec<Variable>,
    mem: Value,
    status: Value,
    ctx: Value,
    depth: Option<Value>,
    callees: &'a [FuncRef],
    ptr: cranelift_codegen::ir::Type,
    call_conv: CallConv,
    tiers: Option<Tiers>,
    /// Scratch variable joining a tree op's fast and slow paths.
    scratch: Variable,
    /// Helper signatures by argument count after the context (1..=5).
    sigs: [Option<SigRef>; 5],
    is_tree: bool,
    /// True when the enclosing module is a `WTModule` (guaranteeing a valid `TreeCtx` even inside unboxed `WFunc` workers).
    mod_is_tree: bool,
    mem_words: u64,
    /// Branch targets of the open labels, innermost last.
    labels: Vec<Block>,
    exits: [Option<Block>; 7],
    /// The current block already ends in a terminator.
    done: bool,
}

impl<'a> Gen<'a> {
    fn build(mut b: FunctionBuilder<'a>, f: &LFunc, target: cranelift_codegen::isa::TargetFrontendConfig) {
        let entry = b.create_block();
        b.append_block_params_for_function_params(entry);
        b.switch_to_block(entry);
        let p = b.block_params(entry).to_vec();
        let (args, mem, status, ctx) = (p[0], p[1], p[2], p[3]);
        let zero = b.ins().iconst(I64, 0);
        let default = if f.is_tree { b.ins().iconst(I64, LEAF_ID as i64) } else { zero };
        let locals: Vec<Variable> = (0..f.locals)
            .map(|i| {
                let v = b.declare_var(I64);
                let init = if i < f.arity { b.ins().load(I64, MemFlagsData::trusted(), args, (8 * i) as i32) } else { default };
                b.def_var(v, init);
                v
            })
            .collect();
        Self::finish(b, f, f.is_tree, locals, mem, status, ctx, None, &[], target);
    }

    fn build_internal(
        mut b: FunctionBuilder<'a>,
        f: &LFunc,
        mod_is_tree: bool,
        callees: &'a [FuncRef],
        target: cranelift_codegen::isa::TargetFrontendConfig,
    ) {
        let entry = b.create_block();
        b.append_block_params_for_function_params(entry);
        b.switch_to_block(entry);
        let p = b.block_params(entry).to_vec();
        let n = f.arity as usize;
        let (mem, status, ctx, depth) = (p[n], p[n + 1], p[n + 2], p[n + 3]);
        let zero = b.ins().iconst(I64, 0);
        let default = if f.is_tree { b.ins().iconst(I64, LEAF_ID as i64) } else { zero };
        let locals: Vec<Variable> = (0..f.locals)
            .map(|i| {
                let v = b.declare_var(I64);
                let init = if i < f.arity { p[i as usize] } else { default };
                b.def_var(v, init);
                v
            })
            .collect();
        Self::finish(b, f, mod_is_tree, locals, mem, status, ctx, Some(depth), callees, target);
    }

    #[allow(clippy::too_many_arguments)]
    fn finish(
        mut b: FunctionBuilder<'a>,
        f: &LFunc,
        mod_is_tree: bool,
        locals: Vec<Variable>,
        mem: Value,
        status: Value,
        ctx: Value,
        depth: Option<Value>,
        callees: &'a [FuncRef],
        target: cranelift_codegen::isa::TargetFrontendConfig,
    ) {
        let zero = b.ins().iconst(I64, 0);
        let slots: Vec<Variable> = (0..f.slots)
            .map(|_| {
                let v = b.declare_var(I64);
                b.def_var(v, zero);
                v
            })
            .collect();
        let vregs: Vec<Variable> = if f.simd_ops {
            let zc = b.func.dfg.constants.insert(ConstantData::from([0u8; 16].as_slice()));
            let zv = b.ins().vconst(I8X16, zc);
            (0..NUM_VREGS)
                .map(|_| {
                    let v = b.declare_var(I8X16);
                    b.def_var(v, zv);
                    v
                })
                .collect()
        } else {
            Vec::new()
        };
        let scratch = b.declare_var(I64);
        let ptr = target.pointer_type();
        let tiers = f.tree_ops.then(|| Tiers { base_len: b.declare_var(I64), base_ptr: b.declare_var(ptr), nodes_adj: b.declare_var(ptr) });
        let mut g = Gen {
            b,
            locals,
            slots,
            vregs,
            mem,
            status,
            ctx,
            depth,
            callees,
            ptr,
            call_conv: target.default_call_conv,
            tiers,
            scratch,
            sigs: [None; 5],
            is_tree: f.is_tree,
            mod_is_tree,
            mem_words: f.mem_words as u64,
            labels: Vec::new(),
            exits: [None; 7],
            done: false,
        };
        if let Some(d) = depth {
            let too_deep = g.b.ins().icmp_imm_u(IntCC::UnsignedGreaterThanOrEqual, d, MAX_CALL_DEPTH as i64);
            g.exit_if(too_deep, WStatus::Trap);
        }
        g.reload_tiers();
        g.list(&f.body);
        if !g.done {
            let z = g.b.ins().iconst(I64, 0);
            g.b.ins().return_(&[z]); // unreachable: lowering ends every live path
        }
        for (code, blk) in g.exits.iter().enumerate() {
            if let Some(blk) = *blk {
                g.b.switch_to_block(blk);
                let s = g.b.ins().iconst(I32, code as i64);
                g.b.ins().store(MemFlagsData::trusted(), s, g.status, 0);
                let z = g.b.ins().iconst(I64, 0);
                g.b.ins().return_(&[z]);
            }
        }
        g.b.seal_all_blocks();
        g.b.finalize(target);
    }

    fn slot(&mut self, k: u32) -> Value {
        self.b.use_var(self.slots[k as usize])
    }

    fn set_slot(&mut self, k: u32, v: Value) {
        self.b.def_var(self.slots[k as usize], v);
    }

    fn exit_block(&mut self, s: WStatus) -> Block {
        let i = s.code() as usize;
        match self.exits[i] {
            Some(b) => b,
            None => {
                let b = self.b.create_block();
                self.exits[i] = Some(b);
                b
            }
        }
    }

    /// Continue in a fresh block after a terminator (any code there is unreachable).
    fn after_terminator(&mut self) {
        let b = self.b.create_block();
        self.b.switch_to_block(b);
        self.done = false;
    }

    /// Branch to `status`'s exit when `cond` is nonzero, else continue.
    fn exit_if(&mut self, cond: Value, s: WStatus) {
        let exit = self.exit_block(s);
        let cont = self.b.create_block();
        self.b.ins().brif(cond, exit, NO, cont, NO);
        self.b.switch_to_block(cont);
    }

    /// Bounds-check `addr + off` and return the address of that word.
    fn word_ptr(&mut self, addr: Value, off: u64) -> Value {
        if off >= self.mem_words {
            let exit = self.exit_block(WStatus::Oob);
            self.b.ins().jump(exit, NO);
            self.after_terminator();
        } else {
            let oob = self.b.ins().icmp_imm_u(IntCC::UnsignedGreaterThanOrEqual, addr, (self.mem_words - off) as i64);
            self.exit_if(oob, WStatus::Oob);
        }
        let idx = self.b.ins().iadd_imm_u(addr, off as i64);
        let byte = self.b.ins().ishl_imm_u(idx, 3);
        self.b.ins().iadd(self.mem, byte)
    }

    /// Bounds-check 2 consecutive words (`addr + off` and `addr + off + 1`) for 128-bit SIMD.
    fn word_ptr_2(&mut self, addr: Value, off: u64) -> Value {
        if off.saturating_add(1) >= self.mem_words {
            let exit = self.exit_block(WStatus::Oob);
            self.b.ins().jump(exit, NO);
            self.after_terminator();
        } else {
            let limit = self.mem_words - 1 - off;
            let oob = self.b.ins().icmp_imm_u(IntCC::UnsignedGreaterThanOrEqual, addr, limit as i64);
            self.exit_if(oob, WStatus::Oob);
        }
        let idx = self.b.ins().iadd_imm_u(addr, off as i64);
        let byte = self.b.ins().ishl_imm_u(idx, 3);
        self.b.ins().iadd(self.mem, byte)
    }

    /// Bounds-check byte `addr + off < mem_words * 8` and return the byte pointer.
    fn byte_ptr(&mut self, addr: Value, off: u64) -> Value {
        let mem_bytes = self.mem_words * 8;
        if off >= mem_bytes {
            let exit = self.exit_block(WStatus::Oob);
            self.b.ins().jump(exit, NO);
            self.after_terminator();
        } else {
            let oob = self.b.ins().icmp_imm_u(IntCC::UnsignedGreaterThanOrEqual, addr, (mem_bytes - off) as i64);
            self.exit_if(oob, WStatus::Oob);
        }
        let byte = self.b.ins().iadd_imm_u(addr, off as i64);
        self.b.ins().iadd(self.mem, byte)
    }

    fn bin(&mut self, op: BinOp, a: Value, b: Value) -> Value {
        match op {
            BinOp::Add => self.b.ins().iadd(a, b),
            BinOp::Sub => self.b.ins().isub(a, b),
            BinOp::Mul => self.b.ins().imul(a, b),
            BinOp::DivU | BinOp::RemU => {
                let z = self.b.ins().icmp_imm_u(IntCC::Equal, b, 0);
                self.exit_if(z, WStatus::DivZero);
                if op == BinOp::DivU {
                    self.b.ins().udiv(a, b)
                } else {
                    self.b.ins().urem(a, b)
                }
            }
            BinOp::DivS => {
                let z = self.b.ins().icmp_imm_u(IntCC::Equal, b, 0);
                self.exit_if(z, WStatus::DivZero);
                let is_min = self.b.ins().icmp_imm_u(IntCC::Equal, a, i64::MIN);
                let is_neg1 = self.b.ins().icmp_imm_u(IntCC::Equal, b, -1i64);
                let ovf = self.b.ins().band(is_min, is_neg1);
                self.exit_if(ovf, WStatus::Trap);
                self.b.ins().sdiv(a, b)
            }
            BinOp::RemS => {
                let z = self.b.ins().icmp_imm_u(IntCC::Equal, b, 0);
                self.exit_if(z, WStatus::DivZero);
                let is_min = self.b.ins().icmp_imm_u(IntCC::Equal, a, i64::MIN);
                let is_neg1 = self.b.ins().icmp_imm_u(IntCC::Equal, b, -1i64);
                let ovf = self.b.ins().band(is_min, is_neg1);
                let safe_blk = self.b.create_block();
                let join_blk = self.b.create_block();
                self.b.append_block_param(join_blk, I64);
                let zero = self.b.ins().iconst(I64, 0);
                self.b.ins().brif(ovf, join_blk, &[BlockArg::Value(zero)], safe_blk, NO);
                self.b.switch_to_block(safe_blk);
                let r = self.b.ins().srem(a, b);
                self.b.ins().jump(join_blk, &[BlockArg::Value(r)]);
                self.b.switch_to_block(join_blk);
                self.b.block_params(join_blk)[0]
            }
            BinOp::And => self.b.ins().band(a, b),
            BinOp::Or => self.b.ins().bor(a, b),
            BinOp::Xor => self.b.ins().bxor(a, b),
            BinOp::Shl => {
                let n = self.b.ins().band_imm_u(b, 63);
                self.b.ins().ishl(a, n)
            }
            BinOp::ShrU => {
                let n = self.b.ins().band_imm_u(b, 63);
                self.b.ins().ushr(a, n)
            }
            BinOp::ShrS => {
                let n = self.b.ins().band_imm_u(b, 63);
                self.b.ins().sshr(a, n)
            }
            BinOp::Eq | BinOp::LtU | BinOp::LeU | BinOp::LtS | BinOp::LeS => {
                let cc = match op {
                    BinOp::Eq => IntCC::Equal,
                    BinOp::LtU => IntCC::UnsignedLessThan,
                    BinOp::LeU => IntCC::UnsignedLessThanOrEqual,
                    BinOp::LtS => IntCC::SignedLessThan,
                    _ => IntCC::SignedLessThanOrEqual,
                };
                let c = self.b.ins().icmp(cc, a, b);
                self.b.ins().uextend(I64, c)
            }
            BinOp::FAdd | BinOp::FSub | BinOp::FMul | BinOp::FDiv | BinOp::FMin | BinOp::FMax => {
                let fa = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let fb = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), b);
                let fr = match op {
                    BinOp::FAdd => self.b.ins().fadd(fa, fb),
                    BinOp::FSub => self.b.ins().fsub(fa, fb),
                    BinOp::FMul => self.b.ins().fmul(fa, fb),
                    BinOp::FDiv => self.b.ins().fdiv(fa, fb),
                    BinOp::FMin => self.b.ins().fmin(fa, fb),
                    _ => self.b.ins().fmax(fa, fb),
                };
                self.b.ins().bitcast(I64, MemFlagsData::new().with_endianness(Endianness::Little), fr)
            }
            BinOp::FEq | BinOp::FLt | BinOp::FLe => {
                let fa = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let fb = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), b);
                let cc = match op {
                    BinOp::FEq => FloatCC::Equal,
                    BinOp::FLt => FloatCC::LessThan,
                    _ => FloatCC::LessThanOrEqual,
                };
                let c = self.b.ins().fcmp(cc, fa, fb);
                self.b.ins().uextend(I64, c)
            }
        }
    }

    fn un(&mut self, op: UnaryOp, a: Value) -> Value {
        match op {
            UnaryOp::FSqrt | UnaryOp::FAbs | UnaryOp::FNeg | UnaryOp::FFloor => {
                let fa = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let fr = match op {
                    UnaryOp::FSqrt => self.b.ins().sqrt(fa),
                    UnaryOp::FAbs => self.b.ins().fabs(fa),
                    UnaryOp::FNeg => self.b.ins().fneg(fa),
                    _ => self.b.ins().floor(fa),
                };
                self.b.ins().bitcast(I64, MemFlagsData::new().with_endianness(Endianness::Little), fr)
            }
            UnaryOp::FConvertU => {
                let fr = self.b.ins().fcvt_from_uint(F64, a);
                self.b.ins().bitcast(I64, MemFlagsData::new().with_endianness(Endianness::Little), fr)
            }
            UnaryOp::FConvertS => {
                let fr = self.b.ins().fcvt_from_sint(F64, a);
                self.b.ins().bitcast(I64, MemFlagsData::new().with_endianness(Endianness::Little), fr)
            }
            UnaryOp::FTruncU => {
                let fa = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), a);
                self.b.ins().fcvt_to_uint_sat(I64, fa)
            }
            UnaryOp::FTruncS => {
                let fa = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), a);
                self.b.ins().fcvt_to_sint_sat(I64, fa)
            }
        }
    }

    fn vbin(&mut self, op: VBinOp, a: Value, b: Value) -> Value {
        match op {
            VBinOp::F64Add | VBinOp::F64Sub | VBinOp::F64Mul | VBinOp::F64Div | VBinOp::F64Min | VBinOp::F64Max => {
                let va = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let vb = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), b);
                let vr = match op {
                    VBinOp::F64Add => self.b.ins().fadd(va, vb),
                    VBinOp::F64Sub => self.b.ins().fsub(va, vb),
                    VBinOp::F64Mul => self.b.ins().fmul(va, vb),
                    VBinOp::F64Div => self.b.ins().fdiv(va, vb),
                    VBinOp::F64Min => self.b.ins().fmin(va, vb),
                    _ => self.b.ins().fmax(va, vb),
                };
                self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vr)
            }
            VBinOp::F64Eq | VBinOp::F64Lt | VBinOp::F64Le => {
                let va = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let vb = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), b);
                let cc = match op {
                    VBinOp::F64Eq => FloatCC::Equal,
                    VBinOp::F64Lt => FloatCC::LessThan,
                    _ => FloatCC::LessThanOrEqual,
                };
                let vr = self.b.ins().fcmp(cc, va, vb);
                self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vr)
            }
            VBinOp::I64Add | VBinOp::I64Sub => {
                let va = self.b.ins().bitcast(I64X2, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let vb = self.b.ins().bitcast(I64X2, MemFlagsData::new().with_endianness(Endianness::Little), b);
                let vr = if op == VBinOp::I64Add { self.b.ins().iadd(va, vb) } else { self.b.ins().isub(va, vb) };
                self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vr)
            }
            VBinOp::I32Add | VBinOp::I32Sub => {
                let va = self.b.ins().bitcast(I32X4, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let vb = self.b.ins().bitcast(I32X4, MemFlagsData::new().with_endianness(Endianness::Little), b);
                let vr = if op == VBinOp::I32Add { self.b.ins().iadd(va, vb) } else { self.b.ins().isub(va, vb) };
                self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vr)
            }
            VBinOp::And => self.b.ins().band(a, b),
            VBinOp::Or => self.b.ins().bor(a, b),
            VBinOp::Xor => self.b.ins().bxor(a, b),
            VBinOp::I8Swizzle => self.b.ins().swizzle(a, b),
        }
    }

    fn vun(&mut self, op: VUnOp, a: Value) -> Value {
        match op {
            VUnOp::F64Sqrt | VUnOp::F64Abs | VUnOp::F64Neg => {
                let va = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), a);
                let vr = match op {
                    VUnOp::F64Sqrt => self.b.ins().sqrt(va),
                    VUnOp::F64Abs => self.b.ins().fabs(va),
                    _ => self.b.ins().fneg(va),
                };
                self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vr)
            }
            VUnOp::Not => self.b.ins().bnot(a),
        }
    }

    // ── tree access ──

    /// Reload the tier pointers from the context (at entry and after every helper call).
    fn reload_tiers(&mut self) {
        let Some(t) = &self.tiers else { return };
        let (bl, bp, na) = (t.base_len, t.base_ptr, t.nodes_adj);
        let f = MemFlagsData::trusted();
        let v = self.b.ins().load(I64, f, self.ctx, CTX_BASE_LEN);
        self.b.def_var(bl, v);
        let v = self.b.ins().load(self.ptr, f, self.ctx, CTX_BASE_PTR);
        self.b.def_var(bp, v);
        let v = self.b.ins().load(self.ptr, f, self.ctx, CTX_NODES_ADJ);
        self.b.def_var(na, v);
    }

    /// Call a Rust helper with the context and `args`, then reload the tiers.
    fn helper(&mut self, f: usize, args: &[Value]) -> Value {
        let n = args.len() - 1;
        let sig = match self.sigs[n] {
            Some(s) => s,
            None => {
                let mut sig = Signature::new(self.call_conv);
                sig.params.push(AbiParam::new(self.ptr));
                sig.params.extend(std::iter::repeat_n(AbiParam::new(I64), args.len()));
                sig.returns.push(AbiParam::new(I64));
                let s = self.b.import_signature(sig);
                self.sigs[n] = Some(s);
                s
            }
        };
        let fp = self.b.ins().iconst(self.ptr, f as i64);
        let mut all = vec![self.ctx];
        all.extend_from_slice(args);
        let call = self.b.ins().call_indirect(sig, fp, &all);
        let r = self.b.inst_results(call)[0];
        self.reload_tiers();
        r
    }

    /// The packed word of node `h`, as stored (a suspension keeps tag 3).
    fn raw_word(&mut self, h: Value) -> Value {
        let t = self.tiers.as_ref().expect("lowered with tree ops");
        let (bl, bp, na) = (t.base_len, t.base_ptr, t.nodes_adj);
        let bl = self.b.use_var(bl);
        let bp = self.b.use_var(bp);
        let na = self.b.use_var(na);
        let in_base = self.b.ins().icmp(IntCC::UnsignedLessThan, h, bl);
        let tier = self.b.ins().select(in_base, bp, na);
        let off = self.b.ins().ishl_imm_u(h, 3);
        let addr = self.b.ins().iadd(tier, off);
        self.b.ins().load(I64, MemFlagsData::trusted(), addr, 0)
    }

    /// The packed word of `h`'s WHNF: inline, forcing a suspension through `rt_whnf_word`.
    fn whnf_word(&mut self, h: Value) -> Value {
        let w = self.raw_word(h);
        let tag = self.b.ins().band_imm_u(w, 3);
        let susp = self.b.ins().icmp_imm_u(IntCC::Equal, tag, 3);
        self.b.def_var(self.scratch, w);
        let (cold, join) = (self.b.create_block(), self.b.create_block());
        self.b.ins().brif(susp, cold, NO, join, NO);
        self.b.switch_to_block(cold);
        let w2 = self.helper(rt_whnf_word as *const () as usize, &[h]);
        let tag2 = self.b.ins().band_imm_u(w2, 3);
        let stuck = self.b.ins().icmp_imm_u(IntCC::Equal, tag2, 3);
        self.exit_if(stuck, WStatus::Trap);
        self.b.def_var(self.scratch, w2);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(join);
        self.b.use_var(self.scratch)
    }

    fn tree_eq(&mut self, a: Value, b: Value) -> Value {
        let same = self.b.ins().icmp(IntCC::Equal, a, b);
        let one = self.b.ins().iconst(I64, 1);
        self.b.def_var(self.scratch, one);
        let (check, slow, join) = (self.b.create_block(), self.b.create_block(), self.b.create_block());
        self.b.ins().brif(same, join, NO, check, NO);
        // different handles: distinct constructor tags differ without a walk
        self.b.switch_to_block(check);
        let wa = self.raw_word(a);
        let wb = self.raw_word(b);
        let ta = self.b.ins().band_imm_u(wa, 3);
        let tb = self.b.ins().band_imm_u(wb, 3);
        let na = self.b.ins().icmp_imm_u(IntCC::NotEqual, ta, 3);
        let nb = self.b.ins().icmp_imm_u(IntCC::NotEqual, tb, 3);
        let ne = self.b.ins().icmp(IntCC::NotEqual, ta, tb);
        let both = self.b.ins().band(na, nb);
        let fast = self.b.ins().band(both, ne);
        let zero = self.b.ins().iconst(I64, 0);
        self.b.def_var(self.scratch, zero);
        self.b.ins().brif(fast, join, NO, slow, NO);
        self.b.switch_to_block(slow);
        let r = self.helper(rt_equal as *const () as usize, &[a, b]);
        let stuck = self.b.ins().icmp_imm_u(IntCC::Equal, r, 2);
        self.exit_if(stuck, WStatus::Trap);
        self.b.def_var(self.scratch, r);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(join);
        self.b.use_var(self.scratch)
    }

    fn list(&mut self, body: &[LInstr]) {
        for ins in body {
            if self.done {
                self.after_terminator();
            }
            match ins {
                LInstr::Const { dst, v } => {
                    let c = self.b.ins().iconst(I64, *v as i64);
                    self.set_slot(*dst, c);
                }
                LInstr::Get { dst, local } => {
                    let v = self.b.use_var(self.locals[*local as usize]);
                    self.set_slot(*dst, v);
                }
                LInstr::Set { local, src } => {
                    let v = self.slot(*src);
                    self.b.def_var(self.locals[*local as usize], v);
                }
                LInstr::Bin { op, dst, a, b } => {
                    let (x, y) = (self.slot(*a), self.slot(*b));
                    let r = self.bin(*op, x, y);
                    self.set_slot(*dst, r);
                }
                LInstr::Un { op, dst, src } => {
                    let x = self.slot(*src);
                    let r = self.un(*op, x);
                    self.set_slot(*dst, r);
                }
                LInstr::Load { dst, addr, off } => {
                    let a = self.slot(*addr);
                    let p = self.word_ptr(a, *off);
                    let v = self.b.ins().load(I64, MemFlagsData::trusted(), p, 0);
                    self.set_slot(*dst, v);
                }
                LInstr::Store { addr, val, off } => {
                    let (a, v) = (self.slot(*addr), self.slot(*val));
                    let p = self.word_ptr(a, *off);
                    self.b.ins().store(MemFlagsData::trusted(), v, p, 0);
                }
                LInstr::Load8U { dst, addr, off } => {
                    let a = self.slot(*addr);
                    let p = self.byte_ptr(a, *off);
                    let v = self.b.ins().uload8(I64, MemFlagsData::trusted(), p, 0);
                    self.set_slot(*dst, v);
                }
                LInstr::Store8 { addr, val, off } => {
                    let (a, v) = (self.slot(*addr), self.slot(*val));
                    let p = self.byte_ptr(a, *off);
                    self.b.ins().istore8(MemFlagsData::trusted(), v, p, 0);
                }
                LInstr::AtomicLoad { dst, addr, off } => {
                    let a = self.slot(*addr);
                    let p = self.word_ptr(a, *off);
                    let v = self.b.ins().atomic_load(I64, MemFlagsData::trusted(), p);
                    self.set_slot(*dst, v);
                }
                LInstr::AtomicStore { addr, val, off } => {
                    let (a, v) = (self.slot(*addr), self.slot(*val));
                    let p = self.word_ptr(a, *off);
                    self.b.ins().atomic_store(MemFlagsData::trusted(), v, p);
                }
                LInstr::AtomicRmw { op, dst, addr, val, off } => {
                    let (a, v) = (self.slot(*addr), self.slot(*val));
                    let p = self.word_ptr(a, *off);
                    let cl_op = match op {
                        AtomicRmwOp::Add => ClAtomicRmwOp::Add,
                        AtomicRmwOp::Sub => ClAtomicRmwOp::Sub,
                        AtomicRmwOp::And => ClAtomicRmwOp::And,
                        AtomicRmwOp::Or => ClAtomicRmwOp::Or,
                        AtomicRmwOp::Xor => ClAtomicRmwOp::Xor,
                        AtomicRmwOp::Xchg => ClAtomicRmwOp::Xchg,
                    };
                    let old = self.b.ins().atomic_rmw(I64, MemFlagsData::trusted(), cl_op, p, v);
                    self.set_slot(*dst, old);
                }
                LInstr::AtomicCmpxchg { dst, addr, expected, replacement, off } => {
                    let (a, exp, rep) = (self.slot(*addr), self.slot(*expected), self.slot(*replacement));
                    let p = self.word_ptr(a, *off);
                    let old = self.b.ins().atomic_cas(MemFlagsData::trusted(), p, exp, rep);
                    self.set_slot(*dst, old);
                }
                LInstr::AtomicFence => {
                    self.b.ins().fence();
                }
                LInstr::VLoad { reg, addr, off } => {
                    let a = self.slot(*addr);
                    let p = self.word_ptr_2(a, *off);
                    let v = self.b.ins().load(I8X16, MemFlagsData::trusted(), p, 0);
                    self.b.def_var(self.vregs[*reg as usize], v);
                }
                LInstr::VStore { reg, addr, off } => {
                    let a = self.slot(*addr);
                    let p = self.word_ptr_2(a, *off);
                    let v = self.b.use_var(self.vregs[*reg as usize]);
                    self.b.ins().store(MemFlagsData::trusted(), v, p, 0);
                }
                LInstr::VSplatF64 { reg, src } => {
                    let w = self.slot(*src);
                    let f = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), w);
                    let vf = self.b.ins().splat(F64X2, f);
                    let v = self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vf);
                    self.b.def_var(self.vregs[*reg as usize], v);
                }
                LInstr::VExtractF64 { reg, lane, dst } => {
                    let v = self.b.use_var(self.vregs[*reg as usize]);
                    let vf = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), v);
                    let f = self.b.ins().extractlane(vf, *lane & 1);
                    let w = self.b.ins().bitcast(I64, MemFlagsData::new().with_endianness(Endianness::Little), f);
                    self.set_slot(*dst, w);
                }
                LInstr::VReplaceF64 { reg, lane, src } => {
                    let v = self.b.use_var(self.vregs[*reg as usize]);
                    let vf = self.b.ins().bitcast(F64X2, MemFlagsData::new().with_endianness(Endianness::Little), v);
                    let w = self.slot(*src);
                    let f = self.b.ins().bitcast(F64, MemFlagsData::new().with_endianness(Endianness::Little), w);
                    let vf2 = self.b.ins().insertlane(vf, f, *lane & 1);
                    let v2 = self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vf2);
                    self.b.def_var(self.vregs[*reg as usize], v2);
                }
                LInstr::VSplatI64 { reg, src } => {
                    let w = self.slot(*src);
                    let vi = self.b.ins().splat(I64X2, w);
                    let v = self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vi);
                    self.b.def_var(self.vregs[*reg as usize], v);
                }
                LInstr::VExtractI64 { reg, lane, dst } => {
                    let v = self.b.use_var(self.vregs[*reg as usize]);
                    let vi = self.b.ins().bitcast(I64X2, MemFlagsData::new().with_endianness(Endianness::Little), v);
                    let w = self.b.ins().extractlane(vi, *lane & 1);
                    self.set_slot(*dst, w);
                }
                LInstr::VReplaceI64 { reg, lane, src } => {
                    let v = self.b.use_var(self.vregs[*reg as usize]);
                    let vi = self.b.ins().bitcast(I64X2, MemFlagsData::new().with_endianness(Endianness::Little), v);
                    let w = self.slot(*src);
                    let vi2 = self.b.ins().insertlane(vi, w, *lane & 1);
                    let v2 = self.b.ins().bitcast(I8X16, MemFlagsData::new().with_endianness(Endianness::Little), vi2);
                    self.b.def_var(self.vregs[*reg as usize], v2);
                }
                LInstr::VBin { op, dst, a, b } => {
                    let va = self.b.use_var(self.vregs[*a as usize]);
                    let vb = self.b.use_var(self.vregs[*b as usize]);
                    let vr = self.vbin(*op, va, vb);
                    self.b.def_var(self.vregs[*dst as usize], vr);
                }
                LInstr::VUn { op, dst, src } => {
                    let va = self.b.use_var(self.vregs[*src as usize]);
                    let vr = self.vun(*op, va);
                    self.b.def_var(self.vregs[*dst as usize], vr);
                }
                LInstr::VBitmask { wide, reg, dst } => {
                    let v = self.b.use_var(self.vregs[*reg as usize]);
                    let bits = if *wide {
                        self.b.ins().vhigh_bits(I32, v)
                    } else {
                        let vi = self.b.ins().bitcast(I64X2, MemFlagsData::new().with_endianness(Endianness::Little), v);
                        self.b.ins().vhigh_bits(I32, vi)
                    };
                    let w = self.b.ins().uextend(I64, bits);
                    self.set_slot(*dst, w);
                }
                LInstr::Block { looping: false, body } => {
                    let end = self.b.create_block();
                    self.labels.push(end);
                    self.list(body);
                    self.labels.pop();
                    if !self.done {
                        self.b.ins().jump(end, NO);
                    }
                    self.b.switch_to_block(end);
                    self.done = false;
                }
                LInstr::Block { looping: true, body } => {
                    let head = self.b.create_block();
                    self.b.ins().jump(head, NO);
                    self.b.switch_to_block(head);
                    self.labels.push(head);
                    self.list(body);
                    self.labels.pop();
                }
                LInstr::If { cond, then, els } => {
                    let c = self.slot(*cond);
                    let (tb, eb, end) = (self.b.create_block(), self.b.create_block(), self.b.create_block());
                    self.b.ins().brif(c, tb, NO, eb, NO);
                    self.labels.push(end);
                    for (blk, arm) in [(tb, then), (eb, els)] {
                        self.b.switch_to_block(blk);
                        self.done = false;
                        self.list(arm);
                        if !self.done {
                            self.b.ins().jump(end, NO);
                        }
                    }
                    self.labels.pop();
                    self.b.switch_to_block(end);
                    self.done = false;
                }
                LInstr::Br { depth } => {
                    let target = self.labels[self.labels.len() - 1 - *depth as usize];
                    self.b.ins().jump(target, NO);
                    self.done = true;
                }
                LInstr::BrIf { cond, depth } => {
                    let c = self.slot(*cond);
                    let target = self.labels[self.labels.len() - 1 - *depth as usize];
                    let cont = self.b.create_block();
                    self.b.ins().brif(c, target, NO, cont, NO);
                    self.b.switch_to_block(cont);
                }
                LInstr::Ret { src } => {
                    let v = self.slot(*src);
                    self.b.ins().return_(&[v]);
                    self.done = true;
                }
                LInstr::Call { func_idx, args, dst } => {
                    let arg_vals: Vec<Value> = args.iter().map(|&a| self.slot(a)).collect();
                    let can_memo = self.mod_is_tree && self.mem_words == 0 && arg_vals.len() <= 3;
                    let depth = self.depth.expect("Call lowered with internal ABI");
                    let next_depth = self.b.ins().iadd_imm_u(depth, 1);
                    let fref = self.callees[*func_idx as usize];

                    if can_memo {
                        let memo_ptr = self.b.ins().load(self.ptr, MemFlagsData::trusted(), self.ctx, CTX_CALL_MEMO);
                        let has_memo = self.b.ins().icmp_imm_u(IntCC::NotEqual, memo_ptr, 0);
                        let memo_chk = self.b.create_block();
                        let do_call = self.b.create_block();
                        let done_blk = self.b.create_block();
                        self.b.append_block_param(done_blk, I64);
                        self.b.ins().brif(has_memo, memo_chk, NO, do_call, NO);

                        self.b.switch_to_block(memo_chk);
                        let fidx_v = self.b.ins().iconst(I64, *func_idx as i64);
                        let zero_v = self.b.ins().iconst(I64, 0);
                        let a0 = arg_vals.first().copied().unwrap_or(zero_v);
                        let a1 = arg_vals.get(1).copied().unwrap_or(zero_v);
                        let a2 = arg_vals.get(2).copied().unwrap_or(zero_v);
                        let cached = self.helper(rt_memo_get as *const () as usize, &[fidx_v, a0, a1, a2]);
                        let is_hit = self.b.ins().icmp_imm_u(IntCC::NotEqual, cached, STUCK as i64);
                        self.b.ins().brif(is_hit, done_blk, &[BlockArg::Value(cached)], do_call, NO);

                        self.b.switch_to_block(do_call);
                        let mut call_args = arg_vals.clone();
                        call_args.extend([self.mem, self.status, self.ctx, next_depth]);
                        let call = self.b.ins().call(fref, &call_args);
                        let res = self.b.inst_results(call)[0];
                        self.reload_tiers();
                        let st = self.b.ins().load(I32, MemFlagsData::trusted(), self.status, 0);
                        let failed = self.b.ins().icmp_imm_u(IntCC::NotEqual, st, 0);
                        let fail_blk = self.b.create_block();
                        let ok_blk = self.b.create_block();
                        self.b.ins().brif(failed, fail_blk, NO, ok_blk, NO);
                        self.b.switch_to_block(fail_blk);
                        let zero = self.b.ins().iconst(I64, 0);
                        self.b.ins().return_(&[zero]);

                        self.b.switch_to_block(ok_blk);
                        let memo_ptr2 = self.b.ins().load(self.ptr, MemFlagsData::trusted(), self.ctx, CTX_CALL_MEMO);
                        let has_memo2 = self.b.ins().icmp_imm_u(IntCC::NotEqual, memo_ptr2, 0);
                        let store_blk = self.b.create_block();
                        self.b.ins().brif(has_memo2, store_blk, NO, done_blk, &[BlockArg::Value(res)]);
                        self.b.switch_to_block(store_blk);
                        let fidx_v2 = self.b.ins().iconst(I64, *func_idx as i64);
                        let zero_v2 = self.b.ins().iconst(I64, 0);
                        let a0_2 = arg_vals.first().copied().unwrap_or(zero_v2);
                        let a1_2 = arg_vals.get(1).copied().unwrap_or(zero_v2);
                        let a2_2 = arg_vals.get(2).copied().unwrap_or(zero_v2);
                        let _ = self.helper(rt_memo_put as *const () as usize, &[fidx_v2, a0_2, a1_2, a2_2, res]);
                        self.b.ins().jump(done_blk, &[BlockArg::Value(res)]);

                        self.b.switch_to_block(done_blk);
                        let final_res = self.b.block_params(done_blk)[0];
                        self.set_slot(*dst, final_res);
                    } else {
                        let mut call_args = arg_vals;
                        call_args.extend([self.mem, self.status, self.ctx, next_depth]);
                        let call = self.b.ins().call(fref, &call_args);
                        let res = self.b.inst_results(call)[0];
                        self.reload_tiers();
                        let st = self.b.ins().load(I32, MemFlagsData::trusted(), self.status, 0);
                        let failed = self.b.ins().icmp_imm_u(IntCC::NotEqual, st, 0);
                        let fail_blk = self.b.create_block();
                        let ok_blk = self.b.create_block();
                        self.b.ins().brif(failed, fail_blk, NO, ok_blk, NO);
                        self.b.switch_to_block(fail_blk);
                        let zero = self.b.ins().iconst(I64, 0);
                        self.b.ins().return_(&[zero]);
                        self.b.switch_to_block(ok_blk);
                        self.set_slot(*dst, res);
                    }
                }
                LInstr::Exit { status } => {
                    let exit = self.exit_block(*status);
                    self.b.ins().jump(exit, NO);
                    self.done = true;
                }
                LInstr::TLeaf { dst } => {
                    let c = self.b.ins().iconst(I64, LEAF_ID as i64);
                    self.set_slot(*dst, c);
                }
                LInstr::TConst { dst, handle } => {
                    let c = self.b.ins().iconst(I64, *handle as i64);
                    self.set_slot(*dst, c);
                }
                LInstr::TTag { dst, src } => {
                    let h = self.slot(*src);
                    let w = self.whnf_word(h);
                    let tag = self.b.ins().band_imm_u(w, 3);
                    self.set_slot(*dst, tag);
                }
                LInstr::TChild { dst, src, right } => {
                    let h = self.slot(*src);
                    let w = self.whnf_word(h);
                    let tag = self.b.ins().band_imm_u(w, 3);
                    let leaf = self.b.ins().iconst(I64, LEAF_ID as i64);
                    let c = if *right {
                        let is_fork = self.b.ins().icmp_imm_u(IntCC::Equal, tag, 2);
                        let r = self.b.ins().ushr_imm_u(w, 33);
                        self.b.ins().select(is_fork, r, leaf)
                    } else {
                        let is_leaf = self.b.ins().icmp_imm_u(IntCC::Equal, tag, 0);
                        let s = self.b.ins().ushr_imm_u(w, 2);
                        let l = self.b.ins().band_imm_u(s, (1i64 << 31) - 1);
                        self.b.ins().select(is_leaf, leaf, l)
                    };
                    self.set_slot(*dst, c);
                }
                LInstr::TMkStem { dst, src } => {
                    let c = self.slot(*src);
                    let h = self.helper(rt_mk_stem as *const () as usize, &[c]);
                    self.set_slot(*dst, h);
                }
                LInstr::TMkFork { dst, l, r } => {
                    let (l, r) = (self.slot(*l), self.slot(*r));
                    let h = self.helper(rt_mk_fork as *const () as usize, &[l, r]);
                    self.set_slot(*dst, h);
                }
                LInstr::TEq { dst, a, b } => {
                    let (a, b) = (self.slot(*a), self.slot(*b));
                    let r = self.tree_eq(a, b);
                    self.set_slot(*dst, r);
                }
                LInstr::TApply { dst, f, x } => {
                    let (f, x) = (self.slot(*f), self.slot(*x));
                    let h = self.helper(rt_tapply as *const () as usize, &[f, x]);
                    let stuck = self.b.ins().icmp_imm_u(IntCC::Equal, h, STUCK as i64);
                    self.exit_if(stuck, WStatus::Trap);
                    self.set_slot(*dst, h);
                }
            }
        }
    }
}
