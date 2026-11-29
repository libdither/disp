//! The Cranelift tier: every lifted `IrFunc` compiled to machine code.
//!
//! - **Dispatch.** `JitState::slots` is a direct-mapped table of `NativeSlot`s (`handle & mask`,
//!   tagged with the handle): the interpreter's fork dispatch and every compiled call site
//!   look a callee up there inline, one load and one compare. It doubles on a collision, up
//!   to `MAX_SLOT_BITS`; a handle that still collides keeps its code in its `Rec` and is
//!   reached through the slow call helper.
//! - **Calling convention.** Compiled functions are `tail fn(ctx, x0 … x(k-1)) -> u32`
//!   (`CallConv::Tail`), so `TailCallDirect`/`TailCallDynamic` are `return_call_indirect`s and
//!   run in constant stack; Rust enters through one SystemV trampoline per arity. Non-tail
//!   calls nest at most `MAX_NATIVE_DEPTH` deep; past that a call goes to the interpreter.
//! - **State.** `JitCtx` carries what generated code reads (node tables, memo table, slots,
//!   budget). Runtime helpers (`rt_*`) may allocate, grow the memo or compile, so each one
//!   re-reads those pointers into the context before it returns, and generated code loads
//!   them from the context at every use and checks `halt` after every call.
//! - **Loops.** A `TailSelfLoop` is a jump with Brent's power-of-two checkpoint (a repeat of
//!   the arguments is `Halt::Loop`). Tail calls spend `tail_fuel`; when it runs out a short
//!   interpreter probe looks for a loop the tail calls would never notice.
//! - **Tier-up.** A handle is lifted once its tier-0 heat reaches `tier_up_calls`, and compiled
//!   once it reaches a threshold that grows with its statement count (`compile_at`), so cold
//!   big functions never pay for Cranelift. Tier 1 compiles with `opt_level = none`.
//! - **Tier 2.** Each dynamic call site has an inline cache (`PicSlot`). At `REOPT_AT` calls
//!   a function is recompiled (`opt_level = speed`) with its monomorphic sites guarded and
//!   called directly (`lift::compile_with_hints`), and its slot swapped to the new code.
//! - **Dynamic calls** settle in `rt_call_dynamic` without the interpreter when one step does
//!   it: a constructor, `K`, a native intercept, compiled code, a recorded partial, a memo hit.
//! - **Reclamation.** Code whose dependencies all sit below the outermost open scope goes in
//!   the permanent module; the rest in a scoped one, freed once `end_scope` leaves nothing
//!   alive in it.

use crate::arena::{Arena, Halt, Node, R};
use crate::memo::CACHE2_BITS;
use crate::ir::{lift, Compiled, IrFunc, IrOp, IrTerm, VReg};
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{
    types, AbiParam, Block, BlockArg, InstBuilder, MemFlagsData, SigRef, Signature, StackSlot, StackSlotData, StackSlotKind, Type, Value,
};
use cranelift_codegen::isa::CallConv;
use cranelift_codegen::settings::{self, Configurable};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Variable};
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::{FuncId, Module};
use rustc_hash::{FxHashMap, FxHashSet};
use std::mem::offset_of;

/// Native frames (non-tail calls) on the machine stack before calls go to the interpreter.
pub(crate) const MAX_NATIVE_DEPTH: u32 = 512;
/// Tail calls between interpreter loop probes.
const TAIL_FUEL: u32 = 1 << 20;
/// Interpreter steps one loop probe may spend.
const PROBE_BUDGET: i64 = 1 << 12;
/// Calls after which a tier-1 function is recompiled against its inline caches.
pub(crate) const REOPT_AT: u32 = 1 << 16;
/// Compiled code uses `CallConv::Tail` (else SystemV, with tail calls as calls + return).
const TAIL_CALLS: bool = true;
/// The slot table starts at 2^10 entries and doubles on a collision up to this.
const MAX_SLOT_BITS: u32 = 20;
const START_SLOT_BITS: u32 = 10;
const MAX_ARGS: usize = lift::MAX_ARITY;
const CHILD_MASK: i64 = (1 << 31) - 1;
const PHI: i64 = 0x9E37_79B9_7F4A_7C15_u64 as i64;
const I32: Type = types::I32;
const I64: Type = types::I64;
const I8: Type = types::I8;

/// One handle's native entry points, as compiled call sites read them.
#[repr(C)]
#[derive(Clone, Copy)]
pub(crate) struct NativeSlot {
    /// `fn(ctx, x0) -> u32`, null if absent.
    pub(crate) entry_1: *const u8,
    /// `fn(ctx, x0 … x(k-1)) -> u32` for `k = sat_arity`, null if `k <= 1`.
    pub(crate) sat_fn: *const u8,
    /// The extended function (see `FnSig::ext`), null if none.
    pub(crate) ext_fn: *const u8,
    pub(crate) sat_arity: u8,
    pub(crate) ext_arity: u8,
    /// 0 none, 1 tier 1, 2 re-optimized.
    pub(crate) tier: u8,
    pub(crate) _pad: u8,
    /// Calls so far (tier-1 code counts them toward `REOPT_AT`).
    pub(crate) exec_count: u32,
    /// The tier-1 code's inline caches (entry's slots, then the saturated function's).
    pub(crate) pic_ptr: *mut PicSlot,
    pub(crate) pic_len: u32,
    /// Which handle owns this slot (0 = empty).
    pub(crate) handle: u32,
}

impl Default for NativeSlot {
    fn default() -> Self {
        NativeSlot {
            entry_1: std::ptr::null(),
            sat_fn: std::ptr::null(),
            ext_fn: std::ptr::null(),
            sat_arity: 0,
            ext_arity: 0,
            tier: 0,
            _pad: 0,
            exec_count: 0,
            pic_ptr: std::ptr::null_mut(),
            pic_len: 0,
            handle: 0,
        }
    }
}

/// One dynamic call site's inline cache: the first callee seen, and how often it recurred.
#[repr(C)]
#[derive(Clone, Copy, Default, Debug)]
pub(crate) struct PicSlot {
    pub(crate) target: u32,
    pub(crate) hits: u32,
    pub(crate) misses: u32,
}

/// What generated code reads and writes while it runs. One per entry from Rust.
#[repr(C)]
pub(crate) struct JitCtx {
    pub(crate) arena: *mut Arena,
    pub(crate) nodes_ptr: *const u64,
    pub(crate) base_ptr: *const u64,
    pub(crate) base_len: u32,
    /// Native frames below this one (non-tail calls).
    pub(crate) depth: u32,
    pub(crate) budget: i64,
    /// `budget` when interactions were last settled: native code charges budget only, and
    /// the difference since is added to the arena's interaction count.
    pub(crate) budget_mark: i64,
    pub(crate) tt: u32,
    pub(crate) ff: u32,
    pub(crate) tree_eq_id: u32,
    pub(crate) machine_id: u32,
    /// The lean memo's slots (null for a costed memo) and hash shift.
    pub(crate) memo_ptr: *mut [u32; 3],
    pub(crate) memo_shift: u32,
    /// The two-argument cache's slots (null until a function probes it).
    pub(crate) memo2_ptr: *mut [u32; 4],
    pub(crate) slots_mask: u32,
    pub(crate) slots_ptr: *mut NativeSlot,
    /// 0 running, 1 out of budget, 2 certain loop.
    pub(crate) halt: u32,
    pub(crate) tail_fuel: u32,
    /// entries, self loops, direct calls, dynamic calls, PIC hits, memo hits.
    pub(crate) stats: [u64; 6],
}

const OFF_NODES: i32 = offset_of!(JitCtx, nodes_ptr) as i32;
const OFF_BASE: i32 = offset_of!(JitCtx, base_ptr) as i32;
const OFF_DEPTH: i32 = offset_of!(JitCtx, depth) as i32;
const OFF_BUDGET: i32 = offset_of!(JitCtx, budget) as i32;
const OFF_MEMO: i32 = offset_of!(JitCtx, memo_ptr) as i32;
const OFF_MEMO_SHIFT: i32 = offset_of!(JitCtx, memo_shift) as i32;
const OFF_MEMO2: i32 = offset_of!(JitCtx, memo2_ptr) as i32;
const OFF_SLOTS_MASK: i32 = offset_of!(JitCtx, slots_mask) as i32;
const OFF_SLOTS: i32 = offset_of!(JitCtx, slots_ptr) as i32;
const OFF_HALT: i32 = offset_of!(JitCtx, halt) as i32;
const OFF_FUEL: i32 = offset_of!(JitCtx, tail_fuel) as i32;
const OFF_STATS: i32 = offset_of!(JitCtx, stats) as i32;
const ST_SELF_LOOPS: usize = 1;
const ST_DIRECT: usize = 2;
const ST_DYNAMIC: usize = 3;
const ST_PIC_HITS: usize = 4;
const ST_MEMO_HITS: usize = 5;

const SLOT_SIZE: i64 = std::mem::size_of::<NativeSlot>() as i64;
const SL_ENTRY: i32 = offset_of!(NativeSlot, entry_1) as i32;
const SL_SAT: i32 = offset_of!(NativeSlot, sat_fn) as i32;
const SL_EXT: i32 = offset_of!(NativeSlot, ext_fn) as i32;
const SL_ARITY: i32 = offset_of!(NativeSlot, sat_arity) as i32;
const SL_EXT_ARITY: i32 = offset_of!(NativeSlot, ext_arity) as i32;
const SL_EXEC: i32 = offset_of!(NativeSlot, exec_count) as i32;
const SL_HANDLE: i32 = offset_of!(NativeSlot, handle) as i32;
const PIC_SIZE: usize = std::mem::size_of::<PicSlot>();

/// Rust's way into compiled code: `tramp_k(ctx, fn, args)` calls `fn(ctx, args[0..k])`.
type Tramp = unsafe extern "C" fn(*mut JitCtx, *const u8, *const u32) -> u32;

impl JitCtx {
    fn new(a: &mut Arena, budget: i64) -> JitCtx {
        let mut c = JitCtx {
            arena: a as *mut Arena,
            nodes_ptr: std::ptr::null(),
            base_ptr: a.base_ptr(),
            base_len: a.base_len(),
            depth: a.jit.native_depth,
            budget,
            budget_mark: budget,
            tt: a.tt,
            ff: a.ff,
            tree_eq_id: a.tree_eq_id,
            machine_id: a.machine_id,
            memo_ptr: std::ptr::null_mut(),
            memo_shift: 0,
            memo2_ptr: std::ptr::null_mut(),
            slots_mask: 0,
            slots_ptr: std::ptr::null_mut(),
            halt: 0,
            tail_fuel: TAIL_FUEL,
            stats: [0; 6],
        };
        c.refresh_from(a);
        c
    }

    /// Re-read everything an allocation, memo insert or compile may have moved.
    fn refresh_from(&mut self, a: &mut Arena) {
        self.nodes_ptr = a.nodes_ptr();
        (self.memo_ptr, self.memo_shift) = a.memo.raw_parts();
        self.memo2_ptr = a.jit.memo2.as_mut().map_or(std::ptr::null_mut(), |m| m.slots.as_mut_ptr());
        self.slots_ptr = a.jit.slots.as_mut_ptr();
        self.slots_mask = a.jit.slots.len().saturating_sub(1) as u32;
    }
}

// ── runtime helpers: called from generated code (SystemV), each leaves `ctx` fresh ──

/// Settle the interactions native code spent since the last mark and publish the native
/// depth, then hand out the arena.
///
/// SAFETY: `c` is the live context of a running native call; its arena outlives the call
/// and nothing else holds a reference into it while generated code runs.
unsafe fn rt_enter<'a>(c: *mut JitCtx) -> &'a mut Arena {
    let a = &mut *(*c).arena;
    a.interactions += ((*c).budget_mark - (*c).budget).max(0) as u64;
    (*c).budget_mark = (*c).budget;
    a.jit.native_depth = (*c).depth;
    a
}

/// After interpreter work (which counts its own interactions): re-mark, refresh, report.
unsafe fn rt_leave(c: *mut JitCtx, budget: i64, r: R) -> u32 {
    (*c).budget = budget;
    (*c).budget_mark = budget;
    let a = &mut *(*c).arena;
    (*c).refresh_from(a);
    match r {
        Ok(v) => v,
        Err(Halt::Budget) => {
            (*c).halt = 1;
            0
        }
        Err(Halt::Loop) => {
            (*c).halt = 2;
            0
        }
    }
}

unsafe fn interp_op(c: *mut JitCtx, op: impl FnOnce(&mut Arena, &mut i64) -> R) -> u32 {
    let a = rt_enter(c);
    let mut b = (*c).budget;
    let r = op(a, &mut b);
    rt_leave(c, b, r)
}

extern "C" fn rt_mk_stem(c: *mut JitCtx, x: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe { interp_op(c, |a, _| Ok(a.stem(x))) }
}

extern "C" fn rt_mk_fork(c: *mut JitCtx, l: u32, r: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe { interp_op(c, |a, _| Ok(a.fork(l, r))) }
}

extern "C" fn rt_whnf(c: *mut JitCtx, h: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe { interp_op(c, |a, b| a.whnf(h, b)) }
}

/// `1` when `x` and `y` are equal normal forms, else `0`.
extern "C" fn rt_equal(c: *mut JitCtx, x: u32, y: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe { interp_op(c, |a, b| a.equal(x, y, b).map(u32::from)) }
}

extern "C" fn rt_s_apply(c: *mut JitCtx, cx: u32, b: u32, x: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe { interp_op(c, |a, bud| a.s_apply(cx, b, x, bud)) }
}

/// `f x` from compiled code. One step settles most calls here without the interpreter (no
/// spine, no nesting level): a constructor, `K`, a native intercept, compiled code or a
/// recorded partial (called on this native stack), or a memo hit.
extern "C" fn rt_call_dynamic(c: *mut JitCtx, f: u32, x: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe {
        let a = rt_enter(c);
        if let Some(r) = fast_apply(c, a, f, x) {
            return r;
        }
        let mut b = (*c).budget;
        let r = a.apply_nested(f, x, &mut b);
        rt_leave(c, b, r)
    }
}

/// `rt_call_dynamic`'s one-step cases; `None` leaves `f x` to the interpreter.
///
/// SAFETY: as `rt_enter`; `a` is `c`'s arena, entered.
unsafe fn fast_apply(c: *mut JitCtx, a: &mut Arena, f: u32, x: u32) -> Option<u32> {
    if (*c).budget <= 0 {
        return None;
    }
    if f != 0 && (f == a.tree_eq_id || f == a.machine_id) {
        let r = a.susp(f, x);
        (*c).refresh_from(a);
        return Some(r);
    }
    let r = match a.node(f) {
        Node::Leaf => a.stem(x),
        Node::Stem(l) => a.fork(l, x),
        Node::Susp(sf, sa) if sf != 0 && sf == a.tree_eq_id => {
            let mut b = (*c).budget;
            let r = a.equal(sa, x, &mut b).map(|e| if e { a.tt } else { a.ff });
            return Some(rt_leave(c, b, r));
        }
        Node::Susp(..) => return None,
        Node::Fork(l, r) if matches!(a.node(l), Node::Leaf) => {
            (*c).budget -= 1;
            return Some(r);
        }
        Node::Fork(..) => {
            if (*c).depth < MAX_NATIVE_DEPTH {
                if let Some(plan) = a.native_plan(f, x, 0) {
                    return Some(match plan {
                        Plan::Value(v) => {
                            (*c).refresh_from(a);
                            v
                        }
                        Plan::Call { fnp, args, k, pap_of, .. } => {
                            let r = call_native(c, fnp, &args[..k]);
                            if let Some(g) = pap_of.filter(|_| (*c).halt == 0) {
                                let a = &mut *(*c).arena;
                                a.pap_record(r, g, &[x]);
                            }
                            r
                        }
                    });
                }
            }
            let r = a.memo_lookup(f, x)?;
            (*c).stats[ST_MEMO_HITS] += 1;
            return Some(r);
        }
    };
    (*c).refresh_from(a);
    Some(r)
}

/// Call native `fnp` on `args` (its exact arity) from a runtime helper, on this native stack.
///
/// SAFETY: `c` is the live context; `fnp` is finalized code taking `args.len()` arguments.
unsafe fn call_native(c: *mut JitCtx, fnp: *const u8, args: &[u32]) -> u32 {
    let tramp = (*(*c).arena).jit.native.tramp(args.len());
    (*c).depth += 1;
    (*c).stats[0] += 1;
    let r = tramp(c, fnp, args.as_ptr());
    (*c).depth -= 1;
    let a = rt_enter(c);
    (*c).refresh_from(a);
    r
}

extern "C" fn rt_memo_put(c: *mut JitCtx, f: u32, x: u32, r: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe {
        let a = &mut *(*c).arena;
        if !a.memo.records_costs() {
            a.memo.insert(f, x, r, 0, 0, 0);
        }
        (*c).refresh_from(a);
    }
    0
}

extern "C" fn rt_memo2_put(c: *mut JitCtx, f: u32, x: u32, y: u32, r: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe {
        let a = &mut *(*c).arena;
        if let Some(m) = a.jit.memo2.as_mut() {
            m.put(f, x, y, r);
        }
    }
    0
}

extern "C" fn rt_reopt(c: *mut JitCtx, h: u32) -> u32 {
    // SAFETY: see `rt_enter`.
    unsafe {
        let a = rt_enter(c);
        a.jit_reopt(h);
        (*c).refresh_from(a);
    }
    0
}

/// `target args…` where the inline path could not call native code: compile `target` if
/// it is new, then call its code here (if the stack allows) or hand it to the interpreter.
extern "C" fn rt_call_direct_slow(c: *mut JitCtx, target: u32, args: *const u32, n: u32) -> u32 {
    // SAFETY: see `rt_enter`; `args` points at `n` handles in the caller's frame.
    unsafe {
        let args = std::slice::from_raw_parts(args, n as usize).to_vec();
        let a = rt_enter(c);
        if a.native_ok() {
            a.native_tier_up(target);
        }
        let code = a.native_code(target, args.len());
        (*c).refresh_from(a);
        if let Some(fnp) = code {
            if (*c).depth < MAX_NATIVE_DEPTH {
                return call_native(c, fnp, &args);
            }
        }
        interp_op(c, |a, b| a.apply_chain(target, &args, b))
    }
}

/// Out of tail fuel: probe `f args…` in the interpreter (which sees every loop) for a few
/// steps. Its result or loop verdict stands; otherwise the fuel refills and the caller's
/// tail call goes ahead (returns 0).
extern "C" fn rt_tail_probe(c: *mut JitCtx, f: u32, args: *const u32, n: u32) -> u32 {
    // SAFETY: see `rt_enter`; `args` points at `n` handles in the caller's frame.
    unsafe {
        let args = std::slice::from_raw_parts(args, n as usize).to_vec();
        let a = rt_enter(c);
        let have = (*c).budget;
        let start = PROBE_BUDGET.min(have);
        let mut pb = start;
        let r = a.detached(|a| a.apply_chain(f, &args, &mut pb));
        let used = start - pb;
        let out = match r {
            Ok(v) => {
                a.interactions += used as u64;
                Ok(v)
            }
            Err(Halt::Loop) => Err(Halt::Loop),
            Err(Halt::Budget) if start == have => Err(Halt::Budget),
            Err(Halt::Budget) => {
                (*c).tail_fuel = TAIL_FUEL;
                return rt_leave(c, have, Ok(0));
            }
        };
        rt_leave(c, have - used, out)
    }
}

/// Run `entry` (`f`'s native one-argument entry) on `x`: the interpreter's way in. When
/// `f` takes more arguments, the partial it returns is remembered (see `Pap`).
pub(crate) fn run_entry(a: &mut Arena, f: u32, entry: *const u8, x: u32, budget: &mut i64) -> R {
    let r = run_code(a, entry, &[x], budget);
    if let Ok(p) = r {
        if a.slot_index(f).is_some_and(|i| a.jit.slots[i].sat_arity > 1) {
            a.pap_record(p, f, &[x]);
        }
    }
    r
}

/// Run native code `fnp` on `args` (its exact arity) from Rust.
pub(crate) fn run_code(a: &mut Arena, fnp: *const u8, args: &[u32], budget: &mut i64) -> R {
    let tramp = a.jit.native.tramp(args.len());
    let saved_depth = a.jit.native_depth;
    a.jit.depth += 1;
    let mut ctx = JitCtx::new(a, *budget);
    ctx.stats[0] = 1;
    let p: *mut JitCtx = &mut ctx;
    // SAFETY: `fnp` is finalized native code taking `args.len()` arguments; `ctx` lives
    // across the call, and `a` is not touched until it returns.
    let r = unsafe { tramp(p, fnp, args.as_ptr()) };
    a.jit.depth -= 1;
    a.jit.native_depth = saved_depth;
    a.interactions += (ctx.budget_mark - ctx.budget).max(0) as u64;
    *budget = ctx.budget;
    let s = &mut a.jit.stats;
    s.entries += ctx.stats[0];
    s.self_loops += ctx.stats[ST_SELF_LOOPS];
    s.direct_calls += ctx.stats[ST_DIRECT];
    s.dynamic_calls += ctx.stats[ST_DYNAMIC];
    s.pic_hits += ctx.stats[ST_PIC_HITS];
    s.memo_hits += ctx.stats[ST_MEMO_HITS];
    match ctx.halt {
        0 => Ok(r),
        1 => Err(Halt::Budget),
        _ => Err(Halt::Loop),
    }
}

// ── modules ──

/// A Cranelift JIT module for the host.
pub(crate) struct NativeBackend {
    module: JITModule,
    builder_ctx: FunctionBuilderContext,
}

fn err(e: impl std::fmt::Display) -> String {
    e.to_string()
}

fn code_conv() -> CallConv {
    if TAIL_CALLS {
        CallConv::Tail
    } else {
        CallConv::SystemV
    }
}

fn sig(conv: CallConv, params: &[Type], ret: Type) -> Signature {
    let mut s = Signature::new(conv);
    s.params.extend(params.iter().map(|&t| AbiParam::new(t)));
    s.returns.push(AbiParam::new(ret));
    s
}

/// A compiled function of `k` arguments.
fn code_sig(k: usize) -> Signature {
    let mut p = vec![I64];
    p.extend(std::iter::repeat_n(I32, k));
    sig(code_conv(), &p, I32)
}

impl NativeBackend {
    /// A module compiling at `opt_level` (`"none"` for tier 1, `"speed"` for tier 2).
    pub(crate) fn new(opt_level: &str) -> Result<Self, String> {
        let mut flags = settings::builder();
        flags.set("use_colocated_libcalls", "false").map_err(err)?;
        flags.set("is_pic", "false").map_err(err)?;
        flags.set("opt_level", opt_level).map_err(err)?;
        // x64 `return_call` needs frame pointers (cranelift 0.138)
        flags.set("preserve_frame_pointers", "true").map_err(err)?;
        flags.set("enable_verifier", if cfg!(debug_assertions) { "true" } else { "false" }).map_err(err)?;
        let isa = cranelift_native::builder().map_err(err)?.finish(settings::Flags::new(flags)).map_err(err)?;
        let builder = JITBuilder::with_isa(isa, cranelift_module::default_libcall_names());
        Ok(NativeBackend { module: JITModule::new(builder), builder_ctx: FunctionBuilderContext::new() })
    }

    /// Unmap every function compiled here.
    ///
    /// SAFETY: no pointer into this module's code may be called afterwards.
    unsafe fn free(self) {
        self.module.free_memory();
    }

    /// Compile `|x| x + k`: the smallest function that exercises declare, build, define,
    /// finalize and call.
    pub(crate) fn compile_add(&mut self, k: u32) -> Result<extern "C" fn(u32) -> u32, String> {
        let mut sig = self.module.make_signature();
        sig.params.push(AbiParam::new(types::I32));
        sig.returns.push(AbiParam::new(types::I32));
        let id = self.module.declare_anonymous_function(&sig).map_err(err)?;
        let mut ctx = self.module.make_context();
        ctx.func.signature = sig;
        let target = self.module.target_config();
        {
            let mut b = FunctionBuilder::new(&mut ctx.func, &mut self.builder_ctx);
            let block = b.create_block();
            b.append_block_params_for_function_params(block);
            b.switch_to_block(block);
            b.seal_block(block);
            let x = b.block_params(block)[0];
            let r = b.ins().iadd_imm_u(x, k as i64);
            b.ins().return_(&[r]);
            b.finalize(target);
        }
        self.module.define_function(id, &mut ctx).map_err(err)?;
        self.module.clear_context(&mut ctx);
        self.module.finalize_definitions().map_err(err)?;
        let code = self.module.get_finalized_function(id);
        // SAFETY: `code` was just finalized with exactly this signature (i32 -> i32, the
        // platform's default call convention) and lives as long as `self.module`.
        Ok(unsafe { std::mem::transmute::<*const u8, extern "C" fn(u32) -> u32>(code) })
    }

    /// The SystemV trampolines `tramp_k(ctx, fn, args)` for `k = 1..=MAX_ARGS`.
    fn trampolines(&mut self) -> Result<[usize; MAX_ARGS + 1], String> {
        let target = self.module.target_config();
        let mut ids: Vec<FuncId> = Vec::new();
        for k in 1..=MAX_ARGS {
            let s = sig(CallConv::SystemV, &[I64, I64, I64], I32);
            let id = self.module.declare_anonymous_function(&s).map_err(err)?;
            let mut ctx = self.module.make_context();
            ctx.func.signature = s;
            {
                let mut b = FunctionBuilder::new(&mut ctx.func, &mut self.builder_ctx);
                let block = b.create_block();
                b.append_block_params_for_function_params(block);
                b.switch_to_block(block);
                b.seal_block(block);
                let p = b.block_params(block).to_vec();
                let mut args = vec![p[0]];
                for i in 0..k {
                    args.push(b.ins().load(I32, MemFlagsData::trusted(), p[2], (4 * i) as i32));
                }
                let callee_sig = b.import_signature(code_sig(k));
                let call = b.ins().call_indirect(callee_sig, p[1], &args);
                let r = b.inst_results(call)[0];
                b.ins().return_(&[r]);
                b.finalize(target);
            }
            self.module.define_function(id, &mut ctx).map_err(err)?;
            self.module.clear_context(&mut ctx);
            ids.push(id);
        }
        self.module.finalize_definitions().map_err(err)?;
        let mut out = [0usize; MAX_ARGS + 1];
        for (k, id) in ids.into_iter().enumerate() {
            out[k + 1] = self.module.get_finalized_function(id) as usize;
        }
        Ok(out)
    }

    fn define(&mut self, arena: &Arena, h: u32, f: &IrFunc, pics: *mut PicSlot, tier: u8) -> Result<FuncId, String> {
        let s = code_sig(f.arity);
        let id = self.module.declare_anonymous_function(&s).map_err(err)?;
        let mut ctx = self.module.make_context();
        ctx.func.signature = s;
        let target = self.module.target_config();
        {
            let b = FunctionBuilder::new(&mut ctx.func, &mut self.builder_ctx);
            let mut g = Gen::new(b, arena, h, f, pics, tier);
            g.build();
            g.b.finalize(target);
        }
        self.module.define_function(id, &mut ctx).map_err(|e| format!("{e:?}"))?;
        self.module.clear_context(&mut ctx);
        Ok(id)
    }
}

/// Address bits of the partial-application cache.
const PAP_BITS: u32 = 12;

/// A partial application the native tier built: `p` is the tree of `f args[..n]`, short of
/// `f`'s saturated arity. The interpreter feeds arguments one at a time, so this is how its
/// curried calls reach the saturated native function (and its loops) at the last argument.
#[derive(Clone, Copy, Default)]
struct Pap {
    p: u32,
    f: u32,
    n: u32,
    args: [u32; MAX_ARGS - 1],
}

/// How to run an application natively (`Arena::native_plan`).
pub(crate) enum Plan {
    /// The next partial, built from a template (no code runs).
    Value(u32),
    /// Call `fnp` on `args[..k]`; `args[..have]` are filled, the caller supplies the rest
    /// (arguments already waiting on its stack). `pap_of`: record the result as a partial of
    /// that function applied to the one argument.
    Call { fnp: *const u8, args: [u32; MAX_ARGS], have: usize, k: usize, pap_of: Option<u32> },
}

/// What the native tier keeps per compiled handle.
struct Rec {
    /// Some of its code lives in the scoped module.
    scoped: bool,
    deps: Vec<u32>,
    /// Inline-cache arrays its code (any tier) points into.
    pics: Vec<Box<[PicSlot]>>,
    entry_1: *const u8,
    sat_fn: *const u8,
    sat_arity: u8,
    ext_fn: *const u8,
    ext_arity: u8,
    reopt_tried: bool,
}

/// Machine code produced for one `Compiled`.
struct Built {
    entry: *const u8,
    sat: *const u8,
    ext: *const u8,
    pics: Option<Box<[PicSlot]>>,
}

/// The native tier's modules and records (the dispatch table is `JitState::slots`).
#[derive(Default)]
pub(crate) struct NativeJit {
    /// Code that can never be invalidated (and the trampolines), per tier (1, 2).
    base: [Option<NativeBackend>; 2],
    /// Code that depends on a handle an open scope may free, per tier.
    scoped: [Option<NativeBackend>; 2],
    tramps: [usize; MAX_ARGS + 1],
    recs: FxHashMap<u32, Rec>,
    /// Handles native compilation was tried on.
    pub(crate) tried: FxHashSet<u32>,
    /// The host ISA is unsupported: never try again.
    broken: bool,
    /// Direct-mapped by `p` (empty until the first partial is recorded).
    paps: Vec<Pap>,
}

/// Cranelift's optimization level per tier.
const OPT_LEVEL: [&str; 2] = ["none", "speed"];

impl NativeJit {
    fn tramp(&self, k: usize) -> Tramp {
        debug_assert!(self.tramps[k] != 0, "trampolines exist once anything is compiled");
        // SAFETY: `tramps[k]` is the finalized SystemV trampoline for arity `k` in the
        // permanent module.
        unsafe { std::mem::transmute::<usize, Tramp>(self.tramps[k]) }
    }

    fn ensure_base(&mut self) -> Result<(), String> {
        if self.base[0].is_none() {
            let mut be = NativeBackend::new(OPT_LEVEL[0]).inspect_err(|_| self.broken = true)?;
            self.tramps = be.trampolines()?;
            self.base[0] = Some(be);
        }
        Ok(())
    }

    /// Whether a scoped module (of either tier) holds code.
    pub(crate) fn has_scoped_module(&self) -> bool {
        self.scoped.iter().any(Option::is_some)
    }

    fn compile(&mut self, arena: &Arena, c: &Compiled, tier: u8, scoped: bool) -> Result<Built, String> {
        self.ensure_base()?;
        let t = (tier.clamp(1, 2) - 1) as usize;
        let modules = if scoped { &mut self.scoped } else { &mut self.base };
        if modules[t].is_none() {
            modules[t] = Some(NativeBackend::new(OPT_LEVEL[t])?);
        }
        let ne = c.entry.num_pic_slots as usize;
        let ns = c.sat.as_ref().map_or(0, |s| s.num_pic_slots as usize);
        let nx = c.ext.as_ref().map_or(0, |s| s.num_pic_slots as usize);
        let mut pics = (tier == 1 && ne + ns + nx > 0).then(|| vec![PicSlot::default(); ne + ns + nx].into_boxed_slice());
        let base_ptr = pics.as_mut().map_or(std::ptr::null_mut(), |p| p.as_mut_ptr());
        let at = |off: usize, n: usize| if n > 0 && !base_ptr.is_null() { base_ptr.wrapping_add(off) } else { std::ptr::null_mut() };
        let (pe, ps, px) = (at(0, ne), at(ne, ns), at(ne + ns, nx));
        let be = modules[t].as_mut().expect("module exists");
        let e = be.define(arena, c.handle, &c.entry, pe, tier)?;
        let s = match &c.sat {
            Some(f) => Some(be.define(arena, c.handle, f, ps, tier)?),
            None => None,
        };
        let x = match &c.ext {
            Some(f) => Some(be.define(arena, c.handle, f, px, tier)?),
            None => None,
        };
        be.module.finalize_definitions().map_err(err)?;
        let get = |id: Option<FuncId>| id.map_or(std::ptr::null(), |id| be.module.get_finalized_function(id));
        Ok(Built { entry: be.module.get_finalized_function(e), sat: get(s), ext: get(x), pics })
    }

    /// Drop the code of freed handles and of code baking in a freed handle; free the
    /// scoped modules once nothing in them is reachable.
    pub(crate) fn retain(&mut self, slots: &mut [NativeSlot], live: &impl Fn(u32) -> bool) {
        let mut dropped = Vec::new();
        self.recs.retain(|&h, r| {
            let keep = live(h) && r.deps.iter().all(|&d| live(d));
            if !keep {
                dropped.push(h);
            }
            keep
        });
        let mask = slots.len().saturating_sub(1);
        for h in dropped {
            if let Some(s) = slots.get_mut(h as usize & mask) {
                if s.handle == h {
                    *s = NativeSlot::default();
                }
            }
            self.tried.remove(&h);
        }
        self.tried.retain(|&h| live(h));
        for e in self.paps.iter_mut() {
            if e.p != 0 && !(live(e.p) && live(e.f) && e.args[..e.n as usize].iter().all(|&x| live(x))) {
                *e = Pap::default();
            }
        }
        if !self.recs.values().any(|r| r.scoped) {
            for be in self.scoped.iter_mut().filter_map(Option::take) {
                // SAFETY: no record (so no slot) points into the scoped modules any more, and
                // `end_scope` runs between reductions, so no native frame is live.
                unsafe { be.free() };
            }
        }
    }

    pub(crate) fn live_scoped(&self) -> usize {
        self.recs.values().filter(|r| r.scoped).count()
    }
}

/// Calls a lifted handle must reach before Cranelift compiles it: `base` (the lift point)
/// scaled by its statement count, 32 calls a statement at the default `base = 1024` (up to
/// 32 statements at 1024, a 300-statement one at 9600, at most 16384): compiling costs
/// tens of microseconds a statement, which a call or two of saved dispatch does not repay.
pub(crate) fn compile_at(stmts: usize, base: u32) -> u32 {
    let b = base as u64;
    (stmts as u64 * b / 32).clamp(b, 16 * b).min(u32::MAX as u64) as u32
}

impl Arena {
    /// Native code for `h` taking exactly `n` arguments, from its slot or (for a handle
    /// whose slot collided) its record.
    pub(crate) fn native_code(&self, h: u32, n: usize) -> Option<*const u8> {
        let r = self.jit.native.recs.get(&h)?;
        let p = if n == 1 {
            r.entry_1
        } else if n == r.sat_arity as usize {
            r.sat_fn
        } else if n == r.ext_arity as usize {
            r.ext_fn
        } else {
            std::ptr::null()
        };
        (!p.is_null()).then_some(p)
    }

    /// Tier-up from heat: lift `f` once it has `tier_up_calls` calls, compile it once it has
    /// `compile_at` calls for its size (a trivial lift never). `true` when `f` has native code.
    pub(crate) fn native_tier_up(&mut self, f: u32) -> bool {
        let t = self.jit.tier_up_calls;
        if t == 0 {
            return false;
        }
        let calls = self.heat_calls(f);
        if calls < t {
            return false;
        }
        if self.jit.native.tried.contains(&f) {
            return self.jit.native.recs.contains_key(&f);
        }
        let c = match self.jit.code.get(&f) {
            Some(c) => c.clone(),
            None if self.jit.native.broken || !self.native_eligible(f) || self.jit.tried.contains(&f) => {
                self.jit.native.tried.insert(f);
                return false;
            }
            None => {
                let t0 = std::time::Instant::now();
                let c = self.jit_compile(f);
                self.jit.stats.compile_ns += t0.elapsed().as_nanos() as u64;
                match c {
                    Some(c) => c,
                    None => {
                        self.jit.native.tried.insert(f);
                        return false;
                    }
                }
            }
        };
        if c.trivial() {
            self.jit.native.tried.insert(f);
            return false;
        }
        calls >= compile_at(c.stmt_count(), t) && self.jit_compile_native(f)
    }

    /// An S or triage fork whose operator is no suspension (the native dispatch runs before
    /// the interpreter would force one), and not a native-intercepted handle.
    fn native_eligible(&self, h: u32) -> bool {
        let native = |x: u32| x != 0 && (x == self.tree_eq_id || x == self.machine_id);
        match self.node(h) {
            Node::Fork(a, _) => matches!(self.node(a), Node::Stem(_) | Node::Fork(..)) && !native(h),
            _ => false,
        }
    }

    /// Lift `h` and compile it to machine code (once). `true` when it has native code.
    pub(crate) fn jit_compile_native(&mut self, h: u32) -> bool {
        if self.jit.native.recs.contains_key(&h) {
            return true;
        }
        if self.jit.native.broken || !self.jit.native.tried.insert(h) || !self.native_eligible(h) {
            return false;
        }
        let t0 = std::time::Instant::now();
        let ok = match &self.jit_compile(h) {
            Some(c) => self.native_install(c, 1).is_ok(),
            None => false,
        };
        self.jit.stats.compile_ns += t0.elapsed().as_nanos() as u64;
        if ok {
            self.jit.stats.native_compiled += 1;
        }
        ok
    }

    /// Compile `c` at `tier` and point its slot at the new code.
    pub(crate) fn native_install(&mut self, c: &Compiled, tier: u8) -> Result<(), String> {
        let floor = self.scope_floor();
        let scoped = c.deps.iter().any(|&d| d >= floor);
        let mut nj = std::mem::take(&mut self.jit.native);
        let built = nj.compile(self, c, tier, scoped);
        self.jit.native = nj;
        let built = built?;
        if [Some(&c.entry), c.sat.as_ref(), c.ext.as_ref()].into_iter().flatten().any(|f| f.use_memo && f.arity == 2) {
            self.jit.memo2.get_or_insert_with(Default::default);
        }
        let h = c.handle;
        let sat_arity = if built.sat.is_null() { 0 } else { c.arity() as u8 };
        let ext_arity = if built.ext.is_null() { 0 } else { c.sig.ext as u8 };
        let (pic_ptr, pic_len) = match &built.pics {
            Some(p) => (p.as_ptr() as *mut PicSlot, p.len() as u32),
            None => (std::ptr::null_mut(), 0),
        };
        let rec = self.jit.native.recs.entry(h).or_insert(Rec {
            scoped: false,
            deps: Vec::new(),
            pics: Vec::new(),
            entry_1: std::ptr::null(),
            sat_fn: std::ptr::null(),
            sat_arity: 0,
            ext_fn: std::ptr::null(),
            ext_arity: 0,
            reopt_tried: false,
        });
        rec.scoped |= scoped;
        rec.deps = c.deps.clone();
        rec.entry_1 = built.entry;
        rec.sat_fn = built.sat;
        rec.sat_arity = sat_arity;
        rec.ext_fn = built.ext;
        rec.ext_arity = ext_arity;
        rec.pics.extend(built.pics);
        if let Some(i) = self.slot_for(h) {
            let s = &mut self.jit.slots[i];
            let fresh = s.handle != h;
            s.handle = h;
            s.entry_1 = built.entry;
            s.sat_fn = built.sat;
            s.sat_arity = sat_arity;
            s.ext_fn = built.ext;
            s.ext_arity = ext_arity;
            s.tier = tier;
            if tier == 1 || fresh {
                s.exec_count = 0;
                s.pic_ptr = pic_ptr;
                s.pic_len = pic_len;
            }
        }
        Ok(())
    }

    /// The slot index `h` owns (taking an empty one, doubling the table on a collision), or
    /// `None` when the table is at its largest and the slot is taken.
    fn slot_for(&mut self, h: u32) -> Option<usize> {
        if self.jit.slots.is_empty() {
            self.jit.slots = vec![NativeSlot::default(); 1 << START_SLOT_BITS];
        }
        loop {
            let i = h as usize & (self.jit.slots.len() - 1);
            let other = self.jit.slots[i].handle;
            if other == 0 || other == h {
                return Some(i);
            }
            if self.jit.slots.len() >= 1 << MAX_SLOT_BITS {
                return None;
            }
            let old = std::mem::take(&mut self.jit.slots);
            let mut grown = vec![NativeSlot::default(); old.len() * 2];
            let mask = grown.len() - 1;
            for s in old.into_iter().filter(|s| s.handle != 0) {
                let j = s.handle as usize & mask;
                if grown[j].handle == 0 {
                    grown[j] = s;
                }
            }
            self.jit.slots = grown;
        }
    }

    /// Tier 2: recompile `h` with each strongly monomorphic call site guarded on its callee
    /// and called directly, then swap the slot to the new code.
    pub(crate) fn jit_reopt(&mut self, h: u32) {
        let Some(rec) = self.jit.native.recs.get_mut(&h) else { return };
        if rec.reopt_tried {
            return;
        }
        rec.reopt_tried = true;
        let Some(i) = self.slot_index(h) else { return };
        let slot = self.jit.slots[i];
        if slot.tier != 1 || slot.pic_ptr.is_null() {
            return;
        }
        let t0 = std::time::Instant::now();
        // SAFETY: `pic_ptr`/`pic_len` describe a PIC array owned by `h`'s record.
        let pics: Vec<PicSlot> = unsafe { std::slice::from_raw_parts(slot.pic_ptr, slot.pic_len as usize) }.to_vec();
        let Some(c) = self.jit.code.get(&h).cloned() else { return };
        let ne = c.entry.num_pic_slots as usize;
        let ns = c.sat.as_ref().map_or(0, |s| s.num_pic_slots as usize);
        let mut hints = [FxHashMap::default(), FxHashMap::default(), FxHashMap::default()];
        for (k, p) in pics.iter().enumerate() {
            let mono = p.target != 0 && p.hits >= 64 && (p.misses as u64) * 16 < p.hits as u64;
            if mono && self.jit_compile_native(p.target) {
                let (side, site) = if k < ne {
                    (0, k)
                } else if k < ne + ns {
                    (1, k - ne)
                } else {
                    (2, k - ne - ns)
                };
                hints[side].insert(site as u16, p.target);
            }
        }
        if hints.iter().all(|m| m.is_empty()) {
            return;
        }
        let c2 = lift::compile_with_hints(self, &c, &hints);
        if self.native_install(&c2, 2).is_ok() {
            self.jit.stats.reoptimized += 1;
        }
        self.jit.stats.compile_ns += t0.elapsed().as_nanos() as u64;
    }

    #[inline]
    fn pap_index(p: u32) -> usize {
        (p.wrapping_mul(0x9E37_79B1) >> (32 - PAP_BITS)) as usize
    }

    pub(crate) fn pap_record(&mut self, p: u32, f: u32, args: &[u32]) {
        if args.len() >= MAX_ARGS {
            return;
        }
        let paps = &mut self.jit.native.paps;
        if paps.is_empty() {
            *paps = vec![Pap::default(); 1 << PAP_BITS];
        }
        let mut e = Pap { p, f, n: args.len() as u32, args: [0; MAX_ARGS - 1] };
        e.args[..args.len()].copy_from_slice(args);
        paps[Self::pap_index(p)] = e;
    }

    /// How to run `f x` natively, with up to `avail` more arguments already waiting (values,
    /// so taking them early evaluates nothing early): the longest of `f`'s functions those
    /// arguments saturate. `f` is a compiled handle (the one-argument entry, whose partial is
    /// then recorded), or a recorded partial of one (its saturated or extended function, else
    /// the next partial from its template). Partials are recorded only below the pure arity:
    /// past it a partial has done work, which only stack arguments may skip.
    #[inline]
    pub(crate) fn native_plan(&mut self, f: u32, x: u32, avail: usize) -> Option<Plan> {
        let mut args = [0u32; MAX_ARGS];
        args[0] = x;
        if let Some(i) = self.slot_index(f) {
            let s = &self.jit.slots[i];
            if s.entry_1.is_null() {
                return None;
            }
            for (fnp, k) in [(s.ext_fn, s.ext_arity as usize), (s.sat_fn, s.sat_arity as usize)] {
                if !fnp.is_null() && k > 1 && k - 1 <= avail {
                    return Some(Plan::Call { fnp, args, have: 1, k, pap_of: None });
                }
            }
            let pap_of = (s.sat_arity > 1).then_some(f);
            return Some(Plan::Call { fnp: s.entry_1, args, have: 1, k: 1, pap_of });
        }
        let e = *self.jit.native.paps.get(Self::pap_index(f))?;
        if e.p != f || f == 0 {
            return None;
        }
        let n = e.n as usize;
        args[..n].copy_from_slice(&e.args[..n]);
        args[n] = x;
        let have = n + 1;
        let r = self.jit.native.recs.get(&e.f)?;
        for (fnp, k) in [(r.ext_fn, r.ext_arity as usize), (r.sat_fn, r.sat_arity as usize)] {
            if !fnp.is_null() && k >= have && k - have <= avail {
                return Some(Plan::Call { fnp, args, have, k, pap_of: None });
            }
        }
        if have >= r.sat_arity as usize {
            return None;
        }
        let c = self.jit.code.get(&e.f)?.clone();
        let v = self.instantiate(c.sig.templates.get(have - 1)?, &args[..have])?;
        self.pap_record(v, e.f, &args[..have]);
        Some(Plan::Value(v))
    }

    /// A template (a pure partial over parameter registers) with `args` for the parameters,
    /// interned. `None` for one that needs runtime forcing.
    fn instantiate(&mut self, v: &lift::SymVal, args: &[u32]) -> Option<u32> {
        use lift::SymVal;
        Some(match v {
            SymVal::Reg(r) => *args.get(r.0 as usize)?,
            SymVal::Const(h) => *h,
            SymVal::VStem(c) => {
                let c = self.instantiate(c, args)?;
                self.stem(c)
            }
            SymVal::VFork(l, r) => {
                let l = self.instantiate(l, args)?;
                let r = self.instantiate(r, args)?;
                self.fork(l, r)
            }
            SymVal::Partial(t, a) => {
                if *t == self.tree_eq_id || *t == self.machine_id {
                    return None;
                }
                let vals = a.iter().map(|v| self.instantiate(v, args)).collect::<Option<Vec<u32>>>()?;
                let tc = self.jit.code.get(t)?.clone();
                let tm = tc.sig.templates.get(vals.len().checked_sub(1)?)?;
                self.instantiate(tm, &vals)?
            }
            SymVal::Forced(_) => return None,
        })
    }

    pub(crate) fn has_paps(&self) -> bool {
        !self.jit.native.paps.is_empty()
    }

    pub(crate) fn slot_index(&self, h: u32) -> Option<usize> {
        let n = self.jit.slots.len();
        let i = h as usize & n.checked_sub(1)?;
        (self.jit.slots[i].handle == h).then_some(i)
    }

    /// `f args…` with `f`'s native code (the extended or saturated function when `args`
    /// saturate it, else the one-argument entry and the interpreter for the rest). Tests'
    /// direct route.
    pub(crate) fn native_call(&mut self, f: u32, args: &[u32], budget: &mut i64) -> Option<R> {
        if !self.jit_compile_native(f) {
            return None;
        }
        let k = match self.jit.native.recs.get(&f) {
            Some(r) if r.ext_arity > 1 && args.len() >= r.ext_arity as usize => r.ext_arity as usize,
            Some(r) if r.sat_arity > 1 && args.len() >= r.sat_arity as usize => r.sat_arity as usize,
            _ => 1,
        };
        let fnp = self.native_code(f, k)?;
        let tramp = self.jit.native.tramp(k);
        let mut ctx = JitCtx::new(self, *budget);
        let p: *mut JitCtx = &mut ctx;
        // SAFETY: `fnp` takes `k` arguments; `ctx` lives across the call.
        let r = unsafe { tramp(p, fnp, args.as_ptr()) };
        self.interactions += (ctx.budget_mark - ctx.budget).max(0) as u64;
        *budget = ctx.budget;
        let mut v = match ctx.halt {
            0 => r,
            1 => return Some(Err(Halt::Budget)),
            _ => return Some(Err(Halt::Loop)),
        };
        for &x in &args[k..] {
            v = match self.reduce(v, x, budget) {
                Ok(v) => v,
                e => return Some(e),
            };
        }
        Some(Ok(v))
    }
}

// ── code generation ──

const NO: &[BlockArg] = &[];

fn fl() -> MemFlagsData {
    MemFlagsData::trusted()
}

/// Lowers one `IrFunc` (handle `h`'s entry or saturated function) into a Cranelift function.
struct Gen<'a, 'b> {
    b: FunctionBuilder<'b>,
    arena: &'a Arena,
    f: &'a IrFunc,
    h: u32,
    tier: u8,
    pics: *mut PicSlot,
    ctx: Value,
    vars: Vec<Variable>,
    blocks: Vec<Block>,
    halt_ret: Block,
    budget_out: Block,
    loop_out: Block,
    code_sigs: [Option<SigRef>; MAX_ARGS + 1],
    helper_sigs: FxHashMap<usize, SigRef>,
    iter: Option<Variable>,
    checkpoint: Vec<Variable>,
    /// The original arguments, for the memo write on return (empty: no memo).
    orig: Vec<Variable>,
    /// Arguments the memo is keyed on: 0 none, 1 the apply memo, 2 the two-argument cache.
    memo: usize,
    args_slot: Option<StackSlot>,
}

impl<'a, 'b> Gen<'a, 'b> {
    fn new(mut b: FunctionBuilder<'b>, arena: &'a Arena, h: u32, f: &'a IrFunc, pics: *mut PicSlot, tier: u8) -> Self {
        let vars = (0..f.num_regs).map(|_| b.declare_var(I32)).collect();
        let start = b.create_block();
        b.append_block_params_for_function_params(start);
        let blocks = (0..f.blocks.len()).map(|_| b.create_block()).collect();
        let halt_ret = b.create_block();
        let budget_out = b.create_block();
        let loop_out = b.create_block();
        for blk in [halt_ret, budget_out, loop_out] {
            b.set_cold_block(blk);
        }
        b.switch_to_block(start);
        let ctx = b.block_params(start)[0];
        Gen {
            b,
            arena,
            f,
            h,
            tier,
            pics,
            ctx,
            vars,
            blocks,
            halt_ret,
            budget_out,
            loop_out,
            code_sigs: [None; MAX_ARGS + 1],
            helper_sigs: FxHashMap::default(),
            iter: None,
            checkpoint: Vec::new(),
            orig: Vec::new(),
            memo: if f.use_memo && f.arity <= 2 { f.arity } else { 0 },
            args_slot: None,
        }
    }

    // ── small builders ──

    fn ctx_ld(&mut self, ty: Type, off: i32) -> Value {
        self.b.ins().load(ty, fl(), self.ctx, off)
    }
    fn ctx_st(&mut self, v: Value, off: i32) {
        self.b.ins().store(fl(), v, self.ctx, off);
    }
    fn stat(&mut self, i: usize) {
        let off = OFF_STATS + 8 * i as i32;
        let v = self.ctx_ld(I64, off);
        let v = self.b.ins().iadd_imm_s(v, 1);
        self.ctx_st(v, off);
    }
    fn new_block(&mut self, cold: bool) -> Block {
        let blk = self.b.create_block();
        if cold {
            self.b.set_cold_block(blk);
        }
        blk
    }
    fn reg(&mut self, r: VReg) -> Value {
        self.b.use_var(self.vars[r.0 as usize])
    }
    fn set(&mut self, r: VReg, v: Value) {
        self.b.def_var(self.vars[r.0 as usize], v);
    }

    fn code_sig(&mut self, k: usize) -> SigRef {
        if let Some(s) = self.code_sigs[k] {
            return s;
        }
        let s = self.b.import_signature(code_sig(k));
        self.code_sigs[k] = Some(s);
        s
    }

    /// Call SystemV helper `fnp` with `ctx` and `args` (`ptr_args` marks i64 ones).
    fn helper(&mut self, fnp: usize, args: &[Value], ptr_arg: Option<usize>) -> Value {
        let key = args.len() * 16 + ptr_arg.map_or(0, |i| i + 1);
        let s = match self.helper_sigs.get(&key) {
            Some(&s) => s,
            None => {
                let mut p = vec![I64];
                p.extend((0..args.len()).map(|i| if ptr_arg == Some(i) { I64 } else { I32 }));
                let s = self.b.import_signature(sig(CallConv::SystemV, &p, I32));
                self.helper_sigs.insert(key, s);
                s
            }
        };
        let callee = self.b.ins().iconst(I64, fnp as i64);
        let mut all = vec![self.ctx];
        all.extend_from_slice(args);
        let call = self.b.ins().call_indirect(s, callee, &all);
        self.b.inst_results(call)[0]
    }

    /// Return 0 at once if the last call halted.
    fn check_halt(&mut self) {
        let h = self.ctx_ld(I32, OFF_HALT);
        let go = self.new_block(false);
        self.b.ins().brif(h, self.halt_ret, NO, go, NO);
        self.b.switch_to_block(go);
    }

    /// The packed word of handle `id`.
    fn load_word(&mut self, id: Value) -> Value {
        let bl = self.arena.base_len();
        let np = self.ctx_ld(I64, OFF_NODES);
        if bl == 0 {
            let i = self.b.ins().uextend(I64, id);
            let off = self.b.ins().ishl_imm_u(i, 3);
            let p = self.b.ins().iadd(np, off);
            return self.b.ins().load(I64, fl(), p, 0);
        }
        let w = self.b.declare_var(I64);
        let (in_base, over, join) = (self.new_block(false), self.new_block(false), self.new_block(false));
        let is_base = self.b.ins().icmp_imm_s(IntCC::UnsignedLessThan, id, bl as i64);
        self.b.ins().brif(is_base, in_base, NO, over, NO);
        self.b.switch_to_block(in_base);
        let bp = self.ctx_ld(I64, OFF_BASE);
        let i = self.b.ins().uextend(I64, id);
        let off = self.b.ins().ishl_imm_u(i, 3);
        let p = self.b.ins().iadd(bp, off);
        let v = self.b.ins().load(I64, fl(), p, 0);
        self.b.def_var(w, v);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(over);
        let rel = self.b.ins().iadd_imm_s(id, -(bl as i64));
        let i = self.b.ins().uextend(I64, rel);
        let off = self.b.ins().ishl_imm_u(i, 3);
        let p = self.b.ins().iadd(np, off);
        let v = self.b.ins().load(I64, fl(), p, 0);
        self.b.def_var(w, v);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(join);
        self.b.use_var(w)
    }

    /// `v`'s WHNF handle and word: a suspension goes through `rt_whnf` (cold).
    fn forced(&mut self, v: Value) -> (Value, Value) {
        let w = self.load_word(v);
        let t = self.b.ins().band_imm_u(w, 3);
        let is_susp = self.b.ins().icmp_imm_s(IntCC::Equal, t, 3);
        let (hv, wv) = (self.b.declare_var(I32), self.b.declare_var(I64));
        self.b.def_var(hv, v);
        self.b.def_var(wv, w);
        let (slow, join) = (self.new_block(true), self.new_block(false));
        self.b.ins().brif(is_susp, slow, NO, join, NO);
        self.b.switch_to_block(slow);
        let r = self.helper(rt_whnf as *const () as usize, &[v], None);
        self.check_halt();
        let w2 = self.load_word(r);
        self.b.def_var(hv, r);
        self.b.def_var(wv, w2);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(join);
        (self.b.use_var(hv), self.b.use_var(wv))
    }

    /// `tree_eq a b` as a bool: identity, then differing constructors (exact when neither is
    /// a suspension), else the structural compare. `b_tag`: `b`'s tag when it is a constant.
    fn eq_test(&mut self, a: Value, b: Value, b_tag: Option<u64>) -> Value {
        let res = self.b.declare_var(I8);
        let (yes, diff, no, slow, join) =
            (self.new_block(false), self.new_block(false), self.new_block(false), self.new_block(true), self.new_block(false));
        let same = self.b.ins().icmp(IntCC::Equal, a, b);
        self.b.ins().brif(same, yes, NO, diff, NO);
        self.b.switch_to_block(yes);
        let one = self.b.ins().iconst(I8, 1);
        self.b.def_var(res, one);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(diff);
        let wa = self.load_word(a);
        let ta = self.b.ins().band_imm_u(wa, 3);
        let a_ok = self.b.ins().icmp_imm_s(IntCC::NotEqual, ta, 3);
        match b_tag {
            Some(3) => {
                self.b.ins().jump(slow, NO);
            }
            Some(tb) => {
                let differ = self.b.ins().icmp_imm_s(IntCC::NotEqual, ta, tb as i64);
                let fast = self.b.ins().band(a_ok, differ);
                self.b.ins().brif(fast, no, NO, slow, NO);
            }
            None => {
                let wb = self.load_word(b);
                let tb = self.b.ins().band_imm_u(wb, 3);
                let b_ok = self.b.ins().icmp_imm_s(IntCC::NotEqual, tb, 3);
                let differ = self.b.ins().icmp(IntCC::NotEqual, ta, tb);
                let both = self.b.ins().band(a_ok, b_ok);
                let fast = self.b.ins().band(both, differ);
                self.b.ins().brif(fast, no, NO, slow, NO);
            }
        }
        self.b.switch_to_block(no);
        let zero = self.b.ins().iconst(I8, 0);
        self.b.def_var(res, zero);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(slow);
        let r = self.helper(rt_equal as *const () as usize, &[a, b], None);
        self.check_halt();
        let t = self.b.ins().icmp_imm_s(IntCC::NotEqual, r, 0);
        self.b.def_var(res, t);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(join);
        self.b.use_var(res)
    }

    /// The address of a scratch array holding `vals` (for the slow-call helpers).
    fn spill_args(&mut self, vals: &[Value]) -> Value {
        let ss = *self.args_slot.get_or_insert_with(|| {
            self.b.create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, (4 * MAX_ARGS) as u32, 2))
        });
        for (i, &v) in vals.iter().enumerate() {
            self.b.ins().stack_store(I64, v, ss, (4 * i) as i32);
        }
        self.b.ins().stack_addr(I64, ss, 0)
    }

    // ── calls ──

    /// The native function at slot `slot` (an i64 address) for `n` arguments, or 0.
    fn slot_fn(&mut self, slot: Value, n: usize) -> Value {
        if n == 1 {
            return self.b.ins().load(I64, fl(), slot, SL_ENTRY);
        }
        let fnp = self.b.ins().load(I64, fl(), slot, SL_SAT);
        let ar = self.b.ins().uload8(I32, fl(), slot, SL_ARITY);
        let fits = self.b.ins().icmp_imm_s(IntCC::Equal, ar, n as i64);
        let xp = self.b.ins().load(I64, fl(), slot, SL_EXT);
        let xar = self.b.ins().uload8(I32, fl(), slot, SL_EXT_ARITY);
        let xfits = self.b.ins().icmp_imm_s(IntCC::Equal, xar, n as i64);
        let zero = self.b.ins().iconst(I64, 0);
        let xp = self.b.ins().select(xfits, xp, zero);
        self.b.ins().select(fits, fnp, xp)
    }

    /// Look `callee` (an i32 handle) up in the slot table: its code for `n` arguments, or 0.
    fn lookup(&mut self, callee: Value, n: usize) -> Value {
        let res = self.b.declare_var(I64);
        let zero = self.b.ins().iconst(I64, 0);
        self.b.def_var(res, zero);
        let mask = self.ctx_ld(I32, OFF_SLOTS_MASK);
        let i = self.b.ins().band(callee, mask);
        let i = self.b.ins().uextend(I64, i);
        let off = self.b.ins().imul_imm_s(i, SLOT_SIZE);
        let sp = self.ctx_ld(I64, OFF_SLOTS);
        let slot = self.b.ins().iadd(sp, off);
        let owner = self.b.ins().load(I32, fl(), slot, SL_HANDLE);
        let mine = self.b.ins().icmp(IntCC::Equal, owner, callee);
        let (hit, join) = (self.new_block(false), self.new_block(false));
        self.b.ins().brif(mine, hit, NO, join, NO);
        self.b.switch_to_block(hit);
        let fnp = self.slot_fn(slot, n);
        self.b.def_var(res, fnp);
        self.b.ins().jump(join, NO);
        self.b.switch_to_block(join);
        self.b.use_var(res)
    }

    /// Call `callee` (`n = args.len()` arguments) through the slot table; `slow` is the
    /// helper call made when there is no native code (or no stack for it). Returns the
    /// result, or `None` after emitting a tail call (the block is finished).
    fn call_via_slots(&mut self, callee: Value, args: Vec<Value>, tail: bool, slow: &dyn Fn(&mut Self) -> Value) -> Option<Value> {
        let n = args.len();
        let retry = self.new_block(false);
        self.b.ins().jump(retry, NO);
        self.b.switch_to_block(retry);
        let fnp = self.lookup(callee, n);
        let (gate, slow_blk) = (self.new_block(false), self.new_block(true));
        self.b.ins().brif(fnp, gate, NO, slow_blk, NO);
        self.b.switch_to_block(gate);
        let mut call_args = vec![self.ctx];
        call_args.extend_from_slice(&args);
        let s = self.code_sig(n);
        let result = self.b.declare_var(I32);
        let join = self.new_block(false);
        if tail && TAIL_CALLS {
            let fuel = self.ctx_ld(I32, OFF_FUEL);
            let (fast, probe) = (self.new_block(false), self.new_block(true));
            self.b.ins().brif(fuel, fast, NO, probe, NO);
            self.b.switch_to_block(fast);
            let f1 = self.b.ins().iadd_imm_s(fuel, -1);
            self.ctx_st(f1, OFF_FUEL);
            self.b.ins().return_call_indirect(s, fnp, &call_args);
            self.b.switch_to_block(probe);
            let addr = self.spill_args(&args);
            let nv = self.b.ins().iconst(I32, n as i64);
            let r = self.helper(rt_tail_probe as *const () as usize, &[callee, addr, nv], Some(1));
            self.check_halt();
            let done = self.new_block(false);
            self.b.ins().brif(r, done, NO, retry, NO);
            self.b.switch_to_block(done);
            self.b.ins().return_(&[r]);
        } else {
            let d = self.ctx_ld(I32, OFF_DEPTH);
            let room = self.b.ins().icmp_imm_s(IntCC::UnsignedLessThan, d, MAX_NATIVE_DEPTH as i64);
            let fast = self.new_block(false);
            self.b.ins().brif(room, fast, NO, slow_blk, NO);
            self.b.switch_to_block(fast);
            let d1 = self.b.ins().iadd_imm_s(d, 1);
            self.ctx_st(d1, OFF_DEPTH);
            let call = self.b.ins().call_indirect(s, fnp, &call_args);
            let r = self.b.inst_results(call)[0];
            self.ctx_st(d, OFF_DEPTH);
            self.check_halt();
            self.b.def_var(result, r);
            self.b.ins().jump(join, NO);
        }
        self.b.switch_to_block(slow_blk);
        let r = slow(self);
        self.check_halt();
        if tail {
            self.b.ins().return_(&[r]);
            if TAIL_CALLS {
                return None;
            }
        } else {
            self.b.def_var(result, r);
            self.b.ins().jump(join, NO);
        }
        self.b.switch_to_block(join);
        let r = self.b.use_var(result);
        if tail {
            self.b.ins().return_(&[r]);
            return None;
        }
        Some(r)
    }

    fn call_direct(&mut self, target: u32, args: &[VReg], tail: bool) -> Option<Value> {
        self.stat(ST_DIRECT);
        let vals: Vec<Value> = args.iter().map(|&r| self.reg(r)).collect();
        let callee = self.b.ins().iconst(I32, target as i64);
        let spill = vals.clone();
        let slow = move |g: &mut Self| {
            let addr = g.spill_args(&spill);
            let t = g.b.ins().iconst(I32, target as i64);
            let nv = g.b.ins().iconst(I32, spill.len() as i64);
            g.helper(rt_call_direct_slow as *const () as usize, &[t, addr, nv], Some(1))
        };
        self.call_via_slots(callee, vals, tail, &slow)
    }

    fn call_dynamic(&mut self, func: VReg, arg: VReg, pic: u16, tail: bool) -> Option<Value> {
        self.stat(ST_DYNAMIC);
        let (fv, xv) = (self.reg(func), self.reg(arg));
        if self.tier == 1 && !self.pics.is_null() {
            self.pic_update(fv, pic);
        }
        let slow = move |g: &mut Self| g.helper(rt_call_dynamic as *const () as usize, &[fv, xv], None);
        self.call_via_slots(fv, vec![xv], tail, &slow)
    }

    /// Record the callee `fv` in inline cache `pic`: claim an empty one, else count a hit
    /// or a miss.
    fn pic_update(&mut self, fv: Value, pic: u16) {
        let addr = self.pics.wrapping_add(pic as usize) as i64;
        debug_assert_eq!(PIC_SIZE, 12);
        let pa = self.b.ins().iconst(I64, addr);
        let t = self.b.ins().load(I32, fl(), pa, 0);
        let (hit, other, claim, miss, cont) =
            (self.new_block(false), self.new_block(false), self.new_block(false), self.new_block(false), self.new_block(false));
        let is_hit = self.b.ins().icmp(IntCC::Equal, t, fv);
        self.b.ins().brif(is_hit, hit, NO, other, NO);
        self.b.switch_to_block(hit);
        let n = self.b.ins().load(I32, fl(), pa, 4);
        let n = self.b.ins().iadd_imm_s(n, 1);
        self.b.ins().store(fl(), n, pa, 4);
        self.stat(ST_PIC_HITS);
        self.b.ins().jump(cont, NO);
        self.b.switch_to_block(other);
        self.b.ins().brif(t, miss, NO, claim, NO);
        self.b.switch_to_block(claim);
        self.b.ins().store(fl(), fv, pa, 0);
        let one = self.b.ins().iconst(I32, 1);
        self.b.ins().store(fl(), one, pa, 4);
        self.b.ins().jump(cont, NO);
        self.b.switch_to_block(miss);
        let m = self.b.ins().load(I32, fl(), pa, 8);
        let m = self.b.ins().iadd_imm_s(m, 1);
        self.b.ins().store(fl(), m, pa, 8);
        self.b.ins().jump(cont, NO);
        self.b.switch_to_block(cont);
    }

    // ── the function ──

    fn build(&mut self) {
        self.prologue();
        for i in 0..self.f.blocks.len() {
            self.lower_block(i);
        }
        self.b.switch_to_block(self.budget_out);
        let one = self.b.ins().iconst(I32, 1);
        self.ctx_st(one, OFF_HALT);
        self.b.ins().jump(self.halt_ret, NO);
        self.b.switch_to_block(self.loop_out);
        let two = self.b.ins().iconst(I32, 2);
        self.ctx_st(two, OFF_HALT);
        self.b.ins().jump(self.halt_ret, NO);
        self.b.switch_to_block(self.halt_ret);
        let zero = self.b.ins().iconst(I32, 0);
        self.b.ins().return_(&[zero]);
        self.b.seal_all_blocks();
    }

    fn prologue(&mut self) {
        let start = self.b.current_block().expect("in the start block");
        let params = self.b.block_params(start).to_vec();
        for i in 0..self.f.arity {
            self.b.def_var(self.vars[i], params[i + 1]);
        }
        let x0 = params[1];
        for i in 0..self.memo {
            let v = self.b.declare_var(I32);
            self.b.def_var(v, params[1 + i]);
            self.orig.push(v);
        }
        let loops = self.f.blocks.iter().any(|b| matches!(b.term, IrTerm::TailSelfLoop(_)));
        if loops {
            let it = self.b.declare_var(I64);
            let z = self.b.ins().iconst(I64, 0);
            self.b.def_var(it, z);
            self.iter = Some(it);
            let z32 = self.b.ins().iconst(I32, 0);
            for _ in 0..self.f.arity {
                let v = self.b.declare_var(I32);
                self.b.def_var(v, z32);
                self.checkpoint.push(v);
            }
        }
        if self.tier == 1 {
            // count calls toward tier 2 (only while this handle owns its slot)
            let h = self.b.ins().iconst(I32, self.h as i64);
            let mask = self.ctx_ld(I32, OFF_SLOTS_MASK);
            let i = self.b.ins().band(h, mask);
            let i = self.b.ins().uextend(I64, i);
            let off = self.b.ins().imul_imm_s(i, SLOT_SIZE);
            let sp = self.ctx_ld(I64, OFF_SLOTS);
            let slot = self.b.ins().iadd(sp, off);
            let owner = self.b.ins().load(I32, fl(), slot, SL_HANDLE);
            let mine = self.b.ins().icmp_imm_s(IntCC::Equal, owner, self.h as i64);
            let (count, reopt, cont) = (self.new_block(false), self.new_block(true), self.new_block(false));
            self.b.ins().brif(mine, count, NO, cont, NO);
            self.b.switch_to_block(count);
            let n = self.b.ins().load(I32, fl(), slot, SL_EXEC);
            let n = self.b.ins().iadd_imm_s(n, 1);
            self.b.ins().store(fl(), n, slot, SL_EXEC);
            let due = self.b.ins().icmp_imm_s(IntCC::Equal, n, REOPT_AT as i64);
            self.b.ins().brif(due, reopt, NO, cont, NO);
            self.b.switch_to_block(reopt);
            self.helper(rt_reopt as *const () as usize, &[h], None);
            self.b.ins().jump(cont, NO);
            self.b.switch_to_block(cont);
        }
        if self.memo == 2 {
            self.memo2_probe(params[1], params[2]);
        }
        if self.memo == 1 {
            let mp = self.ctx_ld(I64, OFF_MEMO);
            let (probe, hit, body) = (self.new_block(false), self.new_block(false), self.new_block(false));
            self.b.ins().brif(mp, probe, NO, body, NO);
            self.b.switch_to_block(probe);
            let shift = self.ctx_ld(I32, OFF_MEMO_SHIFT);
            let shift = self.b.ins().uextend(I64, shift);
            let x = self.b.ins().uextend(I64, x0);
            let key = self.b.ins().bor_imm_u(x, ((self.h as u64) << 32) as i64);
            let hash = self.b.ins().imul_imm_s(key, PHI);
            let idx = self.b.ins().ushr(hash, shift);
            let off = self.b.ins().imul_imm_s(idx, 12);
            let addr = self.b.ins().iadd(mp, off);
            let sf = self.b.ins().load(I32, fl(), addr, 0);
            let sx = self.b.ins().load(I32, fl(), addr, 4);
            let f_ok = self.b.ins().icmp_imm_s(IntCC::Equal, sf, self.h as i64);
            let x_ok = self.b.ins().icmp(IntCC::Equal, sx, x0);
            let ok = self.b.ins().band(f_ok, x_ok);
            self.b.ins().brif(ok, hit, NO, body, NO);
            self.b.switch_to_block(hit);
            self.stat(ST_MEMO_HITS);
            let r = self.b.ins().load(I32, fl(), addr, 8);
            self.b.ins().return_(&[r]);
            self.b.switch_to_block(body);
        }
        let entry = self.blocks[self.f.entry.0 as usize];
        self.b.ins().jump(entry, NO);
    }

    /// The two-argument cache's inline probe (`Cache2::slot_at`): return the cached result
    /// of this function on `(x, y)`, else fall through.
    fn memo2_probe(&mut self, x: Value, y: Value) {
        let mp = self.ctx_ld(I64, OFF_MEMO2);
        let (probe, hit, body) = (self.new_block(false), self.new_block(false), self.new_block(false));
        self.b.ins().brif(mp, probe, NO, body, NO);
        self.b.switch_to_block(probe);
        let hx = self.b.ins().uextend(I64, x);
        let hx = self.b.ins().ishl_imm_u(hx, 32);
        let hy = self.b.ins().uextend(I64, y);
        let k = self.b.ins().bor(hx, hy);
        let fk = (self.h as u64).wrapping_mul(0xC2B2_AE3D_27D4_EB4F);
        let k = self.b.ins().bxor_imm_u(k, fk as i64);
        let hash = self.b.ins().imul_imm_s(k, PHI);
        let idx = self.b.ins().ushr_imm_u(hash, (64 - CACHE2_BITS) as i64);
        let off = self.b.ins().ishl_imm_u(idx, 4);
        let addr = self.b.ins().iadd(mp, off);
        let sf = self.b.ins().load(I32, fl(), addr, 0);
        let sx = self.b.ins().load(I32, fl(), addr, 4);
        let sy = self.b.ins().load(I32, fl(), addr, 8);
        let f_ok = self.b.ins().icmp_imm_s(IntCC::Equal, sf, self.h as i64);
        let x_ok = self.b.ins().icmp(IntCC::Equal, sx, x);
        let y_ok = self.b.ins().icmp(IntCC::Equal, sy, y);
        let ok = self.b.ins().band(f_ok, x_ok);
        let ok = self.b.ins().band(ok, y_ok);
        self.b.ins().brif(ok, hit, NO, body, NO);
        self.b.switch_to_block(hit);
        self.stat(ST_MEMO_HITS);
        let r = self.b.ins().load(I32, fl(), addr, 12);
        self.b.ins().return_(&[r]);
        self.b.switch_to_block(body);
    }

    fn lower_block(&mut self, i: usize) {
        let f = self.f;
        self.b.switch_to_block(self.blocks[i]);
        if f.charges(i) {
            // the IR evaluator's charge (`IrFunc::charges`)
            let bud = self.ctx_ld(I64, OFF_BUDGET);
            let out = self.b.ins().icmp_imm_s(IntCC::SignedLessThanOrEqual, bud, 0);
            let ok = self.new_block(false);
            self.b.ins().brif(out, self.budget_out, NO, ok, NO);
            self.b.switch_to_block(ok);
            let b1 = self.b.ins().iadd_imm_s(bud, -1);
            self.ctx_st(b1, OFF_BUDGET);
        }
        let block = &f.blocks[i];
        for st in &block.stmts {
            let v = self.lower_op(&st.op);
            self.set(st.dst, v);
        }
        self.lower_term(&block.term);
    }

    fn lower_op(&mut self, op: &IrOp) -> Value {
        match op {
            IrOp::Const(h) => self.b.ins().iconst(I32, *h as i64),
            IrOp::Tag(v) => {
                let x = self.reg(*v);
                let (_, w) = self.forced(x);
                let t = self.b.ins().band_imm_u(w, 3);
                self.b.ins().ireduce(I32, t)
            }
            IrOp::Child0(v) => {
                let x = self.reg(*v);
                let (_, w) = self.forced(x);
                let t = self.b.ins().band_imm_u(w, 3);
                let c = self.b.ins().ushr_imm_u(w, 2);
                let c = self.b.ins().band_imm_u(c, CHILD_MASK);
                let c = self.b.ins().ireduce(I32, c);
                let leaf = self.b.ins().icmp_imm_s(IntCC::Equal, t, 0);
                let one = self.b.ins().iconst(I32, 1);
                self.b.ins().select(leaf, one, c)
            }
            IrOp::Child1(v) => {
                let x = self.reg(*v);
                let (_, w) = self.forced(x);
                let t = self.b.ins().band_imm_u(w, 3);
                let c = self.b.ins().ushr_imm_u(w, 33);
                let c = self.b.ins().ireduce(I32, c);
                let fork = self.b.ins().icmp_imm_s(IntCC::Equal, t, 2);
                let one = self.b.ins().iconst(I32, 1);
                self.b.ins().select(fork, c, one)
            }
            IrOp::Whnf(v) => {
                let x = self.reg(*v);
                self.forced(x).0
            }
            IrOp::MkStem(c) => {
                let c = self.reg(*c);
                self.helper(rt_mk_stem as *const () as usize, &[c], None)
            }
            IrOp::MkFork(l, r) => {
                let (l, r) = (self.reg(*l), self.reg(*r));
                self.helper(rt_mk_fork as *const () as usize, &[l, r], None)
            }
            IrOp::Eq(a, b) => {
                let (a, b) = (self.reg(*a), self.reg(*b));
                let e = self.eq_test(a, b, None);
                let tt = self.b.ins().iconst(I32, self.arena.tt as i64);
                let ff = self.b.ins().iconst(I32, self.arena.ff as i64);
                self.b.ins().select(e, tt, ff)
            }
            IrOp::CallDirect { target, args } => self.call_direct(*target, args, false).expect("a non-tail call returns"),
            IrOp::CallDynamic { func, arg, pic_slot } => self.call_dynamic(*func, *arg, *pic_slot, false).expect("a non-tail call returns"),
            IrOp::SApply { cx, b, x } => {
                let (cx, b, x) = (self.reg(*cx), self.reg(*b), self.reg(*x));
                let r = self.helper(rt_s_apply as *const () as usize, &[cx, b, x], None);
                self.check_halt();
                r
            }
        }
    }

    fn goto(&mut self, b: crate::ir::BlockId) -> Block {
        self.blocks[b.0 as usize]
    }

    fn lower_term(&mut self, term: &IrTerm) {
        match term {
            IrTerm::Return(v) => {
                let r = self.reg(*v);
                let h = self.b.ins().iconst(I32, self.h as i64);
                match self.orig[..] {
                    [x] => {
                        let x = self.b.use_var(x);
                        self.helper(rt_memo_put as *const () as usize, &[h, x, r], None);
                    }
                    [x, y] => {
                        let (x, y) = (self.b.use_var(x), self.b.use_var(y));
                        self.helper(rt_memo2_put as *const () as usize, &[h, x, y, r], None);
                    }
                    _ => {}
                }
                self.b.ins().return_(&[r]);
            }
            IrTerm::TailSelfLoop(args) => {
                let vals: Vec<Value> = args.iter().map(|&r| self.reg(r)).collect();
                self.stat(ST_SELF_LOOPS);
                let it = self.iter.expect("a looping function has a counter");
                let n = self.b.use_var(it);
                let n = self.b.ins().iadd_imm_s(n, 1);
                self.b.def_var(it, n);
                // Brent: a repeat of the checkpointed arguments is a certain loop
                let mut same = self.b.ins().iconst(I8, 1);
                for (k, &v) in vals.iter().enumerate() {
                    let c = self.b.use_var(self.checkpoint[k]);
                    let e = self.b.ins().icmp(IntCC::Equal, v, c);
                    same = self.b.ins().band(same, e);
                }
                let (cont, save, go) = (self.new_block(false), self.new_block(false), self.new_block(false));
                self.b.ins().brif(same, self.loop_out, NO, cont, NO);
                self.b.switch_to_block(cont);
                let m = self.b.ins().iadd_imm_s(n, -1);
                let m = self.b.ins().band(n, m);
                self.b.ins().brif(m, go, NO, save, NO);
                self.b.switch_to_block(save);
                for (k, &v) in vals.iter().enumerate() {
                    self.b.def_var(self.checkpoint[k], v);
                }
                self.b.ins().jump(go, NO);
                self.b.switch_to_block(go);
                for (k, &v) in vals.iter().enumerate() {
                    self.b.def_var(self.vars[k], v);
                }
                let entry = self.goto(self.f.entry);
                self.b.ins().jump(entry, NO);
            }
            IrTerm::TailCallDirect { target, args } => {
                self.call_direct(*target, args, true);
            }
            IrTerm::TailCallDynamic { func, arg, pic_slot } => {
                self.call_dynamic(*func, *arg, *pic_slot, true);
            }
            IrTerm::SwitchTag { val, leaf, stem, fork } => {
                let x = self.reg(*val);
                let (_, w) = self.forced(x);
                let t = self.b.ins().band_imm_u(w, 3);
                let is_leaf = self.b.ins().icmp_imm_s(IntCC::Equal, t, 0);
                let rest = self.new_block(false);
                let (lb, sb, fb) = (self.goto(*leaf), self.goto(*stem), self.goto(*fork));
                self.b.ins().brif(is_leaf, lb, NO, rest, NO);
                self.b.switch_to_block(rest);
                let is_stem = self.b.ins().icmp_imm_s(IntCC::Equal, t, 1);
                self.b.ins().brif(is_stem, sb, NO, fb, NO);
            }
            IrTerm::IfK { val, on_k, on_other } => {
                // `△ △ w` read unforced: a fork whose left child is the leaf (id 1)
                let x = self.reg(*val);
                let w = self.load_word(x);
                let m = self.b.ins().band_imm_u(w, (CHILD_MASK << 2) | 3);
                let k = self.b.ins().icmp_imm_s(IntCC::Equal, m, (1 << 2) | 2);
                let (kb, ob) = (self.goto(*on_k), self.goto(*on_other));
                self.b.ins().brif(k, kb, NO, ob, NO);
            }
            IrTerm::GuardConst { val, expect, on_match, on_fail } => {
                let x = self.reg(*val);
                let e = self.b.ins().iconst(I32, *expect as i64);
                let tag = self.arena.node_word(*expect) & 3;
                let ok = self.eq_test(x, e, Some(tag));
                let (mb, fb) = (self.goto(*on_match), self.goto(*on_fail));
                self.b.ins().brif(ok, mb, NO, fb, NO);
            }
            IrTerm::GuardId { val, expect, on_match, on_fail } => {
                let x = self.reg(*val);
                let ok = self.b.ins().icmp_imm_s(IntCC::Equal, x, *expect as i64);
                let (mb, fb) = (self.goto(*on_match), self.goto(*on_fail));
                self.b.ins().brif(ok, mb, NO, fb, NO);
            }
            IrTerm::Jump { target, arg } => {
                let v = self.reg(*arg);
                let p = self.f.blocks[target.0 as usize].param.expect("a join block has a parameter");
                self.set(p, v);
                let t = self.goto(*target);
                self.b.ins().jump(t, NO);
            }
        }
    }
}
