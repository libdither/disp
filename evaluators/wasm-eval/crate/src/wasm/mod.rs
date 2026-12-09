//! Wasm-0/1: a small deterministic subset of WebAssembly over 64-bit words, the machine side
//! of disp's evaluator morphism `decode(eval_wasm(c, encode(x))) == eval_tc(p, x)`.
//!
//! - [`grade`] runs a function exactly as `lib/wasm/eval.disp` does, with its cost grade
//!   (ops executed, misses in a 16-line direct-mapped cache). This is what `wasm_exec` answers.
//! - [`lower`] resolves the operand stack to fixed slots (heights are static in any function
//!   whose branches agree), which both backends read: [`jit`] (Cranelift, native code) and
//!   [`emit`] (a WebAssembly 1.0 module for V8 and browsers).
//! - `u64_tree` and [`decode`] map words, instructions, inputs and results to and from trees.
//!
//! A function's locals are its `arity` arguments followed by `num_locals` zeroed locals.
//!
//! Eight tree ops (`TLeaf`, `TTag`, `TChild0`, `TChild1`, `TMkStem`, `TMkFork`, `TEq`, `TApply`)
//! read, build and apply the session's hash-consed trees directly. A `WTFunc` (`WFunc::is_tree`) takes, returns
//! and stores raw tree handles instead of U64 words; its missing arguments, extra locals and
//! unset memory are the leaf. The graded interpreter converts a word used as a tree (and back)
//! on demand; both native backends decline any program whose slot types are not static.

pub mod decode;
#[cfg(feature = "legacy-egraph")]
pub mod egraph;
pub mod emit;
pub mod grade;
pub mod jit;
pub mod lower;
pub mod morphism;
pub mod parallel;
pub mod programs;
#[path = "u64.rs"]
pub mod u64_tree;

use crate::arena::Arena;
use rustc_hash::FxHashMap;
use std::rc::Rc;
use std::time::Instant;

/// A two-operand instruction: pops `b` (top) then `a`, pushes `a op b`.
/// Floating-point ops interpret the 64-bit word slots as IEEE-754 `f64` bit patterns.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    DivU,
    RemU,
    DivS,
    RemS,
    And,
    Or,
    Xor,
    Shl,
    ShrU,
    ShrS,
    Eq,
    LtU,
    LeU,
    LtS,
    LeS,
    FAdd,
    FSub,
    FMul,
    FDiv,
    FMin,
    FMax,
    FEq,
    FLt,
    FLe,
}

impl BinOp {
    pub const ALL: [BinOp; 27] = [
        BinOp::Add,
        BinOp::Sub,
        BinOp::Mul,
        BinOp::DivU,
        BinOp::RemU,
        BinOp::DivS,
        BinOp::RemS,
        BinOp::And,
        BinOp::Or,
        BinOp::Xor,
        BinOp::Shl,
        BinOp::ShrU,
        BinOp::ShrS,
        BinOp::Eq,
        BinOp::LtU,
        BinOp::LeU,
        BinOp::LtS,
        BinOp::LeS,
        BinOp::FAdd,
        BinOp::FSub,
        BinOp::FMul,
        BinOp::FDiv,
        BinOp::FMin,
        BinOp::FMax,
        BinOp::FEq,
        BinOp::FLt,
        BinOp::FLe,
    ];

    /// The instruction's tag string in the tree encoding.
    pub fn tag(self) -> &'static str {
        match self {
            BinOp::Add => "Add",
            BinOp::Sub => "Sub",
            BinOp::Mul => "Mul",
            BinOp::DivU => "DivU",
            BinOp::RemU => "RemU",
            BinOp::DivS => "DivS",
            BinOp::RemS => "RemS",
            BinOp::And => "And",
            BinOp::Or => "Or",
            BinOp::Xor => "Xor",
            BinOp::Shl => "Shl",
            BinOp::ShrU => "ShrU",
            BinOp::ShrS => "ShrS",
            BinOp::Eq => "Eq",
            BinOp::LtU => "LtU",
            BinOp::LeU => "LeU",
            BinOp::LtS => "LtS",
            BinOp::LeS => "LeS",
            BinOp::FAdd => "FAdd",
            BinOp::FSub => "FSub",
            BinOp::FMul => "FMul",
            BinOp::FDiv => "FDiv",
            BinOp::FMin => "FMin",
            BinOp::FMax => "FMax",
            BinOp::FEq => "FEq",
            BinOp::FLt => "FLt",
            BinOp::FLe => "FLe",
        }
    }

    pub fn from_tag(s: &str) -> Option<BinOp> {
        BinOp::ALL.into_iter().find(|op| op.tag() == s)
    }

    /// `a op b`; `Err(WStatus)` on division by zero or signed `i64::MIN / -1` trap.
    #[inline]
    pub fn eval_checked(self, a: u64, b: u64) -> Result<u64, WStatus> {
        Ok(match self {
            BinOp::Add => a.wrapping_add(b),
            BinOp::Sub => a.wrapping_sub(b),
            BinOp::Mul => a.wrapping_mul(b),
            BinOp::DivU => a.checked_div(b).ok_or(WStatus::DivZero)?,
            BinOp::RemU => a.checked_rem(b).ok_or(WStatus::DivZero)?,
            BinOp::DivS => {
                let (sa, sb) = (a as i64, b as i64);
                if sb == 0 {
                    return Err(WStatus::DivZero);
                }
                if sa == i64::MIN && sb == -1 {
                    return Err(WStatus::Trap);
                }
                sa.wrapping_div(sb) as u64
            }
            BinOp::RemS => {
                let (sa, sb) = (a as i64, b as i64);
                if sb == 0 {
                    return Err(WStatus::DivZero);
                }
                if sa == i64::MIN && sb == -1 {
                    0
                } else {
                    sa.wrapping_rem(sb) as u64
                }
            }
            BinOp::And => a & b,
            BinOp::Or => a | b,
            BinOp::Xor => a ^ b,
            BinOp::Shl => a << (b & 63),
            BinOp::ShrU => a >> (b & 63),
            BinOp::ShrS => ((a as i64) >> (b & 63)) as u64,
            BinOp::Eq => (a == b) as u64,
            BinOp::LtU => (a < b) as u64,
            BinOp::LeU => (a <= b) as u64,
            BinOp::LtS => ((a as i64) < (b as i64)) as u64,
            BinOp::LeS => ((a as i64) <= (b as i64)) as u64,
            BinOp::FAdd => (f64::from_bits(a) + f64::from_bits(b)).to_bits(),
            BinOp::FSub => (f64::from_bits(a) - f64::from_bits(b)).to_bits(),
            BinOp::FMul => (f64::from_bits(a) * f64::from_bits(b)).to_bits(),
            BinOp::FDiv => (f64::from_bits(a) / f64::from_bits(b)).to_bits(),
            BinOp::FMin => wasm_f64_min(f64::from_bits(a), f64::from_bits(b)).to_bits(),
            BinOp::FMax => wasm_f64_max(f64::from_bits(a), f64::from_bits(b)).to_bits(),
            BinOp::FEq => (f64::from_bits(a) == f64::from_bits(b)) as u64,
            BinOp::FLt => (f64::from_bits(a) < f64::from_bits(b)) as u64,
            BinOp::FLe => (f64::from_bits(a) <= f64::from_bits(b)) as u64,
        })
    }

    /// `a op b`; `None` on division by zero or trap.
    #[inline]
    pub fn eval(self, a: u64, b: u64) -> Option<u64> {
        self.eval_checked(a, b).ok()
    }
}

#[inline]
pub(crate) fn wasm_f64_min(a: f64, b: f64) -> f64 {
    if a.is_nan() || b.is_nan() {
        f64::NAN
    } else if a == 0.0 && b == 0.0 {
        if a.is_sign_negative() || b.is_sign_negative() { -0.0 } else { 0.0 }
    } else if a < b {
        a
    } else {
        b
    }
}

#[inline]
pub(crate) fn wasm_f64_max(a: f64, b: f64) -> f64 {
    if a.is_nan() || b.is_nan() {
        f64::NAN
    } else if a == 0.0 && b == 0.0 {
        if a.is_sign_positive() || b.is_sign_positive() { 0.0 } else { -0.0 }
    } else if a > b {
        a
    } else {
        b
    }
}

/// Unary `f64` & integer↔float conversion ops over 64-bit word slots.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum UnaryOp {
    FSqrt,
    FAbs,
    FNeg,
    FFloor,
    FConvertU,
    FConvertS,
    FTruncU,
    FTruncS,
}

impl UnaryOp {
    pub const ALL: [UnaryOp; 8] = [
        UnaryOp::FSqrt,
        UnaryOp::FAbs,
        UnaryOp::FNeg,
        UnaryOp::FFloor,
        UnaryOp::FConvertU,
        UnaryOp::FConvertS,
        UnaryOp::FTruncU,
        UnaryOp::FTruncS,
    ];

    pub fn tag(self) -> &'static str {
        match self {
            UnaryOp::FSqrt => "FSqrt",
            UnaryOp::FAbs => "FAbs",
            UnaryOp::FNeg => "FNeg",
            UnaryOp::FFloor => "FFloor",
            UnaryOp::FConvertU => "FConvertU",
            UnaryOp::FConvertS => "FConvertS",
            UnaryOp::FTruncU => "FTruncU",
            UnaryOp::FTruncS => "FTruncS",
        }
    }

    pub fn from_tag(s: &str) -> Option<UnaryOp> {
        UnaryOp::ALL.into_iter().find(|op| op.tag() == s)
    }

    #[inline]
    pub fn eval(self, a: u64) -> u64 {
        match self {
            UnaryOp::FSqrt => f64::from_bits(a).sqrt().to_bits(),
            UnaryOp::FAbs => f64::from_bits(a).abs().to_bits(),
            UnaryOp::FNeg => (-f64::from_bits(a)).to_bits(),
            UnaryOp::FFloor => f64::from_bits(a).floor().to_bits(),
            UnaryOp::FConvertU => (a as f64).to_bits(),
            UnaryOp::FConvertS => ((a as i64) as f64).to_bits(),
            UnaryOp::FTruncU => f64::from_bits(a) as u64,
            UnaryOp::FTruncS => (f64::from_bits(a) as i64) as u64,
        }
    }
}

/// Number of dedicated 128-bit Wasm SIMD vector registers (`v0..v15`).
pub const NUM_VREGS: usize = 16;

/// Binary 128-bit Wasm SIMD register ops: `v[dst] = v[a] op v[b]`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum VBinOp {
    F64Add,
    F64Sub,
    F64Mul,
    F64Div,
    F64Min,
    F64Max,
    F64Eq,
    F64Lt,
    F64Le,
    I64Add,
    I64Sub,
    I32Add,
    I32Sub,
    And,
    Or,
    Xor,
    I8Swizzle,
}

impl VBinOp {
    pub const ALL: [VBinOp; 17] = [
        VBinOp::F64Add,
        VBinOp::F64Sub,
        VBinOp::F64Mul,
        VBinOp::F64Div,
        VBinOp::F64Min,
        VBinOp::F64Max,
        VBinOp::F64Eq,
        VBinOp::F64Lt,
        VBinOp::F64Le,
        VBinOp::I64Add,
        VBinOp::I64Sub,
        VBinOp::I32Add,
        VBinOp::I32Sub,
        VBinOp::And,
        VBinOp::Or,
        VBinOp::Xor,
        VBinOp::I8Swizzle,
    ];

    pub fn tag(self) -> &'static str {
        match self {
            VBinOp::F64Add => "VF64Add",
            VBinOp::F64Sub => "VF64Sub",
            VBinOp::F64Mul => "VF64Mul",
            VBinOp::F64Div => "VF64Div",
            VBinOp::F64Min => "VF64Min",
            VBinOp::F64Max => "VF64Max",
            VBinOp::F64Eq => "VF64Eq",
            VBinOp::F64Lt => "VF64Lt",
            VBinOp::F64Le => "VF64Le",
            VBinOp::I64Add => "VI64Add",
            VBinOp::I64Sub => "VI64Sub",
            VBinOp::I32Add => "VI32Add",
            VBinOp::I32Sub => "VI32Sub",
            VBinOp::And => "VAnd",
            VBinOp::Or => "VOr",
            VBinOp::Xor => "VXor",
            VBinOp::I8Swizzle => "VI8Swizzle",
        }
    }

    pub fn from_tag(s: &str) -> Option<VBinOp> {
        VBinOp::ALL.into_iter().find(|op| op.tag() == s)
    }

    #[inline]
    pub fn eval(self, a: u128, b: u128) -> u128 {
        let a_f64 = [f64::from_bits(a as u64), f64::from_bits((a >> 64) as u64)];
        let b_f64 = [f64::from_bits(b as u64), f64::from_bits((b >> 64) as u64)];
        let pack_f64 = |lo: f64, hi: f64| (lo.to_bits() as u128) | ((hi.to_bits() as u128) << 64);
        let pack_u64 = |lo: u64, hi: u64| (lo as u128) | ((hi as u128) << 64);
        match self {
            VBinOp::F64Add => pack_f64(a_f64[0] + b_f64[0], a_f64[1] + b_f64[1]),
            VBinOp::F64Sub => pack_f64(a_f64[0] - b_f64[0], a_f64[1] - b_f64[1]),
            VBinOp::F64Mul => pack_f64(a_f64[0] * b_f64[0], a_f64[1] * b_f64[1]),
            VBinOp::F64Div => pack_f64(a_f64[0] / b_f64[0], a_f64[1] / b_f64[1]),
            VBinOp::F64Min => pack_f64(wasm_f64_min(a_f64[0], b_f64[0]), wasm_f64_min(a_f64[1], b_f64[1])),
            VBinOp::F64Max => pack_f64(wasm_f64_max(a_f64[0], b_f64[0]), wasm_f64_max(a_f64[1], b_f64[1])),
            VBinOp::F64Eq => pack_u64(if a_f64[0] == b_f64[0] { u64::MAX } else { 0 }, if a_f64[1] == b_f64[1] { u64::MAX } else { 0 }),
            VBinOp::F64Lt => pack_u64(if a_f64[0] < b_f64[0] { u64::MAX } else { 0 }, if a_f64[1] < b_f64[1] { u64::MAX } else { 0 }),
            VBinOp::F64Le => pack_u64(if a_f64[0] <= b_f64[0] { u64::MAX } else { 0 }, if a_f64[1] <= b_f64[1] { u64::MAX } else { 0 }),
            VBinOp::I64Add => pack_u64((a as u64).wrapping_add(b as u64), ((a >> 64) as u64).wrapping_add((b >> 64) as u64)),
            VBinOp::I64Sub => pack_u64((a as u64).wrapping_sub(b as u64), ((a >> 64) as u64).wrapping_sub((b >> 64) as u64)),
            VBinOp::I32Add | VBinOp::I32Sub => {
                let mut out = 0u128;
                for lane in 0..4 {
                    let sh = lane * 32;
                    let la = (a >> sh) as u32;
                    let lb = (b >> sh) as u32;
                    let r = if self == VBinOp::I32Add { la.wrapping_add(lb) } else { la.wrapping_sub(lb) };
                    out |= (r as u128) << sh;
                }
                out
            }
            VBinOp::And => a & b,
            VBinOp::Or => a | b,
            VBinOp::Xor => a ^ b,
            VBinOp::I8Swizzle => {
                let ab = a.to_le_bytes();
                let bb = b.to_le_bytes();
                let mut out = [0u8; 16];
                for i in 0..16 {
                    let idx = bb[i] as usize;
                    out[i] = if idx < 16 { ab[idx] } else { 0 };
                }
                u128::from_le_bytes(out)
            }
        }
    }
}

/// Unary 128-bit Wasm SIMD register ops: `v[dst] = op v[src]`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum VUnOp {
    F64Sqrt,
    F64Abs,
    F64Neg,
    Not,
}

impl VUnOp {
    pub const ALL: [VUnOp; 4] = [VUnOp::F64Sqrt, VUnOp::F64Abs, VUnOp::F64Neg, VUnOp::Not];

    pub fn tag(self) -> &'static str {
        match self {
            VUnOp::F64Sqrt => "VF64Sqrt",
            VUnOp::F64Abs => "VF64Abs",
            VUnOp::F64Neg => "VF64Neg",
            VUnOp::Not => "VNot",
        }
    }

    pub fn from_tag(s: &str) -> Option<VUnOp> {
        VUnOp::ALL.into_iter().find(|op| op.tag() == s)
    }

    #[inline]
    pub fn eval(self, a: u128) -> u128 {
        let lo = f64::from_bits(a as u64);
        let hi = f64::from_bits((a >> 64) as u64);
        let pack = |x: f64, y: f64| (x.to_bits() as u128) | ((y.to_bits() as u128) << 64);
        match self {
            VUnOp::F64Sqrt => pack(lo.sqrt(), hi.sqrt()),
            VUnOp::F64Abs => pack(lo.abs(), hi.abs()),
            VUnOp::F64Neg => pack(-lo, -hi),
            VUnOp::Not => !a,
        }
    }
}

/// Atomic read-modify-write operations on 64-bit shared linear memory words (Wasm Threads `0xfe`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum AtomicRmwOp {
    Add,
    Sub,
    And,
    Or,
    Xor,
    Xchg,
}

impl AtomicRmwOp {
    pub const ALL: [AtomicRmwOp; 6] = [
        AtomicRmwOp::Add,
        AtomicRmwOp::Sub,
        AtomicRmwOp::And,
        AtomicRmwOp::Or,
        AtomicRmwOp::Xor,
        AtomicRmwOp::Xchg,
    ];

    pub fn tag(self) -> &'static str {
        match self {
            AtomicRmwOp::Add => "AtomicAdd",
            AtomicRmwOp::Sub => "AtomicSub",
            AtomicRmwOp::And => "AtomicAnd",
            AtomicRmwOp::Or => "AtomicOr",
            AtomicRmwOp::Xor => "AtomicXor",
            AtomicRmwOp::Xchg => "AtomicXchg",
        }
    }

    pub fn from_tag(s: &str) -> Option<AtomicRmwOp> {
        AtomicRmwOp::ALL.into_iter().find(|op| op.tag() == s)
    }

    #[inline]
    pub fn eval(self, old: u64, val: u64) -> u64 {
        match self {
            AtomicRmwOp::Add => old.wrapping_add(val),
            AtomicRmwOp::Sub => old.wrapping_sub(val),
            AtomicRmwOp::And => old & val,
            AtomicRmwOp::Or => old | val,
            AtomicRmwOp::Xor => old ^ val,
            AtomicRmwOp::Xchg => val,
        }
    }
}

/// One Wasm-0/1 instruction. Local indices, offsets and depths keep the Nat's full range, so
/// an out-of-range one is a runtime status (`BadLocal`, `OOB`, `Trap`), not a decode failure.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum WInstr {
    Const(u64),
    LGet(u64),
    LSet(u64),
    LTee(u64),
    Drop,
    Bin(BinOp),
    Un(UnaryOp),
    Load(u64),
    Store(u64),
    /// Byte-addressed load (zero-extended to u64) / store over `mem_words * 8` bytes.
    Load8U(u64),
    Store8(u64),
    /// Wasm Threads (`0xfe`) shared-memory 64-bit atomics (SeqCst, word-addressed).
    AtomicLoad(u64),
    AtomicStore(u64),
    AtomicRmw { op: AtomicRmwOp, off: u64 },
    /// Pops `replacement` (top), `expected`, `addr`; atomically swaps if equal and pushes old word.
    AtomicCmpxchg(u64),
    /// Full sequential-consistency memory fence (`atomic.fence`).
    AtomicFence,
    /// 128-bit Wasm SIMD register-file ops (`reg` in `0..16`).
    VLoad { reg: u8, off: u64 },
    VStore { reg: u8, off: u64 },
    VSplatF64(u8),
    VExtractF64 { reg: u8, lane: u8 },
    VReplaceF64 { reg: u8, lane: u8 },
    VSplatI64(u8),
    VExtractI64 { reg: u8, lane: u8 },
    VReplaceI64 { reg: u8, lane: u8 },
    VBin { op: VBinOp, dst: u8, a: u8, b: u8 },
    VUn { op: VUnOp, dst: u8, src: u8 },
    /// Push high-bit mask of `v[reg]`: `wide=false` => `i64x2.bitmask` (2 bits), `wide=true` => `i8x16.bitmask` (16 bits).
    VBitmask { wide: bool, reg: u8 },
    Block(Vec<WInstr>),
    Loop(Vec<WInstr>),
    If(Vec<WInstr>, Vec<WInstr>),
    Br(u64),
    BrIf(u64),
    Ret,
    Trap,
    /// Direct call to function `idx` in the enclosing module (or `0` for self-recursion).
    Call(u64),
    /// Push the leaf.
    TLeaf,
    /// Push a constant arena tree handle directly (0 runtime reconstruction).
    TConst(u32),
    /// Pop a tree, push its shape as a word: 0 leaf, 1 stem, 2 fork.
    TTag,
    /// Pop a tree, push its first child (stem child, fork left; the leaf's is the leaf).
    TChild0,
    /// Pop a tree, push a fork's right child (anything else: the leaf).
    TChild1,
    /// Pop `c`, push `stem(c)`.
    TMkStem,
    /// Pop `r` (top) then `l`, push `fork(l, r)`.
    TMkFork,
    /// Pop `b` (top) then `a`, push 1 when they are the same tree, else 0.
    TEq,
    /// Pop `x` (top) then `f`, push `apply(f, x)` (tree-calculus reduction).
    TApply,
}

impl WInstr {
    /// The tag of a payload-free tree op.
    pub fn tree_tag(&self) -> Option<&'static str> {
        Some(match self {
            WInstr::TLeaf => "TLeaf",
            WInstr::TTag => "TTag",
            WInstr::TChild0 => "TChild0",
            WInstr::TChild1 => "TChild1",
            WInstr::TMkStem => "TMkStem",
            WInstr::TMkFork => "TMkFork",
            WInstr::TEq => "TEq",
            WInstr::TApply => "TApply",
            _ => return None,
        })
    }

    pub fn tree_from_tag(s: &str) -> Option<WInstr> {
        Some(match s {
            "TLeaf" => WInstr::TLeaf,
            "TTag" => WInstr::TTag,
            "TChild0" => WInstr::TChild0,
            "TChild1" => WInstr::TChild1,
            "TMkStem" => WInstr::TMkStem,
            "TMkFork" => WInstr::TMkFork,
            "TEq" => WInstr::TEq,
            "TApply" => WInstr::TApply,
            _ => return None,
        })
    }
}

/// A Wasm-0/1 function: `arity` arguments, `num_locals` more zeroed locals, `mem_words`
/// 64-bit words of linear memory, and a body whose top-of-stack is the result. `is_tree`
/// (a `WTFunc`): arguments, result and memory are tree handles, and the defaults are the leaf.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct WFunc {
    pub arity: u32,
    pub num_locals: u32,
    pub mem_words: u32,
    pub body: Vec<WInstr>,
    pub is_tree: bool,
}

impl WFunc {
    /// Arguments plus declared locals.
    pub fn local_count(&self) -> u64 {
        self.arity as u64 + self.num_locals as u64
    }

    /// Some instruction, however deeply nested, is a tree op.
    pub fn uses_tree_ops(&self) -> bool {
        fn any(b: &[WInstr]) -> bool {
            b.iter().any(|i| match i {
                WInstr::Block(b) | WInstr::Loop(b) => any(b),
                WInstr::If(t, e) => any(t) || any(e),
                WInstr::TConst(_) => true,
                i => i.tree_tag().is_some(),
            })
        }
        any(&self.body)
    }

    /// Needs the session's arena to run (a `WTFunc`, or a `WFunc` with tree ops).
    pub fn needs_arena(&self) -> bool {
        self.is_tree || self.uses_tree_ops()
    }

    /// Some instruction, however deeply nested, is a 128-bit SIMD op.
    pub fn uses_simd(&self) -> bool {
        fn any(b: &[WInstr]) -> bool {
            b.iter().any(|i| match i {
                WInstr::Block(b) | WInstr::Loop(b) => any(b),
                WInstr::If(t, e) => any(t) || any(e),
                WInstr::VLoad { .. }
                | WInstr::VStore { .. }
                | WInstr::VSplatF64(_)
                | WInstr::VExtractF64 { .. }
                | WInstr::VReplaceF64 { .. }
                | WInstr::VSplatI64(_)
                | WInstr::VExtractI64 { .. }
                | WInstr::VReplaceI64 { .. }
                | WInstr::VBin { .. }
                | WInstr::VUn { .. }
                | WInstr::VBitmask { .. } => true,
                _ => false,
            })
        }
        any(&self.body)
    }

    /// Some instruction, however deeply nested, is a direct `Call`.
    pub fn has_calls(&self) -> bool {
        fn any(b: &[WInstr]) -> bool {
            b.iter().any(|i| match i {
                WInstr::Block(b) | WInstr::Loop(b) => any(b),
                WInstr::If(t, e) => any(t) || any(e),
                WInstr::Call(_) => true,
                _ => false,
            })
        }
        any(&self.body)
    }
}

/// A multi-function Wasm-0/1 module: a table of functions (`fns`) sharing one linear memory
/// sized by `fns[entry].mem_words`, entered at `entry`. A single `WFunc`/`WTFunc` is lifted to
/// a 1-function module (`entry = 0`) so self-recursive `Call(0)` works uniformly.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct WModule {
    pub fns: Vec<WFunc>,
    pub entry: u32,
    pub is_tree: bool,
}

impl WModule {
    pub fn single(f: WFunc) -> Self {
        let is_tree = f.is_tree;
        WModule { fns: vec![f], entry: 0, is_tree }
    }

    pub fn entry_fn(&self) -> &WFunc {
        &self.fns[self.entry as usize]
    }

    pub fn uses_tree_ops(&self) -> bool {
        self.fns.iter().any(WFunc::uses_tree_ops)
    }

    pub fn needs_arena(&self) -> bool {
        self.is_tree || self.fns.iter().any(WFunc::needs_arena)
    }

    pub fn has_calls(&self) -> bool {
        self.fns.iter().any(WFunc::has_calls)
    }
}

/// A graded value: a word, or a tree handle. A `WFunc` with no tree ops only ever holds words.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum WVal {
    U64(u64),
    Tree(u32),
}

/// How a run ended. `code()` is the status word the JIT and the emitted module report.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum WStatus {
    Done,
    Fuel,
    DivZero,
    Oob,
    Trap,
    Underflow,
    BadLocal,
}

impl WStatus {
    pub const ALL: [WStatus; 7] =
        [WStatus::Done, WStatus::Fuel, WStatus::DivZero, WStatus::Oob, WStatus::Trap, WStatus::Underflow, WStatus::BadLocal];

    /// The status string in the result tree.
    pub fn name(self) -> &'static str {
        match self {
            WStatus::Done => "Done",
            WStatus::Fuel => "Fuel",
            WStatus::DivZero => "DivZero",
            WStatus::Oob => "OOB",
            WStatus::Trap => "Trap",
            WStatus::Underflow => "Underflow",
            WStatus::BadLocal => "BadLocal",
        }
    }

    pub fn code(self) -> u32 {
        self as u32
    }

    pub fn from_code(c: u32) -> WStatus {
        WStatus::ALL.get(c as usize).copied().unwrap_or(WStatus::Trap)
    }
}

/// A graded run: status, result (the default unless `Done`), final memory, ops executed,
/// cache misses. `V` is `u64` for word programs, `WVal` for programs that use the arena.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct GResult<V> {
    pub status: WStatus,
    pub value: V,
    pub mem: Vec<V>,
    pub ops: u64,
    pub misses: u64,
}

/// A word program's graded run (result 0 unless `Done`).
pub type WResult = GResult<u64>;

/// The memory a run starts with: `init`, cut or padded with `pad` to `mem_words`.
pub fn initial_memory_with<V: Copy>(f: &WFunc, init: &[V], pad: V) -> Vec<V> {
    let mut mem = vec![pad; f.mem_words as usize];
    let n = init.len().min(mem.len());
    mem[..n].copy_from_slice(&init[..n]);
    mem
}

/// The memory a word run starts with: `init`, cut or zero-padded to `mem_words`.
pub fn initial_memory(f: &WFunc, init: &[u64]) -> Vec<u64> {
    initial_memory_with(f, init, 0)
}

/// One JIT run's outcome next to the graded run it was checked against.
#[derive(Clone, Debug)]
pub struct JitMeasure {
    pub status: WStatus,
    pub value: u64,
    pub mem: Vec<u64>,
    /// Mean wall-clock nanoseconds per run (memory reset included).
    pub ns: f64,
    /// Same status, value and final memory as the graded run.
    pub agree: bool,
}

/// `measure`'s report: the exact grade, its timing, and the native run (`Err` says why none).
#[derive(Clone, Debug)]
pub struct Measure {
    pub graded: WResult,
    pub grade_ns: f64,
    pub jit: Result<JitMeasure, String>,
    pub wasm_bytes_len: Option<usize>,
}

/// Run `m` `reps` times through the graded interpreter and (when it finished within `fuel`,
/// since native code has no fuel) through compiled function `jit_id`, comparing the two.
pub fn measure_module(m: &WModule, jit: Result<(&jit::WasmJit, usize), String>, args: &[u64], mem_init: &[u64], fuel: u64, reps: u32) -> Measure {
    let f = m.entry_fn();
    let reps = reps.max(1);
    let t0 = Instant::now();
    let mut graded = grade::run_module_graded(m, args, mem_init, fuel);
    for _ in 1..reps {
        graded = std::hint::black_box(grade::run_module_graded(m, std::hint::black_box(args), mem_init, fuel));
    }
    let grade_ns = t0.elapsed().as_nanos() as f64 / reps as f64;
    let wasm_bytes_len = emit::emit_module_bytes(m).ok().map(|b| b.len());
    let jit = jit.and_then(|(j, id)| {
        if graded.status == WStatus::Fuel {
            return Err("graded run ran out of fuel; native code has none, so it is not run".into());
        }
        let init = initial_memory(f, mem_init);
        let mut mem = init.clone();
        let mut out = j.run(id, args, &mut mem);
        let t0 = Instant::now();
        for _ in 0..reps {
            mem.copy_from_slice(&init);
            out = j.run(id, std::hint::black_box(args), &mut mem);
        }
        let ns = t0.elapsed().as_nanos() as f64 / reps as f64;
        let value = if out.0 == WStatus::Done { out.1 } else { 0 };
        let agree = out.0 == graded.status && value == graded.value && mem == graded.mem;
        Ok(JitMeasure { status: out.0, value, mem, ns, agree })
    });
    Measure { graded, grade_ns, jit, wasm_bytes_len }
}

/// Run `f` `reps` times through the graded interpreter and (when it finished within `fuel`,
/// since native code has no fuel) through compiled function `jit_id`, comparing the two.
pub fn measure(f: &WFunc, jit: Result<(&jit::WasmJit, usize), String>, args: &[u64], mem_init: &[u64], fuel: u64, reps: u32) -> Measure {
    measure_module(&WModule::single(f.clone()), jit, args, mem_init, fuel, reps)
}

/// Per-session Wasm state: the word trees `u64_tree` builds on, decoded programs and compiled
/// code keyed by program handle (swept by `end_scope` with the memo).
#[derive(Default)]
pub(crate) struct WasmState {
    /// `zeros[k]` / `ones[k]`: the all-0 / all-1 subtree of height `k` (0 = not built yet).
    pub(crate) zeros: [u32; 7],
    pub(crate) ones: [u32; 7],
    modules: FxHashMap<u32, Option<Rc<WModule>>>,
    jit: Option<Result<jit::WasmJit, String>>,
    compiled: FxHashMap<u32, Result<usize, String>>,
    pub(crate) execs: u64,
    pub(crate) fallbacks: u64,
}

impl WasmState {
    /// Handles the session must keep alive across `end_scope`.
    pub(crate) fn roots(&self) -> impl Iterator<Item = u32> + '_ {
        self.zeros.iter().chain(self.ones.iter()).copied().filter(|&h| h != 0)
    }

    /// Drop cached programs whose handle was freed (their compiled code stays mapped until the
    /// session ends: a JIT module frees all its functions at once or none).
    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        self.modules.retain(|&h, _| live(h));
        self.compiled.retain(|&h, _| live(h));
    }

    pub(crate) fn cached_programs(&self) -> usize {
        self.modules.len() + self.compiled.len()
    }
}

/// `measure_tree`'s report: a graded run over the arena beside the native one. Values are
/// tree handles (a word program's words as their U64 trees).
#[derive(Clone, Debug)]
pub struct TreeMeasure {
    pub status: WStatus,
    pub value: u32,
    pub mem: Vec<u32>,
    pub ops: u64,
    pub misses: u64,
    pub grade_ns: f64,
    pub jit: Result<TreeJitMeasure, String>,
}

#[derive(Clone, Debug)]
pub struct TreeJitMeasure {
    pub status: WStatus,
    pub value: u32,
    pub ns: f64,
    /// Same status, value and final memory as the graded run.
    pub agree: bool,
}

impl Arena {
    /// Register `wasm_exec`'s handle (Session.recognizeNative).
    pub(crate) fn recognize_wasm_exec(&mut self, handle: u32) {
        self.wasm_exec_id = handle;
    }

    /// The decoded program at `prog`, cached; `None` when it is not a well-formed
    /// `WFunc`/`WTFunc`/`WModule`/`WTModule`.
    pub(crate) fn wasm_module(&mut self, prog: u32) -> Option<Rc<WModule>> {
        if let Some(m) = self.wasm.modules.get(&prog) {
            return m.clone();
        }
        let m = self.decode_module(prog).map(Rc::new);
        self.wasm.modules.insert(prog, m.clone());
        m
    }

    /// `wasm_exec prog input`, answered by the graded interpreter. `None` when `prog` or
    /// `input` is not one the encoding describes: the caller then runs the disp definition.
    pub(crate) fn step_wasm_exec(&mut self, prog: u32, input: u32) -> Option<u32> {
        let r = self.wasm_module(prog).and_then(|m| {
            let f = m.entry_fn();
            if m.needs_arena() {
                let (args, mem, fuel) = self.decode_input_for(f, input)?;
                let r = grade::run_module_in_arena(self, &m, &args, &mem, fuel);
                Some(self.encode_gresult(&r))
            } else {
                let (args, mem, fuel) = self.decode_input(input)?;
                let r = grade::run_module_graded(&m, &args, &mem, fuel);
                Some(self.encode_result(&r))
            }
        });
        match r {
            Some(_) => self.wasm.execs += 1,
            None => self.wasm.fallbacks += 1,
        }
        r
    }

    /// The program at `prog` compiled to native code, cached by handle.
    pub(crate) fn wasm_compiled(&mut self, prog: u32) -> Result<(Rc<WModule>, usize), String> {
        let m = self.wasm_module(prog).ok_or("not a well-formed WFunc/WModule")?;
        if let Some(r) = self.wasm.compiled.get(&prog) {
            return r.clone().map(|id| (m, id));
        }
        let r = match self.wasm.jit.get_or_insert_with(jit::WasmJit::new) {
            Ok(j) => j.compile_module(&m),
            Err(e) => Err(e.clone()),
        };
        self.wasm.compiled.insert(prog, r.clone());
        r.map(|id| (m, id))
    }

    pub(crate) fn jit_info(&self, id: usize) -> jit::FnInfo {
        self.jit_ref().info(id)
    }

    /// Run the compiled word program at `prog` (no fuel, no grade): `(status, value, final memory)`.
    pub(crate) fn wasm_run_jit(&mut self, prog: u32, args: &[u64], mem_init: &[u64]) -> Result<(WStatus, u64, Vec<u64>), String> {
        let (m, id) = self.wasm_compiled(prog)?;
        if m.is_tree {
            return Err("a WTFunc/WTModule takes trees: run it with wasmJitRunTrees".into());
        }
        let mut mem = initial_memory(m.entry_fn(), mem_init);
        let (s, v) = self.jit_call(self.jit_info(id), args, &mut mem);
        Ok((s, if s == WStatus::Done { v } else { 0 }, mem))
    }

    /// Emit a WebAssembly Threads (`0xfe` + imported shared memory) binary for `prog`.
    pub(crate) fn wasm_emit_shared(&mut self, prog: u32, max_pages: Option<u32>) -> Result<Vec<u8>, String> {
        let m = self.wasm_module(prog).ok_or_else(|| "not a WFunc/WModule".to_string())?;
        emit::emit_module_shared_bytes(&m, max_pages)
    }

    /// Execute the compiled word/SIMD/atomic program at `prog` across `num_threads` OS threads
    /// sharing one linear memory (`args = [tid, num_threads, ...extra_args]`).
    pub(crate) fn wasm_run_parallel(
        &mut self,
        prog: u32,
        num_threads: usize,
        extra_args: &[u64],
        mem_init: &[u64],
    ) -> Result<parallel::ParallelRun, String> {
        let (m, id) = self.wasm_compiled(prog)?;
        if m.needs_arena() {
            return Err("parallel Wasm execution supports word/SIMD/atomic modules only".into());
        }
        let info = self.jit_info(id);
        let mut mem = initial_memory(m.entry_fn(), mem_init);
        let (status, values) = parallel::run_parallel_jit(info, num_threads, extra_args, &mut mem)?;
        Ok(parallel::ParallelRun { status, values, mem })
    }

    /// Time `reps` parallel executions of `prog` across `num_threads` OS threads (reusing the
    /// cached Cranelift compilation), optionally verifying bit-for-bit equality against 1 thread.
    pub(crate) fn wasm_measure_parallel(
        &mut self,
        prog: u32,
        num_threads: usize,
        extra_args: &[u64],
        mem_init: &[u64],
        reps: usize,
        compare_serial: bool,
    ) -> Result<parallel::ParallelMeasure, String> {
        let (m, id) = self.wasm_compiled(prog)?;
        if m.needs_arena() {
            return Err("parallel Wasm execution supports word/SIMD/atomic modules only".into());
        }
        let info = self.jit_info(id);
        let n = num_threads.max(1);
        let reps = reps.max(1);
        let base_mem = initial_memory(m.entry_fn(), mem_init);
        let mut mem = base_mem.clone();
        let (status, values) = parallel::run_parallel_jit(info, n, extra_args, &mut mem)?;
        let final_mem = mem.clone();

        let t0 = Instant::now();
        for _ in 0..reps {
            mem.copy_from_slice(&base_mem);
            let _ = parallel::run_parallel_jit(info, n, extra_args, &mut mem)?;
        }
        let parallel_ns = t0.elapsed().as_nanos() as f64 / reps as f64;

        let (serial_ns, agree) = if compare_serial {
            let mut smem = base_mem.clone();
            let (sst, _) = parallel::run_parallel_jit(info, 1, extra_args, &mut smem)?;
            let s_final = smem.clone();
            let ts0 = Instant::now();
            for _ in 0..reps {
                smem.copy_from_slice(&base_mem);
                let _ = parallel::run_parallel_jit(info, 1, extra_args, &mut smem)?;
            }
            let s_ns = ts0.elapsed().as_nanos() as f64 / reps as f64;
            (Some(s_ns), Some(sst == status && s_final == final_mem))
        } else {
            (None, None)
        };

        Ok(parallel::ParallelMeasure {
            status,
            values,
            mem: final_mem,
            num_threads: n,
            parallel_ns,
            serial_ns,
            agree,
        })
    }

    /// Graded and native runs of the word program at `prog`, side by side (`None`: not a
    /// word program; one that needs the arena is measured by `wasm_measure_tree`).
    pub(crate) fn wasm_measure(&mut self, prog: u32, args: &[u64], mem_init: &[u64], fuel: u64, reps: u32) -> Option<Measure> {
        let m = self.wasm_module(prog)?;
        if m.needs_arena() {
            return None;
        }
        let compiled = self.wasm_compiled(prog).map(|(_, id)| id);
        let jit = compiled.map(|id| (self.jit_ref(), id));
        Some(measure_module(&m, jit, args, mem_init, fuel, reps))
    }

    /// `f`'s values for tree handles: as they are for a `WTFunc`, their words for a `WFunc`.
    fn handle_vals(&mut self, f: &WFunc, hs: &[u32]) -> Option<Vec<WVal>> {
        hs.iter().map(|&h| if f.is_tree { Some(WVal::Tree(h)) } else { self.decode_u64(h).map(WVal::U64) }).collect()
    }

    /// The raw word native code holds for `v` in `f` (a handle, or a word).
    fn native_word(&mut self, f: &WFunc, v: WVal) -> Option<u64> {
        if f.is_tree {
            Some(self.val_tree(v) as u64)
        } else {
            self.val_word(v)
        }
    }

    /// The tree for native word `w` of `f`.
    fn native_tree(&mut self, f: &WFunc, w: u64) -> u32 {
        if f.is_tree {
            w as u32
        } else {
            self.encode_u64(w)
        }
    }

    /// Graded (over this arena) and native runs of any program at `prog`, side by side, on
    /// tree-handle arguments and memory. `None`: not a program, or a `WFunc` argument is no U64.
    pub(crate) fn wasm_measure_tree(&mut self, prog: u32, args: &[u32], mem_init: &[u32], fuel: u64, reps: u32) -> Option<TreeMeasure> {
        self.wasm_measure_tree_impl(prog, args, mem_init, fuel, reps, false)
    }

    /// Like `wasm_measure_tree`, but runs the native JIT with per-call `CallMemo` enabled.
    /// When `fuel == 0`, skips the un-memoized graded run so exponential recurrences can be timed directly.
    pub(crate) fn wasm_measure_tree_memo(&mut self, prog: u32, args: &[u32], mem_init: &[u32], fuel: u64, reps: u32) -> Option<TreeMeasure> {
        self.wasm_measure_tree_impl(prog, args, mem_init, fuel, reps, true)
    }

    fn wasm_measure_tree_impl(&mut self, prog: u32, args: &[u32], mem_init: &[u32], fuel: u64, reps: u32, memoize: bool) -> Option<TreeMeasure> {
        let m = self.wasm_module(prog)?;
        let f = m.entry_fn();
        let args = self.handle_vals(f, args)?;
        let mem_init = self.handle_vals(f, mem_init)?;
        let reps = reps.max(1);
        let skip_grade = memoize && fuel == 0;
        let (mut status, mut value, mut mem, ops, misses, grade_ns) = if skip_grade {
            (WStatus::Done, crate::arena::LEAF_ID, vec![], 0u64, 0u64, 0.0)
        } else {
            let t0 = Instant::now();
            let mut g = grade::run_module_in_arena(self, &m, &args, &mem_init, fuel);
            for _ in 1..reps {
                g = std::hint::black_box(grade::run_module_in_arena(self, &m, std::hint::black_box(&args), &mem_init, fuel));
            }
            let grade_ns = t0.elapsed().as_nanos() as f64 / reps as f64;
            let value = self.val_tree(g.value);
            let mem: Vec<u32> = g.mem.iter().map(|&v| self.val_tree(v)).collect();
            (g.status, value, mem, g.ops, g.misses, grade_ns)
        };
        let jit = match self.wasm_compiled(prog) {
            Err(e) => Err(e),
            Ok(_) if !skip_grade && status == WStatus::Fuel => Err("graded run ran out of fuel; native code has none, so it is not run".into()),
            Ok((_, id)) => {
                let info = self.jit_info(id);
                let words: Option<Vec<u64>> = args.iter().map(|&v| self.native_word(f, v)).collect();
                let init: Option<Vec<u64>> = mem_init.iter().map(|&v| self.native_word(f, v)).collect();
                match (words, init) {
                    (Some(words), Some(init)) => {
                        let init = Arena::initial_words(f, &init);
                        let mut mem_buf = init.clone();
                        let mut out = if memoize {
                            self.jit_call_memo(info, &words, &mut mem_buf)
                        } else {
                            self.jit_call(info, &words, &mut mem_buf)
                        };
                        let t0 = Instant::now();
                        for _ in 0..reps {
                            mem_buf.copy_from_slice(&init);
                            out = if memoize {
                                self.jit_call_memo(info, std::hint::black_box(&words), &mut mem_buf)
                            } else {
                                self.jit_call(info, std::hint::black_box(&words), &mut mem_buf)
                            };
                        }
                        let ns = t0.elapsed().as_nanos() as f64 / reps as f64;
                        let jv = if out.0 == WStatus::Done { self.native_tree(f, out.1) } else { value };
                        let jm: Vec<u32> = mem_buf.iter().map(|&w| self.native_tree(f, w)).collect();
                        if skip_grade {
                            status = out.0;
                            value = jv;
                            mem = jm.clone();
                        }
                        let agree = skip_grade || (out.0 == status && (out.0 != WStatus::Done || jv == value) && jm == mem);
                        Ok(TreeJitMeasure { status: out.0, value: jv, ns, agree })
                    }
                    _ => Err("an argument does not fit the program's kind".into()),
                }
            }
        };
        Some(TreeMeasure { status, value, mem, ops, misses, grade_ns, jit })
    }

    /// The `.wasm` module for the program at `prog`.
    pub(crate) fn wasm_emit(&mut self, prog: u32) -> Result<Vec<u8>, String> {
        let m = self.wasm_module(prog).ok_or("not a well-formed WFunc/WModule")?;
        emit::emit_module_bytes(&m)
    }

    /// Evaluate a batch of independent argument vectors against the compiled program at `prog`
    /// in parallel across `num_threads` OS threads (reuses cached Cranelift compilation).
    pub(crate) fn wasm_eval_batch_parallel(
        &mut self,
        prog: u32,
        arg_batches: &[Vec<u64>],
        mem_init: &[u64],
        num_threads: usize,
    ) -> Result<parallel::BatchEvalResult, String> {
        let (_, id) = self.wasm_compiled(prog)?;
        let info = self.jit_info(id);
        parallel::eval_batch_parallel_jit(info, arg_batches, mem_init, num_threads)
    }

    /// Optimize the `WFunc`/`WTFunc`/`WModule`/`WTModule` at `prog` via `egg` equality saturation +
    /// stack peepholes, returning `(optimized_prog_handle, report)`.
    #[cfg(feature = "legacy-egraph")]
    pub(crate) fn wasm_egraph_optimize(&mut self, prog: u32, opts: &egraph::EgraphOpts) -> Option<(u32, egraph::EgraphReport)> {
        let m = self.wasm_module(prog)?;
        let is_mod = self.is_module_tag(prog);
        let (opt_mod, report) = egraph::optimize_module(&m, opts);
        let handle = if report.changed {
            if is_mod {
                self.encode_module(&opt_mod)
            } else {
                self.encode_func(opt_mod.entry_fn())
            }
        } else {
            prog
        };
        Some((handle, report))
    }

    /// `wasm_jit_run_trees`: run natively over tree arguments, answering
    /// `pair(status, pair(result, mem_out))`. A `WFunc`'s lists hold U64 trees, a `WTFunc`'s
    /// any trees.
    pub(crate) fn wasm_jit_run_trees(&mut self, prog: u32, args_list: u32, mem_list: u32) -> Option<u32> {
        let m = self.wasm_module(prog)?;
        let f = m.entry_fn();
        let args = self.decode_vals(f, args_list)?;
        let mem = self.decode_vals(f, mem_list)?;
        let (_, id) = self.wasm_compiled(prog).ok()?;
        let words: Vec<u64> = args.iter().map(|&v| self.native_word(f, v)).collect::<Option<_>>()?;
        let init: Vec<u64> = mem.iter().map(|&v| self.native_word(f, v)).collect::<Option<_>>()?;
        let mut mem_buf = Arena::initial_words(f, &init);
        let (s, v) = self.jit_call(self.jit_info(id), &words, &mut mem_buf);
        let st = self.string_tree(s.name());
        let d = grade::default_val(f);
        let vt = if s == WStatus::Done { self.native_tree(f, v) } else { self.val_tree(d) };
        let items: Vec<u32> = mem_buf.iter().map(|&w| self.native_tree(f, w)).collect();
        let mt = self.encode_list(&items);
        let rest = self.fork(vt, mt);
        Some(self.fork(st, rest))
    }

    fn jit_ref(&self) -> &jit::WasmJit {
        match &self.wasm.jit {
            Some(Ok(j)) => j,
            _ => unreachable!("a program compiled, so the JIT exists"),
        }
    }
}
