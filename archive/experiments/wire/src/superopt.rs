//! Multi-core arena-based wire superoptimizer, certified shift-add-sub table
//! builder, and algebraic rewrite rule miner.
//!
//! All certified entries emit replayable `BitCert` / `ShiftStep` terms verified
//! locally by `bit_cert_check` and formatted for `lib/wire/bit_cert.disp`.

use crate::wire::{
    bit_cert_check, json_number, prove_bit_cert, run_parallel_indexed, shift_atoms,
    synth_verification_inputs, thread_cpu_ns, BitBinaryOp, BitCert, BitExpr, BitUnaryOp, ShiftExpr,
    SplitMix64,
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::time::Instant;

const SIG_LEN: usize = 16;
type Sig = [u32; SIG_LEN];

/// Existing 14 constant multipliers already covered by Track B (`lib/wire/bit_specs.disp`).
const TRACK_B_MULTIPLIERS: &[usize] = &[3, 5, 6, 7, 9, 10, 11, 15, 18, 21, 27, 30, 31, 33];

#[derive(Debug, Clone)]
pub struct DiscoverConfig {
    pub max_k: usize,
    pub unary_max_size: usize,
    pub binary_max_size: usize,
    pub rule_max_size: usize,
    pub candidate_cap: u64,
    pub bucket_cap: usize,
    pub include_certs: bool,
}

impl Default for DiscoverConfig {
    fn default() -> Self {
        Self {
            max_k: 129,
            unary_max_size: 8,
            binary_max_size: 7,
            rule_max_size: 5,
            candidate_cap: 150_000_000,
            bucket_cap: 120_000,
            include_certs: false,
        }
    }
}

// ---- 1. Certified constant-multiplier & multi-atom shift-add-sub synthesis ----

#[derive(Debug, Clone)]
struct ShiftEntry {
    expr: ShiftExpr,
    size: usize,
    span: usize,
    adds: usize,
}

impl ShiftEntry {
    fn rank(&self) -> (usize, usize, usize) {
        (self.size, self.span, self.adds)
    }
}

fn bit_span(e: &BitExpr) -> usize {
    match e {
        BitExpr::Var(_) | BitExpr::Const(_) => 0,
        BitExpr::Un(_, a) => 1 + bit_span(a),
        BitExpr::Bin(_, l, r) => 1 + bit_span(l).max(bit_span(r)),
    }
}

fn bit_add_sub_ops(e: &BitExpr) -> usize {
    match e {
        BitExpr::Var(_) | BitExpr::Const(_) => 0,
        BitExpr::Un(_, a) => bit_add_sub_ops(a),
        BitExpr::Bin(BitBinaryOp::Add | BitBinaryOp::Sub, l, r) => {
            1 + bit_add_sub_ops(l) + bit_add_sub_ops(r)
        }
        BitExpr::Bin(_, l, r) => bit_add_sub_ops(l) + bit_add_sub_ops(r),
    }
}

fn cert_step_count(cert: &BitCert) -> usize {
    match cert {
        BitCert::BRefl | BitCert::BXorComm | BitCert::BAndComm => 0,
        BitCert::BShift(_, _, steps) => steps.len(),
        BitCert::BSubCancel(_, _, child) => cert_step_count(child),
        BitCert::BAddCong(l, r)
        | BitCert::BSubCong(l, r)
        | BitCert::BXorCong(l, r)
        | BitCert::BAndCong(l, r) => cert_step_count(l) + cert_step_count(r),
    }
}

fn cert_kind(cert: &BitCert) -> &'static str {
    match cert {
        BitCert::BRefl => "BRefl",
        BitCert::BShift(_, _, _) => "BShift",
        BitCert::BSubCancel(_, _, _) => "BSubCancel",
        BitCert::BAddCong(_, _) => "BAddCong",
        BitCert::BSubCong(_, _) => "BSubCong",
        BitCert::BXorCong(_, _) => "BXorCong",
        BitCert::BAndCong(_, _) => "BAndCong",
        BitCert::BXorComm => "BXorComm",
        BitCert::BAndComm => "BAndComm",
    }
}

/// Bottom-up exact minimal `ShiftExpr` table for weights `1..=max_weight` over `SAtom(atom)`.
fn build_minimal_shift_table(atom: usize, max_weight: usize, max_size: usize) -> Vec<Option<ShiftEntry>> {
    let mut best: Vec<Option<ShiftEntry>> = vec![None; max_weight + 1];
    let mut by_size: Vec<Vec<(usize, ShiftEntry)>> = vec![Vec::new(); max_size + 1];

    let seed = ShiftEntry {
        expr: ShiftExpr::SAtom(atom),
        size: 1,
        span: 0,
        adds: 0,
    };
    best[1] = Some(seed.clone());
    by_size[1].push((1, seed));

    for sz in 2..=max_size {
        let mut updates: Vec<(usize, ShiftEntry)> = Vec::new();
        for (w, a) in &by_size[sz - 1] {
            let nw = w * 2;
            if nw <= max_weight {
                let cand = ShiftEntry {
                    expr: ShiftExpr::SShl1(Box::new(a.expr.clone())),
                    size: sz,
                    span: a.span + 1,
                    adds: a.adds,
                };
                if best[nw].as_ref().is_none_or(|old| cand.rank() < old.rank()) {
                    updates.push((nw, cand));
                }
            }
        }
        for lsz in 1..sz - 1 {
            let rsz = sz - 1 - lsz;
            if lsz > rsz {
                continue;
            }
            for (li, (wa, a)) in by_size[lsz].iter().enumerate() {
                let start = if lsz == rsz { li } else { 0 };
                for (wb, b) in &by_size[rsz][start..] {
                    let nw = wa + wb;
                    if nw <= max_weight {
                        // Put smaller weight on the left to shorten right-spine normalization traces.
                        let (l, r) = if wa <= wb { (a, b) } else { (b, a) };
                        let cand = ShiftEntry {
                            expr: ShiftExpr::add(l.expr.clone(), r.expr.clone()),
                            size: sz,
                            span: 1 + l.span.max(r.span),
                            adds: 1 + l.adds + r.adds,
                        };
                        if best[nw].as_ref().is_none_or(|old| cand.rank() < old.rank()) {
                            updates.push((nw, cand));
                        }
                    }
                }
            }
        }
        for (w, cand) in updates {
            let replace = best[w].as_ref().is_none_or(|old| cand.rank() < old.rank());
            if replace {
                best[w] = Some(cand);
            }
        }
        for w in 1..=max_weight {
            if let Some(entry) = &best[w] {
                if entry.size == sz {
                    by_size[sz].push((w, entry.clone()));
                }
            }
        }
    }
    best
}

#[derive(Debug, Clone)]
pub struct CertifiedSpecResult {
    pub name: String,
    pub category: &'static str,
    pub is_new: bool,
    pub k: Option<usize>,
    pub spec_size: usize,
    pub shift_only_size: Option<usize>,
    pub impl_size: usize,
    pub impl_span: usize,
    pub impl_add_sub: usize,
    pub cert_kind: &'static str,
    pub trace_steps: usize,
    pub checked: bool,
    pub compact: String,
    pub spec_disp: String,
    pub impl_disp: String,
    pub cert_disp: String,
}

fn best_certified_mul(k: usize, table: &[Option<ShiftEntry>]) -> (BitExpr, Option<usize>) {
    let shift_only = table[k].as_ref().expect("shift table covers k");
    let shift_only_size = shift_only.size;
    let mut best_expr = shift_only.expr.expand();
    let mut best_rank = (shift_only.size, shift_only.span, shift_only.adds);

    // Search all `BSubCancel` decompositions `p - q` with `p - q = k`.
    for q in 1..table.len().saturating_sub(k) {
        let p = k + q;
        let (Some(pe), Some(qe)) = (&table[p], &table[q]) else {
            continue;
        };
        let sz = 1 + pe.size + qe.size;
        let sp = 1 + pe.span.max(qe.span);
        let ops = 1 + pe.adds + qe.adds;
        if (sz, sp, ops) < best_rank {
            best_rank = (sz, sp, ops);
            best_expr = BitExpr::Bin(
                BitBinaryOp::Sub,
                Box::new(pe.expr.expand()),
                Box::new(qe.expr.expand()),
            );
        }
    }

    // Also allow `BAddCong(BRefl, BSubCancel)` for `times_x(k) = x + times_x(k - 1)`.
    if k > 2 {
        let rem = k - 1;
        for q in 1..table.len().saturating_sub(rem) {
            let p = rem + q;
            let (Some(pe), Some(qe)) = (&table[p], &table[q]) else {
                continue;
            };
            let sub_sz = 1 + pe.size + qe.size;
            let sub_sp = 1 + pe.span.max(qe.span);
            let sz = 2 + sub_sz;
            let sp = 1 + sub_sp;
            let ops = 2 + pe.adds + qe.adds;
            if (sz, sp, ops) < best_rank {
                best_rank = (sz, sp, ops);
                let sub = BitExpr::Bin(
                    BitBinaryOp::Sub,
                    Box::new(pe.expr.expand()),
                    Box::new(qe.expr.expand()),
                );
                best_expr = BitExpr::Bin(BitBinaryOp::Add, Box::new(BitExpr::Var(0)), Box::new(sub));
            }
        }
    }

    (best_expr, Some(shift_only_size))
}

/// Synthesize and certify optimal shift-add / shift-sub chains for all non-power-of-2
/// multipliers `k in 3..=max_k` plus 24 new Gen-5+ multi-atom/congruence compositions.
pub fn discover_certified_specs(
    max_k: usize,
    threads: usize,
) -> Result<(Vec<CertifiedSpecResult>, u128, Option<u64>), String> {
    let max_weight = (max_k + 64).next_power_of_two().max(256);
    let max_shift_size = 24;
    let table_x = build_minimal_shift_table(0, max_weight, max_shift_size);
    let table_atoms: [Vec<Option<ShiftEntry>>; 4] = [
        table_x.clone(),
        build_minimal_shift_table(1, 16, 10),
        build_minimal_shift_table(2, 16, 10),
        build_minimal_shift_table(3, 16, 10),
    ];

    let mut tasks: Vec<(String, &'static str, bool, Option<usize>, BitExpr, BitExpr, Option<usize>)> =
        Vec::new();

    for k in 3..=max_k {
        if k.is_power_of_two() {
            continue;
        }
        let spec = ShiftExpr::times_x(k).expand();
        let (best, shift_only_size) = best_certified_mul(k, &table_x);
        let is_new = !TRACK_B_MULTIPLIERS.contains(&k);
        tasks.push((
            format!("mul_{k}x"),
            "constant_mul",
            is_new,
            Some(k),
            spec,
            best,
            shift_only_size,
        ));
    }

    // 24 new Gen-5+ multi-atom & congruence specs beyond the 22-task Track B archive.
    let atom = |i: usize| shift_atoms()[i].clone();
    let atom_mul = |i: usize, m: usize| -> (BitExpr, BitExpr) {
        let spec = (0..m)
            .map(|_| ShiftExpr::SAtom(i))
            .reduce(ShiftExpr::add)
            .unwrap()
            .expand();
        let imp = table_atoms[i][m].as_ref().unwrap().expr.expand();
        (spec, imp)
    };
    let bin = |op: BitBinaryOp, a: BitExpr, b: BitExpr| BitExpr::Bin(op, Box::new(a), Box::new(b));
    let hybrid_defs: Vec<(&str, &'static str, BitBinaryOp, usize, usize, usize)> = vec![
        ("mul_13x_add_clear_lsb", "hybrid_add", BitBinaryOp::Add, 13, 1, 1),
        ("mul_14x_add_isolate_lsb", "hybrid_add", BitBinaryOp::Add, 14, 2, 1),
        ("mul_23x_add_clear_lsb", "hybrid_add", BitBinaryOp::Add, 23, 1, 1),
        ("mul_29x_add_clear_two_lsbs", "hybrid_add", BitBinaryOp::Add, 29, 3, 1),
        ("mul_31x_add_clear_lsb", "hybrid_add", BitBinaryOp::Add, 31, 1, 1),
        ("mul_31x_add_isolate_lsb", "hybrid_add", BitBinaryOp::Add, 31, 2, 1),
        ("mul_45x_add_clear_lsb", "hybrid_add", BitBinaryOp::Add, 45, 1, 1),
        ("mul_63x_add_clear_lsb", "hybrid_add", BitBinaryOp::Add, 63, 1, 1),
        ("mul_63x_add_isolate_lsb", "hybrid_add", BitBinaryOp::Add, 63, 2, 1),
        ("mul_63x_add_clear_two_lsbs", "hybrid_add", BitBinaryOp::Add, 63, 3, 1),
        ("mul_127x_add_clear_lsb", "hybrid_add", BitBinaryOp::Add, 127, 1, 1),
        ("mul_15x_sub_clear_lsb", "hybrid_sub", BitBinaryOp::Sub, 15, 1, 1),
        ("mul_31x_sub_isolate_lsb", "hybrid_sub", BitBinaryOp::Sub, 31, 2, 1),
        ("mul_63x_sub_clear_two_lsbs", "hybrid_sub", BitBinaryOp::Sub, 63, 3, 1),
        ("mul_127x_sub_isolate_lsb", "hybrid_sub", BitBinaryOp::Sub, 127, 2, 1),
        ("mul_15x_xor_clear_lsb", "hybrid_xor", BitBinaryOp::Xor, 15, 1, 1),
        ("mul_29x_xor_clear_lsb", "hybrid_xor", BitBinaryOp::Xor, 29, 1, 1),
        ("mul_31x_xor_isolate_lsb", "hybrid_xor", BitBinaryOp::Xor, 31, 2, 1),
        ("mul_63x_xor_clear_two_lsbs", "hybrid_xor", BitBinaryOp::Xor, 63, 3, 1),
        ("mul_15x_and_clear_lsb", "hybrid_and", BitBinaryOp::And, 15, 1, 1),
        ("mul_31x_and_clear_lsb", "hybrid_and", BitBinaryOp::And, 31, 1, 1),
        ("mul_63x_and_clear_two_lsbs", "hybrid_and", BitBinaryOp::And, 63, 3, 1),
        ("mul_15x_add_3_clear_lsb", "hybrid_scaled", BitBinaryOp::Add, 15, 1, 3),
        ("mul_31x_xor_5_isolate_lsb", "hybrid_scaled", BitBinaryOp::Xor, 31, 2, 5),
    ];

    for (name, cat, op, k, a_idx, a_mul) in hybrid_defs {
        if k > max_k {
            continue;
        }
        let spec_l = ShiftExpr::times_x(k).expand();
        let (impl_l, _) = best_certified_mul(k, &table_x);
        let (spec_r, impl_r) = if a_mul == 1 {
            (atom(a_idx), atom(a_idx))
        } else {
            atom_mul(a_idx, a_mul)
        };
        let spec = bin(op, spec_l, spec_r);
        let imp = bin(op, impl_l, impl_r);
        tasks.push((name.into(), cat, true, Some(k), spec, imp, None));
    }

    let batch = run_parallel_indexed(tasks.len(), threads, |i| -> Result<CertifiedSpecResult, String> {
        let (name, category, is_new, k, spec, imp, shift_only_size) = &tasks[i];
        let cert = prove_bit_cert(spec, imp)
            .ok_or_else(|| format!("failed to synthesize BitCert for {name}"))?;
        let checked = bit_cert_check(spec, imp, &cert);
        if !checked {
            return Err(format!("BitCert self-check failed for {name}"));
        }
        Ok(CertifiedSpecResult {
            name: name.clone(),
            category,
            is_new: *is_new,
            k: *k,
            spec_size: spec.size(),
            shift_only_size: *shift_only_size,
            impl_size: imp.size(),
            impl_span: bit_span(imp),
            impl_add_sub: bit_add_sub_ops(imp),
            cert_kind: cert_kind(&cert),
            trace_steps: cert_step_count(&cert),
            checked,
            compact: imp.fmt_compact(),
            spec_disp: spec.to_disp()?,
            impl_disp: imp.to_disp()?,
            cert_disp: cert.to_disp()?,
        })
    });

    let mut out = Vec::with_capacity(batch.results.len());
    for res in batch.results {
        out.push(res?);
    }
    Ok((out, batch.wall_ns, batch.worker_cpu_ns))
}

// ---- 2. High-throughput multi-core arena CEGIS superoptimizer & rule miner ----

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ArenaNode {
    Var(u8),
    Const(u32),
    Un(BitUnaryOp, u32),
    Bin(BitBinaryOp, u32, u32),
}

#[derive(Debug, Clone, Copy)]
struct ArenaEntry {
    node: ArenaNode,
    size: u8,
    sig: Sig,
}

fn materialize(arena: &[ArenaEntry], id: u32) -> BitExpr {
    match arena[id as usize].node {
        ArenaNode::Var(i) => BitExpr::Var(i as usize),
        ArenaNode::Const(c) => BitExpr::Const(c),
        ArenaNode::Un(op, a) => BitExpr::Un(op, Box::new(materialize(arena, a))),
        ArenaNode::Bin(op, a, b) => BitExpr::Bin(
            op,
            Box::new(materialize(arena, a)),
            Box::new(materialize(arena, b)),
        ),
    }
}

#[inline(always)]
fn eval_un_sig(op: BitUnaryOp, a: &Sig) -> Sig {
    let mut out = [0u32; SIG_LEN];
    match op {
        BitUnaryOp::Not => {
            for i in 0..SIG_LEN {
                out[i] = !a[i];
            }
        }
        BitUnaryOp::Neg => {
            for i in 0..SIG_LEN {
                out[i] = a[i].wrapping_neg();
            }
        }
        BitUnaryOp::Shl1 => {
            for i in 0..SIG_LEN {
                out[i] = a[i].wrapping_shl(1);
            }
        }
        BitUnaryOp::Shr1 => {
            for i in 0..SIG_LEN {
                out[i] = a[i].wrapping_shr(1);
            }
        }
    }
    out
}

#[inline(always)]
fn eval_bin_sig(op: BitBinaryOp, a: &Sig, b: &Sig) -> Sig {
    let mut out = [0u32; SIG_LEN];
    match op {
        BitBinaryOp::Add => {
            for i in 0..SIG_LEN {
                out[i] = a[i].wrapping_add(b[i]);
            }
        }
        BitBinaryOp::Sub => {
            for i in 0..SIG_LEN {
                out[i] = a[i].wrapping_sub(b[i]);
            }
        }
        BitBinaryOp::Xor => {
            for i in 0..SIG_LEN {
                out[i] = a[i] ^ b[i];
            }
        }
        BitBinaryOp::And => {
            for i in 0..SIG_LEN {
                out[i] = a[i] & b[i];
            }
        }
        BitBinaryOp::Or => {
            for i in 0..SIG_LEN {
                out[i] = a[i] | b[i];
            }
        }
    }
    out
}

fn fast_signature_inputs(arity: usize) -> Vec<Vec<u32>> {
    let edge_u: [u32; SIG_LEN] = [
        0,
        1,
        2,
        3,
        7,
        8,
        15,
        0x5555_5555,
        0xAAAA_AAAA,
        0x7FFF_FFFF,
        0x8000_0000,
        0xFFFF_FFFE,
        0xFFFF_FFFF,
        0x1234_5678,
        0x9E37_79B9,
        0xDEAD_BEEF,
    ];
    if arity == 1 {
        return edge_u.iter().map(|&x| vec![x]).collect();
    }
    let edge_b: [(u32, u32); SIG_LEN] = [
        (0, 0),
        (0, 1),
        (1, 0),
        (1, 1),
        (3, 5),
        (7, 2),
        (0xFFFF_FFFF, 0),
        (0, 0xFFFF_FFFF),
        (0xFFFF_FFFF, 1),
        (0x7FFF_FFFF, 1),
        (0x8000_0000, 0x8000_0000),
        (0x5555_5555, 0xAAAA_AAAA),
        (0x1234_5678, 0x9ABC_DEF0),
        (0xF0F0_F0F0, 0x0FF0_0FF0),
        (0x9E37_79B9, 0xBF58_476D),
        (0xDEAD_BEEF, 0xCAFE_BABE),
    ];
    edge_b.iter().map(|&(a, b)| vec![a, b]).collect()
}

fn extended_verification_inputs(arity: usize) -> Vec<Vec<u32>> {
    let mut suite = synth_verification_inputs(arity);
    let mut rng = SplitMix64(0x53A9_1CE5_C0DE_0001 ^ arity as u64);
    for _ in 0..256 {
        suite.push((0..arity).map(|_| rng.next() as u32).collect());
    }
    let mut seen = FxHashSet::default();
    suite.retain(|v| seen.insert(v.clone()));
    suite
}

pub struct BitTargetSpec {
    pub name: &'static str,
    pub arity: usize,
    pub oracle: fn(&[u32]) -> u32,
}

pub fn extended_unary_targets() -> Vec<BitTargetSpec> {
    vec![
        BitTargetSpec { name: "gray_code", arity: 1, oracle: |a| a[0] ^ (a[0] >> 1) },
        BitTargetSpec { name: "right_propagate_lsb", arity: 1, oracle: |a| a[0] | a[0].wrapping_sub(1) },
        BitTargetSpec { name: "isolate_rightmost_zero", arity: 1, oracle: |a| !a[0] & a[0].wrapping_add(1) },
        BitTargetSpec { name: "trailing_zeros_mask", arity: 1, oracle: |a| !a[0] & a[0].wrapping_sub(1) },
        BitTargetSpec { name: "smear_trailing_ones", arity: 1, oracle: |a| a[0] ^ a[0].wrapping_add(1) },
        BitTargetSpec { name: "turn_off_rightmost_ones", arity: 1, oracle: |a| ((a[0] | a[0].wrapping_sub(1)).wrapping_add(1)) & a[0] },
        BitTargetSpec { name: "clear_lsb", arity: 1, oracle: |a| a[0] & a[0].wrapping_sub(1) },
        BitTargetSpec { name: "isolate_lsb", arity: 1, oracle: |a| a[0] & a[0].wrapping_neg() },
        BitTargetSpec { name: "set_lowest_zero", arity: 1, oracle: |a| a[0] | a[0].wrapping_add(1) },
        BitTargetSpec { name: "trailing_ones_mask", arity: 1, oracle: |a| a[0] ^ a[0].wrapping_sub(1) },
        BitTargetSpec { name: "mul_6x", arity: 1, oracle: |a| a[0].wrapping_mul(6) },
        BitTargetSpec { name: "mul_7x", arity: 1, oracle: |a| a[0].wrapping_mul(7) },
        BitTargetSpec { name: "mul_9x", arity: 1, oracle: |a| a[0].wrapping_mul(9) },
        BitTargetSpec { name: "mul_10x", arity: 1, oracle: |a| a[0].wrapping_mul(10) },
        BitTargetSpec { name: "mul_12x", arity: 1, oracle: |a| a[0].wrapping_mul(12) },
        BitTargetSpec { name: "mul_14x", arity: 1, oracle: |a| a[0].wrapping_mul(14) },
        BitTargetSpec { name: "mul_15x", arity: 1, oracle: |a| a[0].wrapping_mul(15) },
        BitTargetSpec { name: "mul_31x", arity: 1, oracle: |a| a[0].wrapping_mul(31) },
        BitTargetSpec { name: "clear_two_lsbs", arity: 1, oracle: |a| { let c = a[0] & a[0].wrapping_sub(1); c & c.wrapping_sub(1) } },
        BitTargetSpec { name: "x_plus_two_not_x", arity: 1, oracle: |a| a[0].wrapping_add((!a[0]).wrapping_shl(1)) },
    ]
}

pub fn extended_binary_targets() -> Vec<BitTargetSpec> {
    vec![
        BitTargetSpec { name: "bitwise_nand", arity: 2, oracle: |a| !(a[0] & a[1]) },
        BitTargetSpec { name: "bitwise_nor", arity: 2, oracle: |a| !(a[0] | a[1]) },
        BitTargetSpec { name: "bitwise_xnor", arity: 2, oracle: |a| !(a[0] ^ a[1]) },
        BitTargetSpec { name: "and_not", arity: 2, oracle: |a| a[0] & !a[1] },
        BitTargetSpec { name: "or_not", arity: 2, oracle: |a| a[0] | !a[1] },
        BitTargetSpec { name: "logical_half_diff", arity: 2, oracle: |a| a[0].wrapping_sub(a[1]) >> 1 },
        BitTargetSpec { name: "add_plus_one", arity: 2, oracle: |a| a[0].wrapping_add(a[1]).wrapping_add(1) },
        BitTargetSpec { name: "sub_minus_one", arity: 2, oracle: |a| a[0].wrapping_sub(a[1]).wrapping_sub(1) },
        BitTargetSpec { name: "sub_plus_one", arity: 2, oracle: |a| a[0].wrapping_sub(a[1]).wrapping_add(1) },
        BitTargetSpec { name: "two_x_plus_y", arity: 2, oracle: |a| a[0].wrapping_shl(1).wrapping_add(a[1]) },
        BitTargetSpec { name: "two_x_minus_y", arity: 2, oracle: |a| a[0].wrapping_shl(1).wrapping_sub(a[1]) },
        BitTargetSpec { name: "x_plus_two_y", arity: 2, oracle: |a| a[0].wrapping_add(a[1].wrapping_shl(1)) },
        BitTargetSpec { name: "xor_or_diff", arity: 2, oracle: |a| (a[0] | a[1]).wrapping_sub(a[0] & a[1]) },
        BitTargetSpec { name: "avg_floor_carryless", arity: 2, oracle: |a| ((a[0] as u64 + a[1] as u64) >> 1) as u32 },
        BitTargetSpec { name: "avg_ceil_carryless", arity: 2, oracle: |a| ((a[0] as u64 + a[1] as u64 + 1) >> 1) as u32 },
        BitTargetSpec { name: "three_x_plus_y", arity: 2, oracle: |a| a[0].wrapping_mul(3).wrapping_add(a[1]) },
    ]
}

#[derive(Debug, Clone)]
pub struct DiscoveredProgram {
    pub name: String,
    pub arity: usize,
    pub solved: bool,
    pub size: Option<usize>,
    pub span: Option<usize>,
    pub compact: Option<String>,
    pub disp_expr: Option<String>,
    pub verify_passed: usize,
}

#[derive(Debug, Clone)]
pub struct DiscoveredRule {
    pub arity: usize,
    pub lhs_size: usize,
    pub rhs_size: usize,
    pub size_saved: usize,
    pub lhs_compact: String,
    pub rhs_compact: String,
    pub lhs_disp: String,
    pub rhs_disp: String,
    pub certifiable: bool,
    pub cert_kind: Option<&'static str>,
    pub cert_disp: Option<String>,
    pub verify_passed: usize,
}

#[derive(Debug)]
pub struct ParallelEnumReport {
    pub arity: usize,
    pub max_size: usize,
    pub rule_max_size: usize,
    pub threads: usize,
    pub candidates_tested: u64,
    pub unique_retained: usize,
    pub capped: bool,
    pub wall_ns: u128,
    pub worker_cpu_ns: Option<u64>,
    pub bucket_sizes: Vec<usize>,
    pub programs: Vec<DiscoveredProgram>,
    pub rules: Vec<DiscoveredRule>,
}

fn is_nontrivial_rule(lhs: &BitExpr, rhs: &BitExpr) -> bool {
    // Skip constant folding where both children are constants or trivial zero/self identities on constants.
    fn has_var(e: &BitExpr) -> bool {
        match e {
            BitExpr::Var(_) => true,
            BitExpr::Const(_) => false,
            BitExpr::Un(_, a) => has_var(a),
            BitExpr::Bin(_, a, b) => has_var(a) || has_var(b),
        }
    }
    if !has_var(lhs) {
        return false;
    }
    // Keep non-trivial simplifications (`size_saved >= 1`), filtering out bare zero-identities
    // and compound instantiations of double-involution (`Not(Not(e))`, `Neg(Neg(e))`) or self-op (`op(e, e)`).
    match lhs {
        BitExpr::Un(BitUnaryOp::Not, inner)
            if matches!(inner.as_ref(), BitExpr::Un(BitUnaryOp::Not, x) if !matches!(x.as_ref(), BitExpr::Var(_))) =>
        {
            false
        }
        BitExpr::Un(BitUnaryOp::Neg, inner)
            if matches!(inner.as_ref(), BitExpr::Un(BitUnaryOp::Neg, x) if !matches!(x.as_ref(), BitExpr::Var(_))) =>
        {
            false
        }
        BitExpr::Bin(
            BitBinaryOp::Sub | BitBinaryOp::Xor | BitBinaryOp::And | BitBinaryOp::Or,
            a,
            b,
        ) if a == b && !matches!(a.as_ref(), BitExpr::Var(_)) => false,
        BitExpr::Bin(
            BitBinaryOp::Add | BitBinaryOp::Sub | BitBinaryOp::Xor | BitBinaryOp::Or,
            a,
            b,
        ) if matches!(a.as_ref(), BitExpr::Const(0)) || matches!(b.as_ref(), BitExpr::Const(0)) => {
            false
        }
        BitExpr::Bin(BitBinaryOp::And, a, b)
            if matches!(a.as_ref(), BitExpr::Const(0)) || matches!(b.as_ref(), BitExpr::Const(0)) =>
        {
            false
        }
        _ => lhs.size() > rhs.size(),
    }
}

/// Multi-core parallel bottom-up observational-equivalence superoptimizer and rewrite-rule miner.
pub fn parallel_bit_discover(
    arity: usize,
    targets: &[BitTargetSpec],
    max_size: usize,
    rule_max_size: usize,
    candidate_cap: u64,
    bucket_cap: usize,
    max_rules: usize,
    threads: usize,
) -> Result<ParallelEnumReport, String> {
    let start = Instant::now();
    let fast_inputs = fast_signature_inputs(arity);
    let verify_suite = extended_verification_inputs(arity);

    let target_sigs: Vec<Sig> = targets
        .iter()
        .map(|t| {
            let mut s = [0u32; SIG_LEN];
            for (i, inp) in fast_inputs.iter().enumerate() {
                s[i] = (t.oracle)(inp);
            }
            s
        })
        .collect();
    let target_expected: Vec<Vec<u32>> = targets
        .iter()
        .map(|t| verify_suite.iter().map(|inp| (t.oracle)(inp)).collect())
        .collect();

    let mut target_by_sig: FxHashMap<Sig, Vec<usize>> = FxHashMap::default();
    for (idx, &sig) in target_sigs.iter().enumerate() {
        target_by_sig.entry(sig).or_default().push(idx);
    }

    let mut solved_exprs: Vec<Option<BitExpr>> = vec![None; targets.len()];
    let mut arena: Vec<ArenaEntry> = Vec::new();
    let mut buckets: Vec<Vec<u32>> = vec![Vec::new(); max_size + 1];
    let mut seen: FxHashMap<Sig, u32> = FxHashMap::default();
    let mut rules: Vec<DiscoveredRule> = Vec::new();
    let mut rule_keys: FxHashSet<(BitExpr, BitExpr)> = FxHashSet::default();

    let unary_ops = [
        BitUnaryOp::Not,
        BitUnaryOp::Neg,
        BitUnaryOp::Shl1,
        BitUnaryOp::Shr1,
    ];
    let binary_ops = [
        BitBinaryOp::Add,
        BitBinaryOp::Sub,
        BitBinaryOp::Xor,
        BitBinaryOp::And,
        BitBinaryOp::Or,
    ];

    let mut total_tested = 0u64;
    let mut total_worker_cpu = Some(0u64);
    let mut candidate_capped = false;
    let mut bucket_capped = false;

    // Seed size 1 atoms: variables + constants {0, 1}.
    let mut seed_nodes = Vec::new();
    for v in 0..arity {
        seed_nodes.push(ArenaNode::Var(v as u8));
    }
    seed_nodes.push(ArenaNode::Const(0));
    seed_nodes.push(ArenaNode::Const(1));

    for node in seed_nodes {
        total_tested += 1;
        let mut sig = [0u32; SIG_LEN];
        for (i, inp) in fast_inputs.iter().enumerate() {
            sig[i] = match node {
                ArenaNode::Var(v) => inp[v as usize],
                ArenaNode::Const(c) => c,
                _ => unreachable!(),
            };
        }
        let id = arena.len() as u32;
        arena.push(ArenaEntry { node, size: 1, sig });
        if let Some(tlist) = target_by_sig.get(&sig) {
            let expr = materialize(&arena, id);
            for &ti in tlist {
                if solved_exprs[ti].is_none()
                    && verify_suite
                        .iter()
                        .zip(&target_expected[ti])
                        .all(|(inp, &exp)| expr.eval(inp) == exp)
                {
                    solved_exprs[ti] = Some(expr.clone());
                }
            }
        }
        if seen.entry(sig).or_insert(id) == &id {
            buckets[1].push(id);
        }
    }

    #[derive(Clone, Copy)]
    enum WorkItem {
        Unary {
            op: BitUnaryOp,
            start: usize,
            end: usize,
        },
        Binary {
            op: BitBinaryOp,
            lsz: usize,
            rsz: usize,
            comm: bool,
            l_start: usize,
            l_end: usize,
        },
    }

    let n_threads = threads.max(1);

    for sz in 2..=max_size {
        if candidate_capped || total_tested >= candidate_cap {
            candidate_capped = true;
            break;
        }
        let mut work: Vec<WorkItem> = Vec::new();
        let prev_len = buckets[sz - 1].len();
        if prev_len > 0 {
            let chunk = 256usize;
            for &op in &unary_ops {
                let mut s = 0;
                while s < prev_len {
                    let e = (s + chunk).min(prev_len);
                    work.push(WorkItem::Unary {
                        op,
                        start: s,
                        end: e,
                    });
                    s = e;
                }
            }
        }
        for lsz in 1..sz - 1 {
            let rsz = sz - 1 - lsz;
            let l_len = buckets[lsz].len();
            let r_len = buckets[rsz].len();
            if l_len == 0 || r_len == 0 {
                continue;
            }
            for &op in &binary_ops {
                let comm = op != BitBinaryOp::Sub;
                if comm && lsz > rsz {
                    continue;
                }
                let target_pairs = 65_536usize;
                let chunk = (target_pairs / r_len.max(1)).clamp(1, 2048).min(l_len);
                let mut s = 0;
                while s < l_len {
                    let e = (s + chunk).min(l_len);
                    work.push(WorkItem::Binary {
                        op,
                        lsz,
                        rsz,
                        comm,
                        l_start: s,
                        l_end: e,
                    });
                    s = e;
                }
            }
        }
        if work.is_empty() {
            continue;
        }

        let mine_rules_this_sz = sz <= rule_max_size && rules.len() < max_rules;
        let already_solved: Vec<bool> = solved_exprs.iter().map(Option::is_some).collect();
        let global_tested = AtomicU64::new(total_tested);
        let next_work = AtomicUsize::new(0);

        // Snapshot read-only references for workers.
        let arena_ref = &arena;
        let buckets_ref = &buckets;
        let seen_ref = &seen;
        let target_map_ref = &target_by_sig;
        let already_solved_ref = &already_solved;
        let verify_ref = &verify_suite;
        let expected_ref = &target_expected;
        let work_ref = &work;

        struct ChunkOut {
            chunk_idx: usize,
            novel: Vec<(Sig, ArenaNode)>,
            hits: Vec<(usize, BitExpr)>,
            raw_rules: Vec<(ArenaNode, u32)>,
        }

        let mut all_chunks: Vec<ChunkOut> = Vec::new();
        let mut layer_cpu = Some(0u64);

        std::thread::scope(|scope| {
            let workers = n_threads.min(work_ref.len());
            let handles: Vec<_> = (0..workers)
                .map(|_| {
                    scope.spawn(|| {
                        let t0 = thread_cpu_ns();
                        let mut outputs: Vec<ChunkOut> = Vec::new();
                        let mut local_seen: FxHashSet<Sig> = FxHashSet::default();
                        loop {
                            let wi = next_work.fetch_add(1, Ordering::Relaxed);
                            if wi >= work_ref.len() {
                                break;
                            }
                            if global_tested.load(Ordering::Relaxed) >= candidate_cap {
                                break;
                            }
                            local_seen.clear();
                            let mut novel: Vec<(Sig, ArenaNode)> = Vec::new();
                            let mut hits: Vec<(usize, BitExpr)> = Vec::new();
                            let mut chunk_hit_mask = vec![false; already_solved_ref.len()];
                            let mut raw_rules: Vec<(ArenaNode, u32)> = Vec::new();
                            let mut local_tested = 0u64;

                            let mut handle_cand =
                                |node: ArenaNode, sig: Sig, tested: &mut u64| {
                                    *tested += 1;
                                    if let Some(tlist) = target_map_ref.get(&sig) {
                                        let mut expr_opt = None;
                                        for &ti in tlist {
                                            if already_solved_ref[ti] || chunk_hit_mask[ti] {
                                                continue;
                                            }
                                            let expr = expr_opt.get_or_insert_with(|| match node {
                                                ArenaNode::Un(op, a) => BitExpr::Un(
                                                    op,
                                                    Box::new(materialize(arena_ref, a)),
                                                ),
                                                ArenaNode::Bin(op, a, b) => BitExpr::Bin(
                                                    op,
                                                    Box::new(materialize(arena_ref, a)),
                                                    Box::new(materialize(arena_ref, b)),
                                                ),
                                                _ => unreachable!(),
                                            });
                                            if verify_ref
                                                .iter()
                                                .zip(&expected_ref[ti])
                                                .all(|(inp, &exp)| expr.eval(inp) == exp)
                                            {
                                                chunk_hit_mask[ti] = true;
                                                hits.push((ti, expr.clone()));
                                            }
                                        }
                                    }
                                    if let Some(&canon_id) = seen_ref.get(&sig) {
                                        if mine_rules_this_sz
                                            && raw_rules.len() < 64
                                            && (arena_ref[canon_id as usize].size as usize) < sz
                                        {
                                            raw_rules.push((node, canon_id));
                                        }
                                    } else if sz < max_size && local_seen.insert(sig) {
                                        novel.push((sig, node));
                                    }
                                };

                            match work_ref[wi] {
                                WorkItem::Unary { op, start, end } => {
                                    for &aid in &buckets_ref[sz - 1][start..end] {
                                        let sig = eval_un_sig(op, &arena_ref[aid as usize].sig);
                                        handle_cand(
                                            ArenaNode::Un(op, aid),
                                            sig,
                                            &mut local_tested,
                                        );
                                    }
                                }
                                WorkItem::Binary {
                                    op,
                                    lsz,
                                    rsz,
                                    comm,
                                    l_start,
                                    l_end,
                                } => {
                                    let lb = &buckets_ref[lsz];
                                    let rb = &buckets_ref[rsz];
                                    let mut next_check = 0u64;
                                    for li in l_start..l_end {
                                        if local_tested >= next_check {
                                            if global_tested.load(Ordering::Relaxed) + local_tested
                                                >= candidate_cap
                                            {
                                                break;
                                            }
                                            next_check = local_tested + 16_384;
                                        }
                                        let aid = lb[li];
                                        let asig = &arena_ref[aid as usize].sig;
                                        let first = if comm && lsz == rsz { li } else { 0 };
                                        for &bid in &rb[first..] {
                                            let sig =
                                                eval_bin_sig(op, asig, &arena_ref[bid as usize].sig);
                                            handle_cand(
                                                ArenaNode::Bin(op, aid, bid),
                                                sig,
                                                &mut local_tested,
                                            );
                                        }
                                    }
                                }
                            }
                            global_tested.fetch_add(local_tested, Ordering::Relaxed);
                            if !novel.is_empty() || !hits.is_empty() || !raw_rules.is_empty() {
                                outputs.push(ChunkOut {
                                    chunk_idx: wi,
                                    novel,
                                    hits,
                                    raw_rules,
                                });
                            }
                        }
                        let cpu = thread_cpu_ns()
                            .zip(t0)
                            .and_then(|(e, s)| e.checked_sub(s));
                        (outputs, cpu)
                    })
                })
                .collect();

            for h in handles {
                let (outs, cpu) = h.join().unwrap();
                layer_cpu = layer_cpu.zip(cpu).and_then(|(a, b)| a.checked_add(b));
                all_chunks.extend(outs);
            }
        });

        total_tested = global_tested.load(Ordering::Relaxed);
        total_worker_cpu = total_worker_cpu
            .zip(layer_cpu)
            .and_then(|(a, b)| a.checked_add(b));
        if total_tested >= candidate_cap {
            candidate_capped = true;
        }

        // Deterministic merge ordered by chunk_idx.
        all_chunks.sort_by_key(|c| c.chunk_idx);
        for chunk in all_chunks {
            for (ti, expr) in chunk.hits {
                if solved_exprs[ti].is_none() {
                    solved_exprs[ti] = Some(expr);
                }
            }
            for (sig, node) in chunk.novel {
                if let std::collections::hash_map::Entry::Vacant(v) = seen.entry(sig) {
                    if buckets[sz].len() >= bucket_cap {
                        bucket_capped = true;
                        break;
                    }
                    let id = arena.len() as u32;
                    arena.push(ArenaEntry {
                        node,
                        size: sz as u8,
                        sig,
                    });
                    v.insert(id);
                    buckets[sz].push(id);
                }
            }
            for (node, canon_id) in chunk.raw_rules {
                if rules.len() >= max_rules {
                    break;
                }
                let lhs = match node {
                    ArenaNode::Un(op, a) => BitExpr::Un(op, Box::new(materialize(&arena, a))),
                    ArenaNode::Bin(op, a, b) => BitExpr::Bin(
                        op,
                        Box::new(materialize(&arena, a)),
                        Box::new(materialize(&arena, b)),
                    ),
                    _ => continue,
                };
                let rhs = materialize(&arena, canon_id);
                if !is_nontrivial_rule(&lhs, &rhs) {
                    continue;
                }
                if !verify_suite
                    .iter()
                    .all(|inp| lhs.eval(inp) == rhs.eval(inp))
                {
                    continue;
                }
                if !rule_keys.insert((lhs.clone(), rhs.clone())) {
                    continue;
                }
                let cert = prove_bit_cert(&lhs, &rhs);
                let cert_disp = match &cert {
                    Some(c) if bit_cert_check(&lhs, &rhs, c) => Some(c.to_disp()?),
                    _ => None,
                };
                let ckind = cert
                    .as_ref()
                    .filter(|_| cert_disp.is_some())
                    .map(cert_kind);
                rules.push(DiscoveredRule {
                    arity,
                    lhs_size: lhs.size(),
                    rhs_size: rhs.size(),
                    size_saved: lhs.size() - rhs.size(),
                    lhs_compact: lhs.fmt_compact(),
                    rhs_compact: rhs.fmt_compact(),
                    lhs_disp: lhs.to_disp()?,
                    rhs_disp: rhs.to_disp()?,
                    certifiable: cert_disp.is_some(),
                    cert_kind: ckind,
                    cert_disp,
                    verify_passed: verify_suite.len(),
                });
            }
        }
    }

    let mut programs = Vec::with_capacity(targets.len());
    for (spec, prog) in targets.iter().zip(solved_exprs) {
        let (solved, size, span, compact, disp_expr) = match prog {
            Some(e) => (
                true,
                Some(e.size()),
                Some(bit_span(&e)),
                Some(e.fmt_compact()),
                Some(e.to_disp()?),
            ),
            None => (false, None, None, None, None),
        };
        programs.push(DiscoveredProgram {
            name: spec.name.into(),
            arity: spec.arity,
            solved,
            size,
            span,
            compact,
            disp_expr,
            verify_passed: if solved { verify_suite.len() } else { 0 },
        });
    }

    Ok(ParallelEnumReport {
        arity,
        max_size,
        rule_max_size,
        threads: n_threads,
        candidates_tested: total_tested,
        unique_retained: arena.len(),
        capped: candidate_capped || bucket_capped,
        wall_ns: start.elapsed().as_nanos(),
        worker_cpu_ns: total_worker_cpu,
        bucket_sizes: buckets.into_iter().skip(1).map(|b| b.len()).collect(),
        programs,
        rules,
    })
}

fn json_opt_str(s: Option<&str>) -> String {
    s.map_or_else(|| "null".into(), |v| format!("{v:?}"))
}

fn format_enum_json(rep: &ParallelEnumReport) -> String {
    let solved = rep.programs.iter().filter(|p| p.solved).count();
    let cands_per_sec = if rep.wall_ns > 0 {
        ((rep.candidates_tested as f64) * 1e9 / (rep.wall_ns as f64)).round() as u64
    } else {
        0
    };
    let eff_cores = rep
        .worker_cpu_ns
        .filter(|_| rep.wall_ns > 0)
        .map(|c| format!("{:.2}", c as f64 / rep.wall_ns as f64))
        .unwrap_or_else(|| "null".into());
    let buckets = rep
        .bucket_sizes
        .iter()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join(",");
    let progs = rep
        .programs
        .iter()
        .map(|p| {
            format!(
                r#"{{"name":{:?},"arity":{},"solved":{},"size":{},"span":{},"verify_passed":{},"program":{},"disp_expr":{}}}"#,
                p.name,
                p.arity,
                p.solved,
                json_number(p.size),
                json_number(p.span),
                p.verify_passed,
                json_opt_str(p.compact.as_deref()),
                json_opt_str(p.disp_expr.as_deref()),
            )
        })
        .collect::<Vec<_>>()
        .join(",");
    let rules = rep
        .rules
        .iter()
        .map(|r| {
            format!(
                r#"{{"arity":{},"lhs_size":{},"rhs_size":{},"size_saved":{},"lhs":{:?},"rhs":{:?},"lhs_disp":{:?},"rhs_disp":{:?},"certifiable":{},"cert_kind":{},"cert_disp":{},"verify_passed":{}}}"#,
                r.arity,
                r.lhs_size,
                r.rhs_size,
                r.size_saved,
                r.lhs_compact,
                r.rhs_compact,
                r.lhs_disp,
                r.rhs_disp,
                r.certifiable,
                json_opt_str(r.cert_kind),
                json_opt_str(r.cert_disp.as_deref()),
                r.verify_passed,
            )
        })
        .collect::<Vec<_>>()
        .join(",");
    let cert_rules = rep.rules.iter().filter(|r| r.certifiable).count();
    format!(
        r#"{{"arity":{},"max_size":{},"rule_max_size":{},"threads":{},"candidates_tested":{},"candidates_per_sec":{cands_per_sec},"unique_retained":{},"capped":{},"wall_ns":{},"worker_cpu_ns":{},"effective_cores":{eff_cores},"bucket_sizes":[{buckets}],"solved":{solved},"total_targets":{},"rules_discovered":{},"rules_certifiable":{cert_rules},"programs":[{progs}],"rules":[{rules}]}}"#,
        rep.arity,
        rep.max_size,
        rep.rule_max_size,
        rep.threads,
        rep.candidates_tested,
        rep.unique_retained,
        rep.capped,
        rep.wall_ns,
        json_number(rep.worker_cpu_ns),
        rep.programs.len(),
        rep.rules.len(),
    )
}

pub fn run_discover(cfg: &DiscoverConfig, threads: usize) -> Result<String, String> {
    let total_start = Instant::now();
    let (certified, cert_wall_ns, cert_cpu_ns) = discover_certified_specs(cfg.max_k, threads)?;
    let unary = parallel_bit_discover(
        1,
        &extended_unary_targets(),
        cfg.unary_max_size,
        cfg.rule_max_size,
        cfg.candidate_cap,
        cfg.bucket_cap,
        160,
        threads,
    )?;
    // Binary rule mining is capped at size 5 to keep rewrite search bounded.
    let binary = parallel_bit_discover(
        2,
        &extended_binary_targets(),
        cfg.binary_max_size,
        cfg.rule_max_size.min(5),
        cfg.candidate_cap,
        cfg.bucket_cap,
        160,
        threads,
    )?;

    let new_certified = certified.iter().filter(|r| r.is_new).count();
    let sub_cancel_wins = certified
        .iter()
        .filter(|r| r.shift_only_size.is_some_and(|s| r.impl_size < s))
        .count();
    let all_checked = certified.iter().all(|r| r.checked);

    let cert_rows = certified
        .iter()
        .map(|r| {
            let extra = if cfg.include_certs {
                format!(
                    r#","spec_disp":{:?},"impl_disp":{:?},"cert_disp":{:?}"#,
                    r.spec_disp, r.impl_disp, r.cert_disp
                )
            } else {
                String::new()
            };
            format!(
                r#"{{"name":{:?},"category":{:?},"is_new":{},"k":{},"spec_size":{},"shift_only_size":{},"impl_size":{},"impl_span":{},"impl_add_sub":{},"cert_kind":{:?},"trace_steps":{},"checked":{},"program":{:?}{extra}}}"#,
                r.name,
                r.category,
                r.is_new,
                json_number(r.k),
                r.spec_size,
                json_number(r.shift_only_size),
                r.impl_size,
                r.impl_span,
                r.impl_add_sub,
                r.cert_kind,
                r.trace_steps,
                r.checked,
                r.compact,
            )
        })
        .collect::<Vec<_>>()
        .join(",");

    let total_wall_ns = total_start.elapsed().as_nanos();
    let total_cands = unary.candidates_tested + binary.candidates_tested;
    let search_wall = unary.wall_ns + binary.wall_ns;
    let combined_cps = if search_wall > 0 {
        ((total_cands as f64) * 1e9 / (search_wall as f64)).round() as u64
    } else {
        0
    };

    Ok(format!(
        r#"{{"threads":{threads},"max_k":{},"total_wall_ns":{total_wall_ns},"combined_candidates":{total_cands},"combined_candidates_per_sec":{combined_cps},"certified_specs":{{"total":{},"new_beyond_22_archive":{new_certified},"sub_cancel_strict_wins":{sub_cancel_wins},"all_self_checked":{all_checked},"wall_ns":{cert_wall_ns},"worker_cpu_ns":{},"specs":[{cert_rows}]}},"unary_superopt":{},"binary_superopt":{}}}"#,
        cfg.max_k,
        certified.len(),
        json_number(cert_cpu_ns),
        format_enum_json(&unary),
        format_enum_json(&binary),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn certified_multiplier_and_hybrid_table_checks_and_beats_shift_only() {
        let (specs, _, _) = discover_certified_specs(129, 2).unwrap();
        assert!(specs.iter().all(|s| s.checked));
        // 63x = shl1^6(x) - x has size 9 vs pure shift-add size 16.
        let s63 = specs.iter().find(|s| s.name == "mul_63x").unwrap();
        assert!(s63.is_new);
        assert_eq!(s63.impl_size, 9);
        assert_eq!(s63.cert_kind, "BSubCancel");
        assert!(s63.impl_size < s63.shift_only_size.unwrap());
        assert!(s63.trace_steps <= 256);

        // 127x = shl1^7(x) - x has size 10 vs pure shift-add size 19.
        let s127 = specs.iter().find(|s| s.name == "mul_127x").unwrap();
        assert!(s127.is_new);
        assert_eq!(s127.impl_size, 10);
        assert_eq!(s127.cert_kind, "BSubCancel");
        assert!(s127.impl_size < s127.shift_only_size.unwrap());
        assert!(s127.trace_steps <= 300);

        // 14x = shl1^4(x) - shl1(x) has size 8 vs pure shift-add size 9.
        let s14 = specs.iter().find(|s| s.name == "mul_14x").unwrap();
        assert!(s14.is_new);
        assert_eq!(s14.impl_size, 8);
        assert_eq!(s14.cert_kind, "BSubCancel");

        // Hybrid congruence specs certify cleanly.
        let h_sub = specs.iter().find(|s| s.name == "mul_63x_sub_clear_two_lsbs").unwrap();
        assert_eq!(h_sub.cert_kind, "BSubCong");
        let h_xor = specs.iter().find(|s| s.name == "mul_63x_xor_clear_two_lsbs").unwrap();
        assert_eq!(h_xor.cert_kind, "BXorCong");
        let h_scaled = specs.iter().find(|s| s.name == "mul_31x_xor_5_isolate_lsb").unwrap();
        assert_eq!(h_scaled.cert_kind, "BXorCong");
    }

    #[test]
    fn parallel_bit_discover_is_deterministic_and_finds_programs_and_rules() {
        let u1 = parallel_bit_discover(1, &extended_unary_targets(), 6, 4, 2_000_000, 10_000, 32, 1)
            .unwrap();
        let u4 = parallel_bit_discover(1, &extended_unary_targets(), 6, 4, 2_000_000, 10_000, 32, 4)
            .unwrap();
        assert_eq!(u1.unique_retained, u4.unique_retained);
        assert_eq!(u1.bucket_sizes, u4.bucket_sizes);
        assert_eq!(
            u1.programs.iter().map(|p| (&p.name, &p.compact)).collect::<Vec<_>>(),
            u4.programs.iter().map(|p| (&p.name, &p.compact)).collect::<Vec<_>>()
        );
        let gray = u4.programs.iter().find(|p| p.name == "gray_code").unwrap();
        assert!(gray.solved);
        assert_eq!(gray.size, Some(4));
        assert!(!u4.rules.is_empty());

        let b4 = parallel_bit_discover(2, &extended_binary_targets(), 5, 4, 2_000_000, 10_000, 32, 4)
            .unwrap();
        for name in ["bitwise_nand", "bitwise_nor", "bitwise_xnor", "add_plus_one", "sub_minus_one"] {
            let p = b4.programs.iter().find(|p| p.name == name).unwrap();
            assert!(p.solved, "expected {name} to be solved at size <= 5");
        }
        assert!(!b4.rules.is_empty());
    }

    #[test]
    fn bucket_cap_and_candidate_cap_report_truncation() {
        let exhaustive =
            parallel_bit_discover(1, &extended_unary_targets(), 3, 3, 10_000_000, 10_000, 16, 2)
                .unwrap();
        assert!(!exhaustive.capped);

        let bucket_capped =
            parallel_bit_discover(1, &extended_unary_targets(), 4, 3, 10_000_000, 4, 16, 2)
                .unwrap();
        assert!(bucket_capped.capped, "dropping vacant signatures at bucket_cap must set capped");
        assert_eq!(bucket_capped.bucket_sizes[1], 4);
        assert!(
            bucket_capped.bucket_sizes[2] > 0,
            "hitting bucket_cap at size 2 must not abort higher size layers"
        );

        let cand_capped =
            parallel_bit_discover(1, &extended_unary_targets(), 6, 4, 200, 10_000, 16, 2).unwrap();
        assert!(cand_capped.capped, "hitting candidate_cap must set capped");
    }
}
