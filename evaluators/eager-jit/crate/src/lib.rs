//! eager-jit — rust-eager's sequential hash-consed tree-calculus reducer, plus a lifted
//! tier: fork handles are partially evaluated into a small IR (`ir`), run by a reference
//! evaluator or compiled to machine code by Cranelift (`jit`).
//!
//! Module map: [`arena`] (nodes, hash-cons table, scopes, snapshots' frozen tier) ·
//! [`interp`] (the tier-0 eager/lazy reducers, heat counts, the JIT hook) · [`memo`] (the
//! growing direct-mapped apply cache) · [`ir`] (lifter + IR + evaluator) · [`jit`] (Cranelift
//! tier) · [`codec`] (ternary) · [`machine`] (native `m_advance`) · [`profile`] (cost
//! centres) · [`snapshot`] (persistent reduction cache) · `native` (N-API session).
// Some accessors serve only tests and the N-API build.
#![allow(dead_code)]

mod arena;
mod codec;
mod interp;
mod ir;
mod jit;
mod machine;
mod memo;
mod profile;
mod snapshot;
#[cfg(all(not(target_arch = "wasm32"), feature = "napi"))]
mod native;
#[cfg(test)]
mod tests;

/// The native session's default tier-up point, in calls (`ir::TIER_UP_CALLS`).
pub const TIER_UP_CALLS: u32 = ir::TIER_UP_CALLS;

/// Left-fold-apply ternary `terms` and dump the normal form (the native CLI's workload):
/// `(normal form, reduce ms, interactions, jit_stats)`, `None` on budget exhaustion or a
/// loop. `jit` runs the native tier (tier-up after `tier_up` calls), else the interpreter.
/// `runs > 1` repeats the workload in one arena with the memo emptied in between (compiled
/// code kept), timing and counting the last run only: the warm-code figure.
pub fn reduce_fold_timed(terms: &[Vec<u8>], budget: i64, jit: bool, tier_up: u32, runs: u32) -> Option<(String, f64, u64, [u64; 10])> {
    let mut a = if jit { arena::Arena::new_jit() } else { arena::Arena::new() };
    a.jit.tier_up_calls = tier_up;
    let mut last = None;
    for run in 0..runs.max(1) {
        if run > 0 {
            a.memo.set_limit(0);
            a.jit.clear_memo2();
        }
        let start = a.interactions;
        let t0 = std::time::Instant::now();
        let mut b = budget;
        let mut acc: Option<u32> = None;
        for t in terms {
            let mut i = 0usize;
            let term = a.parse(t, &mut i);
            acc = Some(match acc {
                None => term,
                Some(f) => a.reduce(f, term, &mut b).ok()?,
            });
        }
        let mut out = Vec::new();
        a.dump_emit(acc?, &mut out, &mut b).ok()?;
        last = Some((String::from_utf8(out).ok()?, t0.elapsed().as_secs_f64() * 1000.0, a.interactions - start));
    }
    let (nf, ms, interactions) = last?;
    Some((nf, ms, interactions, a.jit_stats()))
}
