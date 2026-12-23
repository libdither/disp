//! Fast native Rust wire-graph evaluator, proof-producing rewrite searcher,
//! parallel CEGIS spec synthesizer (Phase 5), and multi-generation recursive
//! policy evolver (Phase 6) for `lib/wire/`.
//!
//! Zero external crates beyond `rustc-hash` (already a `disp-boot` dependency).
//! Every algebraic rewrite emits an explicit `(path, rule)` trace in the exact
//! format verified by `lib/wire/search.disp`'s kernel-checked `wtrace_sound`,
//! so Rust search remains completely untrusted.

use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Instant;

// ---- 1. Reference-matching flat wire graph & deterministic evaluator ----

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Port {
    pub node: usize,
    pub slot: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Edge {
    pub src: Port,
    pub dst: Port,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WireOp {
    Add32,
    Sub32,
    Xor32,
    And32,
    Or32,
    Shl1,
    Const32(u32),
    Box(usize),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WireNode {
    pub op: WireOp,
}

/// Native evaluator for validated graphs with copyable 32-bit ports.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WireGraph {
    pub num_inputs: usize,
    pub num_outputs: usize,
    pub nodes: Vec<WireNode>,
    pub edges: Vec<Edge>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WireStatus {
    Done(Vec<u32>),
    Fault(&'static str),
    Stuck(&'static str),
    Fuel,
}

impl WireGraph {
    /// Deterministic smallest-ready-ID topological schedule matching `lib/wire/eval.disp:wire_schedule`.
    pub fn schedule(&self) -> Option<Vec<usize>> {
        let n = self.nodes.len();
        let mut incoming: Vec<Vec<usize>> = vec![Vec::new(); n + 1];
        for e in &self.edges {
            if e.src.node > n || e.dst.node > n {
                return None;
            }
            incoming[e.dst.node].push(e.src.node);
        }
        let mut pending: Vec<usize> = (1..=n).collect();
        let mut done: Vec<bool> = vec![false; n + 1];
        done[0] = true;
        let mut order = Vec::with_capacity(n);
        while !pending.is_empty() {
            let pos = pending
                .iter()
                .position(|&id| incoming[id].iter().all(|&s| done[s]))?;
            let id = pending.remove(pos);
            done[id] = true;
            order.push(id);
        }
        Some(order)
    }

    /// Execute graph under deterministic schedule, charging 1 fuel per node (including boxes).
    pub fn run(&self, regions: &[WireGraph], inputs: &[u32], fuel: u64) -> WireStatus {
        self.run_inner(regions, regions.len(), inputs, fuel).0
    }

    fn run_inner(
        &self,
        regions: &[WireGraph],
        limit: usize,
        inputs: &[u32],
        mut fuel: u64,
    ) -> (WireStatus, u64) {
        if inputs.len() != self.num_inputs {
            return (WireStatus::Stuck("input arity"), fuel);
        }
        let Some(order) = self.schedule() else {
            return (WireStatus::Stuck("cycle"), fuel);
        };
        let mut env: FxHashMap<Port, u32> = FxHashMap::default();
        for (slot, &val) in inputs.iter().enumerate() {
            env.insert(Port { node: 0, slot }, val);
        }
        let read_args = |node_id: usize,
                         expected: Option<usize>,
                         env: &FxHashMap<Port, u32>|
         -> Result<Vec<u32>, &'static str> {
            let mut inc: Vec<(usize, Port)> = self
                .edges
                .iter()
                .filter(|e| e.dst.node == node_id)
                .map(|e| (e.dst.slot, e.src))
                .collect();
            inc.sort_by_key(|&(slot, _)| slot);
            if let Some(exp) = expected {
                if inc.len() != exp {
                    return Err("output arity");
                }
            }
            let mut args = Vec::with_capacity(inc.len());
            for (idx, (slot, src)) in inc.into_iter().enumerate() {
                if slot != idx {
                    return Err("missing or duplicate input");
                }
                let val = *env.get(&src).ok_or("missing source")?;
                args.push(val);
            }
            Ok(args)
        };

        for id in order {
            if fuel == 0 {
                return (WireStatus::Fuel, 0);
            }
            let args = match read_args(id, None, &env) {
                Ok(a) => a,
                Err(msg) => return (WireStatus::Stuck(msg), fuel),
            };
            fuel -= 1;
            let res = match (&self.nodes[id - 1].op, args.as_slice()) {
                (WireOp::Add32, [x, y]) => vec![x.wrapping_add(*y)],
                (WireOp::Sub32, [x, y]) => vec![x.wrapping_sub(*y)],
                (WireOp::Xor32, [x, y]) => vec![x ^ y],
                (WireOp::And32, [x, y]) => vec![x & y],
                (WireOp::Or32, [x, y]) => vec![x | y],
                (WireOp::Shl1, [x]) => vec![x.wrapping_shl(1)],
                (WireOp::Const32(c), []) => vec![*c],
                (WireOp::Box(idx), _) => {
                    if *idx >= limit {
                        return (WireStatus::Stuck("child index"), fuel);
                    }
                    let (st, left) = regions[*idx].run_inner(regions, *idx, &args, fuel);
                    fuel = left;
                    match st {
                        WireStatus::Done(ys) => ys,
                        other => return (other, fuel),
                    }
                }
                _ => return (WireStatus::Fault("word operation or arity"), fuel),
            };
            for (slot, val) in res.into_iter().enumerate() {
                env.insert(Port { node: id, slot }, val);
            }
        }
        match read_args(0, Some(self.num_outputs), &env) {
            Ok(out) => (WireStatus::Done(out), fuel),
            Err(msg) => (WireStatus::Stuck(msg), fuel),
        }
    }
}

// ---- 2. Proof-producing WExpr & RuleTrace (exact mirror of `lib/wire/search.disp`) ----

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum WExpr {
    Var(usize),
    Zero,
    Add(Box<WExpr>, Box<WExpr>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum WDir {
    Left,
    Right,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum WRule {
    AssocR,
    AssocL,
    Comm,
    ZeroR,
    ZeroL,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct WStep {
    pub path: Vec<WDir>,
    pub rule: WRule,
}

impl WExpr {
    pub fn add(l: WExpr, r: WExpr) -> WExpr {
        WExpr::Add(Box::new(l), Box::new(r))
    }

    pub fn eval(&self, env: &[u32]) -> u32 {
        match self {
            WExpr::Var(i) => *env.get(*i).unwrap_or(&0),
            WExpr::Zero => 0,
            WExpr::Add(l, r) => l.eval(env).wrapping_add(r.eval(env)),
        }
    }

    /// Number of `Add` operations.
    pub fn adds(&self) -> usize {
        match self {
            WExpr::Var(_) | WExpr::Zero => 0,
            WExpr::Add(l, r) => 1 + l.adds() + r.adds(),
        }
    }

    /// Critical-path dependency depth (`Span`).
    pub fn span(&self) -> usize {
        match self {
            WExpr::Var(_) | WExpr::Zero => 0,
            WExpr::Add(l, r) => 1 + l.span().max(r.span()),
        }
    }

    pub fn cost(&self, size_w: usize, span_w: usize) -> usize {
        let nodes = 2 * self.adds() + 1;
        size_w
            .saturating_mul(nodes)
            .saturating_add(span_w.saturating_mul(self.span()))
    }

    fn total_span(&self) -> usize {
        match self {
            Self::Add(l, r) => self.span() + l.total_span() + r.total_span(),
            _ => 0,
        }
    }

    fn score(&self, size_w: usize, span_w: usize) -> (usize, usize) {
        (
            self.cost(size_w, span_w),
            span_w.saturating_mul(self.total_span()),
        )
    }

    /// Lower to a flat `WireGraph` so both Rust and Disp evaluators can execute it.
    pub fn to_graph(&self, arity: usize) -> WireGraph {
        let mut nodes = Vec::new();
        let mut edges = Vec::new();
        fn emit(e: &WExpr, nodes: &mut Vec<WireNode>, edges: &mut Vec<Edge>) -> Port {
            match e {
                WExpr::Var(i) => Port { node: 0, slot: *i },
                WExpr::Zero => {
                    nodes.push(WireNode {
                        op: WireOp::Const32(0),
                    });
                    Port {
                        node: nodes.len(),
                        slot: 0,
                    }
                }
                WExpr::Add(l, r) => {
                    let lp = emit(l, nodes, edges);
                    let rp = emit(r, nodes, edges);
                    nodes.push(WireNode { op: WireOp::Add32 });
                    let id = nodes.len();
                    edges.push(Edge {
                        src: lp,
                        dst: Port { node: id, slot: 0 },
                    });
                    edges.push(Edge {
                        src: rp,
                        dst: Port { node: id, slot: 1 },
                    });
                    Port { node: id, slot: 0 }
                }
            }
        }
        let out = emit(self, &mut nodes, &mut edges);
        edges.push(Edge {
            src: out,
            dst: Port { node: 0, slot: 0 },
        });
        WireGraph {
            num_inputs: arity,
            num_outputs: 1,
            nodes,
            edges,
        }
    }

    /// Format as a Disp expression matching `lib/wire/search.disp` constructors (`WExpr.WVar`, `WExpr.WZero`, `WExpr.WAdd`).
    pub fn to_disp(&self) -> String {
        match self {
            WExpr::Var(i) => format!("WExpr.WVar({i})"),
            WExpr::Zero => "WExpr.WZero".to_string(),
            WExpr::Add(l, r) => format!("WExpr.WAdd({}, {})", l.to_disp(), r.to_disp()),
        }
    }
}

pub fn wrule_apply(rule: WRule, e: &WExpr) -> Option<WExpr> {
    match (rule, e) {
        (WRule::AssocR, WExpr::Add(ab, c)) => match ab.as_ref() {
            WExpr::Add(a, b) => Some(WExpr::add(
                (**a).clone(),
                WExpr::add((**b).clone(), (**c).clone()),
            )),
            _ => None,
        },
        (WRule::AssocL, WExpr::Add(a, bc)) => match bc.as_ref() {
            WExpr::Add(b, c) => Some(WExpr::add(
                WExpr::add((**a).clone(), (**b).clone()),
                (**c).clone(),
            )),
            _ => None,
        },
        (WRule::Comm, WExpr::Add(a, b)) => Some(WExpr::add((**b).clone(), (**a).clone())),
        (WRule::ZeroR, WExpr::Add(a, z)) if matches!(z.as_ref(), WExpr::Zero) => {
            Some((**a).clone())
        }
        (WRule::ZeroL, WExpr::Add(z, a)) if matches!(z.as_ref(), WExpr::Zero) => {
            Some((**a).clone())
        }
        _ => None,
    }
}

pub fn wstep_apply(path: &[WDir], rule: WRule, e: &WExpr) -> Option<WExpr> {
    if path.is_empty() {
        return wrule_apply(rule, e);
    }
    match (path[0], e) {
        (WDir::Left, WExpr::Add(l, r)) => {
            let l2 = wstep_apply(&path[1..], rule, l)?;
            Some(WExpr::add(l2, (**r).clone()))
        }
        (WDir::Right, WExpr::Add(l, r)) => {
            let r2 = wstep_apply(&path[1..], rule, r)?;
            Some(WExpr::add((**l).clone(), r2))
        }
        _ => None,
    }
}

pub fn wtrace_apply(e: &WExpr, trace: &[WStep]) -> Option<WExpr> {
    let mut cur = e.clone();
    for step in trace {
        cur = wstep_apply(&step.path, step.rule, &cur)?;
    }
    Some(cur)
}

pub fn wtrace_to_disp(trace: &[WStep]) -> String {
    let items: Vec<String> = trace
        .iter()
        .map(|s| {
            let path: Vec<&str> = s
                .path
                .iter()
                .map(|d| match d {
                    WDir::Left => "WDir.Left",
                    WDir::Right => "WDir.Right",
                })
                .collect();
            let rule = match s.rule {
                WRule::AssocR => "WRule.AssocR",
                WRule::AssocL => "WRule.AssocL",
                WRule::Comm => "WRule.Comm",
                WRule::ZeroR => "WRule.ZeroR",
                WRule::ZeroL => "WRule.ZeroL",
            };
            format!("WStep.new([{}], {rule})", path.join(", "))
        })
        .collect();
    format!("[{}]", items.join(", "))
}

// ---- 3. Policy-driven proof-producing rewrite search (Phase 4 & 6) ----

/// Explicit policy program over the verified rewrite search space.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SearchPolicy {
    pub name: String,
    /// Ordered subset of rewrite rules tried at each node.
    pub rules: Vec<WRule>,
    /// Cost weights used during search guidance (`size_w * nodes + span_w * span`).
    pub size_w: usize,
    pub span_w: usize,
    /// Beam width (frontier size per step).
    pub beam_width: usize,
    /// Max search depth (steps).
    pub max_depth: usize,
    /// Max node expansions budget `B`.
    pub max_expansions: usize,
    /// Whether to apply zero-cleanup greedily first before branching.
    pub cleanup_first: bool,
    /// Use imbalance only to order the search frontier.
    pub balance_heuristic: bool,
}

impl SearchPolicy {
    /// Naive baseline policy (all rules in uninformative order, no heuristic, wide blind search).
    pub fn baseline(max_expansions: usize) -> Self {
        SearchPolicy {
            name: "baseline".into(),
            rules: vec![
                WRule::Comm,
                WRule::AssocL,
                WRule::AssocR,
                WRule::ZeroL,
                WRule::ZeroR,
            ],
            size_w: 1,
            span_w: 4,
            beam_width: 32,
            max_depth: 12,
            max_expansions,
            cleanup_first: false,
            balance_heuristic: false,
        }
    }

    pub fn mutate_candidates(&self, gen: usize) -> Vec<SearchPolicy> {
        let mut out = Vec::new();
        let mut add = |mut p: SearchPolicy, label: &str| {
            if p != *self {
                p.name = format!("g{gen}:{label}");
                out.push(p);
            }
        };

        let mut p = self.clone();
        p.cleanup_first = !p.cleanup_first;
        add(p, "toggle_cleanup");

        let mut p = self.clone();
        p.balance_heuristic = !p.balance_heuristic;
        add(p, "toggle_balance");

        if self.rules.contains(&WRule::Comm) {
            let mut p = self.clone();
            p.rules.retain(|&r| r != WRule::Comm);
            add(p, "drop_comm");
        } else {
            let mut p = self.clone();
            p.rules.push(WRule::Comm);
            add(p, "add_comm");
        }

        let mut p = self.clone();
        p.rules = vec![WRule::ZeroR, WRule::ZeroL, WRule::AssocR, WRule::AssocL];
        add(p, "zero_assoc");

        let mut p = self.clone();
        p.rules = vec![WRule::AssocR, WRule::AssocL, WRule::ZeroR, WRule::ZeroL];
        add(p, "assoc_zero");

        for &bw in &[2usize, 4, 8, 16, 48] {
            if bw != self.beam_width {
                let mut p = self.clone();
                p.beam_width = bw;
                add(p, &format!("beam{bw}"));
            }
        }

        if self.span_w != 4 {
            let mut p = self.clone();
            p.span_w = 4;
            add(p, "raise_span_w");
        }

        for &md in &[8usize, 16, 24] {
            if md != self.max_depth {
                let mut p = self.clone();
                p.max_depth = md;
                add(p, &format!("depth{md}"));
            }
        }

        out
    }
}

#[derive(Debug, Clone)]
pub struct SearchOutcome {
    pub initial: WExpr,
    pub best: WExpr,
    pub trace: Vec<WStep>,
    pub initial_cost: usize,
    pub best_cost: usize,
    pub expansions: usize,
    pub moves_checked: usize,
    pub verified_replay: bool,
}

fn collect_moves(e: &WExpr, rules: &[WRule], path: &mut Vec<WDir>, out: &mut Vec<(WStep, WExpr)>) {
    for &r in rules {
        if let Some(next) = wrule_apply(r, e) {
            out.push((
                WStep {
                    path: path.clone(),
                    rule: r,
                },
                next,
            ));
        }
    }
    if let WExpr::Add(l, r) = e {
        path.push(WDir::Left);
        let mut lmoves = Vec::new();
        collect_moves(l, rules, path, &mut lmoves);
        for (st, l2) in lmoves {
            out.push((st, WExpr::add(l2, (**r).clone())));
        }
        path.pop();

        path.push(WDir::Right);
        let mut rmoves = Vec::new();
        collect_moves(r, rules, path, &mut rmoves);
        for (st, r2) in rmoves {
            out.push((st, WExpr::add((**l).clone(), r2)));
        }
        path.pop();
    }
}

/// Search guidance only: sum of |span(l) - span(r)| across all Add nodes (0 = perfectly balanced).
fn imbalance(e: &WExpr) -> usize {
    match e {
        WExpr::Var(_) | WExpr::Zero => 0,
        WExpr::Add(l, r) => l.span().abs_diff(r.span()) + imbalance(l) + imbalance(r),
    }
}

#[derive(Default)]
struct SearchWork {
    expansions: usize,
    moves_checked: usize,
}

impl SearchWork {
    fn expand(&mut self, e: &WExpr, rules: &[WRule], limit: usize) -> Option<Vec<(WStep, WExpr)>> {
        if self.expansions >= limit {
            return None;
        }
        self.expansions += 1;
        let mut moves = Vec::new();
        collect_moves(e, rules, &mut Vec::new(), &mut moves);
        self.moves_checked = self.moves_checked.saturating_add(moves.len());
        Some(moves)
    }
}

fn greedy_zero_cleanup(
    policy: &SearchPolicy,
    cur: &mut WExpr,
    trace: &mut Vec<WStep>,
    work: &mut SearchWork,
) {
    let rules: Vec<_> = policy
        .rules
        .iter()
        .copied()
        .filter(|r| matches!(r, WRule::ZeroR | WRule::ZeroL))
        .collect();
    if rules.is_empty() {
        return;
    }
    while let Some(moves) = work.expand(cur, &rules, policy.max_expansions) {
        let Some((step, next)) = moves.into_iter().next() else {
            break;
        };
        trace.push(step);
        *cur = next;
    }
}

/// Search for a lower-cost equivalent expression with an explicit verified `WTrace`.
pub fn search_wexpr(
    policy: &SearchPolicy,
    e0: &WExpr,
    eval_size_w: usize,
    eval_span_w: usize,
) -> SearchOutcome {
    let initial_cost = e0.cost(eval_size_w, eval_span_w);
    let mut work = SearchWork::default();
    let mut seed_trace = Vec::new();
    let mut seed = e0.clone();
    if policy.cleanup_first {
        greedy_zero_cleanup(policy, &mut seed, &mut seed_trace, &mut work);
    }

    let mut best = seed.clone();
    let mut best_trace = seed_trace.clone();
    let mut best_score = best.score(eval_size_w, eval_span_w);

    let mut visited: FxHashSet<WExpr> = FxHashSet::default();
    visited.insert(e0.clone());
    visited.insert(seed.clone());

    let mut frontier: Vec<(WExpr, Vec<WStep>)> = vec![(seed, seed_trace)];

    for _depth in 0..policy.max_depth {
        if work.expansions >= policy.max_expansions || frontier.is_empty() {
            break;
        }
        let mut next_layer: Vec<(usize, usize, WExpr, Vec<WStep>)> = Vec::new();
        for (cur, tr) in frontier {
            let Some(moves) = work.expand(&cur, &policy.rules, policy.max_expansions) else {
                break;
            };
            for (st, nxt) in moves {
                if !visited.insert(nxt.clone()) {
                    continue;
                }
                let mut tr2 = tr.clone();
                tr2.push(st);
                let score = nxt.score(eval_size_w, eval_span_w);
                if score < best_score {
                    best = nxt.clone();
                    best_trace = tr2.clone();
                    best_score = score;
                }
                let guide = nxt.cost(policy.size_w, policy.span_w);
                let secondary = if policy.balance_heuristic {
                    imbalance(&nxt)
                } else {
                    0
                };
                next_layer.push((guide, secondary, nxt, tr2));
            }
        }
        next_layer.sort_by_key(|(g, s, _, _)| (*g, *s));
        next_layer.truncate(policy.beam_width);
        frontier = next_layer
            .into_iter()
            .map(|(_, _, e, tr)| (e, tr))
            .collect();
    }

    let verified_replay = wtrace_apply(e0, &best_trace).as_ref() == Some(&best);
    SearchOutcome {
        initial: e0.clone(),
        best,
        trace: best_trace,
        initial_cost,
        best_cost: best_score.0,
        expansions: work.expansions,
        moves_checked: work.moves_checked,
        verified_replay,
    }
}

// ---- 4. Phase 5: Parallel CEGIS Synthesis from Specification ----

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BitBinaryOp {
    Add,
    Sub,
    Xor,
    And,
    Or,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BitUnaryOp {
    Not,
    Neg,
    Shl1,
    Shr1,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum BitExpr {
    Var(usize),
    Const(u32),
    Un(BitUnaryOp, Box<BitExpr>),
    Bin(BitBinaryOp, Box<BitExpr>, Box<BitExpr>),
}

impl BitExpr {
    pub fn eval(&self, env: &[u32]) -> u32 {
        match self {
            BitExpr::Var(i) => *env.get(*i).unwrap_or(&0),
            BitExpr::Const(c) => *c,
            BitExpr::Un(op, a) => {
                let x = a.eval(env);
                match op {
                    BitUnaryOp::Shl1 => x.wrapping_shl(1),
                    BitUnaryOp::Shr1 => x.wrapping_shr(1),
                    BitUnaryOp::Neg => x.wrapping_neg(),
                    BitUnaryOp::Not => !x,
                }
            }
            BitExpr::Bin(op, a, b) => {
                let x = a.eval(env);
                let y = b.eval(env);
                match op {
                    BitBinaryOp::Add => x.wrapping_add(y),
                    BitBinaryOp::Sub => x.wrapping_sub(y),
                    BitBinaryOp::Xor => x ^ y,
                    BitBinaryOp::And => x & y,
                    BitBinaryOp::Or => x | y,
                }
            }
        }
    }

    pub fn size(&self) -> usize {
        match self {
            BitExpr::Var(_) | BitExpr::Const(_) => 1,
            BitExpr::Un(_, a) => 1 + a.size(),
            BitExpr::Bin(_, a, b) => 1 + a.size() + b.size(),
        }
    }

    fn in_scope(&self, arity: usize) -> bool {
        match self {
            Self::Var(i) => *i < arity,
            Self::Const(_) => true,
            Self::Un(_, a) => a.in_scope(arity),
            Self::Bin(_, a, b) => a.in_scope(arity) && b.in_scope(arity),
        }
    }

    pub fn fmt_compact(&self) -> String {
        match self {
            BitExpr::Var(i) => format!("x{i}"),
            BitExpr::Const(c) => format!("{c}"),
            BitExpr::Un(op, a) => format!("{op:?}({})", a.fmt_compact()),
            BitExpr::Bin(op, a, b) => format!("{op:?}({}, {})", a.fmt_compact(), b.fmt_compact()),
        }
    }

    pub fn to_disp(&self) -> Result<String, String> {
        Ok(match self {
            Self::Var(i) => format!("BitExpr.BVar({i})"),
            Self::Const(0) => "BitExpr.BZero".into(),
            Self::Const(1) => "BitExpr.BOne".into(),
            Self::Const(c) => return Err(format!("unsupported BitExpr constant {c}")),
            Self::Un(op, a) => format!("BitExpr.B{op:?}({})", a.to_disp()?),
            Self::Bin(op, a, b) => format!("BitExpr.B{op:?}({}, {})", a.to_disp()?, b.to_disp()?),
        })
    }
}

pub struct SynthSpec {
    pub name: &'static str,
    pub arity: usize,
    pub oracle: fn(&[u32]) -> u32,
    /// Restrict identity problems to sums of bit masks to exclude trivial solutions.
    pub mask_sum: bool,
}

impl SynthSpec {
    fn new(name: &'static str, arity: usize, oracle: fn(&[u32]) -> u32) -> Self {
        Self {
            name,
            arity,
            oracle,
            mask_sum: false,
        }
    }
}

#[derive(Debug, Clone)]
pub struct SynthPolicy {
    pub unary_ops: Vec<BitUnaryOp>,
    pub binary_ops: Vec<BitBinaryOp>,
    pub consts: Vec<u32>,
    /// Observational equivalence pruning (collapse candidates with identical outputs on active CEGIS examples).
    pub obs_equiv_prune: bool,
    /// Previous example matches count as atoms during search.
    pub library: Vec<BitExpr>,
}

impl SynthPolicy {
    pub fn brute_force() -> Self {
        SynthPolicy {
            unary_ops: vec![
                BitUnaryOp::Not,
                BitUnaryOp::Neg,
                BitUnaryOp::Shl1,
                BitUnaryOp::Shr1,
            ],
            binary_ops: vec![
                BitBinaryOp::Add,
                BitBinaryOp::Sub,
                BitBinaryOp::Xor,
                BitBinaryOp::And,
                BitBinaryOp::Or,
            ],
            consts: vec![0, 1],
            obs_equiv_prune: false,
            library: Vec::new(),
        }
    }

    pub fn cegis_pruned() -> Self {
        let mut p = Self::brute_force();
        p.obs_equiv_prune = true;
        p
    }
}

#[derive(Debug, Clone)]
pub struct SynthResult {
    pub spec_name: String,
    pub solved: bool,
    pub program: Option<BitExpr>,
    pub candidates_tested: u64,
    pub cegis_rounds: usize,
}

struct SplitMix64(u64);

impl SplitMix64 {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }

    fn index(&mut self, n: usize) -> usize {
        self.next() as usize % n
    }
}

/// Finite examples for counterexample search, independent of kernel certification.
fn synth_verification_inputs(arity: usize) -> Vec<Vec<u32>> {
    let vals: [u32; 12] = [
        0,
        1,
        2,
        3,
        7,
        0x5555_5555,
        0xAAAA_AAAA,
        0x7FFF_FFFF,
        0x8000_0000,
        0xFFFF_FFFE,
        0xFFFF_FFFF,
        0x1234_5678,
    ];
    let mut out = Vec::new();
    match arity {
        1 => {
            for &a in &vals {
                out.push(vec![a]);
            }
            for i in 0..32 {
                out.push(vec![1 << i]);
                out.push(vec![!(1 << i)]);
            }
        }
        2 => {
            for a in vals {
                for b in vals {
                    out.push(vec![a, b]);
                }
            }
        }
        _ => {
            for v in [0, 1, u32::MAX] {
                out.push(vec![v; arity]);
            }
        }
    }
    let mut rng = SplitMix64(0);
    for _ in 0..96 {
        out.push((0..arity).map(|_| rng.next() as u32).collect());
    }
    let mut seen = FxHashSet::default();
    out.retain(|v| seen.insert(v.clone()));
    out
}

/// Search for additive decompositions. Unrestricted synthesis would just return x or x+y.
fn mask_terms(arity: usize) -> Vec<BitExpr> {
    use BitBinaryOp::*;
    use BitExpr::*;
    let x = Var(0);
    let rhs = if arity == 2 {
        vec![Var(1)]
    } else {
        vec![
            Un(BitUnaryOp::Neg, Box::new(x.clone())),
            Un(BitUnaryOp::Not, Box::new(x.clone())),
            Bin(Sub, Box::new(x.clone()), Box::new(Const(1))),
            Bin(Add, Box::new(x.clone()), Box::new(Const(1))),
        ]
    };
    let mut terms = Vec::new();
    for y in rhs {
        for op in [And, Xor, Or] {
            terms.push(Bin(op, Box::new(x.clone()), Box::new(y.clone())));
        }
    }
    terms
}

/// Synthesize a program satisfying `spec` under a strict candidate budget `max_candidates`.
pub fn synthesize_spec(
    policy: &SynthPolicy,
    spec: &SynthSpec,
    max_size: usize,
    max_candidates: u64,
) -> SynthResult {
    assert!((1..=12).contains(&max_size));
    let verify_suite = synth_verification_inputs(spec.arity);
    let verify_expected: Vec<u32> = verify_suite.iter().map(|v| (spec.oracle)(v)).collect();

    let mut active_idx: Vec<usize> = (0..4).map(|i| i * verify_suite.len() / 4).collect();
    let mut total_tested = 0u64;
    let mut cegis_rounds = 0usize;

    let program = loop {
        cegis_rounds += 1;
        let active_inputs: Vec<&Vec<u32>> = active_idx.iter().map(|&i| &verify_suite[i]).collect();
        let active_targets: Vec<u32> = active_idx.iter().map(|&i| verify_expected[i]).collect();

        let mut seen = FxHashSet::default();
        let mut by_size: Vec<Vec<BitExpr>> = vec![Vec::new(); max_size + 1];
        let mut consider = |expr: BitExpr, bucket: &mut Vec<BitExpr>, tested: &mut u64| {
            *tested += 1;
            let sig: Vec<_> = active_inputs.iter().map(|inp| expr.eval(inp)).collect();
            if sig == active_targets {
                return Some(expr);
            }
            if !policy.obs_equiv_prune || seen.insert(sig) {
                bucket.push(expr);
            }
            None
        };

        let found_on_active = 'search: {
            if spec.mask_sum {
                let terms = mask_terms(spec.arity);
                for a in &terms {
                    for b in &terms {
                        if total_tested >= max_candidates {
                            break 'search None;
                        }
                        let rhs = if spec.arity == 2 {
                            BitExpr::Un(BitUnaryOp::Shl1, Box::new(b.clone()))
                        } else {
                            b.clone()
                        };
                        let expr =
                            BitExpr::Bin(BitBinaryOp::Add, Box::new(a.clone()), Box::new(rhs));
                        if expr.size() <= max_size {
                            if let Some(hit) = consider(expr, &mut Vec::new(), &mut total_tested) {
                                break 'search Some(hit);
                            }
                        }
                    }
                }
                break 'search None;
            }

            let atoms = (0..spec.arity)
                .map(BitExpr::Var)
                .chain(policy.consts.iter().copied().map(BitExpr::Const))
                .chain(
                    policy
                        .library
                        .iter()
                        .filter(|e| e.in_scope(spec.arity))
                        .cloned(),
                );
            for atom in atoms {
                if total_tested >= max_candidates {
                    break 'search None;
                }
                if let Some(hit) = consider(atom, &mut by_size[1], &mut total_tested) {
                    break 'search Some(hit);
                }
            }
            for sz in 2..=max_size {
                let (smaller, rest) = by_size.split_at_mut(sz);
                let bucket = &mut rest[0];
                for &op in &policy.unary_ops {
                    for a in &smaller[sz - 1] {
                        if total_tested >= max_candidates {
                            break 'search None;
                        }
                        let expr = BitExpr::Un(op, Box::new(a.clone()));
                        if let Some(hit) = consider(expr, bucket, &mut total_tested) {
                            break 'search Some(hit);
                        }
                    }
                }
                for lsz in 1..sz - 1 {
                    let rsz = sz - 1 - lsz;
                    for &op in &policy.binary_ops {
                        let comm = op != BitBinaryOp::Sub;
                        if comm && lsz > rsz {
                            continue;
                        }
                        for (li, a) in smaller[lsz].iter().enumerate() {
                            let first = if comm && lsz == rsz { li } else { 0 };
                            for b in &smaller[rsz][first..] {
                                if total_tested >= max_candidates {
                                    break 'search None;
                                }
                                let expr =
                                    BitExpr::Bin(op, Box::new(a.clone()), Box::new(b.clone()));
                                if let Some(hit) = consider(expr, bucket, &mut total_tested) {
                                    break 'search Some(hit);
                                }
                            }
                        }
                    }
                }
            }
            None
        };

        let Some(cand) = found_on_active else {
            break None;
        };
        let failure = verify_suite
            .iter()
            .zip(&verify_expected)
            .position(|(inp, &expected)| cand.eval(inp) != expected);
        match failure {
            None => break Some(cand),
            Some(_) if total_tested >= max_candidates => break None,
            Some(i) => active_idx.push(i),
        }
    };
    SynthResult {
        spec_name: spec.name.into(),
        solved: program.is_some(),
        program,
        candidates_tested: total_tested,
        cegis_rounds,
    }
}

pub fn standard_synth_specs() -> Vec<SynthSpec> {
    vec![
        SynthSpec::new("triple_x", 1, |a| a[0].wrapping_mul(3)),
        SynthSpec::new("clear_lsb", 1, |a| a[0] & a[0].wrapping_sub(1)),
        SynthSpec::new("isolate_lsb", 1, |a| a[0] & a[0].wrapping_neg()),
        SynthSpec::new("set_lowest_zero", 1, |a| a[0] | a[0].wrapping_add(1)),
        SynthSpec::new("trailing_ones_mask", 1, |a| a[0] ^ a[0].wrapping_sub(1)),
        SynthSpec::new("avg_floor_carryless", 2, |a| {
            ((a[0] as u64 + a[1] as u64) >> 1) as u32
        }),
        SynthSpec {
            name: "add_via_xor_and",
            arity: 2,
            oracle: |a| a[0].wrapping_add(a[1]),
            mask_sum: true,
        },
        SynthSpec {
            name: "isolate_plus_clear",
            arity: 1,
            oracle: |a| a[0],
            mask_sum: true,
        },
        SynthSpec::new("sum3_mod32", 3, |a| {
            a[0].wrapping_add(a[1]).wrapping_add(a[2])
        }),
        SynthSpec::new("sub_plus_one", 2, |a| {
            a[0].wrapping_sub(a[1]).wrapping_add(1)
        }),
        SynthSpec::new("five_x", 1, |a| a[0].wrapping_mul(5)),
    ]
}

/// A thread CPU clock excludes time spent waiting on other workers.
#[cfg(all(target_os = "linux", target_pointer_width = "64"))]
fn thread_cpu_ns() -> Option<u64> {
    #[repr(C)]
    struct Timespec {
        sec: i64,
        nsec: i64,
    }
    unsafe extern "C" {
        fn clock_gettime(clock: i32, time: *mut Timespec) -> i32;
    }
    const CLOCK_THREAD_CPUTIME_ID: i32 = 3;
    let mut time = Timespec { sec: 0, nsec: 0 };
    // SAFETY: time points to writable storage with the Linux LP64 timespec layout.
    if unsafe { clock_gettime(CLOCK_THREAD_CPUTIME_ID, &mut time) } != 0 {
        return None;
    }
    (time.sec as u64)
        .checked_mul(1_000_000_000)?
        .checked_add(time.nsec as u64)
}

#[cfg(not(all(target_os = "linux", target_pointer_width = "64")))]
fn thread_cpu_ns() -> Option<u64> {
    None
}

struct Batch<T> {
    results: Vec<T>,
    wall_ns: u128,
    worker_cpu_ns: Option<u64>,
}

fn run_parallel_indexed<T: Send>(
    count: usize,
    threads: usize,
    job: impl Fn(usize) -> T + Sync,
) -> Batch<T> {
    let start = Instant::now();
    let next = AtomicUsize::new(0);
    let mut results: Vec<_> = (0..count).map(|_| None).collect();
    let mut cpu = Some(0u64);
    std::thread::scope(|scope| {
        let handles: Vec<_> = (0..threads.max(1).min(count))
            .map(|_| {
                scope.spawn(|| {
                    let begin = thread_cpu_ns();
                    let mut local = Vec::new();
                    loop {
                        let i = next.fetch_add(1, Ordering::Relaxed);
                        if i >= count {
                            break;
                        }
                        local.push((i, job(i)));
                    }
                    let elapsed = thread_cpu_ns()
                        .zip(begin)
                        .and_then(|(end, start)| end.checked_sub(start));
                    (local, elapsed)
                })
            })
            .collect();
        for handle in handles {
            let (rows, elapsed) = handle.join().unwrap();
            cpu = cpu.zip(elapsed).and_then(|(a, b)| a.checked_add(b));
            for (i, row) in rows {
                results[i] = Some(row);
            }
        }
    });
    Batch {
        results: results.into_iter().map(Option::unwrap).collect(),
        wall_ns: start.elapsed().as_nanos(),
        worker_cpu_ns: cpu,
    }
}

fn json_number<T: ToString>(n: Option<T>) -> String {
    n.map_or_else(|| "null".into(), |v| v.to_string())
}

impl Batch<SynthResult> {
    fn passed(&self) -> usize {
        self.results.iter().filter(|r| r.solved).count()
    }

    fn candidates(&self) -> u128 {
        self.results
            .iter()
            .map(|r| r.candidates_tested as u128)
            .sum()
    }
}

pub fn run_synth_benchmark(
    max_size: usize,
    max_candidates: u64,
    threads: usize,
) -> Result<String, String> {
    let specs = standard_synth_specs();
    let run = |policy: &SynthPolicy| {
        run_parallel_indexed(specs.len(), threads, |i| {
            synthesize_spec(policy, &specs[i], max_size, max_candidates)
        })
    };
    let brute = run(&SynthPolicy::brute_force());
    let cegis = run(&SynthPolicy::cegis_pruned());
    let mut rows = Vec::new();
    for ((b, c), spec) in brute.results.iter().zip(&cegis.results).zip(&specs) {
        let (program, disp_expr) = match &c.program {
            Some(p) => (
                format!("{:?}", p.fmt_compact()),
                format!("{:?}", p.to_disp()?),
            ),
            None => ("null".into(), "null".into()),
        };
        rows.push(format!(
            r#"{{"spec":"{}","mask_sum":{},"brute_solved":{},"brute_cands":{},"cegis_solved":{},"cegis_cands":{},"cegis_rounds":{},"example_passed":{},"kernel_certified":false,"expanded_size":{},"program":{program},"disp_expr":{disp_expr}}}"#,
            c.spec_name, spec.mask_sum, b.solved, b.candidates_tested, c.solved, c.candidates_tested, c.cegis_rounds, c.solved, json_number(c.program.as_ref().map(BitExpr::size))
        ));
    }
    Ok(format!(
        r#"{{"max_size":{max_size},"max_candidates":{max_candidates},"threads":{threads},"brute_solved":{},"cegis_solved":{},"total_specs":{},"brute_cands":{},"cegis_cands":{},"brute_wall_ns":{},"cegis_wall_ns":{},"brute_worker_cpu_ns":{},"cegis_worker_cpu_ns":{},"results":[{}]}}"#,
        brute.passed(),
        cegis.passed(),
        specs.len(),
        brute.candidates(),
        cegis.candidates(),
        brute.wall_ns,
        cegis.wall_ns,
        json_number(brute.worker_cpu_ns),
        json_number(cegis.worker_cpu_ns),
        rows.join(",")
    ))
}

// ---- 5. Policy evolution over disjoint cohorts ----

fn alpha_shape(e: &WExpr) -> WExpr {
    fn go(e: &WExpr, map: &mut FxHashMap<usize, usize>) -> WExpr {
        match e {
            WExpr::Var(v) => {
                let next = map.len();
                let idx = *map.entry(*v).or_insert(next);
                WExpr::Var(idx)
            }
            WExpr::Zero => WExpr::Zero,
            WExpr::Add(l, r) => WExpr::add(go(l, map), go(r, map)),
        }
    }
    go(e, &mut FxHashMap::default())
}

pub fn gen_workload(
    seed: u64,
    count: usize,
    shifted: bool,
    used: &mut FxHashSet<WExpr>,
) -> Vec<(String, WExpr)> {
    fn tree(rng: &mut SplitMix64, vars: &[usize], shape: usize, noise: usize) -> WExpr {
        let e = if vars.len() == 1 {
            WExpr::Var(vars[0])
        } else {
            let split = match shape {
                0 => vars.len() - 1,
                1 => 1,
                _ => 1 + rng.index(vars.len() - 1),
            };
            WExpr::add(
                tree(rng, &vars[..split], shape, noise),
                tree(rng, &vars[split..], shape, noise),
            )
        };
        match rng.index(noise) {
            0 => WExpr::add(WExpr::Zero, e),
            1 => WExpr::add(e, WExpr::Zero),
            _ => e,
        }
    }

    let mut rng = SplitMix64(seed);
    let mut tasks = Vec::with_capacity(count);
    while tasks.len() < count {
        let arity = (if shifted { 9 } else { 6 }) + rng.index(4);
        let mut vars: Vec<_> = (0..arity).collect();
        for i in (1..arity).rev() {
            vars.swap(i, rng.index(i + 1));
        }
        let shape = rng.index(3);
        let e = tree(&mut rng, &vars, shape, if shifted { 6 } else { 10 });
        if used.insert(alpha_shape(&e)) {
            tasks.push((format!("w{seed}_{}_n{arity}", tasks.len()), e));
        }
    }
    tasks
}

#[derive(Debug, Default)]
pub struct EvalSummary {
    pub total_initial_cost: u64,
    pub total_best_cost: u64,
    pub total_expansions: u64,
    pub total_moves: u64,
    pub wall_ns: u128,
    pub worker_cpu_ns: Option<u64>,
    pub all_replays_ok: bool,
    pub artifacts: Vec<WExpr>,
    pub deliveries: Vec<(String, SearchOutcome)>,
}

impl EvalSummary {
    /// One unit per expansion plus one per enumerated move, including duplicates.
    fn ready_work(&self) -> u64 {
        self.total_moves.saturating_add(self.total_expansions)
    }

    fn proxy_lifetime(&self, horizon_h: u64) -> u128 {
        (self.ready_work() as u128).saturating_add(horizon_h as u128 * self.total_best_cost as u128)
    }

    fn metrics(&self, h: u64) -> String {
        format!(
            r#"{{"total_initial_cost":{},"total_best_cost":{},"total_expansions":{},"total_moves":{},"ready_work":{},"proxy_lifetime":{},"wall_ns":{},"worker_cpu_ns":{},"all_replays_ok":{}}}"#,
            self.total_initial_cost,
            self.total_best_cost,
            self.total_expansions,
            self.total_moves,
            self.ready_work(),
            self.proxy_lifetime(h),
            self.wall_ns,
            json_number(self.worker_cpu_ns),
            self.all_replays_ok
        )
    }

    fn receipts(&self) -> String {
        self.deliveries.iter().map(|(task, o)| format!(
            r#"{{"task":"{task}","initial_disp":"{}","best_disp":"{}","trace_disp":"{}","initial_cost":{},"best_cost":{}}}"#,
            o.initial.to_disp(), o.best.to_disp(), wtrace_to_disp(&o.trace), o.initial_cost, o.best_cost
        )).collect::<Vec<_>>().join(",")
    }
}

pub fn eval_policy_parallel(
    policy: &SearchPolicy,
    tasks: &[(String, WExpr)],
    threads: usize,
) -> EvalSummary {
    let batch = run_parallel_indexed(tasks.len(), threads, |i| {
        search_wexpr(policy, &tasks[i].1, 1, 4)
    });
    let mut summary = EvalSummary {
        wall_ns: batch.wall_ns,
        worker_cpu_ns: batch.worker_cpu_ns,
        all_replays_ok: true,
        ..Default::default()
    };
    for ((task, _), o) in tasks.iter().zip(batch.results) {
        summary.total_initial_cost = summary
            .total_initial_cost
            .saturating_add(o.initial_cost as u64);
        summary.total_best_cost = summary.total_best_cost.saturating_add(o.best_cost as u64);
        summary.total_expansions = summary.total_expansions.saturating_add(o.expansions as u64);
        summary.total_moves = summary.total_moves.saturating_add(o.moves_checked as u64);
        summary.all_replays_ok &= o.verified_replay;
        summary.artifacts.push(o.best.clone());
        summary.deliveries.push((task.clone(), o));
    }
    summary
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum GateDecision {
    Target,
    Discovery,
    Rejected,
}

impl GateDecision {
    fn kind(self) -> &'static str {
        match self {
            Self::Target => "target",
            Self::Discovery => "discovery",
            Self::Rejected => "rejected",
        }
    }
}

fn evaluate_promotion(inc: &EvalSummary, cand: &EvalSummary, horizon_h: u64) -> GateDecision {
    if !inc.all_replays_ok || !cand.all_replays_ok {
        GateDecision::Rejected
    } else if cand.total_best_cost < inc.total_best_cost
        && cand.proxy_lifetime(horizon_h) < inc.proxy_lifetime(horizon_h)
    {
        GateDecision::Target
    } else if cand.artifacts == inc.artifacts && cand.ready_work() < inc.ready_work() {
        GateDecision::Discovery
    } else {
        GateDecision::Rejected
    }
}

#[derive(Default)]
struct Wins {
    promotions: usize,
    current_streak: usize,
    max_consecutive_wins: usize,
}

impl Wins {
    fn record(&mut self, decision: GateDecision) {
        if decision == GateDecision::Rejected {
            self.current_streak = 0;
        } else {
            self.promotions += 1;
            self.current_streak += 1;
            self.max_consecutive_wins = self.max_consecutive_wins.max(self.current_streak);
        }
    }
}

fn select_candidate(
    inc: &SearchPolicy,
    train: &[(String, WExpr)],
    gen: usize,
    h: u64,
    threads: usize,
) -> SearchPolicy {
    let baseline = eval_policy_parallel(inc, train, threads);
    inc.mutate_candidates(gen)
        .into_iter()
        .filter_map(|p| {
            let score = eval_policy_parallel(&p, train, threads);
            (evaluate_promotion(&baseline, &score, h) != GateDecision::Rejected).then(|| {
                (
                    (
                        score.proxy_lifetime(h),
                        score.total_best_cost,
                        score.total_expansions,
                    ),
                    p,
                )
            })
        })
        .min_by_key(|(rank, _)| *rank)
        .map_or_else(|| inc.clone(), |(_, p)| p)
}

fn evolve(
    mut incumbent: SearchPolicy,
    generations: usize,
    horizon_h: u64,
    threads: usize,
    train_count: usize,
    heldout_count: usize,
) -> Result<String, String> {
    let budget = incumbent.max_expansions;
    let stop_budget = budget.checked_mul(8).ok_or("expansion budget too large")?;
    generations
        .checked_mul(train_count + heldout_count)
        .ok_or("too many generations")?;
    let mut used = FxHashSet::default();
    let mut history = Vec::new();
    let mut wins = Wins::default();
    for g in 1..=generations {
        let shifted = g == generations;
        let train = gen_workload(2 * g as u64, train_count, shifted, &mut used);
        let candidate = select_candidate(&incumbent, &train, g, horizon_h, threads);
        let heldout = gen_workload(2 * g as u64 + 1, heldout_count, shifted, &mut used);
        let inc = eval_policy_parallel(&incumbent, &heldout, threads);
        let cand = eval_policy_parallel(&candidate, &heldout, threads);
        let decision = evaluate_promotion(&inc, &cand, horizon_h);
        let promoted = decision != GateDecision::Rejected;
        wins.record(decision);
        history.push(format!(
            r#"{{"gen":{g},"shifted":{shifted},"incumbent":"{}","candidate":"{}","promoted":{promoted},"kind":"{}","all_replays_ok":{},"current_streak":{},"inc_cost":{},"cand_cost":{},"inc":{},"cand":{},"promoted_deliveries":[{}]}}"#,
            incumbent.name, candidate.name, decision.kind(), cand.all_replays_ok, wins.current_streak,
            inc.total_best_cost, cand.total_best_cost, inc.metrics(horizon_h), cand.metrics(horizon_h),
            if promoted { cand.receipts() } else { String::new() }
        ));
        if promoted {
            incumbent = candidate;
        }
    }

    let mut check = |policy: &SearchPolicy, seed, h| {
        let tasks = gen_workload(seed, 10, false, &mut used);
        let inc = eval_policy_parallel(&incumbent, &tasks, threads);
        let cand = eval_policy_parallel(policy, &tasks, threads);
        evaluate_promotion(&inc, &cand, h) == GateDecision::Rejected
    };
    let mut expensive = incumbent.clone();
    expensive.beam_width = 64;
    expensive.max_expansions = stop_budget;
    let stop = check(&expensive, 0, 0);
    let mut regressed = incumbent.clone();
    regressed.rules = vec![WRule::Comm];
    regressed.cleanup_first = false;
    let rollback = check(&regressed, 1, horizon_h);
    Ok(format!(
        r#"{{"generations":{generations},"budget_expansions":{budget},"horizon_h":{horizon_h},"threads":{threads},"train_count":{train_count},"heldout_count":{heldout_count},"unique_tasks":{},"final_policy":"{}","promotions":{},"current_streak":{},"max_consecutive_wins":{},"stop_rejected_expensive":{stop},"rollback_rejected_regression":{rollback},"history":[{}]}}"#,
        used.len(),
        incumbent.name,
        wins.promotions,
        wins.current_streak,
        wins.max_consecutive_wins,
        history.join(",")
    ))
}

pub fn run_recursive_evolve(
    generations: usize,
    budget_expansions: usize,
    horizon_h: u64,
    threads: usize,
) -> Result<String, String> {
    evolve(
        SearchPolicy::baseline(budget_expansions),
        generations,
        horizon_h,
        threads,
        12,
        16,
    )
}

pub fn run_evolve_study(threads: usize) -> Result<String, String> {
    let baseline = SearchPolicy {
        span_w: 1,
        max_depth: 10,
        ..SearchPolicy::baseline(40)
    };
    let track_a = evolve(baseline, 4, 2000, threads, 16, 24)?;

    let synth_gens: [(&str, usize, u64, Vec<SynthSpec>); 4] = [
        (
            "gen1_primitives",
            5,
            60_000,
            vec![
                SynthSpec::new("triple_x", 1, |a| a[0].wrapping_mul(3)),
                SynthSpec::new("isolate_lsb", 1, |a| a[0] & a[0].wrapping_neg()),
                SynthSpec::new("clear_lsb", 1, |a| a[0] & a[0].wrapping_sub(1)),
                SynthSpec::new("five_x", 1, |a| a[0].wrapping_mul(5)),
            ],
        ),
        (
            "gen2_compositions",
            6,
            60_000,
            vec![
                SynthSpec::new("gray_code", 1, |a| a[0] ^ (a[0] >> 1)),
                SynthSpec::new("six_x", 1, |a| a[0].wrapping_mul(6)),
                SynthSpec::new("nine_x", 1, |a| a[0].wrapping_mul(9)),
                SynthSpec::new("ten_x", 1, |a| a[0].wrapping_mul(10)),
                SynthSpec::new("clear_two_lsbs", 1, |a| {
                    let t = a[0] & a[0].wrapping_sub(1);
                    t & t.wrapping_sub(1)
                }),
                SynthSpec::new("triple_plus_clear_lsb", 1, |a| {
                    a[0].wrapping_mul(3)
                        .wrapping_add(a[0] & a[0].wrapping_sub(1))
                }),
            ],
        ),
        (
            "gen3_deep_compositions",
            6,
            80_000,
            vec![
                SynthSpec::new("bitwise_nand", 2, |a| !(a[0] & a[1])),
                SynthSpec::new("eleven_x", 1, |a| a[0].wrapping_mul(11)),
                SynthSpec::new("fifteen_x", 1, |a| a[0].wrapping_mul(15)),
                SynthSpec::new("eighteen_x", 1, |a| a[0].wrapping_mul(18)),
                SynthSpec::new("six_x_plus_isolate_lsb", 1, |a| {
                    a[0].wrapping_mul(6)
                        .wrapping_add(a[0] & a[0].wrapping_neg())
                }),
                SynthSpec::new("nine_x_xor_clear_lsb", 1, |a| {
                    a[0].wrapping_mul(9) ^ (a[0] & a[0].wrapping_sub(1))
                }),
            ],
        ),
        (
            "gen4_ultra_deep_compositions",
            6,
            100_000,
            vec![
                SynthSpec::new("logical_half_difference", 2, |a| {
                    a[0].wrapping_sub(a[1]) >> 1
                }),
                SynthSpec::new("twenty_one_x", 1, |a| a[0].wrapping_mul(21)),
                SynthSpec::new("twenty_seven_x", 1, |a| a[0].wrapping_mul(27)),
                SynthSpec::new("thirty_x", 1, |a| a[0].wrapping_mul(30)),
                SynthSpec::new("thirty_three_x", 1, |a| a[0].wrapping_mul(33)),
                SynthSpec::new("fifteen_x_plus_clear_two_lsbs", 1, |a| {
                    let t = a[0] & a[0].wrapping_sub(1);
                    a[0].wrapping_mul(15).wrapping_add(t & t.wrapping_sub(1))
                }),
            ],
        ),
    ];

    let mut warm = SynthPolicy::cegis_pruned();
    let mut track_b = Vec::new();
    for (g, (label, size, budget, specs)) in synth_gens.into_iter().enumerate() {
        let run = |policy: &SynthPolicy| {
            run_parallel_indexed(specs.len(), threads, |i| {
                synthesize_spec(policy, &specs[i], size, budget)
            })
        };
        let brute = run(&SynthPolicy::brute_force());
        let cold = run(&SynthPolicy::cegis_pruned());
        let archive = run(&warm);
        let lib_before = warm.library.len();
        let mut rows = Vec::new();
        for ((b, c), w) in brute
            .results
            .iter()
            .zip(&cold.results)
            .zip(&archive.results)
        {
            rows.push(format!(
                r#"{{"spec":"{}","example_passed":{},"kernel_certified":false,"expanded_size":{},"brute_example_passed":{},"cold_example_passed":{},"brute_cands":{},"cold_cands":{},"warm_cands":{}}}"#,
                w.spec_name, w.solved, json_number(w.program.as_ref().map(BitExpr::size)), b.solved, c.solved,
                b.candidates_tested, c.candidates_tested, w.candidates_tested
            ));
            if let Some(program) = &w.program {
                if !warm.library.contains(program) {
                    warm.library.push(program.clone());
                }
            }
        }
        track_b.push(format!(
            r#"{{"gen":{},"label":"{label}","max_size":{size},"budget":{budget},"total":{},"lib_before":{lib_before},"lib_after":{},"brute_example_passed":{},"cold_example_passed":{},"warm_example_passed":{},"brute_cands":{},"cold_cands":{},"warm_cands":{},"results":[{}]}}"#,
            g + 1, specs.len(), warm.library.len(), brute.passed(), cold.passed(), archive.passed(),
            brute.candidates(), cold.candidates(), archive.candidates(), rows.join(",")
        ));
    }
    Ok(format!(
        r#"{{"threads":{threads},"track_a_cold_policy":{track_a},"track_b_empirical_archive_synth":[{}]}}"#,
        track_b.join(",")
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wire_graph_sum4_left_vs_bal_and_trace_replay() {
        let e0 = WExpr::add(
            WExpr::add(WExpr::add(WExpr::Var(0), WExpr::Var(1)), WExpr::Var(2)),
            WExpr::Var(3),
        );
        assert_eq!(e0.span(), 3);
        let pol = SearchPolicy {
            name: "test".into(),
            rules: vec![WRule::AssocR, WRule::AssocL, WRule::ZeroR, WRule::ZeroL],
            size_w: 1,
            span_w: 4,
            beam_width: 8,
            max_depth: 6,
            max_expansions: 64,
            cleanup_first: true,
            balance_heuristic: true,
        };
        let out = search_wexpr(&pol, &e0, 1, 4);
        assert!(out.verified_replay);
        assert_eq!(out.best.span(), 2);
        let g0 = e0.to_graph(4);
        let g1 = out.best.to_graph(4);
        let inputs = [0xFFFF_FFFF, 0xFFFF_FFFF, 0xFFFF_FFFF, 0xFFFF_FFFF];
        assert_eq!(g0.run(&[], &inputs, 10), g1.run(&[], &inputs, 10));
        assert_eq!(
            g1.run(&[], &inputs, 10),
            WireStatus::Done(vec![0xFFFF_FFFC])
        );
    }

    #[test]
    fn workloads_are_disjoint_across_generations_and_checks() {
        let mut used = FxHashSet::default();
        let mut seen = FxHashSet::default();
        let mut shapes = FxHashSet::default();
        for seed in 0..10 {
            let count = if seed < 2 {
                10
            } else if seed % 2 == 0 {
                16
            } else {
                24
            };
            for (_, e) in gen_workload(seed, count, seed >= 8, &mut used) {
                shapes.insert((e.adds(), e.span()));
                assert!(seen.insert(e));
            }
        }
        assert_eq!(seen.len(), 180);
        let alpha_seen: FxHashSet<_> = seen.iter().map(alpha_shape).collect();
        assert_eq!(alpha_seen.len(), 180);
        assert_eq!(used, alpha_seen);
        assert!(shapes.len() > 12);
        for (_, e) in gen_workload(2, 16, false, &mut used) {
            assert!(!alpha_seen.contains(&alpha_shape(&e)), "a repeated seed must not leak shapes");
        }
    }

    #[test]
    fn cleanup_and_beam_share_the_budget_and_rules() {
        use WExpr::*;
        let e = WExpr::add(WExpr::add(Var(0), Zero), WExpr::add(Zero, Var(1)));
        let mut policy = SearchPolicy {
            cleanup_first: true,
            ..SearchPolicy::baseline(0)
        };
        let none = search_wexpr(&policy, &e, 1, 4);
        assert_eq!(
            (none.expansions, none.moves_checked, none.trace.len()),
            (0, 0, 0)
        );
        assert_eq!(none.best, e);

        policy.max_expansions = 1;
        let one = search_wexpr(&policy, &e, 1, 4);
        assert_eq!(
            (one.expansions, one.moves_checked, one.trace.len()),
            (1, 2, 1)
        );
        assert!(one.verified_replay);
        for rule in [WRule::ZeroL, WRule::ZeroR] {
            policy.rules = vec![rule];
            let out = search_wexpr(&policy, &e, 1, 4);
            assert_eq!(out.moves_checked, 1);
            assert_eq!(out.trace[0].rule, rule);
        }
        policy.rules = vec![WRule::Comm];
        let out = search_wexpr(&policy, &e, 1, 4);
        assert_eq!((out.expansions, out.moves_checked), (1, 3));
        assert!(out.trace.is_empty());
    }

    #[test]
    fn target_score_uses_nodes_and_weighted_total_span() {
        use WExpr::Var;
        let pair = WExpr::add(Var(0), Var(1));
        let balanced = WExpr::add(pair.clone(), pair.clone());
        let skew = WExpr::add(WExpr::add(pair.clone(), Var(2)), Var(3));
        assert_eq!(balanced.score(1, 4), (15, 16));
        let a = WExpr::add(skew.clone(), balanced);
        let b = WExpr::add(skew.clone(), skew);
        assert_eq!(a.cost(1, 4), b.cost(1, 4));
        assert!(a.score(1, 4) < b.score(1, 4));
        assert_eq!(a.score(1, 0), b.score(1, 0));
    }

    #[test]
    fn promotion_prices_work_and_requires_identical_discovery_outputs() {
        use GateDecision::*;
        let summary = |cost, moves, artifact| EvalSummary {
            total_best_cost: cost,
            total_moves: moves,
            all_replays_ok: true,
            artifacts: vec![artifact],
            ..Default::default()
        };
        let inc = summary(7, 10, WExpr::add(WExpr::Var(0), WExpr::Zero));
        let mut better = summary(1, 16, WExpr::Var(0));
        assert_eq!(evaluate_promotion(&inc, &better, 2), Target);
        assert_eq!(evaluate_promotion(&inc, &better, 1), Rejected);
        assert_eq!(evaluate_promotion(&inc, &better, 0), Rejected);
        assert_eq!(evaluate_promotion(&better, &inc, 2), Rejected);
        better.all_replays_ok = false;
        assert_eq!(evaluate_promotion(&inc, &better, u64::MAX), Rejected);
        better.all_replays_ok = true;
        let mut bad_inc = summary(7, 10, inc.artifacts[0].clone());
        bad_inc.all_replays_ok = false;
        assert_eq!(evaluate_promotion(&bad_inc, &better, u64::MAX), Rejected);

        let mut faster = summary(7, 8, inc.artifacts[0].clone());
        assert_eq!(evaluate_promotion(&inc, &faster, 0), Discovery);
        faster.total_expansions = 2;
        assert_eq!(evaluate_promotion(&inc, &faster, 1), Rejected);
        faster.total_expansions = 0;
        faster.artifacts[0] = WExpr::add(WExpr::Zero, WExpr::Var(0));
        assert_eq!(evaluate_promotion(&inc, &faster, 1), Rejected);
    }

    #[test]
    fn rejection_resets_streak_without_losing_promotions() {
        use GateDecision::*;
        let mut wins = Wins::default();
        for d in [Target, Discovery, Rejected, Target] {
            wins.record(d);
        }
        assert_eq!(
            (
                wins.promotions,
                wins.current_streak,
                wins.max_consecutive_wins
            ),
            (3, 1, 2)
        );
    }

    #[test]
    fn bit_expression_eval_and_disp_constructors_match() {
        use BitExpr::*;
        assert!(Const(2).to_disp().is_err());
        assert!(Un(BitUnaryOp::Not, Box::new(Const(2))).to_disp().is_err());
        assert_eq!(Const(0).to_disp().unwrap(), "BitExpr.BZero");
        for (op, tag, expected) in [
            (BitUnaryOp::Not, "Not", !3u32),
            (BitUnaryOp::Neg, "Neg", 3u32.wrapping_neg()),
            (BitUnaryOp::Shl1, "Shl1", 6),
            (BitUnaryOp::Shr1, "Shr1", 1),
        ] {
            let expr = Un(op, Box::new(Var(0)));
            assert_eq!(expr.eval(&[3]), expected);
            assert_eq!(
                expr.to_disp().unwrap(),
                format!("BitExpr.B{tag}(BitExpr.BVar(0))")
            );
        }
        for (op, tag, expected) in [
            (BitBinaryOp::Add, "Add", 0),
            (BitBinaryOp::Sub, "Sub", u32::MAX - 1),
            (BitBinaryOp::Xor, "Xor", u32::MAX - 1),
            (BitBinaryOp::And, "And", 1),
            (BitBinaryOp::Or, "Or", u32::MAX),
        ] {
            let expr = Bin(op, Box::new(Var(0)), Box::new(Const(1)));
            assert_eq!(expr.eval(&[u32::MAX]), expected);
            assert_eq!(
                expr.to_disp().unwrap(),
                format!("BitExpr.B{tag}(BitExpr.BVar(0), BitExpr.BOne)")
            );
        }
    }

    #[test]
    fn examples_cover_masks_and_edge_pairs() {
        let unary = synth_verification_inputs(1);
        assert_eq!(unary.iter().collect::<FxHashSet<_>>().len(), unary.len());
        for i in 0..32 {
            assert!(unary.contains(&vec![1 << i]));
            assert!(unary.contains(&vec![!(1 << i)]));
        }
        let binary = synth_verification_inputs(2);
        for a in &unary[..12] {
            for b in &unary[..12] {
                assert!(binary.contains(&vec![a[0], b[0]]));
            }
        }
    }

    #[test]
    fn graph_rejects_invalid_endpoints_and_cycles() {
        let mut graph = WExpr::add(WExpr::Var(0), WExpr::Var(1)).to_graph(2);
        graph.edges[0].src.node = 2;
        assert_eq!(graph.schedule(), None);
        graph.edges[0].src.node = 0;
        graph.edges[0].dst.node = 2;
        assert_eq!(graph.schedule(), None);
        graph.edges[0].dst.node = 1;
        graph.edges[0].src.node = 1;
        assert_eq!(graph.schedule(), None);
        assert_eq!(graph.run(&[], &[1, 2], 1), WireStatus::Stuck("cycle"));
    }

    #[test]
    fn graph_faults_on_wrong_operation_arity() {
        let mut graph = WExpr::add(WExpr::Var(0), WExpr::Var(1)).to_graph(2);
        graph.edges.remove(1);
        assert!(matches!(graph.run(&[], &[1, 2], 1), WireStatus::Fault(_)));
        graph.nodes[0].op = WireOp::Const32(1);
        assert!(matches!(graph.run(&[], &[1, 2], 1), WireStatus::Fault(_)));
    }

    #[test]
    fn nested_boxes_charge_fuel_and_wrap_at_32_bits() {
        let add = WExpr::add(WExpr::Var(0), WExpr::Var(1)).to_graph(2);
        let mut inner = add.clone();
        inner.nodes[0].op = WireOp::Box(0);
        let mut outer = add.clone();
        outer.nodes[0].op = WireOp::Box(1);
        let regions = [add, inner];
        assert_eq!(outer.run(&regions, &[u32::MAX, 1], 2), WireStatus::Fuel);
        assert_eq!(
            outer.run(&regions, &[u32::MAX, 1], 3),
            WireStatus::Done(vec![0])
        );
    }

    #[test]
    fn cegis_beats_brute_force_on_clear_lsb() {
        let specs = standard_synth_specs();
        let spec = specs.iter().find(|s| s.name == "clear_lsb").unwrap();
        let c = synthesize_spec(&SynthPolicy::cegis_pruned(), spec, 5, 20000);
        let brute = synthesize_spec(&SynthPolicy::brute_force(), spec, 5, 20000);
        assert!(brute.solved && c.solved);
        assert!(c.candidates_tested < brute.candidates_tested);
    }

    #[test]
    fn recursive_evolve_runs_cleanly() {
        let rep = run_recursive_evolve(3, 60, 200, 2).unwrap();
        assert!(rep.contains("\"generations\":3"));
        assert!(rep.contains("\"unique_tasks\":104"));
        assert!(rep.contains("\"stop_rejected_expensive\":true"));
        assert!(rep.contains("\"rollback_rejected_regression\":true"));
        assert!(rep.contains("\"incumbent\":\"baseline\""));
    }
}
