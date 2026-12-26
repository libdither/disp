//! Fast native Rust wire-graph evaluator, proof-producing rewrite searcher,
//! parallel CEGIS spec synthesizer (Phase 5), and multi-generation recursive
//! policy evolver (Phase 6) for `lib/wire/`.
//!
//! Rust is untrusted. Disp checks (path, rule) traces in search.disp and bit_proof.disp.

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

// ---- Compositional shift proofs (lib/wire/bit_proof.disp) ----

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ShiftExpr {
    SAtom(usize),
    SZero,
    SAdd(Box<Self>, Box<Self>),
    SShl1(Box<Self>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ShiftDir {
    SLeft,
    SRight,
    SArg,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ShiftRule {
    SComm,
    SAssocR,
    SAssocL,
    SZeroR,
    SZeroL,
    SShl1ToAdd,
    SAddToShl1,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ShiftStep {
    pub path: Vec<ShiftDir>,
    pub rule: ShiftRule,
}

pub(crate) fn shift_atoms() -> &'static [BitExpr; 4] {
    use BitExpr::*;
    static ATOMS: std::sync::OnceLock<[BitExpr; 4]> = std::sync::OnceLock::new();
    ATOMS.get_or_init(|| {
        let clear = |x: BitExpr| {
            Bin(
                BitBinaryOp::And,
                Box::new(x.clone()),
                Box::new(Bin(BitBinaryOp::Sub, Box::new(x), Box::new(Const(1)))),
            )
        };
        let isolate = Bin(
            BitBinaryOp::And,
            Box::new(Var(0)),
            Box::new(Un(BitUnaryOp::Neg, Box::new(Var(0)))),
        );
        [Var(0), clear(Var(0)), isolate, clear(clear(Var(0)))]
    })
}

/// Keep exact atom subterms and certifiable structures distinct under observational pruning.
fn cert_class(e: &BitExpr) -> (u8, bool) {
    fn contains(term: &BitExpr, e: &BitExpr) -> bool {
        term == e
            || match term {
                BitExpr::Un(_, a) => contains(a, e),
                BitExpr::Bin(_, a, b) => contains(a, e) || contains(b, e),
                _ => false,
            }
    }
    let kind = if ShiftExpr::project(e).is_some() {
        1
    } else if let BitExpr::Bin(BitBinaryOp::Sub, p, x) = e {
        if ShiftExpr::project(p).is_some() && ShiftExpr::project(x).is_some() {
            2
        } else {
            0
        }
    } else if let BitExpr::Bin(BitBinaryOp::Xor | BitBinaryOp::And, l, r) = e {
        if cert_class(l).0 > 0 && cert_class(r).0 > 0 {
            3
        } else {
            0
        }
    } else {
        0
    };
    (kind, shift_atoms().iter().any(|term| contains(term, e)))
}

impl ShiftExpr {
    pub(crate) fn add(l: Self, r: Self) -> Self {
        Self::SAdd(Box::new(l), Box::new(r))
    }

    pub(crate) fn times_x(k: usize) -> Self {
        (0..k)
            .map(|_| Self::SAtom(0))
            .reduce(|sum, x| Self::add(x, sum))
            .unwrap_or(Self::SZero)
    }

    pub(crate) fn expand(&self) -> BitExpr {
        match self {
            Self::SAtom(i) => shift_atoms()[*i].clone(),
            Self::SZero => BitExpr::Const(0),
            Self::SAdd(a, b) => {
                BitExpr::Bin(BitBinaryOp::Add, Box::new(a.expand()), Box::new(b.expand()))
            }
            Self::SShl1(a) => BitExpr::Un(BitUnaryOp::Shl1, Box::new(a.expand())),
        }
    }

    pub(crate) fn project(e: &BitExpr) -> Option<Self> {
        match e {
            BitExpr::Const(0) => Some(Self::SZero),
            BitExpr::Bin(BitBinaryOp::Add, a, b) => {
                Some(Self::add(Self::project(a)?, Self::project(b)?))
            }
            BitExpr::Un(BitUnaryOp::Shl1, a) => Some(Self::SShl1(Box::new(Self::project(a)?))),
            _ => shift_atoms()
                .iter()
                .position(|atom| atom == e)
                .map(Self::SAtom),
        }
    }

    pub(crate) fn to_disp(&self) -> String {
        match self {
            Self::SAtom(i) => format!("ShiftExpr.SAtom({i})"),
            Self::SZero => "ShiftExpr.SZero".into(),
            Self::SAdd(a, b) => format!("ShiftExpr.SAdd({}, {})", a.to_disp(), b.to_disp()),
            Self::SShl1(a) => format!("ShiftExpr.SShl1({})", a.to_disp()),
        }
    }
}

fn shift_trace_to_disp(trace: &[ShiftStep]) -> String {
    let steps = trace
        .iter()
        .map(|s| {
            let path = s
                .path
                .iter()
                .map(|d| format!("ShiftDir.{d:?}"))
                .collect::<Vec<_>>();
            format!(
                "ShiftStep.new([{}], ShiftRule.{:?})",
                path.join(", "),
                s.rule
            )
        })
        .collect::<Vec<_>>();
    format!("[{}]", steps.join(", "))
}

fn shift_rewrite(e: &mut ShiftExpr, path: &[ShiftDir], rule: ShiftRule) -> Option<()> {
    use ShiftDir::*;
    use ShiftExpr::*;
    use ShiftRule::*;
    let mut at = e;
    for dir in path {
        at = match (dir, at) {
            (SLeft, SAdd(a, _)) | (SRight, SAdd(_, a)) | (SArg, SShl1(a)) => a,
            _ => return None,
        };
    }
    *at = match (rule, &*at) {
        (SComm, SAdd(a, b)) => SAdd(b.clone(), a.clone()),
        (SAssocR, SAdd(ab, c)) => {
            let SAdd(a, b) = &**ab else { return None };
            SAdd(a.clone(), Box::new(SAdd(b.clone(), c.clone())))
        }
        (SAssocL, SAdd(a, bc)) => {
            let SAdd(b, c) = &**bc else { return None };
            SAdd(Box::new(SAdd(a.clone(), b.clone())), c.clone())
        }
        (SZeroR, SAdd(a, z)) | (SZeroL, SAdd(z, a)) if **z == SZero => (**a).clone(),
        (SShl1ToAdd, SShl1(a)) => SAdd(a.clone(), a.clone()),
        (SAddToShl1, SAdd(a, b)) if a == b => SShl1(a.clone()),
        _ => return None,
    };
    Some(())
}

pub fn shift_trace_apply(e: &ShiftExpr, trace: &[ShiftStep]) -> Option<ShiftExpr> {
    let mut out = e.clone();
    for s in trace {
        shift_rewrite(&mut out, &s.path, s.rule)?;
    }
    Some(out)
}

pub fn invert_shift_step(step: &ShiftStep) -> Option<ShiftStep> {
    use ShiftRule::*;
    let rule = match step.rule {
        SComm => SComm,
        SAssocR => SAssocL,
        SAssocL => SAssocR,
        SShl1ToAdd => SAddToShl1,
        SAddToShl1 => SShl1ToAdd,
        SZeroR | SZeroL => return None,
    };
    Some(ShiftStep {
        path: step.path.clone(),
        rule,
    })
}

pub fn normalize_shift(e: &ShiftExpr) -> (ShiftExpr, Vec<ShiftStep>) {
    use ShiftDir::*;
    use ShiftExpr::*;
    use ShiftRule::*;
    fn emit(e: &mut ShiftExpr, path: &[ShiftDir], rule: ShiftRule, trace: &mut Vec<ShiftStep>) {
        shift_rewrite(e, &[], rule).expect("normalizer rule must apply");
        trace.push(ShiftStep {
            path: path.to_vec(),
            rule,
        });
    }
    fn flatten(e: &mut ShiftExpr, path: &mut Vec<ShiftDir>, trace: &mut Vec<ShiftStep>) {
        match e {
            SShl1(a) => {
                path.push(SArg);
                flatten(a, path, trace);
                path.pop();
                emit(e, path, SShl1ToAdd, trace);
            }
            SAdd(l, r) => {
                path.push(SLeft);
                flatten(l, path, trace);
                path.pop();
                path.push(SRight);
                flatten(r, path, trace);
                path.pop();
            }
            _ => return,
        }
        fn spine_len(mut e: &ShiftExpr) -> usize {
            let mut n = 1;
            while let SAdd(_, r) = e {
                n += 1;
                e = r;
            }
            n
        }
        let start = path.len();
        let mut tail = e;
        while let SAdd(l, r) = tail {
            if **l == SZero {
                emit(tail, path, SZeroL, trace);
                break;
            }
            if **r == SZero {
                emit(tail, path, SZeroR, trace);
                break;
            }
            if !matches!(**l, SAdd(..)) {
                break;
            }
            if spine_len(l) > spine_len(r) {
                emit(tail, path, SComm, trace);
                let SAdd(nl, _) = tail else { unreachable!() };
                if !matches!(**nl, SAdd(..)) {
                    break;
                }
            }
            emit(tail, path, SAssocR, trace);
            let SAdd(_, r) = tail else { unreachable!() };
            tail = r;
            path.push(SRight);
        }
        path.truncate(start);
    }
    let mut nf = e.clone();
    let mut trace = Vec::new();
    let mut path = Vec::new();
    flatten(&mut nf, &mut path, &mut trace);
    // Swap adjacent inversions on the right spine, preserving the remaining suffix.
    loop {
        let mut changed = false;
        let mut tail = &mut nf;
        path.clear();
        while let SAdd(a, rest) = tail {
            let SAtom(i) = **a else { unreachable!() };
            let (b, suffix) = match &**rest {
                SAdd(b, _) => (&**b, true),
                b => (b, false),
            };
            if matches!(b, SAtom(j) if i > *j) {
                changed = true;
                if suffix {
                    emit(tail, &path, SAssocL, &mut trace);
                    path.push(SLeft);
                    let SAdd(pair, _) = tail else { unreachable!() };
                    emit(pair, &path, SComm, &mut trace);
                    path.pop();
                    emit(tail, &path, SAssocR, &mut trace);
                } else {
                    emit(tail, &path, SComm, &mut trace);
                }
            }
            let SAdd(_, r) = tail else { unreachable!() };
            tail = r;
            path.push(SRight);
        }
        if !changed {
            break;
        }
    }
    (nf, trace)
}

fn prove_shift_equiv(spec: &ShiftExpr, candidate: &BitExpr) -> Option<(ShiftExpr, Vec<ShiftStep>)> {
    let implementation = ShiftExpr::project(candidate)?;
    let (lhs, mut trace) = normalize_shift(spec);
    let (rhs, reverse) = normalize_shift(&implementation);
    if lhs != rhs {
        return None;
    }
    for step in reverse.iter().rev() {
        trace.push(invert_shift_step(step)?);
    }
    (shift_trace_apply(spec, &trace)? == implementation).then_some((implementation, trace))
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BitCert {
    BRefl,
    BShift(ShiftExpr, ShiftExpr, Vec<ShiftStep>),
    BAddCong(Box<Self>, Box<Self>),
    BSubCong(Box<Self>, Box<Self>),
    BXorCong(Box<Self>, Box<Self>),
    BAndCong(Box<Self>, Box<Self>),
    BSubCancel(BitExpr, BitExpr, Box<Self>),
    BXorComm,
    BAndComm,
}

impl BitCert {
    pub fn to_disp(&self) -> Result<String, String> {
        Ok(match self {
            Self::BRefl => "BitCert.BRefl".into(),
            Self::BShift(s, i, steps) => format!(
                "BitCert.BShift({}, {}, {})",
                s.to_disp(),
                i.to_disp(),
                shift_trace_to_disp(steps)
            ),
            Self::BAddCong(l, r) => format!("BitCert.BAddCong({}, {})", l.to_disp()?, r.to_disp()?),
            Self::BSubCong(l, r) => format!("BitCert.BSubCong({}, {})", l.to_disp()?, r.to_disp()?),
            Self::BXorCong(l, r) => format!("BitCert.BXorCong({}, {})", l.to_disp()?, r.to_disp()?),
            Self::BAndCong(l, r) => format!("BitCert.BAndCong({}, {})", l.to_disp()?, r.to_disp()?),
            Self::BSubCancel(p, x, child) => format!(
                "BitCert.BSubCancel({}, {}, {})",
                p.to_disp()?,
                x.to_disp()?,
                child.to_disp()?
            ),
            Self::BXorComm => "BitCert.BXorComm".into(),
            Self::BAndComm => "BitCert.BAndComm".into(),
        })
    }
}

fn shift_known_atoms(e: &ShiftExpr) -> bool {
    match e {
        ShiftExpr::SAtom(i) => *i < shift_atoms().len(),
        ShiftExpr::SZero => true,
        ShiftExpr::SAdd(l, r) => shift_known_atoms(l) && shift_known_atoms(r),
        ShiftExpr::SShl1(a) => shift_known_atoms(a),
    }
}

pub fn bit_cert_check(spec: &BitExpr, candidate: &BitExpr, cert: &BitCert) -> bool {
    use BitBinaryOp::*;
    use BitExpr::Bin;
    match cert {
        BitCert::BRefl => spec == candidate,
        BitCert::BShift(s, i, steps) => {
            shift_known_atoms(s)
                && shift_known_atoms(i)
                && s.expand() == *spec
                && i.expand() == *candidate
                && shift_trace_apply(s, steps).as_ref() == Some(i)
        }
        BitCert::BAddCong(l, r) => {
            matches!((spec, candidate), (Bin(Add, sl, sr), Bin(Add, cl, cr))
                if bit_cert_check(sl, cl, l) && bit_cert_check(sr, cr, r))
        }
        BitCert::BSubCong(l, r) => {
            matches!((spec, candidate), (Bin(Sub, sl, sr), Bin(Sub, cl, cr))
                if bit_cert_check(sl, cl, l) && bit_cert_check(sr, cr, r))
        }
        BitCert::BXorCong(l, r) => {
            matches!((spec, candidate), (Bin(Xor, sl, sr), Bin(Xor, cl, cr))
                if bit_cert_check(sl, cl, l) && bit_cert_check(sr, cr, r))
        }
        BitCert::BAndCong(l, r) => {
            matches!((spec, candidate), (Bin(And, sl, sr), Bin(And, cl, cr))
                if bit_cert_check(sl, cl, l) && bit_cert_check(sr, cr, r))
        }
        BitCert::BSubCancel(p, x, child) => {
            *candidate == Bin(Sub, Box::new(p.clone()), Box::new(x.clone()))
                && matches!(child.as_ref(), BitCert::BShift(_, _, _))
                && bit_cert_check(
                    &Bin(Add, Box::new(spec.clone()), Box::new(x.clone())),
                    p,
                    child,
                )
        }
        BitCert::BXorComm => {
            matches!((spec, candidate), (Bin(Xor, sl, sr), Bin(Xor, cl, cr)) if sl == cr && sr == cl)
        }
        BitCert::BAndComm => {
            matches!((spec, candidate), (Bin(And, sl, sr), Bin(And, cl, cr)) if sl == cr && sr == cl)
        }
    }
}

pub fn prove_bit_cert(spec: &BitExpr, candidate: &BitExpr) -> Option<BitCert> {
    fn go(spec: &BitExpr, candidate: &BitExpr, depth: usize) -> Option<BitCert> {
        use BitBinaryOp::*;
        use BitExpr::Bin;
        if depth > 6 {
            return None;
        }
        if spec == candidate {
            return Some(BitCert::BRefl);
        }
        if let Some(s_spec) = ShiftExpr::project(spec) {
            if let Some((s_impl, steps)) = prove_shift_equiv(&s_spec, candidate) {
                let cert = BitCert::BShift(s_spec, s_impl, steps);
                if bit_cert_check(spec, candidate, &cert) {
                    return Some(cert);
                }
            }
        }
        if let Bin(Sub, p, x) = candidate {
            if let (Some(sa), Some(sx)) = (ShiftExpr::project(spec), ShiftExpr::project(x)) {
                let s_add = ShiftExpr::SAdd(Box::new(sa), Box::new(sx));
                if let Some((s_p, steps)) = prove_shift_equiv(&s_add, p) {
                    let child = BitCert::BShift(s_add, s_p, steps);
                    let cert = BitCert::BSubCancel((**p).clone(), (**x).clone(), Box::new(child));
                    if bit_cert_check(spec, candidate, &cert) {
                        return Some(cert);
                    }
                }
            }
        }
        match (spec, candidate) {
            (Bin(Xor, sl, sr), Bin(Xor, cl, cr)) if sl == cr && sr == cl => Some(BitCert::BXorComm),
            (Bin(And, sl, sr), Bin(And, cl, cr)) if sl == cr && sr == cl => Some(BitCert::BAndComm),
            (Bin(op1, sl, sr), Bin(op2, cl, cr)) if op1 == op2 => {
                let l = Box::new(go(sl, cl, depth + 1)?);
                let r = Box::new(go(sr, cr, depth + 1)?);
                let cert = match op1 {
                    Add => BitCert::BAddCong(l, r),
                    Sub => BitCert::BSubCong(l, r),
                    Xor => BitCert::BXorCong(l, r),
                    And => BitCert::BAndCong(l, r),
                    Or => return None,
                };
                bit_cert_check(spec, candidate, &cert).then_some(cert)
            }
            _ => None,
        }
    }
    go(spec, candidate, 0)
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
    /// Prior certified implementations count as atoms during Track B search.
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
    pub open_obligations: usize,
    pub cert: Option<BitCert>,
}

pub(crate) struct SplitMix64(pub(crate) u64);

impl SplitMix64 {
    pub(crate) fn next(&mut self) -> u64 {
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
pub(crate) fn synth_verification_inputs(arity: usize) -> Vec<Vec<u32>> {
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
    synthesize(
        policy,
        spec.name,
        spec.arity,
        spec.mask_sum,
        spec.oracle,
        None,
        max_size,
        max_candidates,
    )
}

fn synthesize(
    policy: &SynthPolicy,
    name: &str,
    arity: usize,
    mask_sum: bool,
    oracle: impl Fn(&[u32]) -> u32,
    reference: Option<&BitExpr>,
    max_size: usize,
    max_candidates: u64,
) -> SynthResult {
    assert!((1..=12).contains(&max_size));
    let verify_suite = synth_verification_inputs(arity);
    let verify_expected: Vec<u32> = verify_suite.iter().map(|v| oracle(v)).collect();
    let mut cert = None;
    let mut first_open = None;
    let mut open_obligations = 0;
    let mut accept = |candidate: &BitExpr| {
        let Some(spec) = reference else {
            return true;
        };
        cert = prove_bit_cert(spec, candidate);
        if cert.is_none() {
            open_obligations += 1;
            first_open.get_or_insert_with(|| candidate.clone());
        }
        cert.is_some()
    };
    let (hit, candidates_tested, cegis_rounds) = enumerate(
        policy,
        arity,
        mask_sum,
        reference.is_some(),
        &verify_suite,
        &verify_expected,
        max_size,
        max_candidates,
        &mut accept,
    );
    let program = hit.or(first_open);
    SynthResult {
        spec_name: name.into(),
        solved: program.is_some(),
        program,
        candidates_tested,
        cegis_rounds,
        open_obligations,
        cert,
    }
}

/// Search sees only examples and a final acceptance test, never the reference tree.
fn enumerate(
    policy: &SynthPolicy,
    arity: usize,
    mask_sum: bool,
    keep_cert: bool,
    verify_suite: &[Vec<u32>],
    verify_expected: &[u32],
    max_size: usize,
    max_candidates: u64,
    mut accept: impl FnMut(&BitExpr) -> bool,
) -> (Option<BitExpr>, u64, usize) {
    let mut active_idx: Vec<usize> = (0..4).map(|i| i * verify_suite.len() / 4).collect();
    let mut total_tested = 0u64;
    let mut cegis_rounds = 0usize;

    let program = loop {
        cegis_rounds += 1;
        let active_inputs: Vec<&Vec<u32>> = active_idx.iter().map(|&i| &verify_suite[i]).collect();
        let active_targets: Vec<u32> = active_idx.iter().map(|&i| verify_expected[i]).collect();

        let mut seen = FxHashSet::default();
        let mut by_size: Vec<Vec<BitExpr>> = vec![Vec::new(); max_size + 1];
        let mut counterexample = None;
        let mut consider = |expr: BitExpr, bucket: &mut Vec<BitExpr>, tested: &mut u64| {
            *tested += 1;
            let sig: Vec<_> = active_inputs.iter().map(|inp| expr.eval(inp)).collect();
            if sig == active_targets {
                counterexample = verify_suite
                    .iter()
                    .zip(verify_expected)
                    .position(|(input, &target)| expr.eval(input) != target);
                if counterexample.is_some() || accept(&expr) {
                    return Some(expr);
                }
                if keep_cert && *tested < max_candidates {
                    if let BitExpr::Bin(op @ (BitBinaryOp::Xor | BitBinaryOp::And), a, b) = &expr {
                        let swapped = BitExpr::Bin(*op, b.clone(), a.clone());
                        *tested += 1;
                        if accept(&swapped) {
                            return Some(swapped);
                        }
                    }
                }
            }
            if !policy.obs_equiv_prune || seen.insert((sig, keep_cert.then(|| cert_class(&expr)))) {
                bucket.push(expr);
            }
            None
        };

        let found_on_active = 'search: {
            if mask_sum {
                let terms = mask_terms(arity);
                for a in &terms {
                    for b in &terms {
                        if total_tested >= max_candidates {
                            break 'search None;
                        }
                        let rhs = if arity == 2 {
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

            let atoms = (0..arity)
                .map(BitExpr::Var)
                .chain(policy.consts.iter().copied().map(BitExpr::Const))
                .chain(policy.library.iter().filter(|e| e.in_scope(arity)).cloned());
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
        match counterexample {
            None => break Some(cand),
            Some(_) if total_tested >= max_candidates => break None,
            Some(i) => active_idx.push(i),
        }
    };
    (program, total_tested, cegis_rounds)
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
pub(crate) fn thread_cpu_ns() -> Option<u64> {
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
pub(crate) fn thread_cpu_ns() -> Option<u64> {
    None
}

pub(crate) struct Batch<T> {
    pub(crate) results: Vec<T>,
    pub(crate) wall_ns: u128,
    pub(crate) worker_cpu_ns: Option<u64>,
}

pub(crate) fn run_parallel_indexed<T: Send>(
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

pub(crate) fn json_number<T: ToString>(n: Option<T>) -> String {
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
            r#"{{"task":"{task}","initial_disp":"{}","best_disp":"{}","trace_disp":"{}","initial_cost":{},"best_cost":{},"expansions":{},"moves_checked":{}}}"#,
            o.initial.to_disp(), o.best.to_disp(), wtrace_to_disp(&o.trace), o.initial_cost, o.best_cost, o.expansions, o.moves_checked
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

const STUDY_SALT: u64 = 0x5000_0000;

struct Training {
    folds: [EvalSummary; 2],
    pooled: EvalSummary,
}

impl Training {
    fn new(folds: [EvalSummary; 2]) -> Self {
        let mut pooled = EvalSummary {
            all_replays_ok: true,
            ..Default::default()
        };
        for fold in &folds {
            pooled.total_best_cost += fold.total_best_cost;
            pooled.total_moves += fold.total_moves;
            pooled.total_expansions += fold.total_expansions;
            pooled.all_replays_ok &= fold.all_replays_ok;
            pooled.artifacts.extend_from_slice(&fold.artifacts);
        }
        Self { folds, pooled }
    }

    fn worst_gain(&self, candidate: &Self, h: u64) -> Option<f64> {
        if evaluate_promotion(&self.pooled, &candidate.pooled, h) == GateDecision::Rejected {
            return None;
        }
        let mut worst = 1.0_f64;
        for (inc, cand) in self.folds.iter().zip(&candidate.folds) {
            if cand.total_best_cost > inc.total_best_cost {
                return None;
            }
            let before = inc.proxy_lifetime(h);
            let gain = before.checked_sub(cand.proxy_lifetime(h))?;
            worst = worst.min(gain as f64 / before.max(1) as f64);
        }
        Some(worst)
    }
}

fn select_candidate(
    inc: &SearchPolicy,
    train: &[(String, WExpr)],
    gen: usize,
    h: u64,
    threads: usize,
) -> (SearchPolicy, u64) {
    let (left, right) = train.split_at(train.len() / 2);
    let mut work = 0;
    let mut evaluate = |p: &SearchPolicy| {
        let result =
            Training::new([left, right].map(|fold| eval_policy_parallel(p, fold, threads)));
        work += result.pooled.ready_work();
        result
    };
    let baseline = evaluate(inc);
    let winner = inc
        .mutate_candidates(gen)
        .into_iter()
        .filter_map(|p| {
            let score = evaluate(&p);
            let gain = baseline.worst_gain(&score, h)?;
            Some((
                gain,
                score.pooled.proxy_lifetime(h),
                score.pooled.total_best_cost,
                p,
            ))
        })
        .min_by(|a, b| {
            b.0.total_cmp(&a.0)
                .then_with(|| (a.1, a.2, &a.3.name).cmp(&(b.1, b.2, &b.3.name)))
        })
        .map_or_else(|| inc.clone(), |(_, _, _, p)| p);
    (winner, work)
}

fn evolve(
    mut incumbent: SearchPolicy,
    generations: usize,
    horizon_h: u64,
    threads: usize,
    train_count: usize,
    heldout_count: usize,
    salt: u64,
) -> Result<String, String> {
    let budget = incumbent.max_expansions;
    let stop_budget = budget.checked_mul(8).ok_or("expansion budget too large")?;
    generations
        .checked_mul(train_count + heldout_count)
        .ok_or("too many generations")?;
    let mut used = FxHashSet::default();
    let mut history = Vec::new();
    let mut wins = Wins::default();
    let mut train_eval_work = 0;
    for g in 1..=generations {
        let shifted = g == generations;
        let train = gen_workload(salt + 2 * g as u64, train_count, shifted, &mut used);
        let (candidate, work) = select_candidate(&incumbent, &train, g, horizon_h, threads);
        train_eval_work += work;
        let heldout = gen_workload(salt + 2 * g as u64 + 1, heldout_count, shifted, &mut used);
        let inc = eval_policy_parallel(&incumbent, &heldout, threads);
        let cand = eval_policy_parallel(&candidate, &heldout, threads);
        let decision = evaluate_promotion(&inc, &cand, horizon_h);
        let promoted = decision != GateDecision::Rejected;
        wins.record(decision);
        history.push(format!(
            r#"{{"gen":{g},"shifted":{shifted},"incumbent":"{}","candidate":"{}","promoted":{promoted},"kind":"{}","all_replays_ok":{},"current_streak":{},"inc_cost":{},"cand_cost":{},"inc":{},"cand":{},"train_eval_work":{work},"inc_deliveries":[{}],"cand_deliveries":[{}],"promoted_deliveries":[{}]}}"#,
            incumbent.name, candidate.name, decision.kind(), cand.all_replays_ok, wins.current_streak,
            inc.total_best_cost, cand.total_best_cost, inc.metrics(horizon_h), cand.metrics(horizon_h),
            inc.receipts(), cand.receipts(), if promoted { cand.receipts() } else { String::new() }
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
    let stop = check(&expensive, salt, 0);
    let mut regressed = incumbent.clone();
    regressed.rules = vec![WRule::Comm];
    regressed.cleanup_first = false;
    let rollback = check(&regressed, salt + 1, horizon_h);
    Ok(format!(
        r#"{{"generations":{generations},"budget_expansions":{budget},"horizon_h":{horizon_h},"threads":{threads},"seed_salt":{salt},"train_eval_work":{train_eval_work},"train_count":{train_count},"heldout_count":{heldout_count},"unique_tasks":{},"final_policy":"{}","promotions":{},"current_streak":{},"max_consecutive_wins":{},"stop_rejected_expensive":{stop},"rollback_rejected_regression":{rollback},"history":[{}]}}"#,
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
        0,
    )
}

pub fn run_evolve_study(threads: usize) -> Result<String, String> {
    let baseline = SearchPolicy {
        span_w: 1,
        max_depth: 10,
        ..SearchPolicy::baseline(40)
    };
    let track_a = evolve(baseline, 5, 2000, threads, 24, 24, STUDY_SALT)?;
    Ok(format!(
        r#"{{"threads":{threads},"track_a_cold_policy":{track_a}}}"#
    ))
}

// ---- One Track B generation. Only the local Disp driver advances the archive. ----

enum Target {
    Cert(BitExpr),
    Examples(usize, fn(&[u32]) -> u32),
}

impl Target {
    fn run(&self, name: &str, policy: &SynthPolicy, size: usize, budget: u64) -> SynthResult {
        match self {
            Self::Cert(reference) => synthesize(
                policy,
                name,
                1,
                false,
                |xs| reference.eval(xs),
                Some(reference),
                size,
                budget,
            ),
            Self::Examples(arity, oracle) => {
                synthesize(policy, name, *arity, false, oracle, None, size, budget)
            }
        }
    }

    fn reference(&self) -> Option<&BitExpr> {
        match self {
            Self::Cert(e) => Some(e),
            Self::Examples(..) => None,
        }
    }
}

type Generation = (&'static str, usize, u64, Vec<(&'static str, Target)>);

fn track_b_specs(gen: usize) -> Result<Generation, String> {
    let times_x = |k: usize| ShiftExpr::times_x(k).expand();
    let atom = |i: usize| shift_atoms()[i].clone();
    let badd = |a: BitExpr, b: BitExpr| BitExpr::Bin(BitBinaryOp::Add, Box::new(a), Box::new(b));
    let bxor = |a: BitExpr, b: BitExpr| BitExpr::Bin(BitBinaryOp::Xor, Box::new(a), Box::new(b));
    use Target::*;
    Ok(match gen {
        1 => (
            "gen1_primitives",
            5,
            60_000,
            vec![
                ("triple_x", Cert(times_x(3))),
                ("isolate_lsb", Cert(atom(2))),
                ("clear_lsb", Cert(atom(1))),
                ("five_x", Cert(times_x(5))),
            ],
        ),
        2 => (
            "gen2_compositions",
            6,
            60_000,
            vec![
                ("gray_code", Examples(1, |a| a[0] ^ (a[0] >> 1))),
                ("six_x", Cert(times_x(6))),
                ("seven_x", Cert(times_x(7))),
                ("nine_x", Cert(times_x(9))),
                ("ten_x", Cert(times_x(10))),
                ("clear_two_lsbs", Cert(atom(3))),
                ("triple_plus_clear_lsb", Cert(badd(times_x(3), atom(1)))),
            ],
        ),
        3 => (
            "gen3_deep_compositions",
            6,
            80_000,
            vec![
                ("bitwise_nand", Examples(2, |a| !(a[0] & a[1]))),
                ("eleven_x", Cert(times_x(11))),
                ("fifteen_x", Cert(times_x(15))),
                ("eighteen_x", Cert(times_x(18))),
                ("six_x_plus_isolate_lsb", Cert(badd(times_x(6), atom(2)))),
                ("nine_x_plus_clear_lsb", Cert(badd(times_x(9), atom(1)))),
                ("nine_x_xor_clear_lsb", Cert(bxor(times_x(9), atom(1)))),
            ],
        ),
        4 => (
            "gen4_ultra_deep_compositions",
            6,
            100_000,
            vec![
                (
                    "logical_half_difference",
                    Examples(2, |a| a[0].wrapping_sub(a[1]) >> 1),
                ),
                ("twenty_one_x", Cert(times_x(21))),
                ("twenty_seven_x", Cert(times_x(27))),
                ("thirty_x", Cert(times_x(30))),
                ("thirty_one_x", Cert(times_x(31))),
                ("thirty_three_x", Cert(times_x(33))),
                (
                    "fifteen_x_plus_clear_two_lsbs",
                    Cert(badd(times_x(15), atom(3))),
                ),
            ],
        ),
        _ => return Err("--gen must be in 1..=4".into()),
    })
}

/// The archive is a JSON array of canonical concrete `BitExpr` strings certified in prior generations.
fn parse_archive(json: &str, gen: usize) -> Result<Vec<BitExpr>, String> {
    fn parse_bit(s: &mut &str, depth: usize) -> Option<BitExpr> {
        use BitBinaryOp::*;
        use BitUnaryOp::*;
        if depth > 40 {
            return None;
        }
        if let Some(rest) = s.strip_prefix("BitExpr.BZero") {
            *s = rest;
            return Some(BitExpr::Const(0));
        }
        if let Some(rest) = s.strip_prefix("BitExpr.BOne") {
            *s = rest;
            return Some(BitExpr::Const(1));
        }
        if let Some(rest) = s.strip_prefix("BitExpr.BVar(0)") {
            *s = rest;
            return Some(BitExpr::Var(0));
        }
        for (pfx, op) in [
            ("BitExpr.BNot(", Not),
            ("BitExpr.BNeg(", Neg),
            ("BitExpr.BShl1(", Shl1),
            ("BitExpr.BShr1(", Shr1),
        ] {
            if let Some(rest) = s.strip_prefix(pfx) {
                *s = rest;
                let a = parse_bit(s, depth + 1)?;
                *s = s.strip_prefix(')')?;
                return Some(BitExpr::Un(op, Box::new(a)));
            }
        }
        for (pfx, op) in [
            ("BitExpr.BAdd(", Add),
            ("BitExpr.BSub(", Sub),
            ("BitExpr.BXor(", Xor),
            ("BitExpr.BAnd(", And),
            ("BitExpr.BOr(", Or),
        ] {
            if let Some(rest) = s.strip_prefix(pfx) {
                *s = rest;
                let a = parse_bit(s, depth + 1)?;
                *s = s.strip_prefix(", ")?;
                let b = parse_bit(s, depth + 1)?;
                *s = s.strip_prefix(')')?;
                return Some(BitExpr::Bin(op, Box::new(a), Box::new(b)));
            }
        }
        None
    }
    let mut available = Vec::new();
    for prior in 1..gen {
        let (_, max_size, _, specs) = track_b_specs(prior)?;
        for (_, target) in specs {
            if let Target::Cert(reference) = target {
                available.push((reference, max_size));
            }
        }
    }
    let mut library = Vec::new();
    let mut rest = json
        .trim()
        .strip_prefix('[')
        .and_then(|s| s.strip_suffix(']'))
        .ok_or("expected an archive array")?
        .trim();
    if rest.is_empty() {
        return Ok(library);
    }
    loop {
        rest = rest
            .strip_prefix('"')
            .ok_or("expected quoted archive entry")?;
        let bit = parse_bit(&mut rest, 0).ok_or("invalid archive implementation")?;
        if bit.size() > 64 {
            return Err("oversized archive expression".into());
        }
        rest = rest
            .strip_prefix('"')
            .ok_or("invalid archive entry")?
            .trim_start();
        let index = available
            .iter()
            .position(|(r, max_size)| {
                compressed_size(&bit, &library) <= *max_size && prove_bit_cert(r, &bit).is_some()
            })
            .ok_or("duplicate, oversized, or out-of-generation archive entry")?;
        available.swap_remove(index);
        library.push(bit);
        if rest.is_empty() {
            break;
        }
        rest = rest
            .strip_prefix(',')
            .ok_or("missing archive separator")?
            .trim_start();
    }
    Ok(library)
}

fn compressed_size(e: &BitExpr, library: &[BitExpr]) -> usize {
    if library.contains(e) {
        return 1;
    }
    match e {
        BitExpr::Un(_, a) => 1 + compressed_size(a, library),
        BitExpr::Bin(_, a, b) => 1 + compressed_size(a, library) + compressed_size(b, library),
        _ => 1,
    }
}

fn track_b_row(
    target: &Target,
    result: &SynthResult,
    library: &[BitExpr],
) -> Result<String, String> {
    let string = |s: Option<String>| s.map_or_else(|| "null".into(), |s| format!("{s:?}"));
    let bit = result.program.as_ref();
    let cert = result.cert.as_ref();
    Ok(format!(
        r#"{{"has_bit_ref":{},"example_passed":{},"proof_produced":{},"open_obligations":{},"compressed_size":{},"expanded_size":{},"candidates_tested":{},"spec_disp":{},"cert_disp":{},"bit_expr_disp":{}}}"#,
        target.reference().is_some(),
        result.solved,
        cert.is_some(),
        result.open_obligations,
        json_number(bit.map(|e| compressed_size(e, library))),
        json_number(bit.map(BitExpr::size)),
        result.candidates_tested,
        string(target.reference().map(BitExpr::to_disp).transpose()?),
        string(cert.map(BitCert::to_disp).transpose()?),
        string(bit.map(BitExpr::to_disp).transpose()?)
    ))
}

pub fn run_track_b(gen: usize, archive_json: &str, threads: usize) -> Result<String, String> {
    let (label, size, budget, specs) = track_b_specs(gen)?;
    let warm = SynthPolicy {
        library: parse_archive(archive_json, gen)?,
        ..SynthPolicy::cegis_pruned()
    };
    let run = |policy: &SynthPolicy| {
        run_parallel_indexed(specs.len(), threads, |i| {
            let (name, target) = &specs[i];
            target.run(name, policy, size, budget)
        })
    };
    let brute = run(&SynthPolicy::brute_force());
    let cold = run(&SynthPolicy::cegis_pruned());
    let archive = run(&warm);
    let mut rows = Vec::new();
    for (i, (name, target)) in specs.iter().enumerate() {
        rows.push(format!(
            r#"{{"spec":"{name}","has_bit_ref":{},"brute":{},"cold":{},"warm":{}}}"#,
            target.reference().is_some(),
            track_b_row(target, &brute.results[i], &[])?,
            track_b_row(target, &cold.results[i], &[])?,
            track_b_row(target, &archive.results[i], &warm.library)?
        ));
    }
    Ok(format!(
        r#"{{"gen":{gen},"label":"{label}","max_size":{size},"budget":{budget},"threads":{threads},"total":{},"lib_before":{},"brute_example_passed":{},"cold_example_passed":{},"warm_example_passed":{},"brute_cands":{},"cold_cands":{},"warm_cands":{},"results":[{}]}}"#,
        specs.len(),
        warm.library.len(),
        brute.passed(),
        cold.passed(),
        archive.passed(),
        brute.candidates(),
        cold.candidates(),
        archive.candidates(),
        rows.join(",")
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
    fn shift_normalization_roundtrips_multiples_hybrids_and_zero() {
        use ShiftExpr::*;
        fn binary(k: usize) -> ShiftExpr {
            if k == 1 {
                return SAtom(0);
            }
            let double = SShl1(Box::new(binary(k / 2)));
            if k % 2 == 0 {
                double
            } else {
                ShiftExpr::add(double, SAtom(0))
            }
        }
        for k in [3, 5, 6, 9, 10, 15, 21, 33] {
            for atom in [None, Some(1), Some(2), Some(3)] {
                let mut reference = ShiftExpr::times_x(k);
                let mut candidate = binary(k);
                if let Some(i) = atom {
                    reference = ShiftExpr::add(reference, SAtom(i));
                    candidate = ShiftExpr::add(SAtom(i), candidate);
                }
                let (nf, steps) = normalize_shift(&candidate);
                assert_eq!(shift_trace_apply(&candidate, &steps), Some(nf.clone()));
                assert_eq!(normalize_shift(&reference).0, nf);
                assert_eq!(normalize_shift(&nf), (nf, vec![]));
                let (projected, trace) =
                    prove_shift_equiv(&reference, &candidate.expand()).unwrap();
                assert_eq!(projected, candidate);
                assert_eq!(shift_trace_apply(&reference, &trace), Some(candidate));
            }
        }
        let x = SAtom(0);
        let padded = ShiftExpr::add(SZero, ShiftExpr::add(x.clone(), SZero));
        let (nf, steps) = normalize_shift(&padded);
        assert_eq!(nf, x);
        assert_eq!(shift_trace_apply(&padded, &steps), Some(x.clone()));
        assert!(steps.iter().all(|step| invert_shift_step(step).is_none()));
        assert!(prove_shift_equiv(&x, &padded.expand()).is_none());
        assert!(prove_shift_equiv(&padded, &x.expand()).is_some());
    }

    #[test]
    fn bitcert_certifies_sub_cancel_and_xor_while_rejecting_unproved_terms() {
        use BitExpr::*;
        let times = |k| ShiftExpr::times_x(k).expand();
        let shl_n = |n: usize| (0..n).fold(Var(0), |a, _| Un(BitUnaryOp::Shl1, Box::new(a)));

        // Subtraction cancellation certifies 7x, 15x, and 31x directly.
        for (k, shift) in [(7, 3), (15, 4), (31, 5)] {
            let spec = times(k);
            let sub = Bin(BitBinaryOp::Sub, Box::new(shl_n(shift)), Box::new(Var(0)));
            let cert = prove_bit_cert(&spec, &sub).expect("sub cancel must certify");
            assert!(matches!(cert, BitCert::BSubCancel(..)));
            assert!(bit_cert_check(&spec, &sub, &cert));
        }

        // Compositional XOR congruence certifies nine_x_xor_clear_lsb.
        let nine_spec = times(9);
        let x3 = ShiftExpr::add(
            ShiftExpr::SAtom(0),
            ShiftExpr::SShl1(Box::new(ShiftExpr::SAtom(0))),
        );
        let nine_impl = ShiftExpr::add(x3.clone(), ShiftExpr::SShl1(Box::new(x3))).expand();
        let clear = shift_atoms()[1].clone();
        let xor_spec = Bin(
            BitBinaryOp::Xor,
            Box::new(nine_spec),
            Box::new(clear.clone()),
        );
        let xor_impl = Bin(BitBinaryOp::Xor, Box::new(nine_impl), Box::new(clear));
        let xor_cert = prove_bit_cert(&xor_spec, &xor_impl).expect("xor cong must certify");
        assert!(matches!(xor_cert, BitCert::BXorCong(..)));
        assert!(bit_cert_check(&xor_spec, &xor_impl, &xor_cert));

        // Unproved double negation still opens an obligation, does not stop search, and cannot enter archive.
        let fifteen_spec = times(15);
        let five_opt = ShiftExpr::add(
            ShiftExpr::SAtom(0),
            ShiftExpr::SShl1(Box::new(ShiftExpr::SShl1(Box::new(ShiftExpr::SAtom(0))))),
        );
        let valid = ShiftExpr::add(
            five_opt.clone(),
            ShiftExpr::SShl1(Box::new(five_opt.clone())),
        )
        .expand();
        let unproved = Un(
            BitUnaryOp::Neg,
            Box::new(Un(BitUnaryOp::Neg, Box::new(valid.clone()))),
        );
        let target = Target::Cert(fifteen_spec);
        let policy = SynthPolicy {
            library: vec![unproved.clone(), valid.clone()],
            ..SynthPolicy::cegis_pruned()
        };
        let open = target.run("fifteen_x", &policy, 1, 4);
        assert_eq!(open.program.as_ref(), Some(&unproved));
        assert_eq!(open.open_obligations, 1);
        assert!(open.cert.is_none());
        assert!(parse_archive(&format!("[{:?}]", unproved.to_disp().unwrap()), 4).is_err());
        let proved = target.run("fifteen_x", &policy, 1, 5);
        assert_eq!(proved.candidates_tested, 5);
        assert_eq!(proved.open_obligations, 1);
        assert!(proved.cert.is_some());
        let valid_disp = valid.to_disp().unwrap();
        let five_disp = five_opt.expand().to_disp().unwrap();
        assert!(parse_archive(&format!("[{valid_disp:?}]"), 3).is_err());
        assert!(parse_archive(&format!("[{valid_disp:?}]"), 4).is_err());
        let with_prior = format!("[{five_disp:?},{valid_disp:?}]");
        assert_eq!(
            parse_archive(&with_prior, 4).unwrap(),
            vec![five_opt.expand(), valid]
        );
        assert!(parse_archive(&format!("[{:?}]", times(5).to_disp().unwrap()), 2).is_err());
    }

    #[test]
    fn pruning_preserves_atom_subterms_and_projectable_representatives() {
        let clear = Target::Cert(shift_atoms()[1].clone());
        let result = clear.run("clear_lsb", &SynthPolicy::cegis_pruned(), 5, 60_000);
        assert!(result.open_obligations > 0);
        assert_eq!(result.program.as_ref(), Some(&shift_atoms()[1]));
        assert!(result.cert.is_some());
        let neg = |a| BitExpr::Un(BitUnaryOp::Neg, Box::new(a));
        let three = ShiftExpr::times_x(3).expand();
        let policy = SynthPolicy {
            library: vec![neg(neg(three.clone())), three],
            ..SynthPolicy::cegis_pruned()
        };
        let six = Target::Cert(ShiftExpr::times_x(6).expand()).run("six_x", &policy, 2, 100);
        assert!(six.open_obligations > 0 && six.cert.is_some());
        assert_eq!(six.program.unwrap().eval(&[7]), 42);
    }

    #[test]
    fn pooled_wins_cannot_hide_fold_regressions() {
        let fold = |cost, moves| EvalSummary {
            total_best_cost: cost,
            total_moves: moves,
            all_replays_ok: true,
            artifacts: vec![WExpr::Var(cost as usize)],
            ..Default::default()
        };
        let base = Training::new([fold(100, 100), fold(100, 100)]);
        for worse in [fold(101, 0), fold(99, 120)] {
            let cand = Training::new([fold(50, 50), worse]);
            assert_eq!(
                evaluate_promotion(&base.pooled, &cand.pooled, 10),
                GateDecision::Target
            );
            assert_eq!(base.worst_gain(&cand, 10), None);
        }
        let good = Training::new([fold(50, 50), fold(90, 90)]);
        assert_eq!(base.worst_gain(&good, 10), Some(0.1));
    }

    #[test]
    fn training_charges_incumbent_and_every_mutation_once_per_task() {
        let inc = SearchPolicy::baseline(2);
        let train = gen_workload(STUDY_SALT + 2, 24, false, &mut FxHashSet::default());
        let expected = std::iter::once(inc.clone())
            .chain(inc.mutate_candidates(1))
            .map(|policy| eval_policy_parallel(&policy, &train, 2).ready_work())
            .sum::<u64>();
        let (winner, charged) = select_candidate(&inc, &train, 1, 2000, 2);
        assert_eq!(charged, expected);
        assert_eq!(
            select_candidate(&inc, &train, 1, 2000, 1),
            (winner, charged)
        );
    }

    #[test]
    fn study_folds_holdouts_and_checks_are_alpha_disjoint() {
        let mut used = FxHashSet::default();
        let mut seen = FxHashSet::default();
        let mut check = |tasks: &[(String, WExpr)]| {
            for (name, e) in tasks {
                assert!(seen.insert(alpha_shape(e)), "duplicate shape in {name}");
            }
        };
        for g in 1..=5 {
            let train = gen_workload(STUDY_SALT + 2 * g, 24, g == 5, &mut used);
            check(&train[..12]);
            check(&train[12..]);
            check(&gen_workload(STUDY_SALT + 2 * g + 1, 24, g == 5, &mut used));
        }
        for seed in [STUDY_SALT, STUDY_SALT + 1] {
            check(&gen_workload(seed, 10, false, &mut used));
        }
        assert_eq!(seen.len(), 260);
        assert_eq!(seen, used);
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
