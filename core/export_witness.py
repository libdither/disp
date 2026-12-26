#!/usr/bin/env python
"""Export disp-generated checker-refinement witnesses, lifted models, and step traces for Lean 4 and Rocq 9."""

import argparse
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))
import export as core_export
import lift as core_lift

HOP1_NAMES = ["cert_shape", "make_fast", "F_fast", "fam_hop1", "cert_hop1"]
HOP2_NAMES = [
    "cert_rows_go", "cert_rows_ok", "same_claim_check",
    "fold_ops", "expand_pf", "d_batch_go", "D_batch",
    "make_checked", "F_batch", "fam_hop2", "fam_hop2_2", "fam_hop2_1", "c2_aux", "cert_hop2",
]

# Explicit lifting signatures for witness functions (cert data trees are omitted).
WITNESS_METHODS = {
    "cert_shape": (["c"], None),
    "make_fast": (["M"], None),
    "F_fast": (["c"], None),
    "fam_hop1": (["M"], None),
    "cert_rows_go": (["node", "is_node", "allowed"], 0),
    "cert_rows_ok": (["allowed", "node"], None),
    "same_claim_check": (["c", "d"], None),
    "fold_ops": (["ops", "k"], 0),
    "expand_pf": (["pf"], 0),
    "d_batch_go": (["node", "is_node"], 0),
    "D_batch": (["node"], None),
    "make_checked": (["D", "sc", "M"], None),
    "F_batch": (["c"], None),
    "fam_hop2": (["D", "sc", "M"], None),
    "fam_hop2_2": (["D", "sc"], None),
    "fam_hop2_1": (["D"], None),
}


def unpair_tuple(node, n):
    out = []
    cur = node
    for _ in range(n - 1):
        if len(cur.children) != 2:
            raise ValueError(f"expected fork when unpacking tuple of length {n}")
        out.append(cur.children[0])
        cur = cur.children[1]
    out.append(cur)
    return out


def to_nat(node):
    k = 0
    while len(node.children) == 2 and len(node.children[0].children) == 0:
        k += 1
        node = node.children[1]
    if len(node.children) != 0:
        raise ValueError("expected unary nat")
    return k


def unpack_list(node):
    out = []
    while len(node.children) == 2:
        out.append(node.children[0])
        node = node.children[1]
    return out


def parse_trace(node):
    """Parse a trace tree emitted by `lib/theories/trace_cert.disp`."""
    tag_node, rest = node.children
    req, payload = rest.children
    tag = to_nat(tag_node)
    if tag == 0:
        return ("pruned", req)
    if tag == 1:
        return ("left", req, parse_trace(payload))
    if tag == 2:
        return ("right", req, parse_trace(payload))
    if tag == 3:
        reqs_node, traces_node = payload.children
        reqs = unpack_list(reqs_node)
        traces = [parse_trace(t) for t in unpack_list(traces_node)]
        assert len(reqs) == len(traces)
        return ("step", req, reqs, traces)
    raise ValueError(f"unknown trace tag {tag}")


def collect_trace_trees(tr, out):
    kind = tr[0]
    out.append(tr[1])
    if kind in ("left", "right"):
        collect_trace_trees(tr[2], out)
    elif kind == "step":
        for r in tr[2]:
            out.append(r)
        for sub in tr[3]:
            collect_trace_trees(sub, out)


def load_core_export(compiler):
    with TemporaryDirectory() as tmp:
        path = Path(tmp) / "core.trees"
        run = subprocess.run(
            [compiler.resolve(), "core-export", "--trees", path],
            cwd=ROOT.parent, check=True, text=True, stdout=subprocess.PIPE, timeout=240,
        )
        return core_export.Export(run.stdout, path.read_bytes(), False, None)


def build_witness_defs(compiler):
    with TemporaryDirectory() as tmp:
        dag_path = Path(tmp) / "witness.dag"
        subprocess.run(
            [
                compiler.resolve(), "build", "--raw", "--target=dag",
                "--entry=witness_bundle", "-o", str(dag_path),
                "lib/theories/witness_bundle.disp",
            ],
            cwd=ROOT.parent, check=True, timeout=180,
        )
        nodes = core_export.unpack(dag_path.read_bytes())
    root = nodes[-1]
    hop1_raw, hop2_raw, traces_raw = unpair_tuple(root, 3)
    hop1_nodes = unpair_tuple(hop1_raw, len(HOP1_NAMES))
    hop2_nodes = unpair_tuple(hop2_raw, len(HOP2_NAMES))
    defs = {}
    for name, node in zip(HOP1_NAMES, hop1_nodes):
        defs[name] = node
    for name, node in zip(HOP2_NAMES, hop2_nodes):
        defs[name] = node
    t1_raw, t2a_raw, t2_raw = unpair_tuple(traces_raw, 3)
    traces = {
        "cert_hop1": (t1_raw.children[0], parse_trace(t1_raw.children[1])),
        "c2_aux": (t2a_raw.children[0], parse_trace(t2a_raw.children[1])),
        "cert_hop2": (t2_raw.children[0], parse_trace(t2_raw.children[1])),
    }
    return defs, traces, nodes


class WitnessExport:
    """Adapter exposing `witness_bundle.disp` to `core/lift.py` while reusing `KernelTree`/`KernelLift`."""

    def __init__(self, core_exp, defs, nodes):
        self.ext = True
        self.module = "Witness"
        self.label = "lib/theories/witness_bundle.disp"
        self.core = core_exp.core
        self.defs = defs
        self.nodes = core_exp.nodes + nodes[1:]
        self.source = core_exp.source
        self.methods = dict(core_exp.methods)
        self.methods.update(WITNESS_METHODS)
        self.reuse_by_key = {}
        self.reuse = {}
        for name, node in core_exp.core.items():
            ref = "KernelTree.t_" + name.replace(".", "_")
            self.reuse_by_key.setdefault(node.key, ref)
            self.reuse.setdefault(node, ref)
        self.items, self.unique, self.shared, self.emitted_keys = self._schedule()

    def _schedule(self):
        refs, order = {}, []

        def visit(node):
            k = node.key
            refs[k] = refs.get(k, 0) + 1
            if refs[k] == 1 and k not in self.reuse_by_key:
                for c in node.children:
                    visit(c)
                order.append(node)

        max_depth = max(n.depth for n in self.defs.values())
        sys.setrecursionlimit(max(sys.getrecursionlimit(), max_depth + 256))

        names = {}
        for name, node in self.defs.items():
            names.setdefault(node.key, "t_" + name)
            visit(node)

        shared = 0
        for node in order:
            k = node.key
            if k in names or k in self.reuse_by_key:
                continue
            if (refs[k] >= 2 and node.depth >= 2) or (node.depth >= 20 and node.depth % 12 == 0):
                names[k] = f"wn{shared}"
                shared += 1

        scheduled = set()
        items = []

        def dependencies(node):
            k = node.key
            if k in scheduled or k in self.reuse_by_key:
                return
            for c in node.children:
                dependencies(c)
            if k in names and not names[k].startswith("t_"):
                scheduled.add(k)
                items.append((names[k], node, None))

        for name, node in self.defs.items():
            tname = "t_" + name
            k = node.key
            ref = self.reuse_by_key.get(k, names[k])
            if ref == tname:
                dependencies(node)
                scheduled.add(k)
            items.append((tname, node, ref if tname != ref else None))

        emitted_keys = dict(self.reuse_by_key)
        for sym, node, alias in items:
            if not alias:
                emitted_keys[node.key] = "WitnessTree." + sym
        return items, len(refs), shared, emitted_keys

    def render_tree(self, lean):
        lines = [
            "/-" if lean else "(*",
            "  AUTO-GENERATED BY `core/export_witness.py` — DO NOT EDIT BY HAND.",
            f"  Source: {self.label} (reuses `KernelTree` for core nodes)",
            f"  Hop 1 cert SHA-256: {self.defs['cert_hop1'].key}",
            f"  Hop 2 cert SHA-256: {self.defs['cert_hop2'].key}",
            f"  Witness DAG nodes: {self.unique} unique ({self.shared} shared bindings, {len(self.defs)} exported defs)",
        ]
        if lean:
            lines.extend(["-/", "import Tree", "import KernelTree", "", "namespace DispCore", "namespace WitnessTree", ""])
        else:
            lines.extend(["*)", "From DispCore Require Import Tree KernelTree.", "", "Module WitnessTree.", ""])

        emitted = dict(self.reuse_by_key)
        ctors = ["Tree.leaf", "Tree.stem", "Tree.fork"] if lean else ["TLeaf", "TStem", "TFork"]

        def expr(tree):
            k = tree.key
            if k in emitted:
                return emitted[k]
            args = [expr(c) for c in tree.children]
            return "(" + " ".join([ctors[len(args)], *args]) + ")" if args else ctors[0]

        for sym, node, alias in self.items:
            rhs = alias or expr(node)
            lines.append(f"def {sym} : Tree := {rhs}" if lean else f"Definition {sym} : Tree := {rhs}.")
            if not alias:
                emitted[node.key] = sym

        lines.extend(["", "end WitnessTree", "end DispCore", ""] if lean else ["", "End WitnessTree.", ""])
        return "\n".join(lines)


def render_steps(wexp, defs, traces, lean):
    """Emit DAG-shared normalized step trees + O(ops) step-verified `check_cert_m` proofs."""
    # Collect all trees referenced in traces (envs, reqs, child reqs, ctx/goal/op/k components).
    roots = []
    for cert_name, (env, tr) in traces.items():
        roots.append(env)
        collect_trace_trees(tr, roots)
        # Also include components of the cert and every step req so every node is DAG-shared.
        def add_parts(t):
            req = t[1]
            ctx, rest = req.children
            goal, pf = rest.children
            roots.extend([ctx, goal, pf])
            if t[0] == "step":
                op = pf.children[0].children[1]
                k = pf.children[1]
                roots.extend([op, k])
                for s in t[3]:
                    add_parts(s)
            elif t[0] in ("left", "right"):
                add_parts(t[2])
        add_parts(tr)

    reuse = dict(wexp.emitted_keys)
    refs, order = {}, []

    def visit(node):
        k = node.key
        refs[k] = refs.get(k, 0) + 1
        if refs[k] == 1 and k not in reuse:
            for c in node.children:
                visit(c)
            order.append(node)

    max_depth = max((n.depth for n in roots), default=0)
    sys.setrecursionlimit(max(sys.getrecursionlimit(), max_depth + 256))
    for n in roots:
        visit(n)

    names = {}
    idx = 0
    for node in order:
        k = node.key
        if k in reuse or k in names:
            continue
        if (refs[k] >= 2 and node.depth >= 2) or (node.depth >= 16 and node.depth % 10 == 0):
            names[k] = f"tn{idx}"
            idx += 1
    # Also name every root directly so step lemmas stay tiny!
    for node in roots:
        k = node.key
        if k not in reuse and k not in names:
            names[k] = f"tn{idx}"
            idx += 1

    scheduled = set()
    items = []

    def sched(node):
        k = node.key
        if k in scheduled or k in reuse:
            return
        for c in node.children:
            sched(c)
        if k in names:
            scheduled.add(k)
            items.append((names[k], node))

    for n in roots:
        sched(n)

    emitted = dict(reuse)
    ctors = ["Tree.leaf", "Tree.stem", "Tree.fork"] if lean else ["TLeaf", "TStem", "TFork"]

    def expr(tree):
        k = tree.key
        if k in emitted:
            return emitted[k]
        args = [expr(c) for c in tree.children]
        return "(" + " ".join([ctors[len(args)], *args]) + ")" if args else ctors[0]

    def ref(tree):
        return emitted.get(tree.key) or expr(tree)

    lines = []
    if lean:
        lines.extend([
            "/-",
            "  AUTO-GENERATED BY `core/export_witness.py` — DO NOT EDIT BY HAND.",
            "  Step-by-step zero-axiom `check_cert_m` witnesses verified via `FastLift.dispatch_row_f` + `dispatch_row_mono`.",
            "-/",
            "import FastLift",
            "import Transfer",
            "import WitnessTree",
            "",
            "set_option maxRecDepth 1000000",
            "set_option maxHeartbeats 0",
            "",
            "namespace DispCore",
            "namespace WitnessSteps",
            "open KernelTree KernelLift FastLift WitnessTree",
            "",
            "private def treeSize : Tree → Nat",
            "  | .leaf => 0",
            "  | .stem x => treeSize x + 1",
            "  | .fork l r => treeSize l + treeSize r + 1",
            "",
            "private theorem tree_eq_ne {a b : Tree} (h : a ≠ b) : tree_eq_m a b = .stem .leaf :=",
            "  (tree_eq_bool a b).resolve_left (fun he => h (tree_eq_inv a b he))",
            "",
            "private theorem tree_eq_fork_left (l r : Tree) : tree_eq_m (.fork l r) l = .stem .leaf :=",
            "  tree_eq_ne (fun h => by have := congrArg treeSize h; simp [treeSize] at this; omega)",
            "",
            "private theorem tree_eq_fork_right (l r : Tree) : tree_eq_m (.fork l r) r = .stem .leaf :=",
            "  tree_eq_ne (fun h => by have := congrArg treeSize h; simp [treeSize] at this; omega)",
            "",
            "private noncomputable def memBeq : List Tree → Tree → Tree",
            "  | [], _ => .stem .leaf",
            "  | x :: xs, r => if beqTree r x then .leaf else memBeq xs r",
            "",
            "private theorem beqTree_eq {a b : Tree} (h : beqTree a b = true) : a = b := by",
            "  have he : tree_eq_m a b = .leaf := by rw [tree_eq_f_eq]; unfold tree_eq_f; rw [h]; rfl",
            "  exact tree_eq_inv a b he",
            "",
            "private theorem memBeq_goLe {reqs : List Tree} {g : Tree → Tree}",
            "    (h : ∀ r ∈ reqs, g r = .leaf) : GoLe (memBeq reqs) g := by",
            "  intro r hr",
            "  induction reqs with",
            "  | nil => cases hr",
            "  | cons x xs ih =>",
            "    unfold memBeq at hr",
            "    cases hb : beqTree r x with",
            "    | true => rw [beqTree_eq hb]; exact h x (.head _)",
            "    | false => rw [hb] at hr; exact ih (fun y hy => h y (.tail _ hy)) hr",
            "",
            "private theorem all0 {P : Tree → Prop} : ∀ r ∈ ([] : List Tree), P r := fun _ h => by cases h",
            "private theorem all1 {P : Tree → Prop} {r1} (h1 : P r1) : ∀ r ∈ [r1], P r :=",
            "  fun _ h => by cases h with | head => exact h1 | tail _ h => cases h",
            "private theorem all2 {P : Tree → Prop} {r1 r2} (h1 : P r1) (h2 : P r2) : ∀ r ∈ [r1, r2], P r :=",
            "  fun _ h => by cases h with | head => exact h1 | tail _ h => exact all1 h2 _ h",
            "private theorem all3 {P : Tree → Prop} {r1 r2 r3} (h1 : P r1) (h2 : P r2) (h3 : P r3) : ∀ r ∈ [r1, r2, r3], P r :=",
            "  fun _ h => by cases h with | head => exact h1 | tail _ h => exact all2 h2 h3 _ h",
            "",
            "private theorem eff_pruned (row branch env next goal pf : Tree)",
            "    (hp : pair_fst_m env = .leaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      branch (.fork (.fork env next) (.fork goal pf)) = .leaf := by",
            "  cases branch <;> (rw [eff_engine_m]; have hf : pair_fst_m (pair_fst_m (.fork (.fork env next) (.fork goal pf))) = env := rfl; rw [hf, hp]; rfl)",
            "",
            "private theorem eff_left (row l r ctx goal : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = .stem .leaf)",
            "    (hl : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      l (.fork ctx (.fork goal l)) = .leaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (.fork l r) (.fork ctx (.fork goal l)) = .leaf := by",
            "  rw [eff_engine_m]",
            "  have hf : pair_fst_m (.fork ctx (.fork goal l)) = ctx := rfl",
            "  have hs : pair_snd_m (pair_snd_m (.fork ctx (.fork goal l))) = l := rfl",
            "  rw [hf, hnp, hs, tree_eq_fork_left, tree_eq_refl]",
            "  exact hl",
            "",
            "private theorem eff_right (row l r ctx goal pf : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = .stem .leaf)",
            "    (hne1 : beqTree (.fork l r) pf = false)",
            "    (hne2 : beqTree pf l = false)",
            "    (hr : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      r (.fork ctx (.fork goal pf)) = .leaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (.fork l r) (.fork ctx (.fork goal pf)) = .leaf := by",
            "  rw [eff_engine_m]",
            "  have hf : pair_fst_m (.fork ctx (.fork goal pf)) = ctx := rfl",
            "  have hs : pair_snd_m (pair_snd_m (.fork ctx (.fork goal pf))) = pf := rfl",
            "  rw [hf, hnp, hs, tree_eq_f_eq, tree_eq_f_eq]; unfold tree_eq_f; rw [hne1, hne2]",
            "  exact hr",
            "",
            "private theorem eff_right_eq (row l r ctx goal : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = .stem .leaf)",
            "    (hne2 : beqTree r l = false)",
            "    (hr : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      r (.fork ctx (.fork goal r)) = .leaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (.fork l r) (.fork ctx (.fork goal r)) = .leaf :=",
            "  eff_right row l r ctx goal r hnp (by",
            "    have h := tree_eq_fork_right l r; rw [tree_eq_f_eq] at h; unfold tree_eq_f at h",
            "    cases hb : beqTree (.fork l r) r <;> simp [hb] at h ⊢) hne2 hr",
            "",
            "private theorem eff_step (row op k ctx goal : Tree) (reqs : List Tree)",
            "    (hsub : row_subset_m row row = .leaf)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = .stem .leaf)",
            "    (hstep : dispatch_row_f row (memBeq reqs) (.fork ctx (.fork goal (.fork op k))) = .leaf)",
            "    (hch : ∀ r ∈ reqs, eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r = .leaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (.fork (.fork .leaf op) k) (.fork ctx (.fork goal (.fork (.fork .leaf op) k))) = .leaf := by",
            "  rw [eff_engine_m]",
            "  have hf : pair_fst_m (.fork ctx (.fork goal (.fork (.fork .leaf op) k))) = ctx := rfl",
            "  have hg : pair_fst_m (pair_snd_m (.fork ctx (.fork goal (.fork (.fork .leaf op) k)))) = goal := rfl",
            "  have hs : pair_snd_m (pair_snd_m (.fork ctx (.fork goal (.fork (.fork .leaf op) k)))) = .fork (.fork .leaf op) k := rfl",
            "  have ho : pair_snd_m (pair_fst_m (.fork (.fork .leaf op) k)) = op := rfl",
            "  have hi : is_eff_op_m (.fork (.fork .leaf op) k) = .leaf := rfl",
            "  rw [hf, hnp, hs, tree_eq_refl, hi, hg, ho]",
            "  dsimp only [selT]",
            "  refine dispatch_row_mono hsub .leaf _ _ _ (memBeq_goLe hch) _ ?_",
            "  rw [dispatch_row_f_eq _ _ _ _ (fun _ => rfl)]",
            "  exact hstep",
            "",
            "private theorem cert_walk_cert_ok (row deps ty val pf env goal : Tree)",
            "    (hrow : row_subset_m row t_ROW_INTENSIONAL = tTrue)",
            "    (hdeps : cert_walk_m (.stem (.fork row (.fork (.stem .leaf) (.fork .leaf (.fork .leaf (.fork .leaf (.fork .leaf .leaf))))))) deps = .stem env)",
            "    (hgoal : goal_call_m (.stem ty) (.stem val) = goal)",
            "    (hpf : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
            "      (.fork (.fork env .leaf) (.fork goal pf)) = tTrue) :",
            "    cert_walk_m .leaf (.fork row (.fork deps (.fork ty (.fork val pf)))) = tTrue := by",
            "  change selT (row_subset_m row t_ROW_INTENSIONAL)",
            "    (selT (is_stem_m (cert_walk_m (.stem (.fork row (.fork (.stem .leaf) (.fork .leaf (.fork .leaf (.fork .leaf (.fork .leaf .leaf))))))) deps))",
            "      (eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
            "        (.fork (.fork (pair_fst_m (cert_walk_m (.stem (.fork row (.fork (.stem .leaf) (.fork .leaf (.fork .leaf (.fork .leaf (.fork .leaf .leaf))))))) deps)) .leaf)",
            "          (.fork (goal_call_m (.stem ty) (.stem val)) pf)))",
            "      (.stem .leaf)) (.stem .leaf) = tTrue",
            "  rw [hrow, hdeps, hgoal]",
            "  exact hpf",
            "",
            "private theorem cert_walk_dep_cons (row env env' dep rest : Tree)",
            "    (hsub : row_subset_m (pair_fst_m dep) row = tTrue)",
            "    (hdep : cert_walk_m .leaf dep = tTrue)",
            "    (henv : Ty_assume_verified_f env (pair_fst_m (pair_snd_m (pair_snd_m dep)))",
            "      (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m dep)))) = env') :",
            "    cert_walk_m (.stem (.fork row env)) (.fork dep rest) = cert_walk_m (.stem (.fork row env')) rest := by",
            "  rw [cert_walk_m]",
            "  have h1 : is_leaf_m (.stem (.fork row env)) = .stem .leaf := rfl",
            "  have h2 : pair_fst_m (pair_fst_m (.stem (.fork row env))) = row := rfl",
            "  have h3 : pair_snd_m (pair_fst_m (.stem (.fork row env))) = env := rfl",
            "  rw [h1, h2, h3]",
            "  dsimp only [selT]",
            "  rw [hsub, hdep, Ty_assume_verified_f_eq, henv]",
            "  rfl",
            "",
            "private theorem cert_walk_dep_nil (row env : Tree) : cert_walk_m (.stem (.fork row env)) .leaf = .stem env := rfl",
            "",
            "private theorem row_base_self : row_subset_m t_ROW_BASE t_ROW_BASE = .leaf := rfl",
            "",
        ])
    else:
        lines.extend([
            "(*",
            "  AUTO-GENERATED BY `core/export_witness.py` — DO NOT EDIT BY HAND.",
            "  Step-by-step zero-axiom `check_cert_m` witnesses verified via `eff_step_trace` + `reflexivity.`.",
            "*)",
            "From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.",
            "From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store Model Recursors Sound Proofs Transfer WitnessTree.",
            "Import KernelTree KernelLift WitnessTree.",
            "Open Scope list_scope.",
            "",
            "Module WitnessSteps.",
            "",
            "Fixpoint treeSize (t : Tree) : nat :=",
            "  match t with",
            "  | TLeaf => 0",
            "  | TStem x => S (treeSize x)",
            "  | TFork l r => S (treeSize l + treeSize r)",
            "  end.",
            "",
            "Lemma nat_add_lt_r (a b : nat) : b < S (a + b).",
            "Proof. induction a as [|a ih]; simpl; [apply le_n | apply le_S; exact ih]. Qed.",
            "",
            "Lemma nat_add_lt_l (a b : nat) : a < S (a + b).",
            "Proof. induction a as [|a ih]; simpl; [apply le_n_S, Peano.le_0_n | apply le_n_S; exact ih]. Qed.",
            "",
            "Lemma nat_lt_irrefl (n : nat) : ~(n < n).",
            "Proof. induction n as [|n ih]; intro h; [inversion h | apply ih; exact (Peano.le_S_n _ _ h)]. Qed.",
            "",
            "Lemma tree_eq_ne {a b : Tree} (h : a <> b) : tree_eq_m a b = TStem TLeaf.",
            "Proof.",
            "  destruct (tree_eq_bool a b) as [yes|no]; [|exact no].",
            "  exfalso. exact (h (tree_eq_inv a b yes)).",
            "Qed.",
            "",
            "Lemma tree_eq_fork_left (l r : Tree) : tree_eq_m (TFork l r) l = TStem TLeaf.",
            "Proof.",
            "  apply tree_eq_ne. intro h.",
            "  pose proof (f_equal treeSize h) as hs. simpl in hs.",
            "  apply (nat_lt_irrefl (treeSize l)). rewrite <- hs at 2. apply nat_add_lt_l.",
            "Qed.",
            "",
            "Lemma tree_eq_fork_right (l r : Tree) : tree_eq_m (TFork l r) r = TStem TLeaf.",
            "Proof.",
            "  apply tree_eq_ne. intro h.",
            "  pose proof (f_equal treeSize h) as hs. simpl in hs.",
            "  apply (nat_lt_irrefl (treeSize r)). rewrite <- hs at 2. apply nat_add_lt_r.",
            "Qed.",
            "",
            "Lemma eff_pruned (row branch env next goal pf : Tree)",
            "    (hp : pair_fst_m env = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      branch (TFork (TFork env next) (TFork goal pf)) = TLeaf.",
            "Proof. destruct branch; simpl; rewrite hp; reflexivity. Qed.",
            "",
            "Lemma eff_left (row l r ctx goal : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hl : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      l (TFork ctx (TFork goal l)) = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork l r) (TFork ctx (TFork goal l)) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m triT].",
            "  rewrite hnp, tree_eq_fork_left, tree_eq_refl. exact hl.",
            "Qed.",
            "",
            "Lemma eff_right (row l r ctx goal pf : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hne1 : tree_eq_m (TFork l r) pf = TStem TLeaf)",
            "    (hne2 : tree_eq_m pf l = TStem TLeaf)",
            "    (hr : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      r (TFork ctx (TFork goal pf)) = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork l r) (TFork ctx (TFork goal pf)) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m triT].",
            "  rewrite hnp, hne1, hne2. exact hr.",
            "Qed.",
            "",
            "Lemma eff_right_eq (row l r ctx goal : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hne2 : tree_eq_m r l = TStem TLeaf)",
            "    (hr : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      r (TFork ctx (TFork goal r)) = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork l r) (TFork ctx (TFork goal r)) = TLeaf.",
            "Proof. exact (eff_right row l r ctx goal r hnp (tree_eq_fork_right l r) hne2 hr). Qed.",
            "",
            "Lemma eff_step_0 (row op k ctx goal : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hstep : forall g0 g, dispatch_row_m row g0 g (TFork ctx (TFork goal (TFork op k))) = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork (TFork TLeaf op) k) (TFork ctx (TFork goal (TFork (TFork TLeaf op) k))) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m is_eff_op_m is_fork_m is_leaf_m triT].",
            "  rewrite hnp, tree_eq_refl. simpl selT. exact (hstep _ _).",
            "Qed.",
            "",
            "Lemma eff_step_1 (row op k ctx goal r1 : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hstep : forall g0 g, dispatch_row_m row g0 g (TFork ctx (TFork goal (TFork op k))) = g r1)",
            "    (h1 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r1 = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork (TFork TLeaf op) k) (TFork ctx (TFork goal (TFork (TFork TLeaf op) k))) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m is_eff_op_m is_fork_m is_leaf_m triT].",
            "  rewrite hnp, tree_eq_refl. simpl selT. rewrite hstep. exact h1.",
            "Qed.",
            "",
            "Lemma eff_step_1_and (row op k ctx goal r1 : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hstep : forall g0 g, dispatch_row_m row g0 g (TFork ctx (TFork goal (TFork op k))) = selT (g r1) TLeaf (TStem TLeaf))",
            "    (h1 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r1 = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork (TFork TLeaf op) k) (TFork ctx (TFork goal (TFork (TFork TLeaf op) k))) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m is_eff_op_m is_fork_m is_leaf_m triT].",
            "  rewrite hnp, tree_eq_refl. simpl selT. rewrite hstep, h1. reflexivity.",
            "Qed.",
            "",
            "Lemma eff_step_2 (row op k ctx goal r1 r2 : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hstep : forall g0 g, dispatch_row_m row g0 g (TFork ctx (TFork goal (TFork op k))) = selT (g r1) (g r2) (TStem TLeaf))",
            "    (h1 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r1 = TLeaf)",
            "    (h2 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r2 = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork (TFork TLeaf op) k) (TFork ctx (TFork goal (TFork (TFork TLeaf op) k))) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m is_eff_op_m is_fork_m is_leaf_m triT].",
            "  rewrite hnp, tree_eq_refl. simpl selT. rewrite hstep, h1. exact h2.",
            "Qed.",
            "",
            "Lemma eff_step_2_and (row op k ctx goal r1 r2 : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hstep : forall g0 g, dispatch_row_m row g0 g (TFork ctx (TFork goal (TFork op k))) = selT (selT (g r1) (g r2) (TStem TLeaf)) TLeaf (TStem TLeaf))",
            "    (h1 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r1 = TLeaf)",
            "    (h2 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r2 = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork (TFork TLeaf op) k) (TFork ctx (TFork goal (TFork (TFork TLeaf op) k))) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m is_eff_op_m is_fork_m is_leaf_m triT].",
            "  rewrite hnp, tree_eq_refl. simpl selT. rewrite hstep, h1, h2. reflexivity.",
            "Qed.",
            "",
            "Lemma eff_step_3 (row op k ctx goal r1 r2 r3 : Tree)",
            "    (hnp : pair_fst_m (pair_fst_m ctx) = TStem TLeaf)",
            "    (hstep : forall g0 g, dispatch_row_m row g0 g (TFork ctx (TFork goal (TFork op k))) = selT (g r1) (selT (g r2) (g r3) (TStem TLeaf)) (TStem TLeaf))",
            "    (h1 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r1 = TLeaf)",
            "    (h2 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r2 = TLeaf)",
            "    (h3 : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) k r3 = TLeaf) :",
            "    eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row)",
            "      (TFork (TFork TLeaf op) k) (TFork ctx (TFork goal (TFork (TFork TLeaf op) k))) = TLeaf.",
            "Proof.",
            "  cbn [eff_engine_m pair_fst_m pair_snd_m is_eff_op_m is_fork_m is_leaf_m triT].",
            "  rewrite hnp, tree_eq_refl. simpl selT. rewrite hstep, h1, h2. exact h3.",
            "Qed.",
            "",
            "Lemma cert_walk_cert_ok (row deps ty val pf env goal : Tree)",
            "    (hrow : row_subset_m row t_ROW_INTENSIONAL = tTrue)",
            "    (hdeps : cert_walk_m (TStem (TFork row (TFork (TStem TLeaf) (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))))))) deps = TStem env)",
            "    (hgoal : goal_call_m (TStem ty) (TStem val) = goal)",
            "    (hpf : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
            "      (TFork (TFork env TLeaf) (TFork goal pf)) = tTrue) :",
            "    cert_walk_m TLeaf (TFork row (TFork deps (TFork ty (TFork val pf)))) = tTrue.",
            "Proof. simpl cert_walk_m. rewrite hrow, hdeps, hgoal. exact hpf. Qed.",
            "",
            "Lemma cert_walk_dep_cons (row env env' dep rest : Tree)",
            "    (hsub : row_subset_m (pair_fst_m dep) row = tTrue)",
            "    (hdep : cert_walk_m TLeaf dep = tTrue)",
            "    (henv : Ty_assume_verified_m env (pair_fst_m (pair_snd_m (pair_snd_m dep)))",
            "      (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m dep)))) = env') :",
            "    cert_walk_m (TStem (TFork row env)) (TFork dep rest) = cert_walk_m (TStem (TFork row env')) rest.",
            "Proof. simpl cert_walk_m. rewrite hsub, hdep, henv. reflexivity. Qed.",
            "",
            "Lemma cert_walk_dep_nil (row env : Tree) : cert_walk_m (TStem (TFork row env)) TLeaf = TStem env.",
            "Proof. reflexivity. Qed.",
            "",
            "Lemma row_base_self : row_subset_m t_ROW_BASE t_ROW_BASE = TLeaf. Proof. reflexivity. Qed.",
            "",
        ])

    # Emit DAG-shared trace definitions.
    for sym, node in items:
        rhs = expr(node)
        lines.append(f"private def {sym} : Tree := {rhs}" if lean else f"Definition {sym} : Tree := {rhs}.")
        emitted[node.key] = sym
    lines.append("")

    # Emit bottom-up step lemmas for each cert!
    step_id = [0]

    def emit_trace(row_ref, branch, tr):
        kind = tr[0]
        req = tr[1]
        ctx, rest = req.children
        goal, pf = rest.children
        sid = step_id[0]
        step_id[0] += 1
        lname = f"step_{sid}"
        b_ref = ref(branch)
        req_ref = ref(req)
        ctx_ref = ref(ctx)
        goal_ref = ref(goal)
        pf_ref = ref(pf)

        if kind == "pruned":
            env, next_n = ctx.children
            stmt = (f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = "
                    + (".leaf" if lean else "TLeaf"))
            if lean:
                lines.append(f"private theorem {lname} : {stmt} := eff_pruned {row_ref} {b_ref} {ref(env)} {ref(next_n)} {goal_ref} {pf_ref} rfl")
            else:
                lines.append(f"Lemma {lname} : {stmt}. Proof. exact (eff_pruned {row_ref} {b_ref} {ref(env)} {ref(next_n)} {goal_ref} {pf_ref} eq_refl). Qed.")
            return lname

        if kind == "left":
            l, r = branch.children
            sub_name = emit_trace(row_ref, l, tr[2])
            stmt = (f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = "
                    + (".leaf" if lean else "TLeaf"))
            if lean:
                lines.append(f"private theorem {lname} : {stmt} := eff_left {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} rfl {sub_name}")
            else:
                lines.append(f"Lemma {lname} : {stmt}. Proof. exact (eff_left {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} eq_refl {sub_name}). Qed.")
            return lname

        if kind == "right":
            l, r = branch.children
            sub_name = emit_trace(row_ref, r, tr[2])
            stmt = (f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = "
                    + (".leaf" if lean else "TLeaf"))
            if pf.key == r.key:
                if lean:
                    lines.append(f"private theorem {lname} : {stmt} := eff_right_eq {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} rfl rfl {sub_name}")
                else:
                    lines.append(f"Lemma {lname} : {stmt}. Proof. exact (eff_right_eq {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} eq_refl eq_refl {sub_name}). Qed.")
            else:
                if lean:
                    lines.append(f"private theorem {lname} : {stmt} := eff_right {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} {pf_ref} rfl rfl rfl {sub_name}")
                else:
                    lines.append(f"Lemma {lname} : {stmt}. Proof. exact (eff_right {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} {pf_ref} eq_refl eq_refl eq_refl {sub_name}). Qed.")
            return lname

        # kind == "step" (Lean only — Rocq proves cert_hop1_ok/cert_hop2_ok directly via FastLift vm_compute!)
        op = pf.children[0].children[1]
        k = pf.children[1]
        child_reqs = tr[2]
        child_names = [emit_trace(row_ref, k, sub) for sub in tr[3]]
        op_ref = ref(op)
        k_ref = ref(k)
        nch = len(child_reqs)
        assert nch in (0, 1, 2, 3), f"unsupported child count {nch}"
        stmt = (f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = .leaf")
        reqs_list = "[" + ", ".join(ref(cr) for cr in child_reqs) + "]"
        all_pf = "all0" if nch == 0 else f"(all{nch} " + " ".join(child_names) + ")"
        lines.append(f"private theorem {lname} : {stmt} :=")
        lines.append(f"  eff_step {row_ref} {op_ref} {k_ref} {ctx_ref} {goal_ref} {reqs_list} row_base_self rfl rfl {all_pf}")
        return lname

    cert_order = [
        ("cert_hop1", [], "cert_hop1_ok"),
        ("c2_aux", [], "c2_aux_ok"),
        ("cert_hop2", ["c2_aux"], "cert_hop2_ok"),
    ]
    for cname, dep_names, thm_name in cert_order:
        cert = defs[cname]
        row, deps, ty, val, pf = unpair_tuple(cert, 5)
        env, tr = traces[cname]
        root_step = emit_trace("KernelTree.t_ROW_BASE", pf, tr)
        goal = tr[1].children[1].children[0]
        if lean:
            if not dep_names:
                dep_pf = "cert_walk_dep_nil _ _"
            else:
                dep_pf = f"by rw [cert_walk_dep_cons _ _ {ref(env)} WitnessTree.t_{dep_names[0]} _ rfl {dep_names[0]}_ok rfl]; exact cert_walk_dep_nil _ _"
            lines.append(f"theorem {thm_name} : check_cert_m WitnessTree.t_{cname} = tTrue :=")
            lines.append(f"  cert_walk_cert_ok KernelTree.t_ROW_BASE {ref(deps)} {ref(ty)} {ref(val)} {ref(pf)} {ref(env)} {ref(goal)} rfl ({dep_pf}) rfl {root_step}")
            lines.append("")
        else:
            lines.append(f"Theorem {thm_name} : check_cert_m WitnessTree.t_{cname} = tTrue.")
            if not dep_names:
                lines.append(f"Proof. exact (cert_walk_cert_ok KernelTree.t_ROW_BASE {ref(deps)} {ref(ty)} {ref(val)} {ref(pf)} {ref(env)} {ref(goal)} eq_refl (cert_walk_dep_nil _ _) eq_refl {root_step}). Qed.")
            else:
                lines.append(f"Proof.")
                lines.append(f"  apply (cert_walk_cert_ok KernelTree.t_ROW_BASE {ref(deps)} {ref(ty)} {ref(val)} {ref(pf)} {ref(env)} {ref(goal)} eq_refl _ eq_refl {root_step}).")
                lines.append(f"  rewrite (cert_walk_dep_cons _ _ {ref(env)} WitnessTree.t_{dep_names[0]} _ eq_refl {dep_names[0]}_ok eq_refl). exact (cert_walk_dep_nil _ _).")
                lines.append("Qed.")
            lines.append("")

    if lean:
        lines.extend(["end WitnessSteps", "end DispCore", ""])
    else:
        lines.extend(["End WitnessSteps.", ""])
    return "\n".join(lines), step_id[0]


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT.parent / "bin/disp")
    p.add_argument("--no-lift", action="store_true")
    args = p.parse_args()
    core_exp = load_core_export(args.compiler)
    defs, traces, nodes = build_witness_defs(args.compiler)
    wexp = WitnessExport(core_exp, defs, nodes)
    (ROOT / "lean/WitnessTree.lean").write_text(wexp.render_tree(True))
    (ROOT / "rocq/WitnessTree.v").write_text(wexp.render_tree(False))
    if not args.no_lift:
        lean_lift, rocq_lift = core_lift.generate(wexp)
        (ROOT / "lean/WitnessLift.lean").write_text(lean_lift)
        (ROOT / "rocq/WitnessLift.v").write_text(rocq_lift)
        lean_steps, nsteps = render_steps(wexp, defs, traces, True)
        (ROOT / "lean/WitnessSteps.lean").write_text(lean_steps)
    else:
        nsteps = 0
    print(
        f"witness exported: hop1={defs['cert_hop1'].key[:16]}... "
        f"hop2={defs['cert_hop2'].key[:16]}... "
        f"({wexp.unique} unique nodes, {wexp.shared} shared bindings, {nsteps} trace steps)"
    )


if __name__ == "__main__":
    main()
