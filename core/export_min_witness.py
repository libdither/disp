#!/usr/bin/env python
"""Export minimal-kernel (`core/min_kernel.disp`) 2-hop refinement witnesses for Lean 4 & Rocq 9.

Grounded directly at Layer 1 `MinTree.t_check_cert` with ZERO dependency on `core/kernel.disp`:
  Hop 1: `MinTree.t_check_cert <-[id]     F_min_fast`
  Hop 2: `F_min_fast           <-[D_prod] F_prod_min` (eliminating BOTH StepGoal & MemoEval)
"""

import argparse
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))
import export as core_export
import export_min as core_export_min
import lift as core_lift
from export_witness import unpair_tuple, parse_trace, collect_trace_trees

HOP1_NAMES = ["mcert_shape", "make_mfast", "F_min_fast", "fam_mhop1", "cert_mhop1"]
HOP2_NAMES = [
    "mcert_rows_go", "mcert_rows_ok", "msame_claim_check",
    "mnat_add", "melim_stepgoal_pf", "md_no_stepgoal_go",
    "mshift_val", "msubst_pf", "mm_intro", "mm_arm", "mm_step_hyp", "melim_memo_go", "md_no_memo_go", "D_prod",
    "make_mchecked", "F_prod_min", "fam_mhop2", "fam_mhop2_2", "fam_mhop2_1", "cert_mhop2",
]

MIN_WITNESS_METHODS = {
    "mcert_shape": (["c"], None),
    "make_mfast": (["M"], None),
    "F_min_fast": (["c"], None),
    "fam_mhop1": (["M"], None),
    "mcert_rows_go": (["node", "is_node", "allowed"], 0),
    "mcert_rows_ok": (["allowed", "node"], None),
    "msame_claim_check": (["c", "d"], None),
    "mnat_add": (["a", "b"], 0),
    "melim_stepgoal_pf": (["pf", "acc"], 0),
    "md_no_stepgoal_go": (["node", "is_node"], 0),
    "mshift_val": (["v", "r", "y"], 0),
    "msubst_pf": (["pf", "r", "y"], 0),
    "mm_intro": (["tag", "ctx", "goal", "arg"], None),
    "mm_arm": (["env", "steps", "w", "q", "st", "val", "nx"], None),
    "mm_step_hyp": (["ctx", "u", "P", "steps"], None),
    "melim_memo_go": (["fuel", "mode", "ctx", "goal", "pf"], 0),
    "md_no_memo_go": (["node", "is_node", "env"], 0),
    "D_prod": (["node"], None),
    "make_mchecked": (["D", "sc", "M"], None),
    "F_prod_min": (["c"], None),
    "fam_mhop2": (["D", "sc", "M"], None),
    "fam_mhop2_2": (["D", "sc"], None),
    "fam_mhop2_1": (["D"], None),
}


def build_min_witness_defs(compiler):
    with TemporaryDirectory(prefix="disp-mwit-") as tmp:
        dag_path = Path(tmp) / "min_witness.dag"
        subprocess.run(
            [
                str(compiler.resolve()), "build", "--raw", "--target=dag",
                "--entry=min_witness_bundle", "-o", str(dag_path),
                "lib/theories/min_witness_bundle.disp",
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
    t1_raw, t2_raw = unpair_tuple(traces_raw, 2)
    traces = {
        "cert_mhop1": (t1_raw.children[0], parse_trace(t1_raw.children[1])),
        "cert_mhop2": (t2_raw.children[0], parse_trace(t2_raw.children[1])),
    }
    return defs, traces, nodes


class MinWitnessExport:
    """Adapter exposing `min_witness_bundle.disp` to `core/lift.py`, reusing `MinTree`/`MinLift`."""

    def __init__(self, min_exp, defs, nodes):
        self.ext = True
        self.core_prefix = "Min"
        self.module = "MinWitness"
        self.label = "lib/theories/min_witness_bundle.disp"
        self.core = min_exp.core
        self.defs = defs
        self.nodes = min_exp.nodes + nodes[1:]
        self.source = min_exp.source
        self.methods = dict(min_exp.methods)
        self.methods.update(MIN_WITNESS_METHODS)
        self.reuse_by_key = {}
        self.reuse = {}
        for name, node in min_exp.core.items():
            ref = "MinTree.t_" + name.replace(".", "_")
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
                names[k] = f"mwn{shared}"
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
                emitted_keys[node.key] = "MinWitnessTree." + sym
        return items, len(refs), shared, emitted_keys

    def render_tree(self, lean):
        lines = [
            "/-" if lean else "(*",
            "  AUTO-GENERATED BY `core/export_min_witness.py` — DO NOT EDIT BY HAND.",
            f"  Source: {self.label} (reuses `MinTree` for Layer 1 minimal-kernel nodes)",
            f"  Hop 1 cert SHA-256: {self.defs['cert_mhop1'].key}",
            f"  Hop 2 cert SHA-256: {self.defs['cert_mhop2'].key}",
            f"  Witness DAG nodes: {self.unique} unique ({self.shared} shared bindings, {len(self.defs)} exported defs)",
        ]
        if lean:
            lines.extend(["-/", "import Tree", "import MinTree", "", "namespace DispCore", "namespace MinWitnessTree", ""])
        else:
            lines.extend(["*)", "From DispCore Require Import Tree MinTree.", "", "Module MinWitnessTree.", ""])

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

        lines.extend(["", "end MinWitnessTree", "end DispCore", ""] if lean else ["", "End MinWitnessTree.", ""])
        return "\n".join(lines)


def render_min_steps_lean(wexp, defs, traces):
    """Emit DAG-shared normalized step trees + O(ops) step-verified `check_cert_m` proofs for Lean 4."""
    roots = []
    for cert_name, (env, tr) in traces.items():
        cert = defs[cert_name]
        row, deps, ty, val, pf = unpair_tuple(cert, 5)
        roots.extend([env, row, deps, ty, val, pf])
        collect_trace_trees(tr, roots)

        def add_parts(br, t):
            req = t[1]
            ctx, rest = req.children
            goal, pf_t = rest.children
            roots.extend([br, ctx, goal, pf_t])
            if t[0] == "pruned":
                roots.extend(ctx.children)
            elif t[0] == "step":
                op = pf_t.children[0].children[1]
                k = pf_t.children[1]
                roots.extend([op, k])
                for s in t[3]:
                    add_parts(k, s)
            elif t[0] == "left":
                l, r = br.children
                roots.extend([l, r])
                add_parts(l, t[2])
            elif t[0] == "right":
                l, r = br.children
                roots.extend([l, r])
                add_parts(r, t[2])

        add_parts(pf, tr)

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
        if (refs[k] >= 2 and node.depth >= 1) or (node.depth >= 16 and node.depth % 10 == 0):
            names[k] = f"mst{idx}"
            idx += 1
    for n in roots:
        k = n.key
        if k not in reuse and k not in names:
            names[k] = f"mst{idx}"
            idx += 1

    scheduled = set()
    items = []

    def emit_deps(node):
        k = node.key
        if k in scheduled or k in reuse:
            return
        for c in node.children:
            emit_deps(c)
        if k in names:
            scheduled.add(k)
            items.append((names[k], node))

    for n in roots:
        emit_deps(n)

    emitted = dict(reuse)
    ctors = ["Tree.leaf", "Tree.stem", "Tree.fork"]

    def expr(tree):
        k = tree.key
        if k in emitted:
            return emitted[k]
        args = [expr(c) for c in tree.children]
        return "(" + " ".join([ctors[len(args)], *args]) + ")" if args else ctors[0]

    def ref(tree):
        return emitted.get(tree.key) or expr(tree)

    lines = [
        "/-",
        "  AUTO-GENERATED BY `core/export_min_witness.py` — DO NOT EDIT BY HAND.",
        "  Step-by-step zero-axiom `MinLift.check_cert_m` witnesses verified via `MinFastLift`.",
        "-/",
        "import MinTransfer",
        "import MinFastLift",
        "import MinWitnessTree",
        "",
        "set_option maxRecDepth 1000000",
        "set_option maxHeartbeats 0",
        "",
        "namespace DispCore",
        "namespace MinWitnessSteps",
        "open MinTree MinLift MinFastLift MinCore MinWitnessTree",
        "",
        "private def t_ROW_BASE : Tree :=",
        "  .fork (.fork .leaf .leaf) (.fork (.fork (.fork .leaf .leaf) .leaf) .leaf)",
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
        "    (hdeps : cert_walk_m (.stem (.fork row t_empty_env)) deps = .stem env)",
        "    (hgoal : goal_call_m (.stem ty) (.stem val) = goal)",
        "    (hpf : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
        "      (.fork (.fork env .leaf) (.fork goal pf)) = tTrue) :",
        "    cert_walk_m .leaf (.fork row (.fork deps (.fork ty (.fork val pf)))) = tTrue := by",
        "  change selT (row_subset_m row t_ROW_INTENSIONAL)",
        "    (selT (is_stem_m (cert_walk_m (.stem (.fork row t_empty_env)) deps))",
        "      (eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
        "        (.fork (.fork (pair_fst_m (cert_walk_m (.stem (.fork row t_empty_env)) deps)) .leaf)",
        "          (.fork (goal_call_m (.stem ty) (.stem val)) pf)))",
        "      (.stem .leaf)) (.stem .leaf) = tTrue",
        "  rw [hrow, hdeps, hgoal]",
        "  exact hpf",
        "",
        "private theorem cert_walk_dep_nil (row env : Tree) : cert_walk_m (.stem (.fork row env)) .leaf = .stem env := rfl",
        "private theorem row_base_self : row_subset_m t_ROW_BASE t_ROW_BASE = .leaf := rfl",
        "",
    ]

    for sym, node in items:
        rhs = expr(node)
        lines.append(f"private def {sym} : Tree := {rhs}")
        emitted[node.key] = sym
    lines.append("")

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
            stmt = f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = .leaf"
            lines.append(f"private theorem {lname} : {stmt} := eff_pruned {row_ref} {b_ref} {ref(env)} {ref(next_n)} {goal_ref} {pf_ref} rfl")
            return lname

        if kind == "left":
            l, r = branch.children
            sub_name = emit_trace(row_ref, l, tr[2])
            stmt = f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = .leaf"
            lines.append(f"private theorem {lname} : {stmt} := eff_left {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} rfl {sub_name}")
            return lname

        if kind == "right":
            l, r = branch.children
            sub_name = emit_trace(row_ref, r, tr[2])
            stmt = f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = .leaf"
            if pf.key == r.key:
                lines.append(f"private theorem {lname} : {stmt} := eff_right_eq {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} rfl rfl {sub_name}")
            else:
                lines.append(f"private theorem {lname} : {stmt} := eff_right {row_ref} {ref(l)} {ref(r)} {ctx_ref} {goal_ref} {pf_ref} rfl rfl rfl {sub_name}")
            return lname

        op = pf.children[0].children[1]
        k = pf.children[1]
        child_reqs = tr[2]
        child_names = [emit_trace(row_ref, k, sub) for sub in tr[3]]
        nch = len(child_reqs)
        assert nch in (0, 1, 2, 3), f"unsupported child count {nch}"
        stmt = f"eff_engine_m (dispatch_row_c1 {row_ref}) (dispatch_row_c2 {row_ref}) (dispatch_row_m {row_ref}) {b_ref} {req_ref} = .leaf"
        reqs_list = "[" + ", ".join(ref(cr) for cr in child_reqs) + "]"
        all_pf = "all0" if nch == 0 else f"(all{nch} " + " ".join(child_names) + ")"
        lines.append(f"private theorem {lname} : {stmt} :=")
        lines.append(f"  eff_step {row_ref} {ref(op)} {ref(k)} {ctx_ref} {goal_ref} {reqs_list} row_base_self rfl rfl {all_pf}")
        return lname

    for cname, thm_name in [("cert_mhop1", "cert_mhop1_ok"), ("cert_mhop2", "cert_mhop2_ok")]:
        cert = defs[cname]
        row, deps, ty, val, pf = unpair_tuple(cert, 5)
        env, tr = traces[cname]
        root_step = emit_trace("t_ROW_BASE", pf, tr)
        goal = tr[1].children[1].children[0]
        lines.append(f"theorem {thm_name} : check_cert_m MinWitnessTree.t_{cname} = tTrue :=")
        lines.append(
            f"  cert_walk_cert_ok t_ROW_BASE {ref(deps)} {ref(ty)} {ref(val)} {ref(pf)} {ref(env)} {ref(goal)} "
            f"rfl (cert_walk_dep_nil _ _) rfl {root_step}"
        )
        lines.append("")

    lines.extend(["end MinWitnessSteps", "end DispCore", ""])
    return "\n".join(lines), step_id[0]


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT.parent / "bin/disp")
    p.add_argument("--no-lift", action="store_true")
    args = p.parse_args()
    min_exp = core_export_min.build_min_export(args.compiler)
    defs, traces, nodes = build_min_witness_defs(args.compiler)
    wexp = MinWitnessExport(min_exp, defs, nodes)
    (ROOT / "lean/MinWitnessTree.lean").write_text(wexp.render_tree(True))
    (ROOT / "rocq/MinWitnessTree.v").write_text(wexp.render_tree(False))
    if not args.no_lift:
        lean_lift, rocq_lift = core_lift.generate(wexp)
        (ROOT / "lean/MinWitnessLift.lean").write_text(lean_lift)
        (ROOT / "rocq/MinWitnessLift.v").write_text(rocq_lift)
        lean_steps, nsteps = render_min_steps_lean(wexp, defs, traces)
        (ROOT / "lean/MinWitnessSteps.lean").write_text(lean_steps)
    else:
        nsteps = 0
    print(
        f"min_witness exported: mhop1={defs['cert_mhop1'].key[:16]}... "
        f"mhop2={defs['cert_mhop2'].key[:16]}... "
        f"({wexp.unique} unique nodes, {wexp.shared} shared bindings, {nsteps} trace steps)"
    )


if __name__ == "__main__":
    main()
