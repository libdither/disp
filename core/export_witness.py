#!/usr/bin/env python
"""Export disp-generated checker-refinement witnesses, lifted models, and step traces for Lean 4 and Rocq 9.

Supports both Layer 1 targets:
  - default (`--target kernel`): 2-hop chain grounded at `core/kernel.disp` (`WitnessTree`/`WitnessLift`/`WitnessSteps`)
  - `--min` (`--target min`):    2-hop chain grounded at `core/min_kernel.disp` (`MinWitnessTree`/`MinWitnessLift`/`MinWitnessSteps`)
"""

import argparse
from dataclasses import dataclass
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))
import export as core_export
import export_min as core_export_min
import lift as core_lift


@dataclass(frozen=True)
class WitnessTarget:
    name: str
    bundle_path: str
    bundle_entry: str
    core_prefix: str
    core_tree_mod: str
    core_desc: str
    module: str
    shared_prefix: str
    step_prefix: str
    hop1_names: tuple[str, ...]
    hop2_names: tuple[str, ...]
    methods: dict[str, tuple[list[str], int | None]]
    trace_names: tuple[str, ...]
    cert_order: tuple[tuple[str, tuple[str, ...], str], ...]
    hop1_cert: str
    hop2_cert: str
    lean_imports: tuple[str, ...]
    lean_open: str
    row_base_ref: str
    row_base_def: str | None
    empty_env_expr: str
    has_dep_cons: bool
    min_share_depth: int


TARGETS: dict[str, WitnessTarget] = {
    "kernel": WitnessTarget(
        name="kernel",
        bundle_path="lib/theories/witness_bundle.disp",
        bundle_entry="witness_bundle",
        core_prefix="Kernel",
        core_tree_mod="KernelTree",
        core_desc="core nodes",
        module="Witness",
        shared_prefix="wn",
        step_prefix="tn",
        hop1_names=("cert_shape", "make_fast", "F_fast", "fam_hop1", "cert_hop1"),
        hop2_names=(
            "cert_rows_go", "cert_rows_ok", "same_claim_check",
            "fold_ops", "expand_pf", "d_batch_go", "D_batch",
            "make_checked", "F_batch", "fam_hop2", "fam_hop2_2", "fam_hop2_1", "c2_aux", "cert_hop2",
        ),
        methods={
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
        },
        trace_names=("cert_hop1", "c2_aux", "cert_hop2"),
        cert_order=(
            ("cert_hop1", (), "cert_hop1_ok"),
            ("c2_aux", (), "c2_aux_ok"),
            ("cert_hop2", ("c2_aux",), "cert_hop2_ok"),
        ),
        hop1_cert="cert_hop1",
        hop2_cert="cert_hop2",
        lean_imports=("FastLift", "Transfer", "WitnessTree"),
        lean_open="KernelTree KernelLift FastLift WitnessTree",
        row_base_ref="KernelTree.t_ROW_BASE",
        row_base_def=None,
        empty_env_expr="(.fork (.stem .leaf) (.fork .leaf (.fork .leaf (.fork .leaf (.fork .leaf .leaf)))))",
        has_dep_cons=True,
        min_share_depth=2,
    ),
    "min": WitnessTarget(
        name="min",
        bundle_path="lib/theories/min_witness_bundle.disp",
        bundle_entry="min_witness_bundle",
        core_prefix="Min",
        core_tree_mod="MinTree",
        core_desc="Layer 1 minimal-kernel nodes",
        module="MinWitness",
        shared_prefix="mwn",
        step_prefix="mst",
        hop1_names=("mcert_shape", "make_mfast", "F_min_fast", "fam_mhop1", "cert_mhop1"),
        hop2_names=(
            "mcert_rows_go", "mcert_rows_ok", "msame_claim_check",
            "mnat_add", "melim_stepgoal_pf", "md_no_stepgoal_go",
            "mshift_val", "msubst_pf", "mm_intro", "mm_arm", "mm_step_hyp", "melim_memo_go", "md_no_memo_go", "D_prod",
            "make_mchecked", "F_prod_min", "fam_mhop2", "fam_mhop2_2", "fam_mhop2_1", "cert_mhop2",
        ),
        methods={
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
        },
        trace_names=("cert_mhop1", "cert_mhop2"),
        cert_order=(
            ("cert_mhop1", (), "cert_mhop1_ok"),
            ("cert_mhop2", (), "cert_mhop2_ok"),
        ),
        hop1_cert="cert_mhop1",
        hop2_cert="cert_mhop2",
        lean_imports=("MinTransfer", "MinFastLift", "MinWitnessTree"),
        lean_open="MinTree MinLift MinFastLift MinCore MinWitnessTree",
        row_base_ref="t_ROW_BASE",
        row_base_def=(
            "private def t_ROW_BASE : Tree :=\n"
            "  .fork (.fork .leaf .leaf) (.fork (.fork (.fork .leaf .leaf) .leaf) .leaf)"
        ),
        empty_env_expr="t_empty_env",
        has_dep_cons=False,
        min_share_depth=1,
    ),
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
    """Parse a trace tree emitted by `lib/theories/{trace_cert,min_trace_cert}.disp`."""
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


def load_core_export(compiler, target: WitnessTarget = TARGETS["kernel"]):
    if target.name == "min":
        return core_export_min.build_min_export(compiler)
    with TemporaryDirectory(prefix="disp-core-exp-") as tmp:
        path = Path(tmp) / "core.trees"
        run = subprocess.run(
            [str(compiler.resolve()), "core-export", "--trees", str(path)],
            cwd=ROOT.parent, check=True, text=True, stdout=subprocess.PIPE, timeout=240,
        )
        return core_export.Export(run.stdout, path.read_bytes(), False, None)


def build_witness_defs(compiler, target: WitnessTarget):
    with TemporaryDirectory(prefix=f"disp-wit-{target.name}-") as tmp:
        dag_path = Path(tmp) / f"{target.name}_witness.dag"
        subprocess.run(
            [
                str(compiler.resolve()), "build", "--raw", "--target=dag",
                f"--entry={target.bundle_entry}", "-o", str(dag_path),
                target.bundle_path,
            ],
            cwd=ROOT.parent, check=True, timeout=180,
        )
        nodes = core_export.unpack(dag_path.read_bytes())
    root = nodes[-1]
    hop1_raw, hop2_raw, traces_raw = unpair_tuple(root, 3)
    hop1_nodes = unpair_tuple(hop1_raw, len(target.hop1_names))
    hop2_nodes = unpair_tuple(hop2_raw, len(target.hop2_names))
    defs = {}
    for name, node in zip(target.hop1_names, hop1_nodes):
        defs[name] = node
    for name, node in zip(target.hop2_names, hop2_nodes):
        defs[name] = node
    raw_traces = unpair_tuple(traces_raw, len(target.trace_names))
    traces = {
        cname: (raw.children[0], parse_trace(raw.children[1]))
        for cname, raw in zip(target.trace_names, raw_traces)
    }
    return defs, traces, nodes


class WitnessExport:
    """Adapter exposing a witness bundle to `core/lift.py`, reusing the Layer 1 core trees."""

    def __init__(self, target: WitnessTarget, core_exp, defs, nodes):
        self.target = target
        self.ext = True
        self.core_prefix = target.core_prefix
        self.module = target.module
        self.label = target.bundle_path
        self.core = core_exp.core
        self.defs = defs
        self.nodes = core_exp.nodes + nodes[1:]
        self.source = core_exp.source
        self.methods = dict(core_exp.methods)
        self.methods.update(target.methods)
        self.reuse_by_key = {}
        self.reuse = {}
        for name, node in core_exp.core.items():
            ref = f"{target.core_tree_mod}.t_" + name.replace(".", "_")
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
                names[k] = f"{self.target.shared_prefix}{shared}"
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

        tree_mod = f"{self.target.module}Tree"
        emitted_keys = dict(self.reuse_by_key)
        for sym, node, alias in items:
            if not alias:
                emitted_keys[node.key] = f"{tree_mod}.{sym}"
        return items, len(refs), shared, emitted_keys

    def render_tree(self, lean: bool) -> str:
        t = self.target
        tree_mod = f"{t.module}Tree"
        lines = [
            "/-" if lean else "(*",
            f"  AUTO-GENERATED BY `core/export_witness.py{' --min' if t.name == 'min' else ''}` — DO NOT EDIT BY HAND.",
            f"  Source: {self.label} (reuses `{t.core_tree_mod}` for {t.core_desc})",
            f"  Hop 1 cert SHA-256: {self.defs[t.hop1_cert].key}",
            f"  Hop 2 cert SHA-256: {self.defs[t.hop2_cert].key}",
            f"  Witness DAG nodes: {self.unique} unique ({self.shared} shared bindings, {len(self.defs)} exported defs)",
        ]
        if lean:
            lines.extend(["-/", "import Tree", f"import {t.core_tree_mod}", "", "namespace DispCore", f"namespace {tree_mod}", ""])
        else:
            lines.extend(["*)", f"From DispCore Require Import Tree {t.core_tree_mod}.", "", f"Module {tree_mod}.", ""])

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

        lines.extend(["", f"end {tree_mod}", "end DispCore", ""] if lean else ["", f"End {tree_mod}.", ""])
        return "\n".join(lines)


def render_steps_lean(wexp: WitnessExport, defs, traces):
    """Emit DAG-shared normalized step trees + O(ops) step-verified `check_cert_m` proofs for Lean 4."""
    t = wexp.target
    tree_mod = f"{t.module}Tree"
    steps_mod = f"{t.module}Steps"
    roots = []
    for cert_name, (env, tr) in traces.items():
        cert = defs[cert_name]
        row, _deps, ty, val, pf = unpair_tuple(cert, 5)
        roots.extend([env, row, ty, val, pf])
        collect_trace_trees(tr, roots)

        def add_parts(br, node_tr):
            req = node_tr[1]
            ctx, rest = req.children
            goal, pf_t = rest.children
            roots.extend([br, ctx, goal, pf_t])
            if node_tr[0] == "pruned":
                roots.extend(ctx.children)
            elif node_tr[0] == "step":
                op = pf_t.children[0].children[1]
                k = pf_t.children[1]
                roots.extend([op, k])
                for s in node_tr[3]:
                    add_parts(k, s)
            elif node_tr[0] == "left":
                l, r = br.children
                roots.extend([l, r])
                add_parts(l, node_tr[2])
            elif node_tr[0] == "right":
                l, r = br.children
                roots.extend([l, r])
                add_parts(r, node_tr[2])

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
        if (refs[k] >= 2 and node.depth >= t.min_share_depth) or (node.depth >= 16 and node.depth % 10 == 0):
            names[k] = f"{t.step_prefix}{idx}"
            idx += 1
    for n in roots:
        k = n.key
        if k not in reuse and k not in names:
            names[k] = f"{t.step_prefix}{idx}"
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
        f"  AUTO-GENERATED BY `core/export_witness.py{' --min' if t.name == 'min' else ''}` — DO NOT EDIT BY HAND.",
        "  Step-by-step zero-axiom `check_cert_m` witnesses verified via `dispatch_row_f` + `dispatch_row_mono`.",
        "-/",
        *[f"import {m}" for m in t.lean_imports],
        "",
        "set_option maxRecDepth 1000000",
        "set_option maxHeartbeats 0",
        "",
        "namespace DispCore",
        f"namespace {steps_mod}",
        f"open {t.lean_open}",
        "",
    ]
    if t.row_base_def:
        lines.extend([t.row_base_def, ""])

    lines.extend([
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
        f"    (hdeps : cert_walk_m (.stem (.fork row {t.empty_env_expr})) deps = .stem env)",
        "    (hgoal : goal_call_m (.stem ty) (.stem val) = goal)",
        "    (hpf : eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
        "      (.fork (.fork env .leaf) (.fork goal pf)) = tTrue) :",
        "    cert_walk_m .leaf (.fork row (.fork deps (.fork ty (.fork val pf)))) = tTrue := by",
        "  change selT (row_subset_m row t_ROW_INTENSIONAL)",
        f"    (selT (is_stem_m (cert_walk_m (.stem (.fork row {t.empty_env_expr})) deps))",
        "      (eff_engine_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) pf",
        f"        (.fork (.fork (pair_fst_m (cert_walk_m (.stem (.fork row {t.empty_env_expr})) deps)) .leaf)",
        "          (.fork (goal_call_m (.stem ty) (.stem val)) pf)))",
        "      (.stem .leaf)) (.stem .leaf) = tTrue",
        "  rw [hrow, hdeps, hgoal]",
        "  exact hpf",
        "",
    ])
    if t.has_dep_cons:
        lines.extend([
            "private theorem cert_walk_dep_cons (row env env' dep rest : Tree)",
            "    (hsub : row_subset_m (pair_fst_m dep) row = tTrue)",
            "    (hdep : cert_walk_m .leaf dep = tTrue)",
            "    (henv : Ty_assume_verified_f env (pair_fst_m (pair_snd_m (pair_snd_m dep)))",
            "      (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m dep)))) = env') :",
            "    cert_walk_m (.stem (.fork row env)) (.fork dep rest) = cert_walk_m (.stem (.fork row env')) rest := by",
            "  have hle : core_theory_m (.fork .leaf .leaf) (.fork (pair_fst_m dep) row) = tTrue := hsub",
            "  have hwalk : cert_walk_th_m t_core_theory core_theory_c1 core_theory_m .leaf dep = tTrue := hdep",
            "  have hnext : core_theory_m (.fork .leaf (.fork .leaf (.fork .leaf .leaf))) (.fork env dep) = env' :=",
            "    (Ty_assume_verified_f_eq _ _ _).trans henv",
            "  rw [cert_walk_m, cert_walk_th_m]",
            "  have h1 : is_leaf_m (.stem (.fork row env)) = .stem .leaf := rfl",
            "  have h2 : pair_fst_m (pair_fst_m (.stem (.fork row env))) = row := rfl",
            "  have h3 : pair_snd_m (pair_fst_m (.stem (.fork row env))) = env := rfl",
            "  rw [h1, h2, h3]",
            "  dsimp only [selT]",
            "  rw [hle, hwalk, hnext]",
            "  rfl",
            "",
        ])
    lines.extend([
        "private theorem cert_walk_dep_nil (row env : Tree) : cert_walk_m (.stem (.fork row env)) .leaf = .stem env := rfl",
        "private theorem row_base_self : row_subset_m t_ROW_BASE t_ROW_BASE = .leaf := rfl",
        "",
    ])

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

    for cname, dep_names, thm_name in t.cert_order:
        cert = defs[cname]
        _row, _deps, ty, val, pf = unpair_tuple(cert, 5)
        env, tr = traces[cname]
        root_step = emit_trace(t.row_base_ref, pf, tr)
        goal = tr[1].children[1].children[0]
        if not dep_names:
            deps_ref = "Tree.leaf"
            dep_pf = "cert_walk_dep_nil _ _"
        else:
            if len(dep_names) != 1:
                raise ValueError(f"{cname}: Lean witness step emitter supports <= 1 direct dep, got {dep_names}")
            deps_ref = f"(.fork {tree_mod}.t_{dep_names[0]} .leaf)"
            dep_pf = (
                f"by rw [cert_walk_dep_cons _ _ {ref(env)} {tree_mod}.t_{dep_names[0]} _ "
                f"rfl {dep_names[0]}_ok rfl]; exact cert_walk_dep_nil _ _"
            )
        lines.append(f"theorem {thm_name} : check_cert_m {tree_mod}.t_{cname} = tTrue :=")
        lines.append(
            f"  cert_walk_cert_ok {t.row_base_ref} {deps_ref} {ref(ty)} {ref(val)} {ref(pf)} {ref(env)} {ref(goal)} "
            f"rfl ({dep_pf}) rfl {root_step}"
        )
        lines.append("")

    lines.extend([f"end {steps_mod}", "end DispCore", ""])
    return "\n".join(lines), step_id[0]


def export_target(compiler: Path, target_name: str, no_lift: bool = False):
    t = TARGETS[target_name]
    core_exp = load_core_export(compiler, t)
    defs, traces, nodes = build_witness_defs(compiler, t)
    wexp = WitnessExport(t, core_exp, defs, nodes)
    (ROOT / f"lean/{t.module}Tree.lean").write_text(wexp.render_tree(True))
    (ROOT / f"rocq/{t.module}Tree.v").write_text(wexp.render_tree(False))
    if not no_lift:
        lean_lift, rocq_lift = core_lift.generate(wexp)
        (ROOT / f"lean/{t.module}Lift.lean").write_text(lean_lift)
        (ROOT / f"rocq/{t.module}Lift.v").write_text(rocq_lift)
        lean_steps, nsteps = render_steps_lean(wexp, defs, traces)
        (ROOT / f"lean/{t.module}Steps.lean").write_text(lean_steps)
    else:
        nsteps = 0
    print(
        f"{t.name}_witness exported: hop1={defs[t.hop1_cert].key[:16]}... "
        f"hop2={defs[t.hop2_cert].key[:16]}... "
        f"({wexp.unique} unique nodes, {wexp.shared} shared bindings, {nsteps} trace steps)"
    )


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT.parent / "bin/disp")
    grp = p.add_mutually_exclusive_group()
    grp.add_argument("--target", choices=tuple(TARGETS), default="kernel")
    grp.add_argument("--min", dest="target", action="store_const", const="min", help="alias for --target min")
    p.add_argument("--no-lift", action="store_true")
    args = p.parse_args()
    export_target(args.compiler, args.target, no_lift=args.no_lift)


if __name__ == "__main__":
    main()
