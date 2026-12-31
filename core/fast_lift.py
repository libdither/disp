"""Generate strict/CSE/Tree.rec-optimized mirrors of `KernelLift` (`FastLift.{lean,v}`)
with zero-axiom structural equivalence proofs `check_cert_m c = check_cert_f c`.

Why this exists:
  `KernelLift` keeps `selT`/`triT` and inlines `let` bindings so `Sound`/`Model`/`Replay`
  rewrite cleanly, which causes call-by-name exponential blowup (and Lean `Tree.brecOn`
  overhead) on concrete proof replay. `FastLift` transforms the exact same `core/lift.py`
  AST into native `match` + CSE (`let` in Rocq `vm_compute`; `force` + `Tree.rec` in Lean 4)
  and emits direct zero-axiom congruence proofs relating every `*_m` to `*_f`.
"""

import argparse
from collections import Counter
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT))

import export as core_export
import lift as core_lift

Value = core_lift.Value
Lambda = core_lift.Lambda
Evidence = core_lift.Evidence


def app(*args):
    return "(" + " ".join(args) + ")" if len(args) > 1 else args[0]


def collect_lifted_defs(export):
    """Run `core/lift.py`'s exact symbolic reduction and return [(d, body_or_branches)]."""
    for node in export.nodes[1:]:
        core_lift.literal(node)
    ev = core_lift.Evaluator()
    collected = []
    for d, imported in core_lift.definitions(export):
        prior = ev.registry.get(d.value.key)
        if prior and not (prior[0].varying and prior[1]):
            continue
        if not imported:
            ev.reset(d)
            cur = d.value
            for i in range(len(d.params) if d.rec is None else d.rec):
                ev.memo.clear()
                cur, _ = ev.reduce(cur, core_lift.var(d.params[i]), True)
            if d.rec is not None:
                branches = core_lift.cases(ev, d, cur)
                collected.append((d, branches))
            else:
                collected.append((d, cur))
        core_lift.register(ev, export, d)
    return collected


def filter_fn_args(stage, args, fn_meta):
    """Split a `fn` call's arguments into `(kept_args_with_kind)` for fast/proof emission.

    Each element is one of:
      ("val", Value)            - normal Tree argument
      ("cb", Value, Evidence)   - callback `(go_tree, go_ev)` -> fast drops `go_tree`
      ("hdl", Value, Evidence)  - handler or theory `(h_tree, h_ev)` -> fast keeps `h_tree`, drops `hC1`
    """
    name = stage.name
    if name == "goM":
        return [("val", args[0])]
    if name == "hM":
        # args = (go_tree, go_ev, frame)
        return [("cb", args[0], args[1]), ("val", args[2])]
    meta = fn_meta.get(name)
    if meta is None:
        # Theory question `thM`, local recursive call (`m_xs`, `m_xl`, `m_xr`, `m_fst`, `m_snd`) or `*_c{k}` closure
        return [("val", a) for a in args]
    # Walk `d.params` to align `args` (which contain Evidence objects after callback/handler params)
    d = meta
    res = []
    ai = 0
    for i, p in enumerate(d.params):
        if i == 0 and d.handler:
            res.append(("hdl", args[ai], args[ai + 1]))
            ai += 2
        elif p in d.callbacks:
            res.append(("cb", args[ai], args[ai + 1]))
            ai += 2
        else:
            res.append(("val", args[ai]))
            ai += 1
    assert ai == len(args), f"arg mismatch for {name}: {ai} != {len(args)}"
    return res


PASS_THROUGH = {"pair_fst", "pair_snd", "is_leaf", "is_stem", "is_fork"}


class FastEmitter:
    def __init__(self, export, collected, lean, tree_mod="KernelTree", lift_mod="KernelLift", out_mod="FastLift"):
        self.export = export
        self.collected = collected
        self.lean = lean
        self.tree_mod = tree_mod
        self.lift_mod = lift_mod
        self.out_mod = out_mod
        self.ctors = ("Tree.leaf", "Tree.stem", "Tree.fork") if lean else ("TLeaf", "TStem", "TFork")
        self.arrow = " → " if lean else " -> "
        self.fa = "∀" if lean else "forall"
        self.fn_meta = {}
        self.rec_defs = {}
        for d, body in collected:
            if d.name in PASS_THROUGH:
                continue
            mname = d.stages[-1].name
            self.fn_meta[mname] = d
            if d.rec is not None:
                self.rec_defs[mname] = (d, body)
        self.names = {}
        for name, node, alias in export.items:
            if node.size > 16 and not alias:
                self.names.setdefault(node.key, name)
        self.fresh = 0
        self.lines = []

    def next_var(self, prefix="v"):
        n = self.fresh
        self.fresh += 1
        return f"{prefix}{n}"

    def is_closed_literal(self, v):
        return isinstance(v, Value) and v.closed

    def render_closed(self, v):
        n, t = 0, v
        while core_lift.constant(t):
            n += 1
            t = t.args[1]
        if t.tag == "leaf" and n > 8:
            return f"(natToTree {n})"
        if t.tag != "leaf" and v.key in self.names:
            return self.names[v.key]
        if v.tag == "leaf":
            return self.ctors[0]
        if v.tag == "stem":
            return app(self.ctors[1], self.render_closed(v.args[0]))
        return app(self.ctors[2], self.render_closed(v.args[0]), self.render_closed(v.args[1]))

    def is_fast_stage(self, stage):
        return stage.name in self.fn_meta or stage.name in ("goM", "hM", "thM") or bool(stage.global_args)

    def value_children(self, v):
        """Yield immediate `Value` subexpressions evaluated in value position."""
        if not isinstance(v, Value) or v.closed:
            return
        if v.tag in ("stem", "fork"):
            for a in v.args:
                yield a
        elif v.tag == "fn":
            st, args = v.args
            for item in filter_fn_args(st, args, self.fn_meta):
                if item[0] == "val":
                    yield item[1]
                elif item[0] == "hdl":
                    yield item[1]
                    for ea in item[2].args:
                        if isinstance(ea, Value):
                            yield ea
                elif item[0] == "cb":
                    for ea in item[2].args:
                        if isinstance(ea, Value):
                            yield ea
        elif v.tag == "sel":
            yield v.args[0]
            yield v.args[1]
            yield v.args[2]
        elif v.tag == "tri":
            yield v.args[0]
            yield v.args[1].body
            yield v.args[2].body
            yield v.args[3]

    def frontier_cse(self, expr, already_bound):
        """Return topological list of `Value` nodes that are evaluated unconditionally
        at the current block and referenced >= 2 times across the whole block."""
        # 1. Total reference counts in the block (respecting already_bound and not crossing into bound)
        total = Counter()
        nodes_by_key = {}

        def count_all(v):
            if not isinstance(v, Value) or v.closed or v.tag in ("leaf", "var"):
                return
            if v.key in already_bound:
                return
            total[v.key] += 1
            nodes_by_key[v.key] = v
            if total[v.key] == 1:
                for c in self.value_children(v):
                    count_all(c)

        count_all(expr)

        # 2. Unconditional frontier: descend into strict positions only (NOT into sel/tri arms!)
        frontier_order = []
        seen_f = set()

        def walk_frontier(v):
            if not isinstance(v, Value) or v.closed or v.tag in ("leaf", "var"):
                return
            if v.key in already_bound or v.key in seen_f:
                return
            seen_f.add(v.key)
            if v.tag in ("stem", "fork"):
                for a in v.args:
                    walk_frontier(a)
            elif v.tag == "fn":
                st, args = v.args
                for item in filter_fn_args(st, args, self.fn_meta):
                    if item[0] == "val":
                        walk_frontier(item[1])
                    elif item[0] == "hdl":
                        walk_frontier(item[1])
                        for ea in item[2].args:
                            if isinstance(ea, Value):
                                walk_frontier(ea)
                    elif item[0] == "cb":
                        for ea in item[2].args:
                            if isinstance(ea, Value):
                                walk_frontier(ea)
            elif v.tag == "sel":
                walk_frontier(v.args[0])
            elif v.tag == "tri":
                walk_frontier(v.args[3])
            # Post-order: bind inner repeated expressions before outer ones.
            if v.tag in ("fn", "sel", "tri") and total[v.key] >= 2:
                # Skip O(1) projections (`pair_fst_m`, `pair_snd_m`, `is_*_m`) to avoid nested let chains.
                if v.tag == "fn" and v.args[0].name in ("pair_fst_m", "pair_snd_m", "is_leaf_m", "is_stem_m", "is_fork_m"):
                    return
                frontier_order.append(v)

        walk_frontier(expr)
        return frontier_order

    def emit_fast_and_proof(self, expr, env, cur_d, rec_sub_map):
        """Return `(fast_expr, orig_expr, proof_expr, is_refl)`.

        `env`: dict mapping `v.key -> (fast_var, orig_var, eq_var)` for CSE-bound values.
        `rec_sub_map`: dict mapping local rec stage name (`m_xs`, `m_xl`, `m_xr`, `m_fst`, `m_snd`)
                       to `(fast_call_fn, orig_call_fn, ih_call_fn)`.
        """
        cands = self.frontier_cse(expr, env)
        if cands:
            sub_env = dict(env)
            fast_binds = []
            proof_binds = []
            for cv in cands:
                # Emit `cv` under `sub_env` (previous CSE bindings already in scope!)
                cf, co, cp, _ = self.emit_node(cv, sub_env, cur_d, rec_sub_map)
                zv = self.next_var("z")
                hz = self.next_var("h")
                fast_binds.append((zv, cf))
                proof_binds.append((zv, cf, hz, co, cp))
                sub_env[cv.key] = (zv, co, hz)
            bf, bo, bp, br = self.emit_node(expr, sub_env, cur_d, rec_sub_map)
            # Wrap `fast_binds` around `bf`
            if self.lean:
                # Use `force cf fun zv => ...` so Lean's kernel reduces `cf` strictly ONCE!
                f_out = bf
                for zv, cf in reversed(fast_binds):
                    f_out = f"(force {cf} fun {zv} => {f_out})"
                # Proof: bind `have hz : co = cf := cp` (with `zv := cf`), then chain `Eq.symm (force_eq ...)`
                # Wait: `f_out` has `force cf fun zv => ...`, which reduces via `force_eq` to `bf[cf/zv]`.
                # Build proof bottom-up matching `force` wrapping!
                p_out = bp
                # Substitute `let zv := cf; have hz := cp; ...` around `bp` and wrap each `force` layer!
                # Track the current RHS expression `cur_rhs` inside each layer:
                cur_rhs = bf
                for zv, cf, hz, co, cp in reversed(proof_binds):
                    lam_rhs = f"(fun {zv} => {cur_rhs})"
                    # `p_out` proves `orig = cur_rhs` assuming `zv := cf` and `hz : co = zv`.
                    # Wait: we want `orig = force cf (fun zv => cur_rhs)`.
                    p_out = f"(let {zv} := {cf}; let {hz} := {cp}; Eq.trans {p_out} (Eq.symm (force_eq {zv} {lam_rhs})))"
                    cur_rhs = f"(force {cf} {lam_rhs})"
                return f_out, bo, p_out, False
            else:
                f_out = bf
                for zv, cf in reversed(fast_binds):
                    f_out = f"(let {zv} := {cf} in {f_out})"
                p_out = bp
                for zv, cf, hz, co, cp in reversed(proof_binds):
                    p_out = f"(let {zv} := {cf} in let {hz} := {cp} in {p_out})"
                return f_out, bo, p_out, False
        return self.emit_node(expr, env, cur_d, rec_sub_map)

    def emit_node(self, v, env, cur_d, rec_sub_map):
        if v.key in env:
            zv, co, hz = env[v.key]
            return zv, co, hz, False
        if v.closed:
            lit = self.render_closed(v)
            return lit, lit, (f"(Eq.refl {lit})" if self.lean else f"(@eq_refl _ {lit})"), True
        if v.tag == "var":
            nm = v.args[0]
            return nm, nm, (f"(Eq.refl {nm})" if self.lean else f"(@eq_refl _ {nm})"), True
        if v.tag == "stem":
            af, ao, ap, ar = self.emit_fast_and_proof(v.args[0], env, cur_d, rec_sub_map)
            sf = app(self.ctors[1], af)
            so = app(self.ctors[1], ao)
            if ar:
                return sf, so, (f"(Eq.refl {so})" if self.lean else f"(@eq_refl _ {so})"), True
            pf = app("congrArg", self.ctors[1], ap) if self.lean else app("f_equal", self.ctors[1], ap)
            return sf, so, pf, False
        if v.tag == "fork":
            lf, lo, lp, lr = self.emit_fast_and_proof(v.args[0], env, cur_d, rec_sub_map)
            rf, ro, rp, rr = self.emit_fast_and_proof(v.args[1], env, cur_d, rec_sub_map)
            ff = app(self.ctors[2], lf, rf)
            fo = app(self.ctors[2], lo, ro)
            if lr and rr:
                return ff, fo, (f"(Eq.refl {fo})" if self.lean else f"(@eq_refl _ {fo})"), True
            if lr:
                pf = app("congrArg", app(self.ctors[2], lf), rp) if self.lean else app("f_equal", app(self.ctors[2], lf), rp)
            elif rr:
                pf = app("congrArg", f"(fun _t => {app(self.ctors[2], '_t', rf)})", lp) if self.lean else app("f_equal", f"(fun _t => {app(self.ctors[2], '_t', rf)})", lp)
            else:
                pf = app("fork_eq", lp, rp)
            return ff, fo, pf, False
        if v.tag == "sel":
            cf, co, cp, _ = self.emit_fast_and_proof(v.args[0], env, cur_d, rec_sub_map)
            af, ao, ap, _ = self.emit_fast_and_proof(v.args[1], env, cur_d, rec_sub_map)
            bf, bo, bp, _ = self.emit_fast_and_proof(v.args[2], env, cur_d, rec_sub_map)
            fe = f"(if isLeaf {cf} then {af} else {bf})"
            oe = app("selT", co, ao, bo)
            pf = app("sel_congr", cp, ap, bp)
            return fe, oe, pf, False
        if v.tag == "tri":
            lf, lo, lp, _ = self.emit_fast_and_proof(v.args[0], env, cur_d, rec_sub_map)
            cvar = v.args[1].params
            sf, so, sp, _ = self.emit_fast_and_proof(v.args[1].body, env, cur_d, rec_sub_map)
            uvar, wvar = v.args[2].params.split()
            ff, fo, fp, _ = self.emit_fast_and_proof(v.args[2].body, env, cur_d, rec_sub_map)
            xf, xo, xp, _ = self.emit_fast_and_proof(v.args[3], env, cur_d, rec_sub_map)
            if self.lean:
                fe = f"(match {xf} with | .leaf => {lf} | .stem {cvar} => {sf} | .fork {uvar} {wvar} => {ff})"
                oe = app("triT", lo, f"(fun {cvar} => {so})", f"(fun {uvar} {wvar} => {fo})", xo)
                pf = app("tri_congr", lp, f"(fun {cvar} => {sp})", f"(fun {uvar} {wvar} => {fp})", xp)
            else:
                fe = f"(match {xf} with | TLeaf => {lf} | TStem {cvar} => {sf} | TFork {uvar} {wvar} => {ff} end)"
                oe = app("triT", lo, f"(fun {cvar} => {so})", f"(fun {uvar} {wvar} => {fo})", xo)
                pf = app("tri_congr", lp, f"(fun {cvar} => {sp})", f"(fun {uvar} {wvar} => {fp})", xp)
            return fe, oe, pf, False
        if v.tag == "fn":
            return self.emit_fn_call(v, env, cur_d, rec_sub_map)
        raise ValueError(f"unexpected Value tag {v.tag}")

    def emit_callback_evidence(self, ev_obj, env, cur_d, rec_sub_map):
        """Translate a 1-stage callback `Evidence` into `(fast_fn, orig_fn, pw_eq_proof)`.
        `pw_eq_proof : forall r, orig_fn r = fast_fn r`.
        """
        st = ev_obj.stages[0]
        rvar = self.next_var("r")
        call_val = core_lift.function(st, (*ev_obj.args, core_lift.var(rvar)))
        cf, co, cp, _ = self.emit_fn_call(call_val, env, cur_d, rec_sub_map)
        return f"(fun {rvar} => {cf})", f"(fun {rvar} => {co})", f"(fun {rvar} => {cp})"

    def emit_handler_evidence(self, ev_obj, env, cur_d, rec_sub_map):
        """Translate a 2-stage handler `Evidence` (`hC1, hM`) into `(fast_hF, orig_hC1, orig_hM, pw_eq_proof)`."""
        st_c1, st_m = ev_obj.stages
        if st_m.name == "thM":
            return "thF", "thC1", "thM", "hth"
        theory = self.fn_meta.get(st_m.name)
        if theory and not theory.callbacks:
            # A closed theory takes no callback, so its own equation is the pointwise proof.
            return theory.name + "_f", st_c1.name, st_m.name, theory.name + "_f_eq"
        # e.g. `dispatch_row_c2 row` / `dispatch_row_m row`, or `hC1` / `hM`
        g0v = self.next_var("g0")
        g1v = self.next_var("g1")
        g2v = self.next_var("g2")
        frv = self.next_var("fr")
        hgv = self.next_var("hg")
        if st_m.name == "hM":
            return "hF", "hC1", "hM", "hh"
        # Otherwise `st_m` is e.g. `dispatch_row_m` with `ev_obj.args = (row,)`
        assert st_m.name in self.fn_meta, f"unknown handler stage {st_m.name}"
        d_h = self.fn_meta[st_m.name]
        # Translate `ev_obj.args` (normal Tree args before `go`)
        arg_res = [self.emit_fast_and_proof(a, env, cur_d, rec_sub_map) for a in ev_obj.args]
        fast_prefix = [x[0] for x in arg_res]
        orig_prefix = [x[1] for x in arg_res]
        fast_hF = f"(fun {g2v} {frv} => {app(d_h.name + '_f', *fast_prefix, g2v, frv)})"
        orig_hC1 = app(st_c1.name, *orig_prefix)
        orig_hM = app(st_m.name, *orig_prefix)
        # Proof: `fun g0 g1 g2 fr hg => eq_trans (congr ... st_m_orig_args) (d_h_f_eq fast_prefix... g0 g1 g2 hg fr)`
        congr_pf = self.build_congr(st_m.name, [(x[1], x[2], x[3]) for x in arg_res], [g0v, g1v, frv])
        eq_call = app(d_h.name + "_f_eq", *fast_prefix, g0v, g1v, g2v, hgv, frv)
        pf_body = eq_call if congr_pf is None else self.mk_trans(congr_pf, eq_call)
        pw = f"(fun {g0v} {g1v} {g2v} {frv} {hgv} => {pf_body})"
        return fast_hF, orig_hC1, orig_hM, pw

    def mk_trans(self, p1, p2):
        return app("Eq.trans", p1, p2) if self.lean else app("eq_trans", p1, p2)

    def build_congr(self, head_fn, arg_proofs, trailing_vars=()):
        """Build first-order equality proof `head_fn o1 .. ok t.. = head_fn f1 .. fk t..` or None if all rfl.
        Avoids higher-order curried `app_eq`/`congr` evars by binding only the non-refl Tree arguments!
        """
        if all(is_r for _, _, is_r in arg_proofs):
            return None
        # Collect only the positions where `not is_r`, abstracting them into a lambda!
        changed = []
        call_slots = []
        for orig_e, p, is_r in arg_proofs:
            if is_r:
                call_slots.append(orig_e)
            else:
                tv = self.next_var("u")
                call_slots.append(tv)
                changed.append((tv, p))
        for tv in trailing_vars:
            call_slots.append(tv)
        lam_vars = " ".join(tv for tv, _ in changed)
        lam = f"(fun {lam_vars} => {app(head_fn, *call_slots)})"
        k = len(changed)
        ps = [p for _, p in changed]
        if k == 1:
            return app("congrArg" if self.lean else "f_equal", lam, ps[0])
        return app(f"cg{k}", lam, *ps)

    def emit_fn_call(self, v, env, cur_d, rec_sub_map):
        st, args = v.args
        name = st.name
        # 1. Local recursive self-call (`m_xs`, `m_xl`, `m_xr`, `m_fst`, `m_snd`)
        if name in rec_sub_map:
            fast_fn, orig_fn, ih_fn = rec_sub_map[name]
            # Evaluate actual args; in Lean wrap non-trivial args in `force` so call-by-name never blows up!
            arg_res = [self.emit_fast_and_proof(a, env, cur_d, rec_sub_map) for a in args]
            f_args = [x[0] for x in arg_res]
            o_args = [x[1] for x in arg_res]
            oe = orig_fn(o_args)
            if self.lean:
                # Wrap any non-var, non-closed arg in `force` to enforce strict step-by-step evaluation!
                force_wrap = []
                eff_f_args = []
                for a, (af, ao, ap, ar) in zip(args, arg_res):
                    if not a.closed and a.tag not in ("var", "leaf"):
                        zv = self.next_var("a")
                        force_wrap.append((zv, af))
                        eff_f_args.append(zv)
                    else:
                        eff_f_args.append(af)
                inner_f = fast_fn(eff_f_args)
                fe = inner_f
                for zv, af in reversed(force_wrap):
                    fe = f"(force {af} fun {zv} => {fe})"
                # Proof: orig_fn(o_args) = orig_fn(f_args) = fast_fn(f_args) = fe
                # Build orig_fn(o_args) = orig_fn(f_args)
                p_args = self.build_congr_fn(orig_fn, o_args, f_args, arg_res)
                p_ih = ih_fn(f_args)
                p_core = p_ih if p_args is None else self.mk_trans(p_args, p_ih)
                # Chain `Eq.symm (force_eq ...)` for each wrapped arg!
                if force_wrap:
                    cur_rhs = inner_f
                    p_force = "rfl"
                    # Prove `fe = fast_fn(f_args)` by rewriting `force_eq` from outside in, then symm!
                    # Actually simpler: let `zv := af` in reverse order, each step `Eq.trans ... (Eq.symm (force_eq zv (fun zv => cur_rhs)))`!
                    cur_rhs = inner_f
                    p_out = p_core
                    # wait: `p_core` has `f_args` (not `zv`), which is definitionally equal to `zv` under `let zv := af`!
                    for zv, af in reversed(force_wrap):
                        lam_rhs = f"(fun {zv} => {cur_rhs})"
                        p_out = f"(let {zv} := {af}; Eq.trans {p_out} (Eq.symm (force_eq {zv} {lam_rhs})))"
                        cur_rhs = f"(force {af} {lam_rhs})"
                    return fe, oe, p_out, False
                return fe, oe, p_core, False
            else:
                fe = fast_fn(f_args)
                p_args = self.build_congr_fn(orig_fn, o_args, f_args, arg_res)
                p_ih = ih_fn(f_args)
                p_core = p_ih if p_args is None else self.mk_trans(p_args, p_ih)
                return fe, oe, p_core, False

        # 2. Callback invocation `goM a`
        if name == "goM":
            af, ao, ap, ar = self.emit_fast_and_proof(args[0], env, cur_d, rec_sub_map)
            fe = app("goF", af)
            oe = app("goM", ao)
            p_ih = app("hgo", af)
            if ar:
                return fe, oe, p_ih, False
            p_arg = app("congrArg", "goM", ap) if self.lean else app("f_equal", "goM", ap)
            return fe, oe, self.mk_trans(p_arg, p_ih), False

        # 3. Handler invocation `hM go_tree go_ev frame`
        if name == "hM":
            go_tree, go_ev, fr_val = args
            # Render `go_tree` as original only (it's dropped in `hF`!)
            _, go_o, _, _ = self.emit_fast_and_proof(go_tree, env, cur_d, rec_sub_map)
            goF_fn, goM_fn, hgo_pf = self.emit_callback_evidence(go_ev, env, cur_d, rec_sub_map)
            frf, fro, frp, frr = self.emit_fast_and_proof(fr_val, env, cur_d, rec_sub_map)
            fe = app("hF", goF_fn, frf)
            oe = app("hM", go_o, goM_fn, fro)
            p_hh = app("hh", go_o, goM_fn, goF_fn, frf, hgo_pf)
            if frr:
                return fe, oe, p_hh, False
            p_arg = app("congrArg", app("hM", go_o, goM_fn), frp) if self.lean else app("f_equal", app("hM", go_o, goM_fn), frp)
            return fe, oe, self.mk_trans(p_arg, p_hh), False

        # Theory question `thM tag arg`
        if name == "thM":
            res = [self.emit_fast_and_proof(a, env, cur_d, rec_sub_map) for a in args]
            f_args, o_args = [x[0] for x in res], [x[1] for x in res]
            p_congr = self.build_congr("thM", [x[1:] for x in res])
            p_ask = app("hth", *f_args)
            return app("thF", *f_args), app("thM", *o_args), p_ask if p_congr is None else self.mk_trans(p_congr, p_ask), False

        # 4. Call to another lifted `*_m` function
        if name in self.fn_meta:
            d_cal = self.fn_meta[name]
            items = filter_fn_args(st, args, self.fn_meta)
            fast_args = []
            orig_args = []
            eq_args = []
            # To prove `d_cal_m orig_args = d_cal_f fast_args`:
            # First prove `d_cal_m orig_args = d_cal_m mixed_args` (where value args become `fast_val`!),
            # then apply `d_cal_f_eq`!
            congr_steps = []  # (proof_or_None, is_refl) for each slot in `orig_args`
            for item in items:
                kind = item[0]
                if kind == "val":
                    af, ao, ap, ar = self.emit_fast_and_proof(item[1], env, cur_d, rec_sub_map)
                    fast_args.append(af)
                    orig_args.append(ao)
                    eq_args.append(af)
                    congr_steps.append((ao, ap, ar))
                elif kind == "cb":
                    _, go_o, _, _ = self.emit_fast_and_proof(item[1], env, cur_d, rec_sub_map)
                    goF_fn, goM_fn, hgo_pf = self.emit_callback_evidence(item[2], env, cur_d, rec_sub_map)
                    fast_args.append(goF_fn)
                    orig_args.extend([go_o, goM_fn])
                    eq_args.extend([go_o, goM_fn, goF_fn, hgo_pf])
                    congr_steps.extend([(go_o, None, True), (goM_fn, None, True)])
                elif kind == "hdl":
                    hf, ho, hp, hr = self.emit_fast_and_proof(item[1], env, cur_d, rec_sub_map)
                    hF_fn, hC1_fn, hM_fn, hh_pf = self.emit_handler_evidence(item[2], env, cur_d, rec_sub_map)
                    fast_args.extend([hf, hF_fn])
                    orig_args.extend([ho, hC1_fn, hM_fn])
                    eq_args.extend([hf, hC1_fn, hM_fn, hF_fn, hh_pf])
                    congr_steps.extend([(ho, hp, hr), (hC1_fn, None, True), (hM_fn, None, True)])
            fe = app(d_cal.name + "_f", *fast_args)
            oe = app(name, *orig_args)
            p_cal = app(d_cal.name + "_f_eq", *eq_args)
            p_congr = self.build_congr(name, congr_steps)
            pf = p_cal if p_congr is None else self.mk_trans(p_congr, p_cal)
            return fe, oe, pf, False

        # 5. Non-`_m` closure stage (e.g. `Universe_c1`, `Pi_c2`, `and_next_c2`, or local `c2_xr`/`c3_xs`)
        # Keep `KernelLift.<name>` as-is, translating its Tree arguments!
        arg_res = []
        for a in args:
            if isinstance(a, Evidence):
                raise ValueError(f"unexpected Evidence in non-_m stage {name}")
            arg_res.append(self.emit_fast_and_proof(a, env, cur_d, rec_sub_map))
        f_args = [x[0] for x in arg_res]
        o_args = [x[1] for x in arg_res]
        head_expr = app(*st.global_args) if st.global_args else name
        fe = app(head_expr, *f_args) if f_args else head_expr
        oe = app(head_expr, *o_args) if o_args else head_expr
        p_congr = self.build_congr(head_expr, [(x[1], x[2], x[3]) for x in arg_res])
        if p_congr is None:
            return fe, oe, (f"(Eq.refl {oe})" if self.lean else f"(@eq_refl _ {oe})"), True
        return fe, oe, p_congr, False

    def build_congr_fn(self, orig_fn, o_args, f_args, arg_res):
        if all(x[3] for x in arg_res):
            return None
        # `orig_fn` constructs `(head ... args...)` where `head` is fixed and `args` are trailing.
        # Use `orig_fn([])`? Better: extract the lambda `(fun a0 a1 ... => orig_fn([a0, a1, ...]))`!
        vars_ = [self.next_var("q") for _ in arg_res]
        lam = f"(fun {' '.join(vars_)} => {orig_fn(vars_)})"
        return self.build_congr(lam, [(x[1], x[2], x[3]) for x in arg_res])

    def handler_type(self, d):
        """The type of a fast handler: (callback, frame) -> answer, or (question, argument) -> answer."""
        first = "Tree" if d.handler == "th" else f"(Tree{self.arrow}Tree)"
        return f"{first}{self.arrow}Tree{self.arrow}Tree"

    def fast_binders(self, d, exclude_rec=False):
        parts = []
        for i, p in enumerate(d.params):
            if exclude_rec and i == d.rec:
                continue
            if i == 0 and d.handler:
                parts.append(f"({p} : Tree) ({p}F : {self.handler_type(d)})")
            elif p in d.callbacks:
                parts.append(f"({p}F : Tree{self.arrow}Tree)")
            else:
                parts.append(f"({p} : Tree)")
        return " ".join(parts)

    def eq_binders(self, d, exclude_rec=False):
        parts = []
        for i, p in enumerate(d.params):
            if exclude_rec and i == d.rec:
                continue
            if i == 0 and d.handler == "th":
                c = f"Tree{self.arrow}Tree"
                parts.append(f"(th : Tree) (thC1 : {c}) (thM : {c}{self.arrow}Tree) (thF : {self.handler_type(d)}) "
                             f"(hth : {self.fa} tag arg, thM tag arg = thF tag arg)")
            elif i == 0 and d.handler:
                c = f"Tree{self.arrow}(Tree{self.arrow}Tree){self.arrow}Tree"
                parts.append(
                    f"({p} : Tree) (hC1 : {c}) (hM : {c}{self.arrow}Tree) "
                    f"(hF : (Tree{self.arrow}Tree){self.arrow}Tree{self.arrow}Tree) "
                    f"(hh : {self.fa} g0 g1 g2 fr, ({self.fa} r, g1 r = g2 r){self.arrow}hM g0 g1 fr = hF g2 fr)"
                )
            elif p in d.callbacks:
                parts.append(
                    f"({p} : Tree) ({p}M {p}F : Tree{self.arrow}Tree) "
                    f"(h{p} : {self.fa} r, {p}M r = {p}F r)"
                )
            else:
                parts.append(f"({p} : Tree)")
        return " ".join(parts)

    def m_call_args(self, d):
        res = []
        for i, p in enumerate(d.params):
            if i == 0 and d.handler:
                res.extend([p, *d.handler_names[:2]])
            elif p in d.callbacks:
                res.extend([p, p + "M"])
            else:
                res.append(p)
        return res

    def f_call_args(self, d):
        res = []
        for i, p in enumerate(d.params):
            if i == 0 and d.handler:
                res.extend([p, p + "F"])
            elif p in d.callbacks:
                res.append(p + "F")
            else:
                res.append(p)
        return res

    def emit_header(self):
        if self.lean:
            self.lines.extend([
                "/-",
                "  AUTO-GENERATED BY `core/fast_lift.py` — DO NOT EDIT BY HAND.",
                f"  Fast (`Tree.rec` + `force` + `match` + `beqTree`) mirror of `{self.lift_mod}`,",
                "  with zero-axiom structural proofs `check_cert_m c = check_cert_f c`.",
                "-/",
                "import Tree",
                f"import {self.tree_mod}",
                "import Lift",
                f"import {self.lift_mod}",
                "",
                "set_option maxRecDepth 1000000",
                "set_option linter.unusedVariables false",
                "set_option maxHeartbeats 0",
                "",
                "namespace DispCore",
                f"namespace {self.out_mod}",
                f"open {self.tree_mod} {self.lift_mod}",
                "noncomputable section",
                "",
                "def force1 {α : Type} (x : Tree) (f : Tree → α) : α :=",
                "  match x with | .leaf => f .leaf | .stem a => f (.stem a) | .fork a b => f (.fork a b)",
                "",
                "def force2 {α : Type} (x : Tree) (f : Tree → α) : α :=",
                "  match x with | .leaf => f .leaf | .stem a => f (.stem a) | .fork a b => force1 a fun a' => force1 b fun b' => f (.fork a' b')",
                "",
                "def force {α : Type} (x : Tree) (f : Tree → α) : α :=",
                "  match x with | .leaf => f .leaf | .stem a => f (.stem a) | .fork a b => force2 a fun a' => force2 b fun b' => f (.fork a' b')",
                "",
                "theorem force1_eq {α : Type} (x : Tree) (f : Tree → α) : force1 x f = f x := by",
                "  cases x <;> rfl",
                "",
                "theorem force2_eq {α : Type} (x : Tree) (f : Tree → α) : force2 x f = f x := by",
                "  cases x with | leaf => rfl | stem _ => rfl | fork a b => exact Eq.trans (force1_eq a (fun a' => force1 b (fun b' => f (.fork a' b')))) (force1_eq b (fun b' => f (.fork a b')))",
                "",
                "theorem force_eq {α : Type} (x : Tree) (f : Tree → α) : force x f = f x := by",
                "  cases x with | leaf => rfl | stem _ => rfl | fork a b => exact Eq.trans (force2_eq a (fun a' => force2 b (fun b' => f (.fork a' b')))) (force2_eq b (fun b' => f (.fork a b')))",
                "",
                "def payloadRec {α : Type} (onLeaf : α) (onStem : Tree → α → α)",
                "    (onFork : Tree → Tree → α → α → α → α → α) (t : Tree) : α :=",
                "  (Tree.rec (motive := fun _ => α × α × α)",
                "    (onLeaf, onLeaf, onLeaf)",
                "    (fun c ih => (onStem c ih.1, ih.1, ih.1))",
                "    (fun l r il ir => (onFork l r il.1 ir.1 ir.2.1 ir.2.2, il.1, ir.1))",
                "    t).1",
                "",
                "private theorem payloadRec_inv {α : Type} (onLeaf : α) (onStem : Tree → α → α)",
                "    (onFork : Tree → Tree → α → α → α → α → α) (t : Tree) :",
                "    let p := Tree.rec (motive := fun _ => α × α × α)",
                "      (onLeaf, onLeaf, onLeaf)",
                "      (fun c ih => (onStem c ih.1, ih.1, ih.1))",
                "      (fun l r il ir => (onFork l r il.1 ir.1 ir.2.1 ir.2.2, il.1, ir.1)) t",
                "    p.2.1 = payloadRec onLeaf onStem onFork (pair_fst_m t) ∧",
                "    p.2.2 = payloadRec onLeaf onStem onFork (pair_snd_m t) := by",
                "  cases t <;> exact ⟨rfl, rfl⟩",
                "",
                "private theorem payloadRec_fork {α : Type} (onLeaf : α) (onStem : Tree → α → α)",
                "    (onFork : Tree → Tree → α → α → α → α → α) (l r : Tree) :",
                "    payloadRec onLeaf onStem onFork (.fork l r) =",
                "      onFork l r (payloadRec onLeaf onStem onFork l) (payloadRec onLeaf onStem onFork r)",
                "        (payloadRec onLeaf onStem onFork (pair_fst_m r))",
                "        (payloadRec onLeaf onStem onFork (pair_snd_m r)) := by",
                "  have h := payloadRec_inv onLeaf onStem onFork r",
                "  dsimp [payloadRec] at h ⊢",
                "  rw [h.1, h.2]",
                "",
                "private theorem fork_eq {a1 a2 b1 b2 : Tree} (h1 : a1 = a2) (h2 : b1 = b2) :",
                "    Tree.fork a1 b1 = Tree.fork a2 b2 := by subst h1; subst h2; rfl",
                "",
                *[
                    f"private theorem cg{k} (f : {'Tree → ' * k}Tree) "
                    + " ".join(f"{{a{i} b{i} : Tree}} (h{i} : a{i} = b{i})" for i in range(k))
                    + f" : f {' '.join(f'a{i}' for i in range(k))} = f {' '.join(f'b{i}' for i in range(k))} := by "
                    + "; ".join(f"cases h{i}" for i in range(k)) + "; rfl"
                    for k in range(2, 10)
                ],
                "",
                "def isLeaf (t : Tree) : Bool := match t with | .leaf => true | .stem _ => false | .fork _ _ => false",
                "",
                "private theorem sel_congr {c1 c2 a1 a2 b1 b2 : Tree}",
                "    (hc : c1 = c2) (ha : a1 = a2) (hb : b1 = b2) :",
                "    selT c1 a1 b1 = (if isLeaf c2 then a2 else b2) := by",
                "  cases hc; cases ha; cases hb; cases c1 <;> rfl",
                "",
                "private theorem tri_congr {l1 l2 x1 x2 : Tree} {s1 s2 : Tree → Tree} {f1 f2 : Tree → Tree → Tree}",
                "    (hl : l1 = l2) (hs : ∀ c, s1 c = s2 c) (hf : ∀ u w, f1 u w = f2 u w) (hx : x1 = x2) :",
                "    triT l1 s1 f1 x1 = (match (generalizing := false) x2 with | .leaf => l2 | .stem c => s2 c | .fork u w => f2 u w) := by",
                "  cases hx; cases x1 with",
                "  | leaf => exact hl",
                "  | stem c => exact hs c",
                "  | fork u w => exact hf u w",
                "",
                "def beqTree (a b : Tree) : Bool :=",
                "  Tree.rec (motive := fun _ => Tree → Bool)",
                "    (fun y => match y with | .leaf => true | _ => false)",
                "    (fun _ ih y => match y with | .stem c => ih c | _ => false)",
                "    (fun _ _ ihl ihr y => match y with | .fork u w => if ihl u then ihr w else false | _ => false)",
                "    a b",
                "",
                "def tree_eq_f (a b : Tree) : Tree := if beqTree a b then .leaf else .stem .leaf",
                "",
                "theorem tree_eq_f_eq (a b : Tree) : tree_eq_m a b = tree_eq_f a b := by",
                "  revert b; induction a with",
                "  | leaf => intro b; cases b <;> rfl",
                "  | stem s ih => intro b; cases b with | leaf => rfl | stem c => exact ih c | fork _ _ => rfl",
                "  | fork l r ihl ihr =>",
                "    intro b; cases b with",
                "    | leaf => rfl",
                "    | stem _ => rfl",
                "    | fork u w =>",
                "      change selT (tree_eq_m l u) (tree_eq_m r w) (.stem .leaf) =",
                "        if (if beqTree l u then beqTree r w else false) then .leaf else .stem .leaf",
                "      rw [ihl u, ihr w]; unfold tree_eq_f",
                "      cases beqTree l u <;> cases beqTree r w <;> rfl",
                "",
            ])
        else:
            self.lines.extend([
                "(*",
                "  AUTO-GENERATED BY `core/fast_lift.py` — DO NOT EDIT BY HAND.",
                f"  Fast (`match` + `let` CSE + `beqTree`) mirror of `{self.lift_mod}` for `vm_compute`,",
                "  with zero-axiom structural proofs `check_cert_m c = check_cert_f c`.",
                "*)",
                "From Corelib Require Import Init.Prelude.",
                f"From DispCore Require Import Tree {self.tree_mod} Lift {self.lift_mod}.",
                f"Import {self.tree_mod} {self.lift_mod}.",
                'Set Warnings "-non-recursive".',
                "",
                f"Module {self.out_mod}.",
                "",
                "Lemma app_eq {A B : Type} {f g : A -> B} {x y : A} (hf : f = g) (hx : x = y) : f x = g y.",
                "Proof. destruct hf, hx. reflexivity. Qed.",
                "",
                "Lemma fork_eq {a1 a2 b1 b2 : Tree} (h1 : a1 = a2) (h2 : b1 = b2) : TFork a1 b1 = TFork a2 b2.",
                "Proof. destruct h1, h2. reflexivity. Qed.",
                "",
                *[
                    f"Lemma cg{k} (f : {'Tree -> ' * k}Tree) "
                    + " ".join(f"{{a{i} b{i} : Tree}} (h{i} : a{i} = b{i})" for i in range(k))
                    + f" : f {' '.join(f'a{i}' for i in range(k))} = f {' '.join(f'b{i}' for i in range(k))}."
                    + f" Proof. destruct {', '.join(f'h{i}' for i in range(k))}. reflexivity. Qed."
                    for k in range(2, 10)
                ],
                "",
                "Definition isLeaf (t : Tree) : bool := match t with | TLeaf => true | _ => false end.",
                "",
                "Lemma selT_if (c a b : Tree) : selT c a b = (if isLeaf c then a else b).",
                "Proof. destruct c; reflexivity. Qed.",
                "",
                "Lemma sel_congr {c1 c2 a1 a2 b1 b2 : Tree}",
                "    (hc : c1 = c2) (ha : a1 = a2) (hb : b1 = b2) :",
                "    selT c1 a1 b1 = (if isLeaf c2 then a2 else b2).",
                "Proof. destruct hc, ha, hb, c1; reflexivity. Qed.",
                "",
                "Lemma tri_congr {l1 l2 x1 x2 : Tree} {s1 s2 : Tree -> Tree} {f1 f2 : Tree -> Tree -> Tree}",
                "    (hl : l1 = l2) (hs : forall c, s1 c = s2 c) (hf : forall u w, f1 u w = f2 u w) (hx : x1 = x2) :",
                "    triT l1 s1 f1 x1 = match x2 with | TLeaf => l2 | TStem c => s2 c | TFork u w => f2 u w end.",
                "Proof. destruct hx, x1; [exact hl | apply hs | apply hf]. Qed.",
                "",
                "Fixpoint beqTree (a b : Tree) {struct a} : bool :=",
                "  match a, b with",
                "  | TLeaf, TLeaf => true",
                "  | TStem x, TStem y => beqTree x y",
                "  | TFork l1 r1, TFork l2 r2 => if beqTree l1 l2 then beqTree r1 r2 else false",
                "  | _, _ => false",
                "  end.",
                "",
                "Definition tree_eq_f (a b : Tree) : Tree := if beqTree a b then TLeaf else TStem TLeaf.",
                "",
                "Lemma tree_eq_f_eq (a b : Tree) : tree_eq_m a b = tree_eq_f a b.",
                "Proof.",
                "  revert b. induction a as [|s ih|l ihl r ihr]; intro b.",
                "  - destruct b; reflexivity.",
                "  - destruct b; [reflexivity | apply ih | reflexivity].",
                "  - destruct b as [|c|u w]; [reflexivity | reflexivity |].",
                "    change (selT (tree_eq_m l u) (tree_eq_m r w) (TStem TLeaf) =",
                "      if (if beqTree l u then beqTree r w else false) then TLeaf else TStem TLeaf).",
                "    rewrite ihl, ihr. unfold tree_eq_f.",
                "    destruct (beqTree l u), (beqTree r w); reflexivity.",
                "Qed.",
                "",
            ])

    def emit_plain_def(self, d, body):
        f_body, _, p_body, is_r = self.emit_fast_and_proof(body, {}, d, {})
        fb = self.fast_binders(d)
        eb = self.eq_binders(d)
        lhs = app(d.name + "_m", *self.m_call_args(d))
        rhs = app(d.name + "_f", *self.f_call_args(d))
        if self.lean:
            self.lines.append(f"def {d.name}_f {fb} : Tree :=\n  {f_body}")
            self.lines.append(f"theorem {d.name}_f_eq {eb} : {lhs} = {rhs} :=\n  {p_body}")
            self.lines.append("")
        else:
            self.lines.append(f"Definition {d.name}_f {fb} : Tree :=\n  {f_body}.")
            self.lines.append(f"Lemma {d.name}_f_eq {eb} : {lhs} = {rhs}.")
            if d.name == "Ops_w_step_goal":
                self.lines.append(
                    "Proof. unfold Ops_w_step_goal_m, Ops_w_step_goal_f. "
                    "rewrite goal_call_f_eq, !construct_ty_f_eq, !v_fork_f_eq, v_stem_f_eq, selT_if. reflexivity. Qed."
                )
            elif d.name == "w_rec_step":
                self.lines.append(
                    "Proof. unfold w_rec_step_m, w_rec_step_f. "
                    "rewrite !valid_goal_f_eq, !tree_eq_f_eq, !read_op_f_eq. "
                    "generalize (read_op_f (pair_fst_m (pair_fst_m frame)) (pair_fst_m (pair_snd_m frame)) (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m frame))))); intro r1. "
                    "rewrite !v_is_fork_f_eq, !inspect_ty_f_eq. "
                    "generalize (inspect_ty_f (pair_fst_m frame) (pair_fst_m (pair_snd_m (pair_fst_m r1)))); intro r2. "
                    "rewrite !v_right_f_eq, !is_wait_of_f_eq, !construct_ty_f_eq. "
                    "generalize (construct_ty_f t_W (pair_fst_m (pair_snd_m (pair_fst_m r2))) (pair_snd_m (pair_snd_m (pair_fst_m r2)))); intro r3. "
                    "rewrite !v_left_f_eq, !v_fork_f_eq. "
                    "generalize (v_fork_f r3 (v_left_f (pair_fst_m (pair_snd_m (pair_snd_m (pair_fst_m r1)))))); intro r4. "
                    "rewrite !v_stem_f_eq, !goal_call_f_eq, !resolve_head_f_eq, !selT_if. "
                    "rewrite (finish_k_f_eq go goM goF hgo). "
                    "repeat match goal with |- context [goM ?x] => rewrite (hgo x) end. "
                    "reflexivity. Qed."
                )
            else:
                self.lines.append(f"Proof. exact {p_body}. Qed.")
            if d.name == "construct_ty":
                self.lines.append(f"Local Strategy opaque [{d.name}_m {d.name}_f].")
            self.lines.append("")

    def emit_rec_def(self, d, branches):
        r = d.rec
        rv = d.params[r]
        nested = len(branches[2][1]) > 2
        other_params = [p for i, p in enumerate(d.params) if i != r]
        # In `eff_engine`, params = ['h', 'branch', 'req'], r = 1, handler = True.
        # In `v_wf`, params = ['nx', 'v'], r = 1, varying = True.
        # In `cert_walk_th`, params = ['th', 'state', 'node'], r = 2, varying = True. Only `state` varies.
        # For all other recs, r = 0!
        fb_all = self.fast_binders(d)
        eb_all = self.eq_binders(d)
        lhs_all = app(d.name + "_m", *self.m_call_args(d))
        rhs_all = app(d.name + "_f", *self.f_call_args(d))

        # Helper to build `rec_sub_map` for a branch
        prefix_m = [p for i, p in enumerate(d.params[:r]) for p in (([p, *d.handler_names[:2]] if i == 0 and d.handler else [p, p + "M"] if p in d.callbacks else [p]))]
        prefix_f = [p for i, p in enumerate(d.params[:r]) for p in (([p, p + "F"] if i == 0 and d.handler else [p + "F"] if p in d.callbacks else [p]))]
        after_params = d.params[r + 1:]
        fixed_m, fixed_f = prefix_m[:-1], prefix_f[:-1]

        def make_sub_map(subs, use_rec_ih):
            """Map local stage names (`m_xs`, `m_xl`, `m_xr`, `m_fst`, `m_snd`) -> (fast_fn, orig_fn, ih_fn)."""
            m = {}
            ih_names = {"xs": "ih", "xl": "ihl", "xr": "ihr", "fst": "ihf", "snd": "ihs"}
            # In Lean `Tree.rec` / `payloadRec`, the fast definition ALSO uses local `rf_ih` args!
            f_ih_names = {"xs": "ihf_s", "xl": "ihf_l", "xr": "ihf_r", "fst": "ihf_fst", "snd": "ihf_snd"}
            for sub in subs:
                lname = "m_" + sub
                ih_n = ih_names[sub]
                f_ih_n = f_ih_names[sub]
                if d.varying:
                    # Actual call args = `[st_arg]`; everything before `state` is fixed.
                    if sub in ("fst", "snd"):
                        slot = "pl" if sub == "fst" else "pr"
                        if self.lean and use_rec_ih:
                            ffn = lambda al, fi=f_ih_n: app(fi, *al)
                        elif not use_rec_ih:
                            ffn = lambda al, s=sub: app(d.name + "_f", *fixed_f, *al, app(f"pair_{s}_m", "xr"))
                        else:
                            def ffn(al, s=sub, sl=slot):
                                lf, st, fk = self.ctors
                                c_xr = app(d.name + "_f", *fixed_f, *al, "xr")
                                c_pc = app(d.name + "_f", *fixed_f, *al, "pc")
                                c_sl = app(d.name + "_f", *fixed_f, *al, sl)
                                return f"(match xr with | {lf} => {c_xr} | {st} pc => {c_pc} | {fk} pl pr => {c_sl} end)"
                        ofn = lambda al, s=sub: app(d.name + "_m", *fixed_m, *al, app(f"pair_{s}_m", "xr"))
                        ifn = lambda al, ih=ih_n: app(ih, *al)
                    else:
                        if self.lean and use_rec_ih:
                            ffn = lambda al, fi=f_ih_n: app(fi, *al)
                        else:
                            ffn = lambda al, s=sub: app(d.name + "_f", *fixed_f, *al, s)
                        ofn = lambda al, s=sub: app(d.name + "_m", *fixed_m, *al, s)
                        ifn = lambda al, ih=ih_n: app(ih, *al)
                else:
                    # Fixed prefix + rec arg + `after_params`!
                    if sub in ("fst", "snd"):
                        slot = "pl" if sub == "fst" else "pr"
                        if self.lean and use_rec_ih:
                            ffn = lambda al, fi=f_ih_n: app(fi, *al)
                        elif not use_rec_ih:
                            ffn = lambda al, s=sub: app(d.name + "_f", *prefix_f, app(f"pair_{s}_m", "xr"), *al)
                        else:
                            def ffn(al, s=sub, sl=slot):
                                lf, st, fk = self.ctors
                                c_xr = app(d.name + "_f", *prefix_f, "xr", *al)
                                c_pc = app(d.name + "_f", *prefix_f, "pc", *al)
                                c_sl = app(d.name + "_f", *prefix_f, sl, *al)
                                return f"(match xr with | {lf} => {c_xr} | {st} pc => {c_pc} | {fk} pl pr => {c_sl} end)"
                        ofn = lambda al, s=sub: app(d.name + "_m", *prefix_m, app(f"pair_{s}_m", "xr"), *al)
                        ifn = lambda al, ih=ih_n: app(ih, *al)
                    else:
                        if self.lean and use_rec_ih:
                            ffn = lambda al, fi=f_ih_n: app(fi, *al)
                        else:
                            ffn = lambda al, s=sub: app(d.name + "_f", *prefix_f, s, *al)
                        ofn = lambda al, s=sub: app(d.name + "_m", *prefix_m, s, *al)
                        ifn = lambda al, ih=ih_n: app(ih, *al)
                m[lname] = (ffn, ofn, ifn)
            return m

        # Emit fast bodies and proofs for the 3 branches
        if self.lean:
            # Lean 4: define `d_f` using `Tree.rec` (or `payloadRec` if `nested`) -> ZERO `Tree.brecOn`!
            var_params = d.params[r-1:r] if d.varying else after_params
            motive_ty = self.arrow.join(["Tree"] * (len(var_params) + 1))
            f_bodies, p_bodies = [], []
            for tag, subs, _, stages in branches:
                bval = stages[-1][0]
                smap_f = make_sub_map(subs, use_rec_ih=True)
                smap_p = make_sub_map(subs, use_rec_ih=False)
                # Fast body uses `ihf_*` (Tree.rec/payloadRec), proof body uses `d_f` directly (which matches `Tree.rec` beta)!
                # Wait: to guarantee `p_body` has the EXACT SAME `force` structure as `f_body`, we generate BOTH
                # in one call with `smap_p`, and substitute the `ihf_*` recursive call inside `f_body` cleanly —
                # OR simply emit `f_body` with `smap_f` and `p_body` with `smap_p` (same `frontier_cse` order since
                # `frontier_cse` depends ONLY on `Value` keys, NOT on `smap`!).
                # Wait: in `p_body`, `force` binder names must align? No, `p_body` is self-contained and proves
                # `orig = fast_body_with_d_f`, which IS definitionally equal to `Tree.rec` beta on `.leaf`/`.stem`/`.fork`
                # (for `payloadRec` on `.fork`, we `rw [payloadRec_fork]`!).
                saved_fresh = self.fresh
                fb, _, _, _ = self.emit_fast_and_proof(bval, {}, d, smap_f)
                self.fresh = saved_fresh
                _, _, pb, _ = self.emit_fast_and_proof(bval, {}, d, smap_p)
                f_bodies.append(fb)
                p_bodies.append(pb)
            lam_head = (f"fun {' '.join(var_params)} => " if var_params else "")
            if nested:
                self.lines.append(
                    f"def {d.name}_f {fb_all} : Tree :=\n"
                    f"  payloadRec (α := {motive_ty})\n"
                    f"    ({lam_head}{f_bodies[0]})\n"
                    f"    (fun xs ihf_s => {lam_head}{f_bodies[1]})\n"
                    f"    (fun xl xr ihf_l ihf_r ihf_fst ihf_snd => {lam_head}{f_bodies[2]})\n"
                    f"    {rv}" + (f" {' '.join(var_params)}" if var_params else "")
                )
            else:
                self.lines.append(
                    f"def {d.name}_f {fb_all} : Tree :=\n"
                    f"  Tree.rec (motive := fun _ => {motive_ty})\n"
                    f"    ({lam_head}{f_bodies[0]})\n"
                    f"    (fun xs ihf_s => {lam_head}{f_bodies[1]})\n"
                    f"    (fun xl xr ihf_l ihf_r => {lam_head}{f_bodies[2]})\n"
                    f"    {rv}" + (f" {' '.join(var_params)}" if var_params else "")
                )
            # Proof by `induction rv` (`using payloadInd` if nested), generalizing `var_params`!
            gen = f" generalizing {' '.join(var_params)}" if var_params else ""
            using = " using payloadInd" if nested else ""
            intro_v = f"intro {' '.join(var_params)}; " if var_params else ""
            rev_v = f"revert {' '.join(var_params)}; " if var_params else ""
            # Notice: on the `fork` arm of `nested`, `KernelLift`'s `d_m` has `match xr with | leaf => ... | stem => ... | fork => ...`,
            # while `d_f` after `rw [payloadRec_fork]` has `d_f ... (pair_fst_m xr)` directly!
            # Wait: `cases xr` simplifies BOTH `match xr with ...` AND `pair_fst_m xr`/`pair_snd_m xr` simultaneously!
            # Let's prove `fork` for `nested` via: `rw [d.name_m]; rw [payloadRec_fork]; ...`!
            # Actually `have h := p_bodies[2]` proves `d_m_with_pair_fst = d_f_with_pair_fst`;
            # if `nested`, `d_m (.fork xl xr)` has `match xr with | leaf => ... | stem pc => ... | fork pl pr => ...`
            # which equals `d_m_with_pair_fst` by `cases xr <;> rfl`!
            self.lines.append(f"theorem {d.name}_f_eq {eb_all} : {lhs_all} = {rhs_all} := by")
            if var_params:
                self.lines.append(f"  revert {' '.join(var_params)}")
            self.lines.append(f"  induction {rv}{using} with")
            self.lines.append(f"  | leaf => {intro_v}exact {p_bodies[0]}")
            self.lines.append(f"  | stem xs ih => {intro_v}exact {p_bodies[1]}")
            if nested:
                self.lines.append(f"  | fork xl xr ihl ihr ihf ihs =>")
                if var_params:
                    self.lines.append(f"    intro {' '.join(var_params)}")
                self.lines.append(f"    have hres := {p_bodies[2]}")
                self.lines.append(f"    unfold {d.name}_f")
                self.lines.append(f"    rw [payloadRec_fork]")
                self.lines.append(f"    cases xr <;> exact hres")
            else:
                self.lines.append(f"  | fork xl xr ihl ihr => {intro_v}exact {p_bodies[2]}")
            self.lines.append("")
        else:
            # Rocq 9: `Fixpoint {d.name}_f ... {struct rv} : Tree := match rv with ... end.`
            f_bodies, p_bodies = [], []
            for tag, subs, _, stages in branches:
                bval = stages[-1][0]
                smap_f = make_sub_map(subs, use_rec_ih=True)
                smap_p = make_sub_map(subs, use_rec_ih=False)
                saved = self.fresh
                fb, _, _, _ = self.emit_fast_and_proof(bval, {}, d, smap_f)
                self.fresh = saved
                _, _, pb, _ = self.emit_fast_and_proof(bval, {}, d, smap_p)
                f_bodies.append(fb)
                p_bodies.append(pb)
            self.lines.append(f"Fixpoint {d.name}_f {fb_all} {{struct {rv}}} : Tree :=")
            self.lines.append(f"  match {rv} with")
            self.lines.append(f"  | TLeaf => {f_bodies[0]}")
            self.lines.append(f"  | TStem xs => {f_bodies[1]}")
            self.lines.append(f"  | TFork xl xr => {f_bodies[2]}")
            self.lines.append("  end.")
            var_params = d.params[r-1:r] if d.varying else after_params
            self.lines.append(f"Lemma {d.name}_f_eq {eb_all} : {lhs_all} = {rhs_all}.")
            self.lines.append("Proof.")
            if var_params:
                self.lines.append(f"  revert {' '.join(var_params)}.")
            if nested:
                self.lines.append(f"  induction {rv} as [| xs ih | xl xr ihl ihr ihf ihs] using payloadInd.")
            else:
                self.lines.append(f"  induction {rv} as [| xs ih | xl ihl xr ihr].")
            intro_v = f"intros {' '.join(var_params)}. " if var_params else ""
            self.lines.append(f"  - {intro_v}exact {p_bodies[0]}.")
            self.lines.append(f"  - {intro_v}exact {p_bodies[1]}.")
            if nested:
                self.lines.append(f"  - {intro_v}pose proof {p_bodies[2]} as hres. destruct xr; exact hres.")
            else:
                self.lines.append(f"  - {intro_v}exact {p_bodies[2]}.")
            self.lines.append("Qed.")
            if d.name == "m_steps_env_go":
                self.lines.append(f"Local Strategy opaque [{d.name}_m {d.name}_f].")
            self.lines.append("")

    def generate(self):
        self.emit_header()
        for d, body in self.collected:
            if d.name == "tree_eq" or d.name in PASS_THROUGH:
                continue
            if d.rec is None:
                self.emit_plain_def(d, body)
            else:
                self.emit_rec_def(d, body)
        end = ["end", f"end {self.out_mod}", "end DispCore", ""] if self.lean else [f"End {self.out_mod}.", ""]
        self.lines.extend(end)
        return "\n".join(self.lines)


def fix_lean_nested_fork(emitter, d, branches, smap_p, p_body, var_params):
    pass


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT.parent / "bin/disp")
    p.add_argument("--min", action="store_true", help="Generate MinFastLift for core/min_kernel.disp")
    p.add_argument("--rocq-only", action="store_true")
    p.add_argument("--lean-only", action="store_true")
    args = p.parse_args()
    if args.min:
        import export_min as em
        core_exp = em.build_min_export(args.compiler)
        tree_mod, lift_mod, out_mod = "MinTree", "MinLift", "MinFastLift"
    else:
        import export_witness as ew
        core_exp = ew.load_core_export(args.compiler)
        tree_mod, lift_mod, out_mod = "KernelTree", "KernelLift", "FastLift"
    collected = collect_lifted_defs(core_exp)
    if not args.lean_only:
        rocq_src = FastEmitter(core_exp, collected, lean=False, tree_mod=tree_mod, lift_mod=lift_mod, out_mod=out_mod).generate()
        (ROOT / f"rocq/{out_mod}.v").write_text(rocq_src)
        print(f"wrote core/rocq/{out_mod}.v ({len(rocq_src.splitlines())} lines)")
    if not args.rocq_only:
        lean_src = FastEmitter(core_exp, collected, lean=True, tree_mod=tree_mod, lift_mod=lift_mod, out_mod=out_mod).generate()
        (ROOT / f"lean/{out_mod}.lean").write_text(lean_src)
        print(f"wrote core/lean/{out_mod}.lean ({len(lean_src.splitlines())} lines)")


if __name__ == "__main__":
    main()
