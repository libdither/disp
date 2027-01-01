"""Construct a relational proof term for each lifted handler, shared by Lean and Rocq.

Infer the argument relations from the flat model. The proof assistants check
that each side reduces to its own exported definition, including bucket routing.
"""

import argparse
import re
from itertools import zip_longest
from pathlib import Path

# V is literal tree equality. E relates physical stores. Contexts and
# frames pair a store with an identical nonce and request payload.
V, E = "V", "E"
C = (E, V)
F = (C, V)
FST, SND, FORK = "pair_fst_m", "pair_snd_m", "Tree.fork"


def parse(s):
    tokens = iter(re.findall(r"\(|\)|[^\s()]+", s))

    def term(token):
        if token is None or token == ")":
            raise ValueError("expected a lifted expression")
        if token != "(":
            return token
        items = []
        while (token := next(tokens, None)) != ")":
            if token is None:
                raise ValueError("unclosed application in lifted expression")
            items.append(term(token))
        if not items:
            raise ValueError("empty application in lifted expression")
        return tuple(items)

    result = term(next(tokens, None))
    if next(tokens, None) is not None:
        raise ValueError("trailing tokens in lifted expression")
    return result


def app(f, *args):
    return "(" + " ".join([f, *args]) + ")"


def rel(k):
    if k == C:
        return "C"
    if k == F:
        return "F"
    return app("P", *(rel(z) for z in k)) if isinstance(k, tuple) else k


def proof(name, args, body, known, rocq):
    def atom(s):
        if re.fullmatch(r"n\d+|t_\w+", s):
            return "FlatTree." + s
        return s

    def word(s):
        if rocq:
            return {"Tree.leaf": "TLeaf", "Tree.stem": "TStem", "Tree.fork": "TFork"}.get(s, s)
        return s

    def var(n):
        if n == "goM":
            return "Callback V E" if name == "Ops_decompose_m" else "Callback F V"
        if n in ("env", "next_", "before"):
            return E
        return {"ctx": C, "frame": F}.get(n, V)

    rec = body.startswith("match ")
    params = {}
    bindings = []
    for i, n in enumerate(args):
        if n == "go":
            continue
        k = var(n)
        ty = ("(Tree -> Tree)" if rocq else "(Tree → Tree)") if n == "goM" else "Tree"
        bindings.append(f"{{l{i} r{i} : {ty}}} (h{i} : {rel(k)} l{i} r{i})")
        params[n] = (k, "h" + str(i))

    def ih(*args):
        return app("ih", *(("_ _ " if rocq else "") + a for a in args))

    # Return the result relation and a proof that the two expressions satisfy it.
    def expression(tree):
        if isinstance(tree, str):
            return params.get(tree, (V, app("same", word(atom(tree)))))
        if name == "run_ctor_m" and tree == (FORK, ("Tree.stem", "Tree.leaf"), "Tree.leaf"):
            return E, "emptyHistory"
        op, *xs = tree
        if op == "natToTree":
            return V, app("same", app(op, *xs))
        if op == "goM":
            _, val = expression(xs[0])
            return (E if name == "Ops_decompose_m" else V), app("call", params[op][1], val)
        if op == "Ops_decompose_m":
            cb = xs[1]
            k = (
                ih(*(expression(q)[1] for q in cb[2:]))
                if name == "Ops_learn_sequence_base_m"
                else app(
                    ("@r_" if rocq else "r_") + cb[0],
                    *(("_ _ " if rocq else "") + expression(q)[1] for q in cb[1:]),
                )
            )
            return E, app("r_" + op, k, *(expression(q)[1] for q in xs[2:]))
        # A flat environment is a pruning bit followed by an ordered log.
        # Consecutive inline writes may be fused into a single constructor.
        if op == FORK and isinstance(xs[1], tuple):
            tail = xs[1]
            entries = []
            while tail[0] == FORK:
                entries.append(tail[1])
                tail = tail[2]
                if not isinstance(tail, tuple):
                    break
            if isinstance(tail, tuple) and tail[0] == SND and expression(tail[1])[0] == E:
                env = tail[1]
                value = expression(env)[1]
                if xs[0] == "Tree.leaf" and not entries:
                    return E, app("prune", value)
                if xs[0] == (FST, env):
                    if not entries:
                        raise ValueError("expected an inline store write")
                    for ent in reversed(entries):
                        value = app("recordEntry", value, expression(ent)[1])
                    return E, value
        if op == "Env_push_fact_m":
            op = "push"
        if op in known and op != "Ops_split_facts_m":
            return known[op], app("r_" + op, *(expression(q)[1] for q in xs if q != "go"))
        if op == name:
            return (
                E
                if name
                in (
                    "Ops_invert_base_m",
                    "Ops_split_facts_m",
                    "Ops_learn_sequence_base_m",
                    "Ty_import_product_m",
                )
                else V
            ), ih(*(expression(q)[1] for q in xs[1:]))
        ks, ps = zip(*(expression(q) for q in xs))
        if op in (FST, SND) and ks[0] != V:
            if ks[0] == E:
                return (V, app("readFlag", ps[0])) if op == FST else ("log", ps[0])
            return ks[0][int(op == SND)], app("first" if op == FST else "second", *ps)
        if op == "Ops_split_facts_m":
            if ks[0] == "log":
                return E, app("splitInput", ("(@r_" + op + ")" if rocq else "r_" + op), *ps)
            return E, app("r_" + op, *ps)
        if op == FORK and ks != (V, V):
            return ks, app("pack", *ps)
        if op == "selT":
            if ks[1] != ks[2]:
                raise ValueError(f"{name}: branches have different relations {ks[1:]}")
            return ks[1], app("pick", *ps)
        if op == "project_changes_m":
            return V, app("substLog" if xs[1] == "Tree.leaf" else "eqLog", ps[0])
        if op == "valid_ancestors_m":
            return E, app("anc", *ps[1:])
        rules = {
            "env_has_pair_m": "hasPair",
            "env_lookup_tagged_m": "lookup",
            "resolve_head_m": "resolve",
            "deep_resolve_m": "deep",
            "env_has_univ_le_m": "univ",
            "check_eq_go_m": "compare",
            "m_step_env_m": "step",
            "push": "recordEntry",
        }
        if op in rules and ks[0] != V:
            return (E if op == "push" else V), app(rules[op], *ps)
        if any(k != V for k in ks):
            raise ValueError(f"{name}: no rule for {op} with argument relations {ks}")
        return V, app("lift" + str(len(ps)), word(op), *ps)

    # Handler code is opaque to dispatch. Only the callback function matters.
    def side(left):
        vals = ["Tree.leaf" if n == "go" else ("l" if left else "r") + str(i) for i, n in enumerate(args)]
        return app(("" if left else "FlatLift.") + name, *map(word, vals))

    lines = []
    if rec:
        branches = re.split(r"\n  \| [^\n]*? => ", body)[1:]
        if len(branches) != 3:
            raise ValueError(f"{name}: expected three tree cases, found {len(branches)}")
        terms = [expression(parse(s)) for s in branches]
        out = terms[0][0]
        if any(k != out for k, _ in terms):
            raise ValueError(f"{name}: tree cases have different result relations")
    else:
        out, term = expression(parse(body))
    title = ("Lemma " if rocq else "theorem ") + "r_" + name + " "
    result = rel(out) + " " + side(True) + " " + side(False)
    if rec:
        title += bindings[0] + " : " + ("forall " if rocq else "∀ ") + " ".join(bindings[1:]) + ", " + result
        intro = " ".join(f"l{i} r{i} h{i}" for i in range(1, len(args)))
        if rocq:
            lines = [
                title + ".",
                "Proof.",
                f"  destruct h0. induction l0 as [|xs ih|xl il xr ih]; intros {intro}.",
            ]
            lines += [f"  - exact {p}." for _, p in terms] + ["Qed."]
        else:
            lines = [title + " := by", "  cases h0", "  induction l0 with"]
            for pat, (_, p) in zip(["leaf", "stem xs ih", "fork xl xr il ih"], terms):
                lines.extend([f"  | {pat} =>", f"    intro {intro}", f"    exact {p}"])
    else:
        title += " ".join(bindings) + " : " + result
        lines = [title + ".", "Proof. exact " + term + ". Qed."] if rocq else [title + " :=", "  " + term]
    known[name] = out
    return "\n".join(lines) + "\n"


def check_headers(language, headers, parsed):
    seen = set()
    for i, (expected, actual) in enumerate(zip_longest(headers, parsed), 1):
        if expected != actual:
            raise ValueError(f"{language} declaration {i}: expected {expected}, parsed {actual}")
        if expected in seen:
            raise ValueError(f"duplicate {language} declaration: {expected}")
        seen.add(expected)


def produce(s, rocq):
    out = [ROCQ_HEAD if rocq else LEAN_HEAD]
    known = {}
    # Check the full set of model headers independently of the body parser.
    headers = re.findall(r"^\s*def\s+(\w+_m)\b", s, re.MULTILINE)
    models = re.findall(r"^def +(\w+_m) +([^\n]+?) : Tree :=\n  (.*?)(?=\n\S|\n\n)", s, re.DOTALL | re.MULTILINE)
    check_headers("Lean", headers, (n for n, _, _ in models))
    for n, header, body in models:
        args = [x for names in re.findall(r"\((\w+(?: \w+)*) : Tree", header) for x in names.split()]
        if n == "only_descendants_m":
            known[n] = V
            out.append(ROCQ_DESCENDANTS if rocq else LEAN_DESCENDANTS)
            continue
        if n in ["env_has_univ_le_m", "valid_ancestors_m", "Env_push_fact_m"]:
            continue
        # Constructor evaluation starts from the physical empty store, even
        # though none of these functions has an explicit store parameter.
        constructor = n in {"run_ctor_m", "construct_ty_m", "Ops_children_m", "Ops_w_step_goal_m"}
        if (
            constructor
            or n == "m_steps_env_go_m"
            or (known and ("ctx" in args or "env" in args or "frame" in args))
        ):
            try:
                out.append(proof(n, args, body.strip(), known, rocq))
            except (ValueError, KeyError, IndexError, TypeError) as exc:
                raise ValueError(f"cannot pair {n}: {exc}") from exc
        if n == "dispatch_row_m":
            break
    missing = {"passed_m", "Ty_assume_verified_m", "dispatch_row_m"} - known.keys()
    if missing:
        raise ValueError("missing paired proofs for " + ", ".join(sorted(missing)))
    if not rocq:
        out.append("end DispCore.Paired\n")
    return "\n".join(out), {name.removesuffix("_m") for name in known}


LEAN_HEAD = """import Paired
namespace DispCore.Paired
open KernelTree KernelLift SoundStore
set_option maxRecDepth 100000
set_option maxHeartbeats 5000000
set_option linter.unusedVariables false
theorem emptyHistory : E bucketStore.empty flatStore.empty := SameHistory.empty
"""

ROCQ_HEAD = """From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift Store Model Proofs StoreReplay Replay FlatTree FlatLift Paired.
Import KernelTree KernelLift.
Lemma emptyHistory : E (initial bucketStore) (initial flatStore).
Proof. constructor. Qed.
"""

LEAN_DESCENDANTS = """theorem r_only_descendants_m {a b : Tree} (i : V a b) {x y : Tree} (h : E x y) {c d : Tree} (j : V c d) :
    V (only_descendants_m a x c) (FlatLift.only_descendants_m b y d) := by
  cases i; cases j
  have desc (w) := r_descendant_of_m h (same c) (same w)
  unfold V at desc ⊢
  induction a using payloadInd with
  | leaf | stem => rfl
  | fork l r il ir iu iw =>
    rw [only_descendants_m, FlatLift.only_descendants_m]
    cases r <;> simp only [triT, id] at iu iw <;>
      simp only [desc, ir, iu, iw] <;> rfl
"""

ROCQ_DESCENDANTS = """Lemma r_only_descendants_m {a b} (i : V a b) {x y} (h : E x y) {c d} (j : V c d) :
    V (only_descendants_m a x c) (FlatLift.only_descendants_m b y d).
Proof.
  destruct i, j. unfold V.
  assert (desc : forall w, descendant_of_m x c w = FlatLift.descendant_of_m y c w)
    by (intro w; exact (r_descendant_of_m h (same c) (same w))).
  induction a as [|z iz|l r il ir iu iw] using payloadInd; try reflexivity.
  cbn [only_descendants_m FlatLift.only_descendants_m].
  destruct r; cbn [triT] in iu, iw; rewrite desc, ?ir, ?iu, ?iw; reflexivity.
Qed.
"""

# Share the store-independent recursive definitions. In Lean two separately
# elaborated recursive definitions need not be definitionally equal. Both lift
# proofs still have to compute these functions from their own actual trees.
SHARED = [
    "Nat",
    "tree_eq",
    "nat_le",
    "env_lookup_tagged",
    "env_has_pair",
    "resolve_head",
    "subst_val",
    "deep_resolve",
    "subterm",
    "compare_val",
    "m_deliver_go",
    "v_wf",
    "row_has",
    "env_has_univ_le",
    "returns_bool",
    "eff_engine",
    "row_subset",
    "pair_fst",
    "pair_snd",
]


def lean_companion(s):
    s = s.replace("import Tree\n", "import Tree\nimport KernelLift\n")
    names = "|".join(SHARED)
    return re.sub(
        r"^def ((?:" + names + r")_(?:m|c\d+)) .*?\n(?=\S|\n)",
        r"abbrev \1 := KernelLift.\1\n",
        s,
        flags=re.DOTALL | re.MULTILINE,
    )


def rocq_companion(s, handlers):
    # Reuse the actual checked lifts of store-independent functions. Repeating
    # those fixpoints makes conversion expand entire nested evaluations in Rocq.
    local = handlers | {
        "env_lookup_memo",
        "check_eq_go",
        "m_step_env",
        "Env_push_fact",
        "valid_ancestors",
        "project_changes",
        "cert_walk_th",
        "core_theory",
        "cert_walk",
        "check_cert",
        "H_FULL",
        "H_ELIM",
        "check_eff",
    }
    units = re.split(r"(?=^(?:Lemma |Definition |Fixpoint |End FlatLift\.))", s, flags=re.MULTILINE)
    if not units[-1].startswith("End FlatLift."):
        raise ValueError("missing end of Rocq FlatLift module")
    headers = re.findall(r"^\s*(?:Lemma|Definition|Fixpoint)\s+(\w+)\b", s, re.MULTILINE)
    names = [unit.split(None, 2)[1] for unit in units[1:-1]]
    check_headers("Rocq", headers, names)
    missing = {base + "_m" for base in local} - set(names)
    if missing:
        raise ValueError("missing Rocq models: " + ", ".join(sorted(missing)))
    head = units[0].replace("Tree FlatTree Lift.", "Tree FlatTree Lift KernelLift.")
    head = head.replace("Import FlatTree.", "Import FlatTree KernelLift.")
    kept = []
    for name, unit in zip(names, units[1:-1]):
        base = re.sub(r"_(?:m|c\d+|l\d+|case_.*|lift)$", "", name)
        if base in local:
            kept.append(unit)
    return head + "".join(kept) + units[-1]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("flat", type=Path, help="directory containing the independent flat proof exports")
    parser.add_argument("out", type=Path)
    args = parser.parse_args()

    def read(lang, filename):
        raw = (args.flat / lang / filename).read_text()
        return raw.replace("KernelTree", "FlatTree").replace("KernelLift", "FlatLift")

    # Both printers consume one application tree. The models emitted by
    # lift.py use fully parenthesized prefix applications in the Lean export.
    model = lean_companion(read("lean", "KernelLift.lean"))
    for lang, ext in [("lean", "lean"), ("rocq", "v")]:
        dest = args.out / lang
        dest.mkdir(parents=True, exist_ok=True)
        terms, handlers = produce(model, lang == "rocq")
        lift = model if lang == "lean" else rocq_companion(read(lang, "KernelLift.v"), handlers)
        (dest / f"FlatTree.{ext}").write_text(read(lang, f"KernelTree.{ext}"))
        (dest / f"FlatLift.{ext}").write_text(lift)
        (dest / f"Handlers.{ext}").write_text(terms)


if __name__ == "__main__":
    main()
