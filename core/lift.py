"""Symbolically reduce tree applications while building proofs of the reduction.

The printers share a proof term. Lean and Rocq each check it independently.
"""

from dataclasses import dataclass
from functools import cache
import hashlib
import re


def digest(s):
    return hashlib.sha256(s.encode()).hexdigest()


@dataclass(slots=True)
class Stage:
    name: str
    lemma: str = ""
    next: "Stage | None" = None
    go_arity: int = 0
    handler: bool = False
    global_args: tuple = ()
    varying: bool = False


@dataclass(slots=True)
class Value:
    tag: str
    key: str
    args: tuple = ()
    closed: bool = False


@dataclass(slots=True)
class Evidence:
    key: str
    stages: tuple
    args: tuple
    proofs: tuple
    handler: bool = False


@dataclass(slots=True)
class Lambda:
    params: str
    body: object


LEAF = Value("leaf", digest("L"), (), True)


@cache
def literal(node):
    return Value(("leaf", "stem", "fork")[len(node.children)], node.key,
                 tuple(literal(c) for c in node.children), True)


def var(name):
    return Value("var", "v:" + name, (name,))


def construct(*args):
    closed = all(a.closed for a in args)
    tag = "stem" if len(args) == 1 else "fork"
    label = tag[0].upper()
    key = digest(":".join([label, *(a.key for a in args)])) if closed else app_key(label, args)
    return Value(tag, key, args, closed)


def app_key(name, args):
    return name + "(" + ",".join(a.key for a in args) + ")"


def function(stage, args):
    return Value("fn", app_key(stage.name, args), (stage, args))


def numeral(n):
    t = LEAF
    for _ in range(n):
        t = construct(LEAF, t)
    return t


def constant(v):
    return v.tag == "fork" and v.args[0].tag == "leaf"


def constructor(v):
    return v.tag in ("leaf", "stem", "fork")


def lemma_args(args):
    return tuple(x for a in args for x in ((a, *a.proofs) if isinstance(a, Evidence) else (a,)))


class Evaluator:
    def __init__(self):
        self.registry = {}
        self.fresh = 0
        self.reset()

    def reset(self, d=None, prefix=None):
        self.memo = {}
        self.hypotheses = {}
        self.evidence = {}
        self.recursive = d if d and d.rec is not None else None
        self.prefix = prefix
        self.subtrees = {}
        if d:
            self.evidence.update({"v:" + name: ev for name, ev in d.callbacks.items()})
        if d and d.handler:
            self.evidence["v:h"] = Evidence("H:hM", (Stage("hC1"), Stage("hM")), (), ("hh1", "hh2"), handler=True)

    def witness(self, v, handler=False, arity=1):
        known = self.evidence.get(v.key)
        if known:
            return known if handler == known.handler and (handler or len(known.stages) == arity) else None
        if v.tag == "fn":
            stage, args = v.args
        elif v.closed and v.key in self.registry:
            d, args = self.registry[v.key]
            stage = d.stages[len(args)]
        else:
            return None
        # A handler first consumes a unary callback. Ordinary callbacks consume only trees.
        args_proof = lemma_args(args)
        chain, proofs = [], []
        for expected in ((1, 0) if handler else (0,) * arity):
            if not stage.next or stage.handler or stage.go_arity != expected:
                return None
            proofs.append((stage.lemma, *args_proof))
            stage = stage.next
            chain.append(stage)
        if not stage.next:
            key = app_key(("H:" if handler else "M:") + stage.name, args)
            return Evidence(key, tuple(chain), args, tuple(proofs), handler)
        return None

    def advance(self, stage, args, x):
        args = (*args, x)
        if stage.handler or stage.go_arity:
            ev = self.witness(x, stage.handler, stage.go_arity)
            if not ev:
                raise ValueError("missing function evidence for " + stage.name)
            args += (ev,)
        return function(stage.next, args), (stage.lemma, *lemma_args(args))

    def apply(self, f, x):
        key = f.key, x.key
        if key not in self.memo:
            self.memo[key] = self.reduce(f, x)
        return self.memo[key]

    def reduce(self, f, x, top=False):
        ih = self.hypotheses.get((f.key, x.key))
        if ih:
            return ih
        ev = self.evidence.get(f.key)
        if ev:
            if not ev.handler:
                return function(ev.stages[0], (x,)), (ev.proofs[0], x)
            go = self.witness(x)
            if not go:
                raise ValueError("missing evidence for handler argument")
            stage = Stage(ev.stages[0].name, "hh2", ev.stages[1])
            return function(stage, (x, go)), (ev.proofs[0], x, go, go.proofs[0])
        if self.subtrees and f.tag == "fn" and f.args[0] is self.prefix.next:
            if x.key not in self.subtrees:
                raise ValueError("stateful recursion requires a strict subtree")
            stage = self.subtrees[x.key]
            return function(stage, f.args[1]), (f"h2_{x.args[0]}", *f.args[1])
        if f.tag == "fn" and f.args[0].next:
            return self.advance(*f.args, x)
        if f.closed:
            if self.recursive and f.key == self.recursive.value.key:
                if not top:
                    if self.prefix and (self.recursive.varying or x.key == var(self.recursive.params[0]).key):
                        return self.advance(self.prefix, (), x)
                    raise ValueError("recursive call without an induction hypothesis")
            elif f.key in self.registry:
                d, args = self.registry[f.key]
                # A constant combinator must stay reducible when used as data.
                if not constant(f) and (not d.ctor or not constructor(x)):
                    stage = d.stages[len(args)]
                    if not (stage.go_arity or stage.handler) or self.witness(x, stage.handler, stage.go_arity):
                        return self.advance(stage, args, x)
        if f.tag == "sel":
            c, a, b = f.args
            u, p = self.apply(a, x)
            v, q = self.apply(b, x)
            return selection(c, u, v), ("evals_sel_app", p, q)
        if f.tag == "leaf":
            return construct(x), ("evals_leaf", "_")
        if f.tag == "stem":
            return construct(f.args[0], x), ("evals_stem", "_", "_")
        if f.tag != "fork":
            raise ValueError("opaque function " + f.key[:100])
        head, b = f.args
        if head.tag == "leaf":
            return b, ("evals_K", "_", "_")
        if head.tag == "stem":
            u, p = self.apply(head.args[0], x)
            if constant(u):
                return u.args[1], ("evals_S_K", p)
            v, q = self.apply(b, x)
            w, r = self.apply(u, v)
            return w, ("evals_S", p, q, r)
        if head.tag != "fork":
            raise ValueError("opaque fork head " + head.key[:100])
        left, stem = head.args
        if left.tag == stem.tag == b.tag == "leaf":
            return x, ("evals_I", "_")
        if x.tag == "leaf":
            return left, ("evals_triage_leaf", "_", "_", "_")
        if x.tag == "stem":
            v, p = self.apply(stem, x.args[0])
            return v, ("evals_triage_stem", p)
        if x.tag == "fork":
            u, p = self.apply(b, x.args[0])
            v, q = self.apply(u, x.args[1])
            return v, ("evals_triage_fork", p, q)
        if constant(stem) and constant(b) and constant(b.args[1]) and stem.args[1].key == b.args[1].args[1].key:
            return selection(x, left, stem.args[1]), ("evals_sel", "_", "_", "_")
        n = self.fresh
        self.fresh += 1
        c, u, w = f"xc{n}", f"xu{n}", f"xw{n}"
        s, ps = self.apply(stem, var(c))
        a, pa = self.apply(b, var(u))
        y, py = self.apply(a, var(w))
        key = f"tri({left.key},{c}.{s.key},{u}.{w}.{y.key},{x.key})"
        result = Value("tri", key, (left, Lambda(c, s), Lambda(u + " " + w, y), x))
        return result, ("evals_triT", Lambda(c, ps), Lambda(u, pa), Lambda(u + " " + w, py))


def selection(*args):
    return Value("sel", app_key("sel", args), args)


RESERVED = set("fun at end in fix as do return match with open from then else if let Type Prop Set next".split())
INLINE = set("""test triage select cond_t cond_f cond pair and or not wait omega fix succ cons
                v_conc v_sym v_call Ops_mk_req eff_pure eff_op eff_val eff_op_val eff_op_k perform
                Eq Sigma Pi Universe W Pair Fn Any Empty sup""".split())
SKIP = set("seal b_as_apply Sigma_h Bool Ty.v_fn eff_bind peel eff_map_op handle_prism".split())
CTORS = set("is_leaf is_stem is_fork pair_fst pair_snd".split())


def identifier(p):
    return "u" + p if p.startswith("_") else p + "_" if p in RESERVED else p


def callback(name, arity):
    """A goN parameter has N curried applications, each with its own EvalsTo proof."""
    proofs = tuple("h" + name + (str(i) if arity > 1 else "") for i in range(1, arity + 1))
    stages = [Stage(name + "M")]
    for i in reversed(range(1, arity)):
        stages.insert(0, Stage(f"{name}C{i}", proofs[i], stages[0]))
    return Evidence("M:" + name + "M", tuple(stages), (), proofs)


class Definition:
    def __init__(self, name, node, params, rec):
        self.name = name
        self.value = literal(node)
        self.params = list(map(identifier, params))
        self.handler = self.params[0] == "h"
        self.callbacks = {p: callback(p, int(m[1] or 1)) for p in self.params
                          if (m := re.fullmatch(r"go([1-9]\d*)?(?:_.*)?", p))}
        # In a binary fold the state can change at each strict subtree.
        self.varying = rec == 1 and len(params) == 2 and not self.handler and not self.callbacks
        self.rec = rec
        self.ctor = name in CTORS
        self.stages = []
        for i in range(len(params), -1, -1):
            label = f"{name}_m" if i == len(params) else "t_" + name if not i else f"{name}_c{i}"
            cb = self.callbacks.get(self.params[i]) if i < len(params) else None
            stage = Stage(label, f"{name}_l{i+1}", self.stages[0] if self.stages else None,
                          len(cb.stages) if cb else 0, i == 0 and self.handler)
            self.stages.insert(0, stage)


def definitions(export):
    rec_arg = {"eff_engine": 1, "check_module_go": 1, "mod_walk": 1}
    explicit = {"tree_eq": (["a", "b"], 0), "stack_caps": (["row"], 0), "stack_of_row": (["row"], None)}
    for key in "proj_pure proj_pi proj_univ proj_ind proj_w".split():
        explicit[key] = (["op"], None)
    handlers = "h_fail H_PURE H_BASE H_IND H_FULL H_ELIM".split()
    excluded = INLINE | SKIP
    if export.ext:
        handlers += ["h_ext_core", *(k for k in export.defs if k.startswith("H_"))]
        excluded |= set("""ext_ty SubUniv SubMahlo SetUniv GrothUniv ext_pf ext_pf0 ext_pf1 ext_pf2
                           ext_op_close_pf h_fail handle_ext check_power""".split())
    for key in handlers:
        explicit[key] = (["go", "frame"], None)
    for k, spec in export.methods.items():
        explicit.setdefault(k.replace(".", "_"), spec)
    for k, node in (export.core | export.defs).items():
        name = k.replace(".", "_")
        if name in excluded:
            continue
        if name in explicit:
            params, rec = explicit[name]
        else:
            m = re.search(r"^[ \t]*(?:raw\s+)?(rec\s+)?" + re.escape(name) +
                          r"(?:\s*:[^:=\n]+)?\s*:=\s*\{([^}]*)\}\s*=>", export.source, re.M)
            if not m:
                continue
            params = [s.strip() for s in m[2].split(",") if s.strip()]
            rec = rec_arg.get(name, 0) if m[1] else None
        if params:
            yield Definition(name, node, params, rec), export.ext and k in export.core


def app(*args):
    return "(" + " ".join(args) + ")" if len(args) > 1 else args[0]


def spaced(*args):
    return " ".join(x for x in args if x)


def bind(names):
    return f"({' '.join(names)} : Tree)" if names else ""


def arguments(d, count, lemma=False):
    args = []
    for i, name in enumerate(d.params[:count]):
        args.append(name)
        if i == 0 and d.handler:
            args.extend(["hC1", "hM", "hh1", "hh2"] if lemma else ["hC1", "hM"])
        elif name in d.callbacks:
            cb = d.callbacks[name]
            args.extend(s.name for s in cb.stages)
            if lemma:
                args.extend(cb.proofs)
    return args


def local(d, j, sub):
    return ("m" if j == len(d.params) else f"c{j}") + "_" + sub


def cases(ev, d, base):
    r, n = d.rec, len(d.params)
    prefix = arguments(d, r)
    base_key = d.value.key
    if r:
        args = []
        for p in d.params[:r]:
            v = var(p)
            args.append(v)
            if v.key in ev.evidence:
                args.append(ev.evidence[v.key])
        base_key = function(d.stages[r], tuple(args)).key
    result = []
    for tag, subs, pattern in [("leaf", [], LEAF), ("stem", ["xs"], construct(var("xs"))),
                               ("fork", ["xl", "xr"], construct(var("xl"), var("xr")))]:
        ev.reset(d, d.stages[0] if r else None)
        for sub in subs:
            stage = None
            for j in range(n, r, -1):
                head = (d.stages[j].name, *prefix, sub)
                stage = Stage(local(d, j, sub), f"h{j+1}_{sub}", stage, global_args=head, varying=d.varying)
            if d.varying:
                ev.subtrees[var(sub).key] = stage
            else:
                ev.hypotheses[base_key, var(sub).key] = (function(stage, ()), f"h{r+1}_{sub}")
        cur = base
        stages = []
        for x in [pattern, *map(var, d.params[r+1:])]:
            ev.memo.clear()
            cur, proof = ev.reduce(cur, x, True)
            stages.append((cur, proof))
        result.append((tag, subs, pattern, stages))
    return result


class Printer:
    def __init__(self, export, lean):
        self.lean = lean
        self.fa = "∀" if lean else "forall"
        self.arrow = " → " if lean else " -> "
        self.conj = " ∧ " if lean else " /\\ "
        self.ctors = ("Tree.leaf", "Tree.stem", "Tree.fork") if lean else ("TLeaf", "TStem", "TFork")
        self.module = export.module + "Lift"
        self.names = {node.key: ref for node, ref in export.reuse.items() if node.size > 16}
        for name, node, alias in export.items:
            if node.size > 16 and not alias:
                self.names.setdefault(node.key, ("ExtTree." if export.ext else "") + name)
        modules = (["KernelTree", "KernelLift"] if export.ext else []) + [export.module + "Tree"]
        self.lines = ["/-" if lean else "(*", "  AUTO-GENERATED BY `core/export.py` (`core/lift.py`) — DO NOT EDIT BY HAND.",
                      f'  One host function ("model") per compiled `{export.label}` definition, with a checked',
                      "  derivation that the exported tree computes it."]
        imports = ["Tree", *modules, "Lift"]
        if lean:
            self.lines.extend(["-/", *("import " + m for m in imports), "", "set_option maxRecDepth 100000",
                               "set_option linter.unusedVariables false", "set_option maxHeartbeats 0", "",
                               "namespace DispCore", "namespace " + self.module, "open " + " ".join(modules), ""])
        else:
            self.lines.extend(["*)", "From DispCore Require Import " + " ".join(imports) + ".",
                               "Import " + " ".join(modules) + ".", 'Set Warnings "-non-recursive".', "",
                               "Module " + self.module + ".", ""])

    def output(self):
        end = ["end " + self.module, "end DispCore"] if self.lean else ["End " + self.module + "."]
        return "\n".join([*self.lines, *end, ""])

    def render(self, obj, global_names=False):
        if isinstance(obj, str):
            return obj
        if isinstance(obj, Lambda):
            return f"(fun {obj.params} => {self.render(obj.body, global_names)})"
        if isinstance(obj, tuple):
            return app(*(self.render(a, global_names) for a in obj))
        if isinstance(obj, Evidence):
            return " ".join(self.render(function(s, obj.args), global_names) for s in obj.stages)
        if obj.tag == "var":
            return obj.args[0]
        if obj.tag == "fn":
            stage, args = obj.args
            if global_names and stage.varying:
                fn, _, sub = stage.global_args
                return app(fn, self.render(args[0], True), sub)
            head = stage.global_args if global_names and stage.global_args else (stage.name,)
            return app(*head, *(self.render(a, global_names) for a in args))
        if obj.closed:
            n, t = 0, obj
            while constant(t):
                n += 1
                t = t.args[1]
            if t.tag == "leaf":
                if n > 8:
                    return f"(natToTree {n})"
            elif obj.key in self.names:
                return self.names[obj.key]
        op = {"sel": "selT", "tri": "triT"}.get(obj.tag)
        return app(op or self.ctors[len(obj.args)], *(self.render(a, global_names) for a in obj.args))

    def binders(self, d, count, lemma=False):
        arrow, fa = self.arrow, self.fa
        terms = []
        for i, name in enumerate(d.params[:count]):
            terms.append(bind([name]))
            if i == 0 and d.handler:
                c = f"Tree{arrow}(Tree{arrow}Tree){arrow}Tree"
                terms.extend([f"(hC1 : {c})", f"(hM : {c}{arrow}Tree)"])
                if lemma:
                    intro = f"{fa} go goM, ({fa} r, EvalsTo go r (goM r)){arrow}"
                    terms.extend([f"(hh1 : {intro}EvalsTo h go (hC1 go goM))",
                                  f"(hh2 : {intro}{fa} fr, EvalsTo (hC1 go goM) fr (hM go goM fr))"])
            elif name in d.callbacks:
                cb = d.callbacks[name]
                for j, stage in enumerate(cb.stages, 2):
                    terms.append(f"({stage.name} : {arrow.join(['Tree'] * j)})")
                if lemma:
                    prev, xs = name, []
                    for stage, proof in zip(cb.stages, cb.proofs):
                        x = f"r{len(xs)}" if len(cb.stages) > 1 else "r"
                        xs.append(x)
                        cur = app(stage.name, *xs)
                        terms.append(f"({proof} : {fa} {' '.join(xs)}, EvalsTo {prev} {x} {cur})")
                        prev = cur
        return " ".join(terms)

    def lemma(self, name, binders, statement, proof):
        if self.lean:
            self.lines.append(f"theorem {name} {binders} : {statement} :=\n  {proof}")
        else:
            self.lines.append(f"Lemma {name} {binders} : {statement}.\nProof. exact {proof}. Qed.")
        self.lines.append("")

    def plain(self, d, i, value, proof):
        name = d.stages[i+1].name
        start = app(d.stages[i].name, *arguments(d, i))
        end = app(name, *arguments(d, i+1))
        stmt = f"EvalsTo {start} {d.params[i]} {end}"
        keyword, suffix = ("def", "") if self.lean else ("Definition", ".")
        self.lines.append(f"{keyword} {name} {self.binders(d, i+1)} : Tree :=\n  {self.render(value)}{suffix}")
        self.lemma(d.stages[i].lemma, self.binders(d, i+1, True), stmt, self.render(proof))

    def quantified(self, params, stmt):
        return f"{self.fa} {bind(params)}, {stmt}" if params else stmt

    def case_lemma(self, d, case):
        r, n = d.rec, len(d.params)
        tag, subs, pattern, stages = case
        base = app(d.stages[r].name, *arguments(d, r))
        hypotheses = []
        for sub in subs:
            for j in range(r+1, n+1):
                ty = self.arrow.join(["Tree"] * (2 if d.varying else j-r))
                hypotheses.append(f"({local(d, j, sub)} : {ty})")
            prev = base
            for j in range(r+1, n+1):
                qs = d.params[:r] if d.varying else d.params[r+1:j]
                cur = app(local(d, j, sub), *qs)
                stmt = self.quantified(qs, f"EvalsTo {prev} {sub if d.varying or not qs else qs[-1]} {cur}")
                hypotheses.append(f"(h{j}_{sub} : {stmt})")
                prev = cur
        prev = base
        goals, proofs = [], []
        for j, (v, p) in enumerate(stages, r+1):
            qs = d.params[r+1:j]
            arg = qs[-1] if qs else self.render(pattern)
            cur = self.render(v)
            goals.append("(" + self.quantified(qs, f"EvalsTo {prev} {arg} {cur}") + ")")
            proofs.append(self.render(Lambda(" ".join(qs), p) if qs else p))
            prev = cur
        params = spaced(self.binders(d, r, True), bind(subs), *hypotheses)
        stmt = f"{d.name}_case_{tag} {params} :\n    {self.conj.join(goals)}"
        if self.lean:
            proof = proofs[0] if len(proofs) == 1 else "⟨" + ", ".join(proofs) + "⟩"
            self.lines.append(f"theorem {stmt} :=\n  {proof}")
        else:
            self.lines.append(f"Lemma {stmt}.\nProof.")
            if len(proofs) > 1:
                holes = "(conj _ " * (len(proofs)-1) + "_" + ")" * (len(proofs)-1)
                self.lines.append(f"  refine {holes}.")
            self.lines.extend(f"  - exact {p}." for p in proofs)
            self.lines.append("Qed.")
        self.lines.append("")

    def recursive_models(self, d, branches):
        r, n = d.rec, len(d.params)
        rv = d.params[r]
        bodies = [[self.render(b[3][i][0], True) for b in branches] for i in range(n-r)]
        mutual = any("(" + s.name + " " in body for i, bs in enumerate(bodies, r+1)
                     for body in bs for s in d.stages[i+1:])
        if mutual and self.lean:
            self.lines.append("mutual")
        for j, bs in enumerate(bodies, r+1):
            nm = d.stages[j].name
            params = spaced(self.binders(d, r), bind(d.params[r:j]))
            if self.lean:
                head = f"def {nm} {params}"
                patterns = (".leaf", ".stem xs", ".fork xl xr")
            else:
                keyword = "with" if mutual and j > r+1 else "Fixpoint"
                head = f"{keyword} {nm} {params} {{struct {rv}}}"
                patterns = ("TLeaf", "TStem xs", "TFork xl xr")
            self.lines.append(f"{head} : Tree :=\n  match {rv} with")
            self.lines.extend(f"  | {pat} => {b}" for pat, b in zip(patterns, bs))
            if not self.lean:
                self.lines.append("  end" if mutual and j < n else "  end.")
            if not mutual:
                self.lines.append("")
        if mutual:
            if self.lean:
                self.lines.append("end")
            self.lines.append("")

    def induction(self, d, branches):
        r, n = d.rec, len(d.params)
        rv = d.params[r]
        prefix = arguments(d, r)
        lemma_prefix = arguments(d, r, True)
        binders = self.binders(d, r, True)

        def parts(h):
            for j in range(n-r):
                last = j == n-r-1
                if self.lean:
                    yield h if last else h + ".1"
                    h += ".2"
                else:
                    yield h if last else "(proj1 " + h + ")"
                    h = "(proj2 " + h + ")"

        def invoke(branch, *hypotheses):
            tag, subs, _, _ = branch
            args = [*lemma_prefix, *subs]
            for sub, ih in zip(subs, hypotheses):
                if d.varying:
                    args.append(f"(fun s => {d.stages[-1].name} s {sub})")
                else:
                    args.extend(app(stage.name, *prefix, sub) for stage in d.stages[r+1:])
                args.extend(parts(ih))
            return app(f"{d.name}_case_{tag}", *args)

        statements, full = [], []
        prev = app(d.stages[r].name, *prefix)
        for j in range(r+1, n+1):
            qs = d.params[r+1:j]
            cur = app(d.stages[j].name, *prefix, rv, *qs)
            stmt = f"EvalsTo {prev} {d.params[j-1]} {cur}"
            statements.append(stmt)
            full.append("(" + self.quantified(qs, stmt) + ")")
            prev = cur
        label = f"{d.name}_lift"
        conclusion = f"{label} {binders} : {self.fa} {rv} : Tree,\n    {self.conj.join(full)}"
        calls = [invoke(branches[0]), invoke(branches[1], "ih"), invoke(branches[2], "ihl", "ihr")]
        if self.lean:
            generalize = f" generalizing {prefix[0]}" if d.varying else ""
            self.lines.extend([f"theorem {conclusion} := by", f"  intro {rv}", f"  induction {rv}{generalize} with",
                               f"  | leaf => exact {calls[0]}", f"  | stem xs ih => exact {calls[1]}",
                               f"  | fork xl xr ihl ihr => exact {calls[2]}"])
        else:
            step = f"induction {rv} as [| xs ih | xl ihl xr ihr]"
            if d.varying:
                step = f"intro {rv}. revert {prefix[0]}. {step}; intro {prefix[0]}"
            self.lines.extend([f"Lemma {conclusion}.", "Proof.", f"  {step}.",
                               *(f"  - exact {call}." for call in calls), "Qed."])
        self.lines.append("")
        projections = parts(app(label, *lemma_prefix, rv))
        for j, (stmt, proj) in enumerate(zip(statements, projections), r+1):
            params = spaced(binders, bind(d.params[r:j]))
            self.lemma(f"{d.name}_l{j}", params, stmt, app(proj, *d.params[r+1:j]))


def generate(export):
    # The packed table is topological, including deeply nested literal trees.
    for node in export.nodes[1:]:
        literal(node)
    printers = [Printer(export, lean) for lean in (True, False)]
    ev = Evaluator()
    numerals = dict(re.findall(r"^[ \t]*(?:raw\s+)?(?:let\s+)?([A-Z][A-Z0-9_]*)(?:\s*:[^:=\n]+)?\s*:=\s*(\d+)\b",
                               export.source, re.M))
    for d, imported in definitions(export):
        if d.value.key in ev.registry:
            continue
        if not imported:
            ev.reset(d)
            cur = d.value
            for i in range(len(d.params) if d.rec is None else d.rec):
                ev.memo.clear()
                cur, proof = ev.reduce(cur, var(d.params[i]), True)
                for printer in printers:
                    printer.plain(d, i, cur, proof)
            if d.rec is not None:
                branches = cases(ev, d, cur)
                for printer in printers:
                    for branch in branches:
                        printer.case_lemma(d, branch)
                    printer.recursive_models(d, branches)
                    printer.induction(d, branches)
        ev.registry[d.value.key] = (d, ())
        if d.rec == 0 and len(d.params) >= 2 and not d.callbacks and not d.handler:
            for match in re.findall(r"\b" + re.escape(d.name) + r"\((\d+|[A-Z][A-Z0-9_]*),", export.source):
                n = match if match.isdigit() else numerals.get(match)
                if n is not None:
                    arg = numeral(int(n))
                    closure, _ = Evaluator().apply(d.value, arg)
                    ev.registry.setdefault(closure.key, (d, (arg,)))
    return tuple(p.output() for p in printers)
