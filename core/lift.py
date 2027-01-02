"""Symbolically reduce tree applications while building proofs of the reduction.

The printers share a proof term. Lean and Rocq each check it independently.
"""

from collections import Counter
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
    go: bool = False
    handler: str = ""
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


def supplied(args):
    """The number of object arguments, not counting their evidence."""
    return sum(not isinstance(a, Evidence) for a in args)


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
            for name in d.callbacks:
                self.evidence["v:" + name] = Evidence("M:" + name + "M", (Stage(name + "M"),), (), ("h" + name,))
        if d and d.handler:
            c1, m, l1, l2 = d.handler_names
            self.evidence["v:" + d.params[0]] = Evidence("H:" + m, (Stage(c1), Stage(m)), (), (l1, l2))

    def witness(self, v, handler=""):
        known = self.evidence.get(v.key)
        if known and len(known.stages) == (2 if handler else 1):
            return known
        if v.tag == "fn":
            stage, args = v.args
        elif v.closed and v.key in self.registry:
            d, args = self.registry[v.key]
            stage = d.stages[supplied(args)]
        else:
            return None
        nxt = stage.next
        la = lemma_args(args)
        if handler:
            if stage.go == (handler == "h") and nxt and nxt.next and not nxt.next.next:
                key = app_key("H:" + nxt.next.name, args)
                return Evidence(key, (nxt, nxt.next), args, ((stage.lemma, *la), (nxt.lemma, *la)))
        elif nxt and not nxt.next:
            return Evidence(app_key("M:" + nxt.name, args), (nxt,), args, ((stage.lemma, *la),))
        return None

    def advance(self, stage, args, x):
        args = (*args, x)
        if stage.handler or stage.go:
            ev = self.witness(x, stage.handler)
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
            if len(ev.stages) == 1:
                return function(ev.stages[0], (x,)), (ev.proofs[0], x)
            if f.key == "v:th":
                return function(Stage(ev.stages[0].name, ev.proofs[1], ev.stages[1]), (x,)), (ev.proofs[0], x)
            go = self.witness(x)
            if not go:
                raise ValueError("missing evidence for handler argument")
            stage = Stage(ev.stages[0].name, "hh2", ev.stages[1])
            return function(stage, (x, go)), (ev.proofs[0], x, go, go.proofs[0])
        if self.subtrees and f.tag == "fn" and f.args[0] is self.recursive.stages[self.recursive.rec]:
            if x.key not in self.subtrees:
                raise ValueError(f"{self.recursive.name}: {x.key} is not a strict subtree")
            stage = self.subtrees[x.key]
            state = f.args[1][-1:]
            return function(stage, state), (stage.name.replace("m_", f"h{self.recursive.rec+1}_", 1), *state)
        if f.tag == "fn" and f.args[0].next:
            return self.advance(*f.args, x)
        if f.closed:
            if self.recursive and f.key == self.recursive.value.key:
                if not top:
                    changes = self.recursive.varying and self.recursive.rec == 1
                    if self.prefix and (changes or x.key == var(self.recursive.params[0]).key):
                        return self.advance(self.prefix, (), x)
                    raise ValueError(f"{self.recursive.name}: recursive call on {x.key} without an induction hypothesis")
            elif f.key in self.registry:
                d, args = self.registry[f.key]
                if not constant(f) and (not d.ctor or not constructor(x)):
                    stage = d.stages[supplied(args)]
                    if not (stage.go or stage.handler) or self.witness(x, stage.handler):
                        return self.advance(stage, args, x)
        if f.tag == "sel":
            c, a, b = f.args
            u, p = self.apply(a, x)
            v, q = self.apply(b, x)
            return selection(c, u, v), ("@evals_sel_app", c, a, b, x, u, v, p, q)
        if f.tag == "leaf":
            return construct(x), ("evals_leaf", x)
        if f.tag == "stem":
            return construct(f.args[0], x), ("evals_stem", f.args[0], x)
        if f.tag != "fork":
            raise ValueError("opaque function " + f.key[:100])
        head, b = f.args
        if head.tag == "leaf":
            return b, ("evals_K", b, x)
        if head.tag == "stem":
            u, p = self.apply(head.args[0], x)
            if constant(u):
                return u.args[1], ("@evals_S_K", head.args[0], b, x, u.args[1], p)
            v, q = self.apply(b, x)
            w, r = self.apply(u, v)
            return w, ("@evals_S", head.args[0], b, x, u, v, w, p, q, r)
        if head.tag != "fork":
            raise ValueError("opaque fork head " + head.key[:100])
        left, stem = head.args
        if left.tag == stem.tag == b.tag == "leaf":
            return x, ("evals_I", x)
        if x.tag == "leaf":
            return left, ("evals_triage_leaf", left, stem, b)
        if x.tag == "stem":
            v, p = self.apply(stem, x.args[0])
            return v, ("@evals_triage_stem", left, stem, b, x.args[0], v, p)
        if x.tag == "fork":
            u, p = self.apply(b, x.args[0])
            v, q = self.apply(u, x.args[1])
            return v, ("@evals_triage_fork", left, stem, b, *x.args, u, v, p, q)
        if constant(stem) and constant(b) and constant(b.args[1]) and stem.args[1].key == b.args[1].args[1].key:
            return selection(x, left, stem.args[1]), ("evals_sel", left, stem.args[1], x)
        n = self.fresh
        self.fresh += 1
        c, u, w = f"xc{n}", f"xu{n}", f"xw{n}"
        s, ps = self.apply(stem, var(c))
        a, pa = self.apply(b, var(u))
        y, py = self.apply(a, var(w))
        key = f"tri({left.key},{c}.{s.key},{u}.{w}.{y.key},{x.key})"
        arm_s, arm_f = Lambda(c, s), Lambda(u + " " + w, y)
        result = Value("tri", key, (left, arm_s, arm_f, x))
        return result, ("@evals_triT", left, stem, b, x, arm_s, Lambda(u, a), arm_f,
                        Lambda(c, ps), Lambda(u, pa), Lambda(u + " " + w, py))


def selection(*args):
    return Value("sel", app_key("sel", args), args)


RESERVED = set("fun at end in fix as do return match with open from then else if let Type Prop Set next".split())
INLINE = set("""test triage select cond_t cond_f cond pair and or not wait omega fix succ cons
                v_conc v_sym eff_op eff_val eff_op_val eff_op_k perform
                Fn Any Empty sup""".split())
SKIP = set("tree_rec_h w_rec_h seal sigma_body and_call Tree eff_bind peel eff_map_op".split())
CTORS = set("is_leaf is_stem is_fork pair_fst pair_snd".split())


def identifier(p):
    return "u" + p if p.startswith("_") else p + "_" if p in RESERVED else p


class Definition:
    def __init__(self, name, node, params, rec):
        self.name = name
        self.value = literal(node)
        self.params = list(map(identifier, params))
        # An effect handler `h` takes a callback, then a frame. A theory `th` takes a question, then its argument.
        self.handler = self.params[0] if self.params[0] in ("h", "th") else ""
        self.handler_names = [part.format(self.handler) for part in ("{}C1", "{}M", "h{}1", "h{}2")]
        self.callbacks = {p for p in self.params if p == "go" or p.startswith("go_")}
        # In a binary fold the state can change at each strict subtree. A theory in front of it stays fixed.
        self.varying = rec == len(params) - 1 and not self.callbacks and (
            rec == 1 and not self.handler or rec == 2 and self.handler == "th")
        self.rec = rec
        self.ctor = name in CTORS
        self.stages = []
        for i in range(len(params), -1, -1):
            label = f"{name}_m" if i == len(params) else "t_" + name if not i else f"{name}_c{i}"
            stage = Stage(label, f"{name}_l{i+1}", self.stages[0] if self.stages else None,
                          i < len(params) and self.params[i] in self.callbacks, self.handler if i == 0 else "")
            self.stages.insert(0, stage)


def definitions(export):
    rec_arg = {"eff_engine": 1, "cert_walk": 1, "cert_walk_th": 2, "v_wf": 1}
    explicit = {"Sigma": (["A", "fam"], None), "tree_eq": (["a", "b"], 0), "and_then": (["m"], None), "Data": (["P"], None)}
    for key in "proj_pure proj_pi proj_univ proj_ind proj_w proj_tree_rec proj_w_rec".split():
        explicit[key] = (["op"], None)
    handlers = "H_FULL H_ELIM".split()
    excluded = INLINE | SKIP
    if export.ext:
        handlers.extend(k for k in export.defs if k.startswith("H_"))
        excluded |= set("""SubUniv SubMahlo SetUniv GrothUniv ext_pf ext_pf0 ext_pf1 ext_pf2
                           ext_op_close_pf check_power""".split())
    for key in handlers:
        explicit[key] = (["go", "frame"], None)
    for k, spec in export.methods.items():
        explicit.setdefault(k.replace(".", "_"), spec)
    from export import _strip_comments, extract_decl_params
    clean_source = _strip_comments(export.source)
    for k, node in (export.core | export.defs).items():
        name = k.replace(".", "_")
        if name in excluded:
            continue
        if name in explicit:
            params, rec = explicit[name]
        else:
            params, rec = None, None
            for m in re.finditer(r"^[ \t]*(?:raw\s+)?(rec\s+)?" + re.escape(name) + r"\b", clean_source, re.M):
                ok, ps, _ = extract_decl_params(clean_source, m.end())
                if ok and ps:
                    params = ps
                    rec = rec_arg.get(name, 0) if m.group(1) else None
                    break
            if not params:
                continue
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
            args.extend(d.handler_names if lemma else d.handler_names[:2])
        elif name in d.callbacks:
            args.append(name + "M")
            if lemma:
                args.append("h" + name)
    return args


def payload(sub):
    return f"(pair_{sub}_m xr)" if sub in ("fst", "snd") else sub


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
        # A tagged pair stores its fields one level below the fork's right child.
        fields = {}
        if tag == "fork":
            for side in ("fst", "snd"):
                fields[side] = function(Stage("pair_" + side + "_m"), (var("xr"),))
        for sub in [*subs, *fields]:
            child = fields.get(sub, var(sub))
            stage = None
            for j in range(n, r, -1):
                head = (d.stages[j].name, *prefix, sub)
                stage = Stage(local(d, j, sub), f"h{j+1}_{sub}", stage, global_args=head, varying=d.varying)
            if d.varying:
                ev.subtrees[child.key] = stage
            else:
                ev.hypotheses[base_key, child.key] = (function(stage, ()), f"h{r+1}_{sub}")
        cur = base
        stages = []
        for x in [pattern, *map(var, d.params[r+1:])]:
            ev.memo.clear()
            cur, proof = ev.reduce(cur, x, True)
            stages.append((cur, proof))
        used = " ".join(v.key for v, _ in stages)
        if any(local(d, j, side) in used for side in fields for j in range(r+1, n+1)):
            subs.extend(fields)
        result.append((tag, subs, pattern, stages))
    return result


class Printer:
    def __init__(self, export, lean):
        self.lean = lean
        self.explicit = not lean and not export.ext
        self.fa = "∀" if lean else "forall"
        self.arrow = " → " if lean else " -> "
        self.conj = " ∧ " if lean else " /\\ "
        self.ctors = ("Tree.leaf", "Tree.stem", "Tree.fork") if lean else ("TLeaf", "TStem", "TFork")
        self.module = export.module + "Lift"
        self.names = {node.key: ref for node, ref in export.reuse.items() if node.size > 16}
        for name, node, alias in export.items:
            if node.size > 16 and not alias:
                self.names.setdefault(node.key, (export.module + "Tree." if export.ext else "") + name)
        core_prefix = getattr(export, "core_prefix", "Kernel")
        modules = ([core_prefix + "Tree", core_prefix + "Lift"] if export.ext else []) + [export.module + "Tree"]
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

    def proof(self, obj):
        if not self.explicit:
            return self.render(obj)
        # Rocq spends most of its time inferring intermediate trees of nested
        # S applications in KernelLift. Supply them explicitly with bounded
        # let-sharing (refs > 2) so stack depth stays well within OCaml 4.14 limits.
        refs = Counter()

        def count(part):
            if isinstance(part, (Lambda, str)):
                return
            key = part.key if isinstance(part, (Value, Evidence)) else id(part)
            refs[key] += 1
            if refs[key] == 1:
                for arg in part if isinstance(part, tuple) else part.args:
                    if isinstance(arg, (Value, tuple, Evidence)):
                        count(arg)

        count(obj)
        bindings, names = [], {}

        def emit(part):
            if isinstance(part, Lambda):
                return f"(fun {part.params} => {self.proof(part.body)})"
            if isinstance(part, (str, Evidence)):
                return self.render(part)
            key = part.key if isinstance(part, Value) else id(part)
            if key in names:
                return names[key]
            expr = self._render(part, False, emit)
            if refs[key] > 2 and len(expr) > 24:
                name = f"z{len(bindings)}"
                names[key] = name
                bindings.append(f"let {name} := {expr} in\n")
                return name
            return expr

        body = emit(obj)
        return "(" + "".join(bindings) + body + ")" if bindings else body

    def render(self, obj, global_names=False):
        return self._render(obj, global_names, lambda arg: self.render(arg, global_names))

    def _render(self, obj, global_names, emit):
        if isinstance(obj, str):
            return obj
        if isinstance(obj, Lambda):
            return f"(fun {obj.params} => {self.render(obj.body, global_names)})"
        if isinstance(obj, tuple):
            if not self.explicit and isinstance(obj[0], str):
                rule = obj[0]
                if rule.startswith("@evals_"):
                    arity = {"@evals_S": 3, "@evals_triT": 3, "@evals_sel_app": 2, "@evals_triage_fork": 2}
                    return app(rule[1:], *(emit(a) for a in obj[-arity.get(rule, 1):]))
                if rule.startswith("evals_"):
                    return app(rule, *(["_"] * (len(obj) - 1)))
            return app(*(emit(a) for a in obj))
        if isinstance(obj, Evidence):
            return " ".join(self.render(function(s, obj.args), global_names) for s in obj.stages)
        if obj.tag == "var":
            return obj.args[0]
        if obj.tag == "fn":
            stage, args = obj.args
            if global_names and stage.global_args:
                fn, *fixed, sub = stage.global_args
                actual = [self.render(a, True) for a in args]
                def invoke(node):
                    if stage.varying:
                        return app(fn, *fixed[:-1], actual[0], node)
                    return app(fn, *fixed, node, *actual)
                if sub in ("fst", "snd"):
                    leaf, stem, fork = self.ctors
                    slot = "pl" if sub == "fst" else "pr"
                    end = "" if self.lean else " end"
                    sep = ";" if self.lean else " in"
                    # Evaluate a recursive accumulator before splitting xr. Inside
                    # the match Lean specializes xr, hiding the original subtree.
                    bindings = ""
                    for i, arg in enumerate(actual):
                        if f"({fn} " in arg:
                            actual[i] = f"acc{i}"
                            bindings += f"let {actual[i]} := {arg}{sep}\n      "
                    return (f"({bindings}let base := {invoke('xr')}{sep}\n"
                            f"      match xr with | {leaf} => base | {stem} pc => {invoke('pc')} "
                            f"| {fork} pl pr => {invoke(slot)}{end})")
                return invoke(sub)
            head = stage.global_args if global_names and stage.global_args else (stage.name,)
            return app(*head, *(emit(a) for a in args))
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
        return app(op or self.ctors[len(obj.args)], *(emit(a) for a in obj.args))

    def binders(self, d, count, lemma=False):
        arrow, fa = self.arrow, self.fa
        terms = []
        for i, name in enumerate(d.params[:count]):
            terms.append(bind([name]))
            if i == 0 and d.handler:
                c1, m, l1, l2 = d.handler_names
                c = f"Tree{arrow}Tree" if d.handler == "th" else f"Tree{arrow}(Tree{arrow}Tree){arrow}Tree"
                terms.extend([f"({c1} : {c})", f"({m} : {c}{arrow}Tree)"])
                if lemma and d.handler == "th":
                    terms.extend([f"({l1} : {fa} tag, EvalsTo {name} tag ({c1} tag))",
                                  f"({l2} : {fa} tag arg, EvalsTo ({c1} tag) arg ({m} tag arg))"])
                elif lemma:
                    intro = f"{fa} go goM, ({fa} r, EvalsTo go r (goM r)){arrow}"
                    terms.extend([f"(hh1 : {intro}EvalsTo h go (hC1 go goM))",
                                  f"(hh2 : {intro}{fa} fr, EvalsTo (hC1 go goM) fr (hM go goM fr))"])
            elif name in d.callbacks:
                terms.append(f"({name}M : Tree{arrow}Tree)")
                if lemma:
                    terms.append(f"(h{name} : {fa} r, EvalsTo {name} r ({name}M r))")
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
        self.lemma(d.stages[i].lemma, self.binders(d, i+1, True), stmt, self.proof(proof))

    def quantified(self, params, stmt):
        return f"{self.fa} {bind(params)}, {stmt}" if params else stmt

    def case_lemma(self, d, case):
        r, n = d.rec, len(d.params)
        tag, subs, pattern, stages = case
        base = app(d.stages[r].name, *arguments(d, r))
        hypotheses = []
        for sub in subs:
            arg = payload(sub)
            for j in range(r+1, n+1):
                ty = self.arrow.join(["Tree"] * (2 if d.varying else j-r))
                hypotheses.append(f"({local(d, j, sub)} : {ty})")
            prev = base
            for j in range(r+1, n+1):
                qs = d.params[r-1:r] if d.varying else d.params[r+1:j]
                cur = app(local(d, j, sub), *qs)
                stmt = self.quantified(qs, f"EvalsTo {prev} {arg if d.varying or not qs else qs[-1]} {cur}")
                hypotheses.append(f"(h{j}_{sub} : {stmt})")
                prev = cur
        prev = base
        goals, proofs = [], []
        for j, (v, p) in enumerate(stages, r+1):
            qs = d.params[r+1:j]
            arg = qs[-1] if qs else self.render(pattern)
            cur = self.render(v)
            goals.append("(" + self.quantified(qs, f"EvalsTo {prev} {arg} {cur}") + ")")
            proofs.append(self.proof(Lambda(" ".join(qs), p) if qs else p))
            prev = cur
        params = spaced(self.binders(d, r, True), bind(subs[:2]), *hypotheses)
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
            args = [*lemma_prefix, *subs[:2]]
            for sub, ih in zip(subs, hypotheses):
                sub = payload(sub)
                if d.varying:
                    args.append(f"(fun s => {spaced(d.stages[-1].name, *prefix[:-1])} s {sub})")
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
        nested = len(branches[2][1]) > 2
        calls = [invoke(branches[0]), invoke(branches[1], "ih"), invoke(branches[2], "ihl", "ihr", "ihf", "ihs")]
        extra = " ihf ihs" if nested else ""
        if self.lean:
            generalize = f" generalizing {prefix[-1]}" if d.varying else ""
            using = " using payloadInd" if nested else ""
            finish = f"have result := {calls[2]}; cases xr <;> exact result" if nested else f"exact {calls[2]}"
            self.lines.extend([f"theorem {conclusion} := by", f"  intro {rv}", f"  induction {rv}{using}{generalize} with",
                               f"  | leaf => exact {calls[0]}", f"  | stem xs ih => exact {calls[1]}",
                               f"  | fork xl xr ihl ihr{extra} => {finish}"])
        else:
            step = (f"induction {rv} as [| xs ih | xl xr ihl ihr ihf ihs] using payloadInd" if nested
                    else f"induction {rv} as [| xs ih | xl ihl xr ihr]")
            if d.varying:
                step = f"intro {rv}. revert {prefix[-1]}. {step}; intro {prefix[-1]}"
            self.lines.extend([f"Lemma {conclusion}.", "Proof.", f"  {step}.",
                               *(f"  - pose proof {call} as result. destruct xr; exact result." if nested and i == 2 else f"  - exact {call}." for i, call in enumerate(calls)), "Qed."])
        self.lines.append("")
        projections = parts(app(label, *lemma_prefix, rv))
        for j, (stmt, proj) in enumerate(zip(statements, projections), r+1):
            params = spaced(binders, bind(d.params[r:j]))
            self.lemma(f"{d.name}_l{j}", params, stmt, app(proj, *d.params[r+1:j]))


def recursor_equations(export, printers):
    """Reduce open W applications given only their argument evaluations."""
    if export.ext or "w_at_shape" not in export.defs:
        return

    def seal(head, value):
        return construct(construct(literal(export.defs[head])), construct(LEAF, value))

    params = "a f step u v y".split()
    a, f, step, u, v, y = map(var, params)
    rec = seal("w_rec_h", step)
    ih = construct(construct(construct(LEAF, rec)), f)
    arg = construct(a, f)
    premises = [(step, a, u), (u, f, v), (v, ih, y)]
    ev = Evaluator()
    for i, (fn, x, value) in enumerate(premises):
        ev.hypotheses[fn.key, x.key] = (value, f"e{i}")
    result, proof = ev.apply(rec, arg)
    for p in printers:
        def stmt(fn, x, value):
            return p.render(("EvalsTo", fn, x, value))[1:-1]
        args = [bind(params), *(f"(e{i} : {stmt(*h)})" for i, h in enumerate(premises))]
        p.lemma("w_rec_beta", " ".join(args), stmt(rec, arg, result), p.proof(proof))


def closures(d, *args):
    """The trees `d(args[0])`, `d(args[0], args[1])`, ..., for closed arguments."""
    v = d.value
    for i, x in enumerate(args, 1):
        v, _ = Evaluator().apply(v, x)
        yield v.key, args[:i]


def register(ev, export, d):
    """Recognize `d`, and its closed partial applications, in later definitions."""
    ev.registry[d.value.key] = (d, ())
    if d.varying and not d.handler:
        for key, args in closures(d, LEAF):
            ev.registry.setdefault(key, (d, args))
    # A theory fold may be defined before or after the theory it is applied to.
    known = [e for e, args in ev.registry.values() if not args]
    for fold in [e for e in known if e.varying and e.handler]:
        for theory in [e for e in known if e.params == ["tag", "arg"]]:
            if d in (fold, theory):
                evidence = ev.witness(theory.value, "th")
                for key, args in closures(fold, theory.value, LEAF):
                    ev.registry.setdefault(key, (fold, (args[0], evidence, *args[1:])))
    if d.rec in (None, 0) and len(d.params) >= 2 and not d.callbacks and not d.handler:
        # Recognize partially applied functions even when the compiler has
        # already evaluated their first (closed) argument, e.g. construct_ty(W).
        numerals = dict(re.findall(r"^[ \t]*(?:raw\s+)?(?:let\s+)?([A-Z][A-Z0-9_]*)(?:\s*:[^:=\n]+)?\s*:=\s*(\d+)\b",
                                   export.source, re.M))
        source_name = {key.replace(".", "_"): key for key in export.methods}.get(d.name, d.name)
        for match in sorted(set(re.findall(r"\b" + re.escape(source_name) + r"\((\w+),", export.source))):
            n = match if match.isdigit() else numerals.get(match)
            if n is not None:
                arg = numeral(int(n))
            elif d.rec is None and match in export.defs:
                arg = literal(export.defs[match])
            else:
                continue
            for key, args in closures(d, arg):
                ev.registry.setdefault(key, (d, args))


def generate(export):
    # The packed table is topological, including deeply nested literal trees.
    for node in export.nodes[1:]:
        literal(node)
    printers = [Printer(export, lean) for lean in (True, False)]
    ev = Evaluator()
    for d, imported in definitions(export):
        prior = ev.registry.get(d.value.key)
        # A named entry point may itself be a fold with its initial state supplied.
        # Keep its evaluation lemma even when the closure is already recognized.
        if prior and not (prior[0].varying and prior[1]):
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
        register(ev, export, d)
    recursor_equations(export, printers)
    return tuple(p.output() for p in printers)
