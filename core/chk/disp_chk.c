/* Rule checker: replays a certificate with the proof rules written directly in C. It never runs check_cert. */
#include "tree.h"

/* ---- 1. The type programs that rules mention, taken from the kernel file by their locked hashes ---- */

#define VOCABULARY(X) X(id_comb) X(fix_sig) X(tree_eq) X(and_then) X(eff_pure) X(Nat) X(Bool) X(Unit) X(Any) X(Tree) \
    X(Sigma) X(sigma_body) X(Pi) X(Fn) X(W) X(Universe) X(eq_with) X(tree_rec_h) X(w_rec_h) X(w_at_shape)
#define FIELD(name) Tree name;
static struct { VOCABULARY(FIELD) } locked;
#define K(name) (stem(locked.name)) /* the locked tree as a concrete value */

/* Total projections: a stem's only child is both its first and its second part. */
static Tree fst(Tree t) { return t == LEAF ? LEAF : nodes[t].a; }
static Tree snd(Tree t) { return is_fork(t) ? nodes[t].b : fst(t); }

static Tree nat(uint32_t n) {
    Tree t = LEAF;
    while (n--) t = fork(LEAF, t);
    return t;
}

static int read_nat(Tree t, uint32_t *n) {
    for (*n = 0; is_fork(t) && nodes[t].a == LEAF; t = nodes[t].b) ++*n;
    return t == LEAF;
}

/* A step budget counts how often the second projection applies before reaching a leaf. */
static uint32_t read_fuel(Tree t) {
    uint32_t n = 0;
    for (; t != LEAF; t = snd(t)) n++;
    return n;
}

static void *alloc(size_t size) {
    static char *chunk;
    static size_t left;
    size = (size + 7) & ~(size_t)7;
    if (left < size) chunk = grow(NULL, left = 1 << 20, 1);
    left -= size;
    return chunk + left;
}

/* ---- 2. Symbolic values, in the encoding that proofs use for their operands ----
   stem(x) is the concrete tree x. Forks carry a tag: 0 stem(c), 1 fork(l, r), 2 variable u, 3 tree_eq(lhs). */

typedef Tree Val;
static Tree ONE, TWO, THREE;
static Val TRUE_V, FALSE_V, DONE_V, EQ_TRUE_V; /* true, false, eff_pure(true) and tree_eq(true) */

static Val sym(uint32_t u) { return fork(TWO, nat(u)); }
static Val v_stem(Val c) { return is_stem(c) ? stem(c) : fork(LEAF, c); }
static Val v_fork(Val l, Val r) {
    return is_stem(l) && is_stem(r) ? stem(fork(nodes[l].a, nodes[r].a)) : fork(ONE, fork(l, r));
}
static int tagged(Val v, Tree tag) { return is_fork(v) && nodes[v].a == tag; }
static int v_is_sym(Val v) { return tagged(v, TWO); }
static int v_is_eq1(Val v) { return tagged(v, THREE); }
static int v_is_leaf(Val v) { return v == TRUE_V; }
static int v_is_stem(Val v) { return tagged(v, LEAF) || (is_stem(v) && is_stem(nodes[v].a)); }
static int v_is_fork(Val v) { return tagged(v, ONE) || (is_stem(v) && is_fork(nodes[v].a)); }
static Val v_child(Val v) { return is_stem(v) ? stem(nodes[nodes[v].a].a) : nodes[v].b; }
static Val v_left(Val v) { return is_stem(v) ? stem(nodes[nodes[v].a].a) : nodes[nodes[v].b].a; }
static Val v_right(Val v) { return is_stem(v) ? stem(nodes[nodes[v].a].b) : nodes[nodes[v].b].b; }

static int is_const(Val v) { return v_is_fork(v) && v_is_leaf(v_left(v)); }
static int not_const(Val v) {
    return v_is_leaf(v) || v_is_stem(v) || (v_is_fork(v) && (v_is_stem(v_left(v)) || v_is_fork(v_left(v))));
}
static int ordinary(Val v) { return v_is_leaf(v) || v_is_stem(v) || (v_is_fork(v) && not_const(v_left(v))); }
static int is_triage(Val v) { return v_is_fork(v) && v_is_fork(v_left(v)) && v_left(v) != K(fix_sig); }
static Val v_seal(Val fn, Val p) { return v_fork(v_stem(fn), v_fork(TRUE_V, p)); }
static int is_sealed(Tree fn, Val v) {
    return v_is_fork(v) && v_is_stem(v_left(v)) && v_child(v_left(v)) == stem(fn) && is_const(v_right(v));
}

/* A compiled `if`: applied to a Boolean, it returns *yes or *no. */
static int read_branches(Val f, Val *yes, Val *no) {
    if (!v_is_fork(f) || !v_is_fork(v_left(f))) return 0;
    Val on_stem = v_right(v_left(f)), on_fork = v_right(f);
    if (!is_const(on_stem) || !is_const(on_fork) || v_right(on_fork) != on_stem) return 0;
    *yes = v_left(v_left(f));
    *no = v_right(on_stem);
    return 1;
}

/* Every variable in v is a natural number below next, and every tag is known. */
static int in_scope(uint32_t next, Val v) {
    uint32_t u;
    if (is_stem(v)) return 1;
    if (!is_fork(v)) return 0;
    if (v_is_sym(v)) return read_nat(nodes[v].b, &u) && u < next;
    if (tagged(v, LEAF) || v_is_eq1(v)) return in_scope(next, nodes[v].b);
    return tagged(v, ONE) && is_fork(nodes[v].b) && in_scope(next, v_left(v)) && in_scope(next, v_right(v));
}

/* Whether tree a occurs in tree b. Shared parts are visited once. */
static int occurs(Tree a, Tree b) {
    static uint32_t *seen, seen_cap, stamp;
    static Tree *todo;
    if (seen_cap < node_count) {
        uint32_t old = seen_cap;
        seen = grow(seen, seen_cap = node_cap, sizeof *seen);
        todo = grow(todo, seen_cap, sizeof *todo);
        memset(seen + old, 0, (seen_cap - old) * sizeof *seen);
    }
    size_t n = 0;
    if (!++stamp) memset(seen, 0, seen_cap * sizeof *seen), stamp = 1;
    for (todo[n++] = b; n;) {
        Tree t = todo[--n], kids[2] = {nodes[t].a, nodes[t].b};
        if (t == a) return 1;
        for (int i = 0; i < 2; i++)
            if (kids[i] >= a && seen[kids[i]] != stamp) { seen[kids[i]] = stamp; todo[n++] = kids[i]; }
    }
    return 0;
}

static int is_part(Val a, Val b) {
    if (a == b) return 1;
    if (is_stem(b)) return is_stem(a) && occurs(nodes[a].a, nodes[b].a);
    if (tagged(b, LEAF)) return is_part(a, nodes[b].b);
    return tagged(b, ONE) && (is_part(a, v_left(b)) || is_part(a, v_right(b)));
}

static int is_strict_part(Val a, Val b) {
    if (v_is_stem(b)) return is_part(a, v_child(b));
    return v_is_fork(b) && (is_part(a, v_left(b)) || is_part(a, v_right(b)));
}

/* ---- 3. The environment: a flag for contradictory branches and a newest-first log of facts ---- */

typedef enum {
    SUBST, /* variable number a is value b */
    EQ, NEQ, /* a and b are equal, or different */
    PRED, /* the decidable predicate b accepts a */
    TYPED, /* a : b */
    VALID, /* a(x) is a type at level lvl whenever x is a strict part of b */
    PI, /* a : Pi(b, c) */
    REC, /* a : Pi(b, c) on strict parts of d */
    UNIV, /* a : Universe(lvl) */
    MEMO, /* a(b) is variable number lvl */
    WTYPE /* a : W(b, c) */
} Kind;

typedef struct Fact {
    Kind kind;
    uint32_t lvl;
    Val a, b, c, d;
    const struct Fact *next, *older_subst;
} Fact;

typedef struct { int pruned; const Fact *log; } Env;
typedef struct { Env env; uint32_t next; } Ctx;
static const Env EMPTY = {0, NULL};

static Env add(Env env, Fact fact) {
    Fact *f = alloc(sizeof *f);
    *f = fact;
    f->next = env.log;
    f->older_subst = !env.log || env.log->kind == SUBST ? env.log : env.log->older_subst;
    env.log = f;
    return env;
}
#define ADD(env, ...) add(env, (Fact){__VA_ARGS__})
static Env prune(Env env) { return (Env){1, env.log}; }
static const Fact *newest_subst(const Fact *log) { return !log || log->kind == SUBST ? log : log->older_subst; }

static const Fact *find(const Fact *log, Kind kind, Val a) {
    while (log && (log->kind != kind || log->a != a)) log = log->next;
    return log;
}

static int has(const Fact *log, Kind kind, Val a, Val b) {
    while ((log = find(log, kind, a)) && log->b != b) log = log->next;
    return log != NULL;
}

static int has_level(Env env, Val type, uint32_t lvl) {
    const Fact *f = env.log;
    while ((f = find(f, UNIV, type)) && f->lvl > lvl) f = f->next;
    return f != NULL;
}

/* Substitutions apply from oldest to newest, because an older one can introduce a variable refined later. */
static Val resolve_at(const Fact *subst, Val v) {
    if (!subst || !v_is_sym(v)) return v;
    Val w = resolve_at(subst->older_subst, v);
    return v_is_sym(w) && nodes[w].b == subst->a ? resolve_at(subst->older_subst, subst->b) : w;
}
static Val resolve(Env env, Val v) { return resolve_at(newest_subst(env.log), v); }

static Val replace(Val v, Tree u, Val by) {
    if (!is_fork(v)) return v;
    if (v_is_sym(v)) return nodes[v].b == u ? by : v;
    if (tagged(v, LEAF)) return v_stem(replace(nodes[v].b, u, by));
    if (tagged(v, ONE)) return v_fork(replace(v_left(v), u, by), replace(v_right(v), u, by));
    return v_is_eq1(v) ? fork(THREE, replace(nodes[v].b, u, by)) : v;
}

static Val resolve_all_at(const Fact *subst, Val v) {
    return !subst || is_stem(v) ? v : replace(resolve_all_at(subst->older_subst, v), subst->a, subst->b);
}
static Val resolve_all(Env env, Val v) { return resolve_all_at(newest_subst(env.log), v); }

typedef enum { SAME, DIFFERENT, UNKNOWN } Verdict;

static int shape(Val v) { return v_is_leaf(v) ? 0 : v_is_stem(v) ? 1 : v_is_fork(v) ? 2 : -1; }

static Verdict compare_parts(const Fact *log, Val a, Val b) {
    if (a == b) return SAME;
    if (is_stem(a) && is_stem(b)) return DIFFERENT;
    if (has(log, EQ, a, b) || has(log, EQ, b, a)) return SAME;
    if (has(log, NEQ, a, b) || has(log, NEQ, b, a)) return DIFFERENT;
    if (shape(a) < 0 || shape(b) < 0) return UNKNOWN;
    if (shape(a) != shape(b)) return DIFFERENT;
    if (v_is_stem(a)) return compare_parts(log, v_child(a), v_child(b));
    if (!v_is_fork(a)) return UNKNOWN;
    Verdict left = compare_parts(log, v_left(a), v_left(b));
    if (left == DIFFERENT) return DIFFERENT;
    Verdict right = compare_parts(log, v_right(a), v_right(b));
    return right == SAME ? left : right;
}
static Verdict compare(Env env, Val a, Val b) {
    return a == b ? SAME : compare_parts(env.log, resolve_all(env, a), resolve_all(env, b));
}

/* ---- 4. The symbolic machine. It evaluates f(x) under a stack and gets STUCK on an undecided variable. ---- */

typedef enum {
    TO, /* apply the result to a */
    RES, /* apply a to the result */
    SHARE, /* S rule: the result is the first half, a(b) is the second */
    FAM /* check the result against the type a(b) */
} FrameKind;
typedef struct Frame { FrameKind kind; Val a, b; const struct Frame *next; } Frame;
typedef struct { enum { DONE, RUN, STUCK } state; Val f, x; const Frame *st; } Mach; /* DONE keeps its value in f */

static const Frame *push(FrameKind kind, Val a, Val b, const Frame *next) {
    Frame *f = alloc(sizeof *f);
    *f = (Frame){kind, a, b, next};
    return f;
}
static Mach run(Val f, Val x) { return (Mach){RUN, f, x, NULL}; }

/* `open` stops where a variable could be a constant function, since that would skip an evaluation. */
static Mach deliver(const Frame *st, int open, Val v) {
    for (; st; st = st->next) {
        if (st->kind == TO) return (Mach){RUN, v, st->a, st->next};
        if (st->kind == RES) return (Mach){RUN, st->a, v, st->next};
        if (st->kind == FAM) return (Mach){RUN, st->a, st->b, push(TO, v, 0, st->next)};
        if (is_const(v)) { v = v_right(v); continue; }
        if (!not_const(v)) {
            if (is_const(st->a)) return (Mach){RUN, v, v_right(st->a), st->next};
            if (st->a == K(id_comb)) return (Mach){RUN, v, st->b, st->next};
            if (open && !v_is_eq1(v)) return (Mach){STUCK, TRUE_V, TRUE_V, push(TO, TRUE_V, 0, NULL)};
        }
        return (Mach){RUN, st->a, st->b, push(RES, v, 0, st->next)};
    }
    return (Mach){DONE, v, 0, NULL};
}

/* One Tree Calculus rule, ignoring the environment. */
static Mach reduce(int open, Val f, Val x, const Frame *st) {
    if (v_is_leaf(f)) return deliver(st, open, v_stem(x));
    if (v_is_stem(f)) return deliver(st, open, v_fork(v_child(f), x));
    if (v_is_fork(f)) {
        Val a = v_left(f), b = v_right(f);
        if (v_is_leaf(a)) return deliver(st, open, b);
        if (v_is_stem(a)) {
            Val c = v_child(a);
            const Frame *next = push(SHARE, b, x, st);
            return is_const(c) ? deliver(next, open, v_right(c)) : (Mach){RUN, c, x, next};
        }
        if (v_is_fork(a)) {
            if (v_is_leaf(x)) return deliver(st, open, v_left(a));
            if (v_is_stem(x)) return (Mach){RUN, v_right(a), v_child(x), st};
            if (v_is_fork(x)) return (Mach){RUN, b, v_left(x), push(TO, v_right(x), 0, st)};
        }
    }
    return (Mach){STUCK, f, x, st};
}

static Mach step(Env env, int open, Mach m) {
    Val f = resolve(env, m.f), x = resolve(env, m.x);
    for (const Fact *e = env.log; e; e = e->next)
        if (e->kind == MEMO && compare(env, e->a, f) == SAME && compare(env, e->b, x) == SAME)
            return deliver(m.st, open, sym(e->lvl));
    if (has(env.log, PRED, x, f)) return deliver(m.st, open, TRUE_V);
    if (f == K(id_comb)) return deliver(m.st, open, x);
    if (f == K(Tree) && is_stem(x)) return deliver(m.st, open, TRUE_V);
    if (f == K(tree_eq)) return deliver(m.st, open, fork(THREE, x));
    if (v_is_eq1(f) || f == EQ_TRUE_V) {
        Val lhs = v_is_eq1(f) ? nodes[f].b : TRUE_V;
        Verdict verdict = compare(env, lhs, x);
        if (verdict == UNKNOWN) return (Mach){STUCK, fork(THREE, lhs), x, m.st};
        return deliver(m.st, open, verdict == SAME ? TRUE_V : FALSE_V);
    }
    if (open && v_is_fork(f) && v_left(f) == K(fix_sig) && v_is_sym(x)) return (Mach){STUCK, f, x, m.st};
    return reduce(open, f, x, m.st);
}

static Mach steps(uint32_t fuel, Env env, int open, Mach m) {
    while (fuel-- && m.state == RUN) m = step(env, open, m);
    return m;
}
static Mach restart(Mach m) {
    if (m.state == STUCK) m.state = RUN;
    return m;
}

/* The value of m, or NONE. */
static Val eval(Env env, uint32_t fuel, Mach m) {
    m = steps(fuel, env, 0, restart(m));
    return m.state == DONE ? resolve(env, m.f) : NONE;
}

/* ctor(A, F), or a leaf (which is no value at all) when that does not finish. */
static Val apply_type(Tree ctor, Val A, Val F) {
    Val v = eval(EMPTY, 512, (Mach){RUN, stem(ctor), A, push(TO, F, 0, NULL)});
    return v == NONE ? LEAF : v;
}

static Val apply_closed(Tree f, Tree x) {
    Mach m = run(stem(f), stem(x));
    while (m.state == RUN) m = reduce(0, m.f, m.x, m.st);
    return m.f;
}

/* Run until an application is alone on the stack. */
static Mach to_call(uint32_t fuel, Env env, Mach m) {
    while (fuel-- && m.state == RUN && m.st) m = step(env, 0, m);
    return restart(m);
}

/* `and_then(A(v), thunk)` found inside a running type. */
typedef struct { int found; Val A, v, thunk; Mach m; } Sequence;

static Val waiting_thunk(Ctx ctx, const Frame *st, uint32_t fuel) {
    Val r = sym(ctx.next);
    if (!st || st->kind != RES || st->a != K(and_then) || !st->next) return NONE;
    const Frame *arg = st->next;
    if (arg->next && eval(ctx.env, fuel, deliver(arg->next, 0, r)) != r) return NONE;
    return arg->kind == TO ? arg->a : arg->kind == SHARE ? eval(ctx.env, fuel, run(arg->a, arg->b)) : NONE;
}

static Sequence find_sequence(uint32_t fuel, Ctx ctx, int open, Mach m) {
    for (; m.state == RUN; m = step(ctx.env, open, m)) {
        Val thunk = waiting_thunk(ctx, m.st, fuel);
        if (thunk) return (Sequence){1, resolve(ctx.env, m.f), resolve(ctx.env, m.x), thunk, m};
        if (!fuel--) break;
    }
    return (Sequence){0, 0, 0, 0, m};
}

/* ---- 5. What a successful check teaches the environment ---- */

static Env assume_eq(Env env, Val a, Val b) {
    a = resolve_all(env, a);
    b = resolve_all(env, b);
    if (compare(env, a, b) == DIFFERENT) return prune(env);
    if (a == b) return env;
    env = ADD(env, .kind = EQ, .a = a, .b = b);
    Val var = v_is_sym(a) ? a : b, val = v_is_sym(a) ? b : a;
    if (v_is_sym(var) && !is_part(var, val)) env = ADD(env, .kind = SUBST, .a = nodes[var].b, .b = val);
    return env;
}
static Env assume_eq_parts(Env env, Val a, Val b) {
    if (!v_is_fork(a) || !v_is_fork(b)) return assume_eq(env, a, b);
    return assume_eq(assume_eq(env, v_left(a), v_left(b)), v_right(a), v_right(b));
}

static int returns_bool(const Frame *st, Val f) {
    for (; st; st = st->next) f = st->kind == RES ? st->a : TRUE_V;
    return v_is_eq1(f) || f == EQ_TRUE_V;
}

/* The predicate returns a Boolean on every input. */
static int decides(Ctx ctx, Val type, uint32_t fuel) {
    if (type == K(Nat) || type == K(Bool) || type == K(Unit) || type == K(Any) || type == K(Tree)) return 1;
    Mach m = steps(fuel, ctx.env, 1, run(type, sym(ctx.next)));
    return m.state == DONE ? m.f == TRUE_V || m.f == FALSE_V : returns_bool(m.st, m.f);
}

/* An effect ((true, (tag, (A, rest))), resume) requested by a type: 0 Pi, 1 Universe, 2 W. */
typedef struct { int found; Val tag, A, rest, resume; } Request;

static Request read_request(Val r) {
    if (v_is_fork(r) && v_is_fork(v_left(r)) && v_is_leaf(v_left(v_left(r)))) {
        Val op = v_right(v_left(r));
        if (v_is_fork(op) && v_is_fork(v_right(op)))
            return (Request){1, v_left(op), v_left(v_right(op)), v_right(v_right(op)), v_right(r)};
    }
    return (Request){0, 0, 0, 0, 0};
}

static Env learn_request(Env env, Request r) {
    uint32_t lvl;
    if (r.tag == stem(ONE) && is_stem(r.A) && read_nat(nodes[r.A].a, &lvl)) return ADD(env, .kind = UNIV, .a = r.rest, .lvl = lvl);
    if (!v_is_fork(r.rest) || (r.tag != stem(LEAF) && r.tag != stem(TWO))) return env;
    return ADD(env, .kind = r.tag == stem(TWO) ? WTYPE : PI, .a = v_right(r.rest), .b = r.A, .c = v_left(r.rest));
}

static Env learn_result(Env env, Val r) {
    Request req = read_request(r);
    if (req.found) {
        env = learn_request(env, req);
        return req.resume == K(eff_pure) ? env : ADD(env, .kind = TYPED, .a = TRUE_V, .b = req.resume);
    }
    return is_stem(r) && ordinary(r) && r != TRUE_V && r != DONE_V ? prune(env) : env;
}

static Env learn_typed(Ctx ctx, Val type, Val v) {
    type = resolve(ctx.env, type);
    Env env = ADD(ctx.env, .kind = TYPED, .a = v, .b = type);
    if (v_is_sym(type)) return env;
    Mach m = steps(64, ctx.env, 1, run(type, v));
    if (m.state == DONE) return learn_result(env, resolve(ctx.env, m.f));
    if (m.state == STUCK && !m.st && v_is_eq1(m.f)) return assume_eq_parts(env, nodes[m.f].b, m.x);
    return decides(ctx, type, 64) ? ADD(env, .kind = PRED, .a = v, .b = type) : env;
}

/* Learn from the fact that m finishes with success. `tail` allows typing a variable at the last call. */
static Env invert(uint32_t fuel, Ctx ctx, Mach m, int tail) {
    for (; m.state == RUN; m = step(ctx.env, 1, m)) {
        if (tail && !m.st && v_is_sym(m.x)) {
            ctx.env = learn_typed(ctx, m.f, m.x);
            tail = 0;
        }
        if (!fuel--) return ctx.env;
    }
    Env env = ctx.env;
    if (m.state == DONE) return learn_result(env, resolve(env, m.f));
    if (!m.st) return v_is_eq1(m.f) ? assume_eq_parts(env, nodes[m.f].b, m.x) : learn_typed(ctx, m.f, m.x);
    Val yes, no;
    if (!v_is_eq1(m.f) || m.st->next || m.st->kind != RES || !read_branches(m.st->a, &yes, &no)) return env;
    Val lhs = nodes[m.f].b;
    if (yes == FALSE_V && no == TRUE_V)
        return compare(env, lhs, m.x) == SAME ? prune(env) : ADD(env, .kind = NEQ, .a = lhs, .b = m.x);
    return yes == TRUE_V && no == FALSE_V ? assume_eq_parts(env, lhs, m.x) : env;
}

static int is_open_node(Val v) { return !is_stem(v) && (v_is_stem(v) || v_is_fork(v)); }
static Env learn_sequence(uint32_t depth, Ctx ctx, uint32_t fuel, Sequence s);

/* Learn from P(v), splitting sequences up to `depth` levels. */
static Env learn_parts(uint32_t depth, Ctx ctx, uint32_t fuel, Val P, Val v) {
    Mach m = reduce(1, resolve(ctx.env, P), resolve(ctx.env, v), NULL);
    Sequence s = find_sequence(fuel, ctx, 1, m);
    if (s.found) return learn_sequence(depth, ctx, fuel, s);
    return decides(ctx, P, 64) ? ctx.env : invert(fuel, ctx, m, 1);
}

static Env learn_sequence(uint32_t depth, Ctx ctx, uint32_t fuel, Sequence s) {
    for (;; depth--) {
        ctx.env = learn_typed(ctx, s.A, s.v);
        if (depth && is_open_node(s.v)) ctx.env = learn_parts(depth - 1, ctx, fuel, s.A, s.v);
        Mach rest = run(s.thunk, TRUE_V);
        s = find_sequence(fuel, ctx, 1, rest);
        if (!depth || !s.found) return invert(fuel, ctx, rest, 1);
    }
}

static int changed(Env now, Env before, int substitutions) {
    for (const Fact *f = now.log; f && f != before.log; f = f->next)
        if (substitutions ? f->kind == SUBST : f->kind == EQ || f->kind == NEQ) return 1;
    return 0;
}

/* Revisit typing facts whose subject was refined since `before`. */
static Env relearn(const Fact *facts, Ctx ctx, Env before) {
    for (; facts; facts = facts->next) {
        Val x = facts->a, P = facts->b;
        if (facts->kind != TYPED || ctx.env.pruned || !(v_is_sym(x) || is_open_node(x))) continue;
        if (resolve_all(before, x) == resolve_all(ctx.env, x) &&
            !(changed(ctx.env, before, 0) && is_open_node(resolve(ctx.env, x)))) continue;
        if (!has(facts->next, TYPED, x, P)) ctx.env = learn_parts(8, ctx, 512, P, x);
    }
    return ctx.env;
}
static Env settle(Ctx ctx, Env env) {
    return changed(env, ctx.env, 1) ? relearn(ctx.env.log, (Ctx){env, ctx.next}, ctx.env) : env;
}

/* Assume that the fresh variable u has a type. */
static Env learn_fresh(Env env, Val type, uint32_t u) {
    Ctx ctx = {env, u + 1};
    return settle(ctx, learn_typed(ctx, type, sym(u)));
}

/* T is Pair(A, B), a Sigma with a constant family. */
static int read_pair_type(Tree T, Tree *A, Tree *B) {
    Tree parts = snd(snd(T));
    *A = fst(parts);
    *B = snd(snd(parts));
    return T == fork(stem(locked.sigma_body), fork(LEAF, fork(*A, fork(LEAF, *B))));
}

static Env import_claim(Env env, Tree T, Tree v) {
    Tree A, B;
    for (; is_fork(v) && read_pair_type(T, &A, &B); T = B, v = nodes[v].b)
        env = learn_typed((Ctx){env, 0}, stem(A), stem(nodes[v].a));
    return learn_typed((Ctx){env, 0}, stem(T), stem(v));
}

/* ---- 6. Proof rules ---- */

/* EFF: m succeeds. FORMS: m is the body of a type at level lvl, applied to the variable root. */
typedef struct { enum { EFF, FORMS } kind; uint32_t lvl, root; Mach m; } Goal;

/* The rule being checked: its goal, argument and premises, all of which sit inside `proofs`. */
typedef struct { unsigned row; Ctx ctx; Goal goal; Tree arg, proofs; } Rule;
enum { CAP_PI, CAP_UNIV, CAP_IND, CAP_W, CAP_TREE_REC, CAP_W_REC, CAP_INTENSIONAL };

static int prove(unsigned row, Ctx ctx, Goal goal, Tree branch, Tree proof);
static int sub(const Rule *r, Env env, uint32_t next, Goal goal, Tree proof) {
    return prove(r->row, (Ctx){env, next}, goal, r->proofs, proof);
}
static Goal succeeds(Mach m) { return (Goal){EFF, 0, 0, m}; }
static Goal has_type(Val type, Val v) { return succeeds(run(type, v)); }
static Goal with_machine(Goal goal, Mach m) { goal.m = m; return goal; }
static Val universe(uint32_t lvl) { return apply_closed(locked.Universe, nat(lvl)); }

static Mach advance(const Rule *r, uint32_t fuel) {
    int forms = r->goal.kind == FORMS;
    return steps(fuel, r->ctx.env, forms, forms ? r->goal.m : to_call(fuel, r->ctx.env, r->goal.m));
}

static int is_descendant(Env env, uint32_t root, Val w) {
    return v_is_sym(w) && (w == sym(root) || is_part(w, resolve_all(env, sym(root))));
}
static int only_descendants(Env env, uint32_t root, Val v) {
    if (!is_fork(v)) return 1;
    if (v_is_sym(v)) return is_descendant(env, root, v);
    if (v_is_fork(v)) return only_descendants(env, root, v_left(v)) && only_descendants(env, root, v_right(v));
    return only_descendants(env, root, nodes[v].b);
}

static int forms_binder(const Rule *r, Val A, Val family, Tree proof) {
    Val U = universe(r->goal.lvl);
    uint32_t u = r->ctx.next;
    return is_fork(proof) && sub(r, r->ctx.env, u, has_type(U, A), fst(proof)) &&
           sub(r, learn_fresh(r->ctx.env, A, u), u + 1, succeeds((Mach){RUN, family, sym(u), push(RES, U, 0, NULL)}), snd(proof));
}

/* Read the request of the goal. Its own premise is *proof, then `resumes` checks what follows the request. */
static Request request_of(const Rule *r, uint32_t fuel, uint32_t code, Tree *proof) {
    Mach m = advance(r, fuel);
    Request req = {0, 0, 0, 0, 0};
    if (m.state == DONE) req = read_request(resolve(r->ctx.env, m.f));
    req.found = req.found && req.tag == stem(nat(code));
    *proof = req.found && req.resume == K(eff_pure) ? r->proofs : fst(r->proofs);
    return req;
}
static int resumes(const Rule *r, Request req) {
    return req.resume == K(eff_pure) ||
           sub(r, learn_request(r->ctx.env, req), r->ctx.next, with_machine(r->goal, run(req.resume, TRUE_V)), snd(r->proofs));
}

/* Give the call f(x) : family(x) the next variable as its result. */
static int uses_call(const Rule *r, Val f, Val A, Val family, Val x, uint32_t fuel) {
    Env env = r->ctx.env;
    uint32_t u = r->ctx.next;
    if (!in_scope(u, x) || !sub(r, env, u, has_type(A, x), fst(r->proofs))) return 0;
    Val type = eval(env, fuel, run(family, x));
    if (!type) return 0;
    Ctx after = {env, u + 1};
    Env typed = is_const(f) ? learn_typed(after, type, v_right(f)) : env;
    typed = settle(after, learn_typed((Ctx){typed, u + 1}, type, sym(u)));
    return sub(r, ADD(typed, .kind = MEMO, .a = f, .b = x, .lvl = u), u + 1, r->goal, snd(r->proofs));
}

/* The three shapes of a tree, built from fresh variables. */
static Val fresh_shape(int i, uint32_t n) { return i == 0 ? TRUE_V : i == 1 ? v_stem(sym(n)) : v_fork(sym(n), sym(n + 1)); }
static Tree third(Tree proofs, int i) { return i == 0 ? fst(proofs) : i == 1 ? fst(snd(proofs)) : snd(snd(proofs)); }
static int has_three(Tree proofs) { return is_fork(proofs) && is_fork(snd(proofs)); }

static int splits(const Rule *r, Tree u) {
    Env env = r->ctx.env;
    uint32_t n = r->ctx.next;
    if (!has_three(r->proofs)) return 0;
    for (uint32_t i = 0; i < 3; i++) {
        Ctx arm = {ADD(env, .kind = SUBST, .a = u, .b = fresh_shape((int)i, n)), n + i};
        if (!sub(r, relearn(env.log, arm, env), n + i, r->goal, third(r->proofs, (int)i))) return 0;
    }
    return 1;
}

static int splits_equality(const Rule *r, Val a, Val b) {
    Env env = r->ctx.env, cases[2] = {assume_eq_parts(env, a, b), ADD(env, .kind = NEQ, .a = a, .b = b)};
    uint32_t n = r->ctx.next;
    return is_fork(r->proofs) && sub(r, relearn(env.log, (Ctx){cases[0], n}, env), n, r->goal, fst(r->proofs)) &&
           sub(r, relearn(env.log, (Ctx){cases[1], n}, env), n, r->goal, snd(r->proofs));
}

static Env learn_run(uint32_t fuel, Ctx ctx, Mach m) {
    Sequence s = find_sequence(fuel, ctx, 1, m);
    return s.found ? learn_sequence(8, ctx, fuel, s) : invert(fuel, ctx, s.m, 0);
}

/* PureOp.Check */
static int closes(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t fuel = read_fuel(r->arg);
    const Goal *g = &r->goal;
    Mach m = advance(r, fuel);
    if (g->kind == FORMS) {
        if (m.state == DONE) return ordinary(resolve(env, m.f));
        if (returns_bool(m.st, m.f)) return 1;
        if (m.st) return 0;
        if (decides(r->ctx, m.f, 64) || has_level(env, m.f, g->lvl)) return 1;
        const Fact *f = env.log;
        while ((f = find(f, VALID, m.f)) && f->lvl != g->lvl) f = f->next;
        return f && is_strict_part(resolve_all(env, m.x), resolve_all(env, f->b));
    }
    if (m.state == DONE && (resolve(env, m.f) == TRUE_V || resolve(env, m.f) == DONE_V)) return 1;
    m = to_call(fuel, env, g->m);
    if (m.state != RUN || m.st) return 0;
    Val type = resolve(env, m.f);
    return has(env.log, TYPED, resolve(env, m.x), type) && decides(r->ctx, type, fuel);
}

/* PureOp.AndThen */
static int checks_sequence(const Rule *r) {
    Sequence s = find_sequence(read_fuel(r->arg), r->ctx, r->goal.kind == FORMS, r->goal.m);
    uint32_t n = r->ctx.next;
    return is_fork(r->proofs) && s.found &&
           sub(r, r->ctx.env, n, with_machine(r->goal, run(s.A, s.v)), fst(r->proofs)) &&
           sub(r, settle(r->ctx, learn_typed(r->ctx, s.A, s.v)), n, with_machine(r->goal, run(s.thunk, TRUE_V)), snd(r->proofs));
}

/* PureOp.StepHyp */
static int refines_hypothesis(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t n = r->ctx.next, u;
    if (!is_fork(r->arg) || !is_fork(snd(r->arg)) || !read_nat(fst(r->arg), &u)) return 0;
    Val x = sym(u), P = fst(snd(r->arg));
    uint32_t fuel = read_fuel(snd(snd(r->arg)));
    if (!has(env.log, TYPED, x, P) && !has(env.log, TYPED, resolve(env, x), P) && !has(env.log, PRED, x, P)) return 0;
    Sequence s = find_sequence(fuel, r->ctx, 1, reduce(1, resolve(env, P), resolve(env, x), NULL));
    if (s.found) return sub(r, settle(r->ctx, learn_sequence(8, r->ctx, fuel, s)), n, r->goal, r->proofs);
    Mach m = s.m;
    if (m.state == STUCK && is_triage(m.f) && is_descendant(env, u, m.x)) {
        if (!has_three(r->proofs)) return 0;
        for (uint32_t i = 0; i < 3; i++) {
            Val shape_i = fresh_shape((int)i, n);
            Ctx arm = {ADD(env, .kind = SUBST, .a = nodes[m.x].b, .b = shape_i), n + i};
            arm.env = learn_run(fuel, arm, reduce(1, m.f, shape_i, m.st));
            if (!sub(r, relearn(env.log, arm, env), n + i, r->goal, third(r->proofs, (int)i))) return 0;
        }
        return 1;
    }
    if (m.state != STUCK || !m.st) return sub(r, settle(r->ctx, invert(0, r->ctx, m, 0)), n, r->goal, r->proofs);
    Val answers[2];
    if (m.st->kind != RES || !only_descendants(env, u, resolve_all(env, m.f)) ||
        !only_descendants(env, u, resolve_all(env, m.x)) || !read_branches(m.st->a, &answers[0], &answers[1])) return 0;
    Env cases[2] = {env, env};
    if (v_is_eq1(m.f)) {
        cases[0] = assume_eq_parts(env, nodes[m.f].b, m.x);
        cases[1] = ADD(env, .kind = NEQ, .a = nodes[m.f].b, .b = m.x);
    } else if (v_is_sym(m.x)) cases[0] = ADD(env, .kind = PRED, .a = m.x, .b = m.f);
    if (!is_fork(r->proofs)) return 0;
    for (int i = 0; i < 2; i++) {
        Env learned = learn_run(fuel, (Ctx){cases[i], n}, deliver(m.st->next, 1, answers[i]));
        if (!sub(r, settle(r->ctx, learned), n, r->goal, i ? snd(r->proofs) : fst(r->proofs))) return 0;
    }
    return 1;
}

/* PureOp.SplitValid */
static int splits_formation(const Rule *r) {
    Env env = r->ctx.env;
    if (r->goal.kind != FORMS) return 0;
    uint32_t root = r->goal.root;
    Mach m = steps(read_fuel(r->arg), env, 1, r->goal.m);
    if (m.state == DONE) {
        Val w = resolve(env, m.f);
        return is_descendant(env, root, w) && splits(r, nodes[w].b);
    }
    if (m.state != STUCK) return 0;
    if (is_triage(m.f) && is_descendant(env, root, m.x)) return splits(r, nodes[m.x].b);
    return v_is_eq1(m.f) && only_descendants(env, root, resolve_all(env, nodes[m.f].b)) &&
           only_descendants(env, root, resolve_all(env, m.x)) &&
           splits_equality(r, resolve(env, nodes[m.f].b), resolve(env, m.x));
}

/* PureOp.StepGoal */
static int steps_goal(const Rule *r) {
    return r->goal.kind == EFF &&
           sub(r, r->ctx.env, r->ctx.next, succeeds(to_call(read_fuel(r->arg), r->ctx.env, r->goal.m)), r->proofs);
}

/* IndOp.MemoEval */
static int memos_eval(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t u = r->ctx.next;
    if (!is_fork(r->arg) || !is_fork(snd(r->arg))) return 0;
    Val f = fst(r->arg), x = fst(snd(r->arg));
    if (!in_scope(u, f) || !in_scope(u, x)) return 0;
    Val y = eval(env, read_fuel(snd(snd(r->arg))), run(f, x));
    if (!y) return 0;
    env = ADD(env, .kind = MEMO, .a = f, .b = x, .lvl = u);
    env = ADD(env, .kind = EQ, .a = sym(u), .b = y);
    env = ADD(env, .kind = SUBST, .a = nat(u), .b = y);
    return sub(r, env, u + 1, r->goal, r->proofs);
}

/* PureOp.Cut */
static int cuts(const Rule *r) {
    if (!is_fork(r->arg) || !is_fork(r->proofs)) return 0;
    Val type = stem(fst(r->arg)), v = stem(snd(r->arg));
    return sub(r, r->ctx.env, r->ctx.next, has_type(type, v), fst(r->proofs)) &&
           sub(r, settle(r->ctx, learn_typed(r->ctx, type, v)), r->ctx.next, r->goal, snd(r->proofs));
}

/* PiOp.Check, and IndOp.Check on functions */
static int introduces(const Rule *r, int inductive) {
    Tree proof;
    Request req = request_of(r, read_fuel(r->arg), 0, &proof);
    if (!req.found || !v_is_fork(req.rest)) return 0;
    Val family = v_left(req.rest), fn = v_right(req.rest);
    if (r->goal.kind == FORMS) return !inductive && forms_binder(r, req.A, family, proof) && resumes(r, req);
    uint32_t u = r->ctx.next;
    Val x = sym(u);
    Env env = learn_fresh(r->ctx.env, req.A, u);
    if (inductive) env = ADD(env, .kind = REC, .a = fn, .b = req.A, .c = family, .d = x);
    return sub(r, env, u + 1, succeeds((Mach){RUN, fn, x, push(FAM, family, x, NULL)}), proof) && resumes(r, req);
}

/* IndOp.Check and TreeRecOp.Check on formation goals: assume the type is formed on strict parts. */
static Env add_valid_parts(const Fact *f, Env env, Val x, Val fresh) {
    if (!f) return env;
    Env out = add_valid_parts(f->next, env, x, fresh);
    if (f->kind == VALID && is_strict_part(resolve_all(env, x), resolve_all(env, f->b)))
        out = ADD(out, .kind = VALID, .a = f->a, .b = fresh, .lvl = f->lvl);
    return out;
}
static int forms_by_induction(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t u = r->ctx.next, lvl = r->goal.lvl;
    Mach m = restart(steps(read_fuel(r->arg), env, 1, r->goal.m));
    if (m.state != RUN || m.st) return 0;
    env = add_valid_parts(env.log, env, m.x, sym(u));
    env = learn_fresh(ADD(env, .kind = VALID, .a = m.f, .b = sym(u), .lvl = lvl), K(Tree), u);
    return sub(r, env, u + 1, (Goal){FORMS, lvl, u, reduce(1, m.f, sym(u), NULL)}, r->proofs);
}

/* PiOp.App */
static int applies(const Rule *r) {
    Env env = r->ctx.env;
    Tree rest = snd(r->arg), sig = fst(rest);
    if (!is_fork(r->arg) || !is_fork(rest) || !is_fork(snd(rest)) || !is_fork(r->proofs) || !is_fork(sig)) return 0;
    Val f = resolve(env, fst(r->arg));
    const Fact *e = env.log;
    while ((e = find(e, PI, f)) && (e->b != fst(sig) || e->c != snd(sig))) e = e->next;
    return e && uses_call(r, f, e->b, e->c, resolve(env, fst(snd(rest))), read_fuel(snd(snd(rest))));
}

/* IndOp.App */
static int applies_hypothesis(const Rule *r) {
    Env env = r->ctx.env;
    if (!is_fork(r->arg) || !is_fork(snd(r->arg)) || !is_fork(r->proofs)) return 0;
    Val f = resolve(env, fst(r->arg)), x = resolve(env, fst(snd(r->arg)));
    const Fact *e = find(env.log, REC, f);
    return e && in_scope(r->ctx.next, x) && is_strict_part(resolve_all(env, x), resolve_all(env, e->d)) &&
           uses_call(r, f, e->b, e->c, x, read_fuel(snd(snd(r->arg))));
}

/* UnivOp.Check */
static int checks_universe(const Rule *r) {
    uint32_t fuel = r->arg == LEAF ? 32 : read_fuel(r->arg), lvl, u = r->ctx.next;
    Tree proof;
    Request req = request_of(r, fuel, 1, &proof);
    if (!req.found || !is_stem(req.A) || !read_nat(nodes[req.A].a, &lvl)) return 0;
    if (r->goal.kind == FORMS) return lvl < r->goal.lvl && resumes(r, req);
    return (has_level(r->ctx.env, req.rest, lvl) || decides(r->ctx, req.rest, fuel) ||
            sub(r, learn_fresh(r->ctx.env, K(Tree), u), u + 1, (Goal){FORMS, lvl, u, run(req.rest, sym(u))}, proof)) &&
           resumes(r, req);
}

/* UnivOp.Transfer */
static int transfers(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t lvl;
    if (!is_fork(r->arg) || r->goal.kind != EFF || !read_nat(snd(r->arg), &lvl)) return 0;
    Mach m = r->goal.m;
    for (uint32_t fuel = read_fuel(fst(r->arg)); m.state == RUN; fuel--, m = step(env, 0, m)) {
        Val type = resolve(env, m.f);
        if (!m.st && has(env.log, TYPED, resolve(env, m.x), type))
            return has_level(env, type, lvl) || sub(r, env, r->ctx.next, has_type(universe(lvl), type), r->proofs);
        if (!fuel) return 0;
    }
    return 0;
}

/* WOp.Check */
static int checks_w(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t fuel = read_fuel(r->arg), n = r->ctx.next;
    Tree proof;
    Request req = request_of(r, fuel, 2, &proof);
    if (!req.found || !v_is_fork(req.rest)) return 0;
    Val A = req.A, B = v_left(req.rest), w = v_right(req.rest);
    if (r->goal.kind == FORMS) return forms_binder(r, A, B, proof) && resumes(r, req);
    if (!v_is_fork(w) || !is_fork(proof) || !sub(r, env, n, has_type(A, v_left(w)), fst(proof))) return 0;
    Val positions = eval(env, fuel, run(B, v_left(w)));
    return positions && sub(r, env, n, has_type(apply_type(locked.Fn, positions, apply_type(locked.W, A, B)), v_right(w)), snd(proof)) &&
           resumes(r, req);
}

/* WOp.Unpack */
static int unpacks_w(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t n = r->ctx.next;
    const Fact *w = is_fork(r->arg) ? find(env.log, WTYPE, fork(TWO, fst(r->arg))) : NULL;
    if (!w) return 0;
    Env shaped = learn_fresh(env, w->b, n);
    Val node = v_fork(sym(n), sym(n + 1));
    Env next = relearn(env.log, (Ctx){ADD(shaped, .kind = SUBST, .a = fst(r->arg), .b = node), n + 2}, env);
    Val positions = eval(shaped, read_fuel(snd(r->arg)), run(w->c, sym(n)));
    if (positions)
        next = learn_typed((Ctx){next, n + 2}, apply_type(locked.Fn, positions, apply_type(locked.W, w->b, w->c)), sym(n + 1));
    return sub(r, next, n + 2, r->goal, r->proofs);
}

/* f delayed until x : A is known, as in the recursive calls of tree_rec */
static Val delayed(Val f, Val x) { return v_fork(v_stem(v_fork(TRUE_V, f)), v_fork(TRUE_V, x)); }
static Env learn_child(Env env, Val A, Val family, Val fn, Val x) {
    Val dom = apply_type(locked.Sigma, A, v_seal(K(eq_with), x));
    return dom != LEAF ? ADD(env, .kind = PI, .a = delayed(fn, x), .b = dom, .c = delayed(family, x)) : env;
}

/* TreeRecOp.Check on functions */
static int folds_tree(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t u = r->ctx.next, n = u + 1;
    Tree proof;
    Request req = request_of(r, read_fuel(r->arg), 0, &proof);
    if (!req.found || !v_is_fork(req.rest)) return 0;
    Val A = req.A, family = v_left(req.rest), fn = v_right(req.rest);
    if (!is_sealed(locked.tree_rec_h, fn) || !has_three(proof)) return 0;
    Mach m = steps(read_fuel(r->arg), env, 1, reduce(1, resolve(env, A), resolve(env, sym(u)), NULL));
    if (m.state != STUCK || !is_triage(m.f) || m.x != sym(u)) return 0;
    Env known = learn_fresh(env, A, u);
    Fact subject = {.kind = TYPED, .a = sym(u), .b = A};
    for (uint32_t i = 0; i < 3; i++) {
        if (i) known = learn_child(known, A, family, fn, sym(u + i));
        Val x = fresh_shape((int)i, n);
        Env arm = relearn(&subject, (Ctx){ADD(known, .kind = SUBST, .a = nat(u), .b = x), n + i}, known);
        if (!sub(r, arm, n + i, succeeds((Mach){RUN, fn, x, push(FAM, family, x, NULL)}), third(proof, (int)i))) return 0;
    }
    return resumes(r, req);
}

/* WRecOp.Check */
static int folds_w(const Rule *r) {
    Env env = r->ctx.env;
    uint32_t n = r->ctx.next;
    Tree proof;
    Request req = request_of(r, read_fuel(r->arg), 0, &proof);
    if (r->goal.kind != EFF || !req.found || !v_is_fork(req.rest)) return 0;
    Val family = v_left(req.rest), fn = v_right(req.rest);
    if (!is_sealed(locked.w_rec_h, fn)) return 0;
    Val r_dom = eval(env, 128, run(req.A, sym(n)));
    Request dom = r_dom ? read_request(r_dom) : (Request){0, 0, 0, 0, 0};
    if (!dom.found || dom.tag != stem(TWO) || dom.resume != K(eff_pure) || !in_scope(n, dom.A) || !v_is_fork(dom.rest) ||
        v_right(dom.rest) != sym(n) || !in_scope(n, v_left(dom.rest))) return 0;
    Val A = dom.A, B = v_left(dom.rest), W = apply_type(locked.W, A, B);
    Val at_shape = v_fork(v_stem(v_seal(K(w_at_shape), v_fork(W, family))), B);
    return req.A == W && sub(r, env, n, has_type(apply_type(locked.Pi, A, at_shape), resolve(env, v_right(v_right(fn)))), proof) &&
           resumes(r, req);
}

/* IntensionalOp.Split and SplitEq */
static int splits_any(const Rule *r) {
    uint32_t u;
    return read_nat(r->arg, &u) && u < r->ctx.next && splits(r, r->arg);
}
static int splits_any_equality(const Rule *r) {
    if (!is_fork(r->arg)) return 0;
    Val a = resolve(r->ctx.env, fst(r->arg)), b = resolve(r->ctx.env, snd(r->arg));
    return in_scope(r->ctx.next, a) && in_scope(r->ctx.next, b) && splits_equality(r, a, b);
}

/* A proof is ((true, (code, arg)), premises). A contradictory branch needs none.
   `branch` holds the premises of the rule above. The proof must lie on its right spine or hang left off it. */
static int prove(unsigned row, Ctx ctx, Goal goal, Tree branch, Tree proof) {
    if (ctx.env.pruned) return 1;
    while (is_fork(branch) && branch != proof) branch = nodes[branch].a == proof ? proof : nodes[branch].b;
    if (!is_fork(branch) || !is_fork(fst(proof)) || fst(fst(proof)) != LEAF) return 0;
    Tree op = snd(fst(proof));
    uint32_t code;
    if (!is_fork(op) || !read_nat(fst(op), &code)) return 0;
    Rule r = {row, ctx, goal, snd(op), snd(proof)};
#define NEEDS(cap) (row >> (cap) & 1) &&
    switch (code) {
    case 0: return closes(&r);
    case 1: return checks_sequence(&r);
    case 2: return refines_hypothesis(&r);
    case 3: return splits_formation(&r);
    case 4: return cuts(&r);
    case 5: return steps_goal(&r);
    case 6: return NEEDS(CAP_PI) introduces(&r, 0);
    case 7: return NEEDS(CAP_PI) applies(&r);
    case 8: return NEEDS(CAP_UNIV) checks_universe(&r);
    case 9: return NEEDS(CAP_UNIV) transfers(&r);
    case 10: return NEEDS(CAP_IND) (goal.kind == FORMS ? forms_by_induction(&r) : introduces(&r, 1));
    case 11: return NEEDS(CAP_IND) applies_hypothesis(&r);
    case 12: return NEEDS(CAP_IND) memos_eval(&r);
    case 13: return NEEDS(CAP_W) checks_w(&r);
    case 14: return NEEDS(CAP_W) unpacks_w(&r);
    case 15: return NEEDS(CAP_TREE_REC) (goal.kind == FORMS ? forms_by_induction(&r) : folds_tree(&r));
    case 16: return NEEDS(CAP_W_REC) folds_w(&r);
    case 17: return NEEDS(CAP_INTENSIONAL) splits_any(&r);
    case 18: return NEEDS(CAP_INTENSIONAL) splits_any_equality(&r);
    default: return 0;
    }
}

/* ---- 7. Certificates: (row, (deps, (type, (value, proof)))) ---- */

/* A row lists capabilities (number, leaf). */
static int read_row(Tree row, unsigned *caps) {
    for (*caps = 0; is_fork(row); row = nodes[row].b) {
        Tree cap = nodes[row].a;
        uint32_t n;
        if (!is_fork(cap) || nodes[cap].b != LEAF || !read_nat(nodes[cap].a, &n) || n > CAP_INTENSIONAL) return 0;
        *caps |= 1u << n;
    }
    return row == LEAF;
}

/* A dependency is checked on its own, then contributes only its claim. Shared dependencies are checked once. */
static int check_cert(Tree cert) {
    static Tree *known;
    static size_t known_count, known_cap;
    for (size_t i = 0; i < known_count; i++)
        if (known[i] == cert) return 1;
    Tree deps = snd(cert), type = snd(deps), val = snd(type), proof = snd(val);
    unsigned row, dep_row;
    if (!is_fork(cert) || !is_fork(deps) || !is_fork(type) || !is_fork(val) || !read_row(fst(cert), &row)) return 0;
    Env env = EMPTY;
    for (deps = fst(deps); is_fork(deps); deps = nodes[deps].b) {
        Tree dep = nodes[deps].a;
        if (!read_row(fst(dep), &dep_row) || (dep_row & ~row) || !check_cert(dep)) return 0;
        env = import_claim(env, fst(snd(snd(dep))), fst(snd(snd(snd(dep)))));
    }
    if (deps != LEAF || !prove(row, (Ctx){env, 0}, has_type(stem(fst(type)), stem(fst(val))), proof, proof)) return 0;
    if (known_count == known_cap) known = grow(known, known_cap = known_cap ? 2 * known_cap : 64, sizeof *known);
    known[known_count++] = cert;
    return 1;
}

int main(int argc, char **argv) {
    if (argc < 4) die(BAD_INPUT, "usage: disp_chk KERNEL.dcert LOCK.json CERT.dcert...", "");
    trees_init();
    read_tree(argv[1]);
    Hash *h = hash_trees();
#define FIND(name) locked.name = find_locked(argv[2], #name, h);
    VOCABULARY(FIND)
    free(h);
    ONE = nat(1);
    TWO = nat(2);
    THREE = nat(3);
    TRUE_V = stem(LEAF);
    FALSE_V = stem(TRUE_V);
    DONE_V = apply_closed(locked.eff_pure, LEAF);
    EQ_TRUE_V = apply_closed(locked.tree_eq, LEAF);
    return check_files(argc - 3, argv + 3, check_cert);
}
