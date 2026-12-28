/* Reference evaluator: runs the locked check_cert tree on a certificate with the machine of core/lean/Tree.lean. */
#include "tree.h"

/* Frames: TO applies the result to x, RES applies f to the result, S continues S-reduction with (b, x),
   and MEMO records the result of the application (f, x). */
enum { TO, RES, S, MEMO };
typedef struct { uint32_t kind; Tree f, x; } Frame;
typedef struct { Tree f, x, result; } Memo;

static Frame *stack;
static size_t depth, stack_cap;
static Memo *memo;
enum { MEMO_SLOTS = 1 << 22 };

static void push(uint32_t kind, Tree f, Tree x) {
    if (depth == stack_cap) stack = grow(stack, stack_cap = stack_cap ? 2 * stack_cap : 1024, sizeof *stack);
    stack[depth++] = (Frame){kind, f, x};
}

/* An earlier result for the same application. Reduction is deterministic, so dropping entries only costs time. */
static Memo *memo_at(Tree f, Tree x) { return &memo[mix(f, x) & (MEMO_SLOTS - 1)]; }

static Tree apply(Tree f, Tree x) {
    size_t base = depth;
    for (;;) {
        Tree v = NONE, l = nodes[f].a, r = nodes[f].b;
        if (f == LEAF) v = stem(x);
        else if (is_stem(f)) v = fork(l, x);
        else if (l == LEAF) v = r;
        else {
            Memo *m = memo_at(f, x);
            if (m->f == f && m->x == x) v = m->result;
            else {
                push(MEMO, f, x);
                if (is_stem(l)) { push(S, r, x); f = nodes[l].a; }
                else if (x == LEAF) v = nodes[l].a;
                else if (is_stem(x)) { f = nodes[l].b; x = nodes[x].a; }
                else { push(TO, 0, nodes[x].b); f = r; x = nodes[x].a; }
            }
        }
        while (v) {
            if (depth == base) return v;
            Frame top = stack[--depth];
            if (top.kind == MEMO) *memo_at(top.f, top.x) = (Memo){top.f, top.x, v};
            else if (top.kind == TO) { f = v; x = top.x; v = NONE; }
            else if (top.kind == RES) { f = top.f; x = v; v = NONE; }
            else if (is_fork(v) && nodes[v].a == LEAF) v = nodes[v].b;
            else { push(RES, v, 0); f = top.f; x = top.x; v = NONE; }
        }
    }
}

static Tree check_cert;
static int accepts(Tree cert) { return apply(check_cert, cert) == LEAF; }

int main(int argc, char **argv) {
    if (argc < 4) die(BAD_INPUT, "usage: ref_eval KERNEL.dcert LOCK.json CERT.dcert...", "");
    trees_init();
    Tree last = read_tree(argv[1]);
    Hash *h = hash_trees(last);
    check_cert = find_locked(argv[2], "rootSha256", h, last);
    free(h);
    memo = calloc(MEMO_SLOTS, sizeof *memo);
    if (!memo) die(NO_RESOURCES, "out of memory", "");
    return check_files(argc - 3, argv + 3, accepts);
}
