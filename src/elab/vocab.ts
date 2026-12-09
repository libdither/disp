// The desugar vocabulary: every name the elaborator resolves from scope by
// convention when compiling surface syntax (literals, if/match/projection,
// binder->Pi, record/sum encodings). All such lookups funnel through sugarTree:
// a scope binding `elab_settings` — an association list of (name, payload)
// pairs, first match wins — re-points any target per scope without renaming
// kernel definitions; otherwise the bare name resolves as before.
// Declaration-protocol names (default_guard/let/test/given/check_module, the
// functor face, the guard request record) are deliberately not routed: they
// run while a module is loading, before any user configuration could exist.
import type { Tree } from "../eval/eager.js"
import { elab, type ScopeEntry } from "./state.js"
import { stringToTree } from "./literals.js"

export type SugarName =
  | "Pi"            // binder->Pi type desugar target + gate
  | "zero" | "succ" // numeric literals
  | "cond"          // if
  | "not"           // `!e` prefix logical negation
  | "tree_eq"       // `==` infix equality and `if let` tag comparison
  | "op_sub"        // `a - b` Rust-style `.sub` / `nat_pred` / `Nat.sub` dispatch
  | "op_lt"         // `a < b` / `a > b` Rust-style `.lt` / `nat_lt` dispatch
  | "op_le"         // `a <= b` / `a >= b` Rust-style `.le` / `nat_le` dispatch
  | "op_append"     // `a ++ b` list/string append dispatch
  | "prod"          // match
  | "eff_bind"      // `x <- e` block bind
  | "dot"           // projection vocabulary hook
  | "faced"         // '#'-marked record face field
  | "make_record" | "list_const" // record value literals + module tuples
  | "Record"        // module tuple typ former + record schema target
  | "Sigma"         // dependent record schema spine target
  | "LiftTo"        // dependent record constructor: a field's type seen from the record's universe level
  | "Type" | "Bool" // record/sum schema universe & predicate return type targets
  | "Telescope" | "proj_cell" | "derive_cell" // record type literals
  | "Coproduct" | "pair" // sum type literals
  | "pair_fst" | "pair_snd" // xs[k] constant-index unrolling & variant destructuring
  | "is_fork" | "is_leaf" | "is_stem" | "stem_child" // safe variant & tree-shape match guards
  | "idx"           // xs[i] computed-index runtime accessor
  | "fst" | "snd"   // .fst/.snd pair accessors (settings-scoped)
  | "ADT"           // `data` algebraic data type former
  | "Implicit"      // erased universal quantifier for `data` polymorphic constructors/eliminators and `[A] -> ...`
  | "Path"          // `a <-> b` / `a <->[T] b` cubical path type former
  | "Pair"          // `A * B` product type former
  | "Either"        // `A + B` sum type former (dispatches to `enum_merge` on schemas)
  | "enum_merge"    // `s1 + s2` enum/effect schema merge target
  | "as"            // inline `(e : T)` verified type ascription combinator
  | "type_world"    // world sub-universe restricting legal type annotations in this scope
  | "seed_eff_root"      // pinned `T_0` algebraic-effect verifier (`check_module_eff`) in `core/kernel.lock.json`
  | "seed_handler_stack" // pinned handler stack (`H_PURE` / `H_BASE` / `H_IND` / `H_FULL`) in `core/kernel.lock.json`
  | "seed_stack_of_row"  // row-to-handler-stack selector (`stack_of_row`) in `core/kernel.lock.json`
  | "seed_cert_gen"      // UNTRUSTED cert-generator (`(row, depth, fuel, entries) -> Option(certEntries)`)
  | "seed_root"          // legacy/compat root (`b_check_module`)
  | "seed_root_row"      // legacy/compat row root (`b_check_module_row`)
  | "seed_row"           // optional checking effect row (`ROW_PURE` / `ROW_BASE` / `ROW_FULL`)
  | "seed_cert"          // optional `T_1+` certified module checker (`SeedCertDirect` / `SeedCertWrap`)
  | "seed_depth"    // optional depth override for `seed_root`
  | "seed_fuel"     // optional fuel override for `seed_root`
  | "enum_tag"      // default enum tag encoding for `< ... >` ("name" | "idx" | custom `{name, idx} => tag`)

// Desugars that emit a var (binder->Pi, match's prod, the parser's eff_bind)
// mark it with this prefix; exprToCir resolves the mark through sugarTree so
// only sugar-emitted vars are re-pointed, never user-written names.
export const SUGAR_PREFIX = "@sugar:"
export const sugarVarName = (name: SugarName): string => SUGAR_PREFIX + name

// First (name, payload) hit in the elab_settings pair-list — a fork spine of
// fork(interned-name, payload) entries, so a settings value is host-walkable
// without the evaluator and a cons-prepend overrides an opened base list.
function settingsTarget(settings: Tree, name: SugarName): Tree | undefined {
  if (!elab.cs.classify || !elab.cs.equal) return undefined
  const key = stringToTree(name)
  let cur = elab.cs.classify(settings)
  while (cur.tag === "fork") {
    const entry = elab.cs.classify(cur.left)
    if (entry.tag === "fork" && elab.cs.equal(entry.left, key)) return entry.right
    cur = elab.cs.classify(cur.right)
  }
  return undefined
}

export function sugarTree(
  lookupEntry: (name: string) => ScopeEntry | undefined,
  name: SugarName,
): Tree | undefined {
  const settings = lookupEntry("elab_settings")?.tree
  if (settings != null) {
    const hit = settingsTarget(settings, name)
    if (hit != null) return hit
  }
  return lookupEntry(name)?.tree
}

// .fst/.snd are pair projections wherever pair_fst/pair_snd are in scope. An
// elab_settings entry re-points them (the archived kernel routes them back to
// its record cut); otherwise they resolve to the scope's pair_fst/pair_snd.
export function pairAccessor(
  lookupEntry: (name: string) => ScopeEntry | undefined,
  which: "fst" | "snd",
): Tree | undefined {
  const settings = lookupEntry("elab_settings")?.tree
  const raw = lookupEntry(which === "fst" ? "pair_fst" : "pair_snd")?.tree
  if (settings == null) return raw
  return settingsTarget(settings, which) ?? raw
}
