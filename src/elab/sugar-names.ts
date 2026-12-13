/// Pure, zero-dependency sugar vocabulary names shared by parser, inlay hints,
/// and elaborator without pulling elaborator state or `node:fs` into browser bundles.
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
  | "seed_mod_root"      // pinned check_mod for linked module certificates
  | "seed_import_gen"    // untrusted search with selected dependencies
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
