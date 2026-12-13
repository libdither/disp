// Expr -> Cir -> Tree: scope resolution + value/type compilation. exprToCir is
// the one fold over the surface AST (mirrored case-for-case by the deleted
// in-language lib/elab/compile.disp; recover via git when re-validating);
// compileExpr/compileType are the entry points the driver calls.

import type { Tree } from "../eval/eager.js"
import type { Expr } from "../parse.js"
import type { BundleMethodMeta, BundleVariantMeta } from "../core/frontend.js"
import { type CoreExpr, coreApp, copySpan, spanOf, formatSpan } from "../core/ir.js"
import { elab, B, isPristineVocab, type ScopeEntry, type CompileSinks, type LicenseCert, type SigParam } from "./state.js"
import { cirToTree, eliminateLams, containsFree, collectFreeVars } from "./cir.js"
import { tryRewriteSelectLazy, tryNamedCall, binderToPi, peelTestMarker, exprMentions } from "./sugar.js"
import { stringToTree, accTree, recordFieldsFromTree, isSchemaTree } from "./literals.js"
import { sugarTree, sugarVarName, pairAccessor, SUGAR_PREFIX, type SugarName } from "./vocab.js"
import { qualified, pickOwner, typeOf, typeName, resolveUnderlyingType, underlyingTypeName, unwrapTryType, attachAnnParamTypes, inferPathType, withLocals, isLocal, lookupVariantFieldTypes, lookupVariantTagTree, isRegisteredVariant } from "./fields.js"

// Local aliases: exprToCir produces strictly S/K/I-free CoreExpr nodes.
type Cir = CoreExpr
const cap = coreApp

// moduleTupleCir: a resolved file's module tuple { record, typ } (§2.6 records):
//   record = a product of the file's exported values, keyed by name;
//   typ    = `Record [(name, declaredType)…]` over the *annotated* exports.
// Verification goes through the kernel's `verify` helper —
// `verify (use "f")` = `param_apply (use "f").typ (use "f").record` — so it
// runs UNDER the walker (parametricity guards apply to every export). It must
// NOT be the raw juxtaposition `(use "f").typ (use "f").record`, which bypasses
// the walker and would let a non-parametric export slip through. (Gradual:
// unannotated exports are absent from `typ`, so skipped.) Falls back to the bare
// value record when the cut/Record formers aren't in scope (e.g. files that don't
// open the kernel — they carry no checkable annotations anyway). `open use` is
// unaffected: it splices the export metadata, not this value. `use raw "f"` skips
// the file's annotations (no `typ`); it falls through to the bare value record
// since `entry.fieldTypes` are all null.
function moduleTupleCir(entry: ScopeEntry, lookupEntry: (name: string) => ScopeEntry | undefined): Cir {
  const make_record = sugarTree(lookupEntry, "make_record")
  const list_const = sugarTree(lookupEntry, "list_const")
  const Record = sugarTree(lookupEntry, "Record")
  if (!make_record || !list_const || !Record || !entry.fields || !entry.fieldTrees)
    return { tag: "lit", t: entry.tree! }
  const consList = (items: Tree[]): Tree => items.reduceRight<Tree>((acc, h) => elab.cs.fork(h, acc), elab.cs.leaf())
  const constWrap = (v: Tree): Tree => elab.cs.apply(list_const, v, B())
  const mkRecord = (names: string[], vals: Tree[]): Tree =>
    elab.cs.apply(elab.cs.apply(make_record, consList(names.map(stringToTree)), B()), consList(vals.map(constWrap)), B())
  const names = entry.fields, vals = entry.fieldTrees, types = entry.fieldTypes ?? []
  const valuesRecord = mkRecord(names, vals)
  // typ = Record [ pair name type ]  over annotated exports (pair = fork(name,type))
  const typEntries: Tree[] = []
  for (let i = 0; i < names.length; i++)
    if (types[i]) typEntries.push(elab.cs.fork(stringToTree(names[i]), types[i]!))
  const typ = elab.cs.apply(Record, consList(typEntries), B())
  return { tag: "lit", t: mkRecord(["record", "typ"], [valuesRecord, typ]) }
}

type ResolveUseFn = (path: string, raw?: boolean, fills?: Map<string, Tree>, fillEntries?: Map<string, ScopeEntry>) => ScopeEntry

// compileFills: the record literal of a module instantiation `use "f" { … }` —
// plain `name := value` fields (puns included), each compiled in the CURRENT
// scope. Members/trailing (a block in fill position) are rejected.
// Also captures record/module `ScopeEntry` metadata per fill so `open <given>` works natively.
function compileFills(
  rv: Extract<Expr, { tag: "recValue" }>,
  lookupEntry: (name: string) => ScopeEntry | undefined,
  resolveUse: ResolveUseFn,
  sinks?: CompileSinks,
): { fills: Map<string, Tree>; fillEntries: Map<string, ScopeEntry> } {
  if ((rv.members && rv.members.some(m => m.tag !== "field")) || rv.trailing != null)
    throw new Error("use fills: the fill record must be plain `name := value` fields")
  const fills = new Map<string, Tree>()
  const fillEntries = new Map<string, ScopeEntry>()
  for (const f of rv.fields) {
    if (f.value == null) throw new Error(`use fills: fill '${f.name}' has no value`)
    const tree = compileExpr(f.value, lookupEntry, resolveUse, sinks)
    fills.set(f.name, tree)
    const rec = resolveExprRecord(f.value, lookupEntry, resolveUse)
    if (rec) fillEntries.set(f.name, { ...rec, tree })
  }
  return { fills, fillEntries }
}

const atSpan = (e: Expr, msg: string): string => {
  const s = spanOf(e)
  return s ? `${msg} (at ${formatSpan(s)})` : msg
}

const isBlockLetApp = (e: Expr): e is Extract<Expr, { tag: "app" }> & { f: Extract<Expr, { tag: "binder" }> } =>
  e.tag === "app" && e.f.tag === "binder" && Boolean(e.f.fat) && e.f.params.length === 1

const isEffBindApp = (e: Expr): e is Extract<Expr, { tag: "app" }> & {
  f: Extract<Expr, { tag: "app" }>
  x: Extract<Expr, { tag: "binder" }>
} =>
  e.tag === "app"
  && e.f.tag === "app"
  && e.f.f.tag === "var"
  && e.f.f.name === sugarVarName("eff_bind")
  && e.x.tag === "binder"
  && Boolean(e.x.fat)
  && e.x.params.length === 1

/// True when `e` contains a postfix `?` (`try`) within the current function/block boundary
/// (stopping at nested closures, which form their own `?` return boundaries).
function hasTryInBoundary(e: Expr): boolean {
  switch (e.tag) {
    case "try": return true
    case "leaf": case "num": case "str": case "var": case "hole": case "use":
    case "binder": case "recType": case "sumType": case "recValue":
      return false
    case "app":
      if (isBlockLetApp(e)) return hasTryInBoundary(e.x) || hasTryInBoundary(e.f.body)
      if (isEffBindApp(e)) return hasTryInBoundary(e.f.x) || hasTryInBoundary(e.x.body)
      return hasTryInBoundary(e.f) || hasTryInBoundary(e.x)
    case "proj": return hasTryInBoundary(e.target)
    case "index": return hasTryInBoundary(e.target) || hasTryInBoundary(e.index)
    case "ann": return hasTryInBoundary(e.expr)
    case "if": return hasTryInBoundary(e.cond) || hasTryInBoundary(e.thenBody) || hasTryInBoundary(e.elseBody)
    case "match": return hasTryInBoundary(e.cond) || e.arms.some(a => hasTryInBoundary(a.body))
    case "path": return hasTryInBoundary(e.lhs) || hasTryInBoundary(e.rhs)
  }
}

/// Lower postfix `e?` inside one function/block boundary into `.and_then` chains
/// (`Option.and_then`, `Result.and_then`, or any receiver type's `.and_then`).
function lowerTryBoundary(
  root: Expr,
  lookupEntry: (name: string) => ScopeEntry | undefined,
): Expr {
  if (!hasTryInBoundary(root)) return root
  let nextId = 0

  const resolveBindExpr = (
    target: Expr,
    spanNode: Expr,
    curLookup: (name: string) => ScopeEntry | undefined,
  ): Expr => {
    const ty = typeOf(target, curLookup)
    const direct = typeName(ty)
    const base = ty ? underlyingTypeName(ty, curLookup) : null
    for (const tyName of [direct, base]) {
      if (!tyName) continue
      const q = qualified(tyName, "and_then")
      if (curLookup(q)?.tree != null) return { tag: "var", name: q }
    }
    if (direct != null) {
      throw new Error(atSpan(
        spanNode,
        `'?' on value of type '${direct}': no '${direct}.and_then'${base && base !== direct ? ` or '${base}.and_then'` : ""} method in scope`,
      ))
    }
    if (isLocal("eff_bind")) return { tag: "var", name: "eff_bind" }
    const hasOpt = curLookup("Option.and_then")?.tree != null
    const hasRes = curLookup("Result.and_then")?.tree != null
    if (hasOpt && !hasRes) return { tag: "var", name: "Option.and_then" }
    if (hasRes && !hasOpt) return { tag: "var", name: "Result.and_then" }
    throw new Error(atSpan(
      spanNode,
      `'?' on value of unknown type: annotate the value or parameter as 'Option(...)' or 'Result(...)'`,
    ))
  }

  const mkBind = (
    bindFn: Expr,
    scrut: Expr,
    varName: string,
    varDoc: Expr | null,
    body: Expr,
    spanNode: Expr,
  ): Expr =>
    copySpan(spanNode, {
      tag: "app",
      f: { tag: "app", f: bindFn, x: scrut },
      x: {
        tag: "binder",
        fat: true,
        params: [{ name: varName, type: null, ...(varDoc ? { doc: varDoc } : {}) }],
        body,
      },
    })

  const extract = (
    e: Expr,
    k: ((v: Expr) => Expr) | null,
    curLookup: (name: string) => ScopeEntry | undefined,
  ): Expr => {
    if (!hasTryInBoundary(e)) return k ? k(e) : e
    switch (e.tag) {
      case "try":
        return extract(e.expr, innerVal => {
          const bindFn = resolveBindExpr(innerVal, e, curLookup)
          const unwrappedTy = unwrapTryType(typeOf(innerVal, curLookup), curLookup)
          const tmp = `__try_${nextId++}`
          const body = withLocals(new Map([[tmp, unwrappedTy]]), () => {
            const v: Expr = { tag: "var", name: tmp }
            return k ? k(v) : v
          })
          return mkBind(bindFn, innerVal, tmp, unwrappedTy, body, e)
        }, curLookup)

      case "app": {
        if (isBlockLetApp(e)) {
          const p0 = e.f.params[0]
          const xName = p0.name ?? `_try_let_${nextId++}`
          const restLookup = (n: string) => (n === xName ? undefined : curLookup(n))
          // Direct fast path: `let x := inner?; rest` → `<Type>.and_then(inner, {x} => rest)` (no dummy redex)
          if (e.x.tag === "try") {
            const tryNode = e.x
            return extract(tryNode.expr, innerVal => {
              const bindFn = resolveBindExpr(innerVal, tryNode, curLookup)
              const xTy = p0.type ?? p0.doc ?? unwrapTryType(typeOf(innerVal, curLookup), curLookup)
              const loweredRest = withLocals(new Map([[xName, xTy]]), () => extract(e.f.body, k, restLookup))
              return mkBind(bindFn, innerVal, xName, xTy, loweredRest, tryNode)
            }, curLookup)
          }
          return extract(e.x, valPure => {
            const xTy = p0.type ?? p0.doc ?? typeOf(valPure, curLookup)
            const loweredRest = withLocals(new Map([[xName, xTy]]), () => extract(e.f.body, k, restLookup))
            const nextParam = xTy && p0.type == null && p0.doc == null ? { ...p0, doc: xTy } : p0
            return copySpan(e, {
              tag: "app",
              f: { ...e.f, params: [nextParam], body: loweredRest },
              x: valPure,
            })
          }, curLookup)
        }
        if (isEffBindApp(e)) {
          const p0 = e.x.params[0]
          const xName = p0.name ?? `_try_bind_${nextId++}`
          const restLookup = (n: string) => (n === xName ? undefined : curLookup(n))
          return extract(e.f.x, rhsPure => {
            const loweredRest = withLocals(new Map([[xName, p0.doc ?? p0.type ?? null]]), () =>
              extract(e.x.body, k, restLookup))
            return copySpan(e, {
              tag: "app",
              f: copySpan(e.f, { tag: "app", f: e.f.f, x: rhsPure }),
              x: { ...e.x, body: loweredRest },
            })
          }, curLookup)
        }
        return extract(e.f, fP =>
          extract(e.x, xP => {
            const app: Expr = copySpan(e, { tag: "app" as const, f: fP, x: xP })
            return k ? k(app) : app
          }, curLookup), curLookup)
      }

      case "proj":
        return extract(e.target, tP => {
          const p: Expr = copySpan(e, { tag: "proj" as const, target: tP, field: e.field })
          return k ? k(p) : p
        }, curLookup)

      case "index":
        return extract(e.target, tP =>
          extract(e.index, iP => {
            const idx: Expr = copySpan(e, { tag: "index" as const, target: tP, index: iP })
            return k ? k(idx) : idx
          }, curLookup), curLookup)

      case "ann":
        return extract(e.expr, vP => {
          const a: Expr = copySpan(e, { ...e, expr: vP })
          return k ? k(a) : a
        }, curLookup)

      case "if":
        return extract(e.cond, cP => {
          if (k === null) {
            return copySpan(e, {
              tag: "if",
              cond: cP,
              thenBody: extract(e.thenBody, null, curLookup),
              elseBody: extract(e.elseBody, null, curLookup),
            })
          }
          // Non-tail `if` containing `?` in a branch: bind continuation once to avoid duplicating `k`.
          const kName = `__try_k_${nextId++}`
          const rName = `__try_r_${nextId++}`
          const resTy = typeOf(e, curLookup)
          const kBody = withLocals(new Map([[rName, resTy]]), () => k({ tag: "var", name: rName }))
          const callK = (v: Expr): Expr => ({ tag: "app", f: { tag: "var", name: kName }, x: v })
          const branched: Expr = copySpan(e, {
            tag: "if",
            cond: cP,
            thenBody: extract(e.thenBody, callK, curLookup),
            elseBody: extract(e.elseBody, callK, curLookup),
          })
          return {
            tag: "app",
            f: { tag: "binder", fat: true, params: [{ name: kName, type: null }], body: branched },
            x: {
              tag: "binder",
              fat: true,
              params: [{ name: rName, type: null, ...(resTy ? { doc: resTy } : {}) }],
              body: kBody,
            },
          }
        }, curLookup)

      case "match":
        return extract(e.cond, cP => {
          const lowerArms = (armK: ((v: Expr) => Expr) | null) =>
            e.arms.map(arm => {
              const bset = new Set(arm.binders.filter(b => b && b !== "_"))
              const armLookup = (n: string) => (bset.has(n) ? undefined : curLookup(n))
              return { ...arm, body: extract(arm.body, armK, armLookup) }
            })
          if (k === null) {
            return copySpan(e, { ...e, cond: cP, arms: lowerArms(null) })
          }
          const kName = `__try_k_${nextId++}`
          const rName = `__try_r_${nextId++}`
          const resTy = typeOf(e, curLookup)
          const kBody = withLocals(new Map([[rName, resTy]]), () => k({ tag: "var", name: rName }))
          const callK = (v: Expr): Expr => ({ tag: "app", f: { tag: "var", name: kName }, x: v })
          const matched: Expr = copySpan(e, { ...e, cond: cP, arms: lowerArms(callK) })
          return {
            tag: "app",
            f: { tag: "binder", fat: true, params: [{ name: kName, type: null }], body: matched },
            x: {
              tag: "binder",
              fat: true,
              params: [{ name: rName, type: null, ...(resTy ? { doc: resTy } : {}) }],
              body: kBody,
            },
          }
        }, curLookup)

      case "path":
        return extract(e.lhs, lP =>
          extract(e.rhs, rP => {
            const p = copySpan(e, { ...e, lhs: lP, rhs: rP })
            return k ? k(p) : p
          }, curLookup), curLookup)

      default:
        return k ? k(e) : e
    }
  }

  return extract(root, null, lookupEntry)
}

// Expr → Cir, with scope lookup and use-resolution.
export function exprToCir(
  e: Expr,
  lookupEntry: (name: string) => ScopeEntry | undefined,
  resolveUse: ResolveUseFn,
  sinks?: CompileSinks,
): Cir {
  return copySpan(e, exprToCirInner(e, lookupEntry, resolveUse, sinks))
}

function exprToCirInner(
  e: Expr,
  lookupEntry: (name: string) => ScopeEntry | undefined,
  resolveUse: ResolveUseFn,
  sinks?: CompileSinks,
): Cir {
  switch (e.tag) {
    case "leaf": return { tag: "lit", t: elab.cs.leaf() }
    case "num": {
      const zero = sugarTree(lookupEntry, "zero")
      const succ = sugarTree(lookupEntry, "succ")
      if (!zero || !succ) throw new Error(atSpan(e, `numeric literal ${e.value}: zero and succ must be in scope`))
      let result = zero
      for (let i = 0; i < e.value; i++) {
        result = elab.cs.apply(succ, result, B())
      }
      return { tag: "lit", t: result }
    }
    case "str": return { tag: "lit", t: stringToTree(e.value) }
    case "var": {
      // A desugar-emitted var (SUGAR_PREFIX mark) resolves through the settings
      // funnel; unresolved, it degrades to the bare name (the legacy free var).
      if (e.name.startsWith(SUGAR_PREFIX)) {
        const bare = e.name.slice(SUGAR_PREFIX.length) as SugarName
        const target = sugarTree(lookupEntry, bare)
        return target ? { tag: "lit", t: target } : { tag: "var", name: bare }
      }
      const entry = lookupEntry(e.name)
      if (entry?.tree) return { tag: "lit", t: entry.tree }
      // a bare record field: the one record in scope that has it (fields.ts)
      if (entry === undefined && !isLocal(e.name)) {
        const owner = pickOwner(null, e.name, lookupEntry, true, true)
        if (owner) return { tag: "lit", t: lookupEntry(qualified(owner, e.name))!.tree! }
      }
      return { tag: "var", name: e.name }
    }
    case "hole": throw new Error(atSpan(e, "hole '_' cannot appear in untyped compilation"))
    case "app": {
      // Module instantiation: `use "f" { fills }` — a record literal applied
      // directly to a use-atom supplies the file's declared givens (MODULES.md).
      // Detected structurally; resolveUse validates the fills against the
      // pre-scanned given list (unknown names / missing fills error there).
      if (e.f.tag === "use" && e.x.tag === "recValue") {
        const { fills, fillEntries } = compileFills(e.x, lookupEntry, resolveUse, sinks)
        const entry = resolveUse(e.f.path, e.f.raw, fills, fillEntries)
        return moduleTupleCir(entry, lookupEntry)
      }
      // S2: rewrite `select_lazy (\_ -> A) (\_ -> B) cond [args...]` to
      // `if cond then A else B [args...]` so the recursive branch
      // bodies don't hit cirToTree's eager K-body reduction. See
      // tryRewriteSelectLazy for details.
      const rewritten = tryRewriteSelectLazy(e, lookupEntry)
      if (rewritten !== null) return exprToCir(rewritten, lookupEntry, resolveUse, sinks)
      // Fast-path `x == 0` / `0 == x` / `x == []` / `[] == x` → `is_leaf(x)` when `is_leaf`
      // is in scope: `0 === zero === nil === [] === Leaf`, so `tree_eq(x, Leaf)` is bit-identical
      // to `is_leaf(x)` while costing a single triage step in both runtime and kernel proofs.
      if (e.f.tag === "app" && e.f.f.tag === "var" && e.f.f.name === sugarVarName("tree_eq")) {
        const isLeafTree = sugarTree(lookupEntry, "is_leaf")
        if (isLeafTree) {
          const isZeroOrLeaf = (x: Expr): boolean => (x.tag === "num" && x.value === 0) || x.tag === "leaf"
          if (isZeroOrLeaf(e.x)) {
            return cap({ tag: "lit", t: isLeafTree }, exprToCir(e.f.x, lookupEntry, resolveUse, sinks))
          }
          if (isZeroOrLeaf(e.f.x)) {
            return cap({ tag: "lit", t: isLeafTree }, exprToCir(e.x, lookupEntry, resolveUse, sinks))
          }
        }
      }
      // Rust-style binary operator dispatch on `+`, `*`, `-`, `<`, `<=`, `++`:
      // Checks receiver/operand type's `.add`/`.mul`/`.sub`/`.lt`/`.le`/`.append` method first
      // (unfolding `Refine`/`The`/`Lift` and type aliases when the outer alias has no method);
      // `+` keeps `Enum.merge` on schemas and `Either` on types, `*` keeps `Pair` on types.
      if (e.f.tag === "app" && e.f.f.tag === "var" && e.f.f.name.startsWith(SUGAR_PREFIX)) {
        const opName = e.f.f.name.slice(SUGAR_PREFIX.length)
        const lhsE = e.f.x
        const rhsE = e.x
        const isUnivName = (n: string | null): boolean =>
          n === "Type" || n === "Type_0" || n === "Type_1" || n === "Type_2"
          || n === "SetType_0" || n === "TotalType_0" || n === "TypeFam"
        const valueTypesOfPair = (): { direct: string | null; base: string | null } => {
          const taExpr = typeOf(lhsE, lookupEntry)
          const ta = typeName(taExpr)
          if (ta && !isUnivName(ta) && ta !== "Tree") {
            return { direct: ta, base: underlyingTypeName(taExpr, lookupEntry) ?? ta }
          }
          const tbExpr = typeOf(rhsE, lookupEntry)
          const tb = typeName(tbExpr)
          if (tb && !isUnivName(tb) && tb !== "Tree") {
            return { direct: tb, base: underlyingTypeName(tbExpr, lookupEntry) ?? tb }
          }
          return { direct: null, base: null }
        }
        const lookupOpMethod = (
          vty: { direct: string | null; base: string | null },
          methods: readonly string[],
        ): Tree | undefined => {
          for (const ty of [vty.direct, vty.base]) {
            if (!ty) continue
            for (const m of methods) {
              const hit = lookupEntry(qualified(ty, m))?.tree
              if (hit) return hit
            }
          }
          return undefined
        }
        const isNumLit = (x: Expr, n?: number): boolean => x.tag === "num" && (n === undefined || x.value === n)
        const isTypeLike = (x: Expr): boolean => {
          if (x.tag === "app" && x.f.tag === "app" && x.f.f.tag === "var") {
            const hd = x.f.f.name
            if (hd === sugarVarName("Either") || hd === sugarVarName("Pair")) {
              return isTypeLike(x.f.x) || isTypeLike(x.x)
            }
            if (hd === sugarVarName("op_sub") || hd === sugarVarName("op_lt")
                || hd === sugarVarName("op_le") || hd === sugarVarName("op_append")
                || hd === sugarVarName("tree_eq")) {
              return false
            }
          }
          if (isUnivName(typeName(typeOf(x, lookupEntry)))) return true
          if (x.tag === "recType" || x.tag === "sumType" || (x.tag === "binder" && !x.fat)) return true
          let head: Expr = x
          while (head.tag === "app") head = head.f
          if (head.tag === "var") {
            const n = head.name.startsWith(SUGAR_PREFIX) ? head.name.slice(SUGAR_PREFIX.length) : head.name
            const leafName = n.includes(".") ? n.slice(n.lastIndexOf(".") + 1) : n
            if (/^[A-Z]/.test(leafName) && typeName(typeOf(x, lookupEntry)) == null) return true
          }
          return false
        }
        const hasTypeSide = (): boolean => isTypeLike(lhsE) || isTypeLike(rhsE)

        if (opName === "Either") {
          // 1. Enum/effect schema merge (`A.schema + B.schema`, `Color.schema + < Cyan >`)
          const mergeTree = sugarTree(lookupEntry, "enum_merge") ?? lookupEntry("Enum.merge")?.tree
          if (mergeTree) {
            const aCir = exprToCir(lhsE, lookupEntry, resolveUse, sinks)
            const bCir = exprToCir(rhsE, lookupEntry, resolveUse, sinks)
            const schemaHeads = [mergeTree, lookupEntry("Enum.merge")?.tree, lookupEntry("Enum.prefix")?.tree]
              .filter((t): t is Tree => t != null)
            const isSchemaHead = (c: Cir): boolean => {
              let cur: Cir = c
              while (cur.tag === "app") cur = cur.f
              return cur.tag === "lit" && schemaHeads.some(h => elab.cs.equal?.(cur.t, h))
            }
            const isSchemaSide = (c: Cir, orig: Expr): boolean =>
              orig.tag === "sumType"
              || (orig.tag === "binder" && orig.body.tag === "sumType")
              || (c.tag === "lit" && isSchemaTree(c.t))
              || (c.tag === "app" && isSchemaHead(c))
            const aIsSchema = isSchemaSide(aCir, lhsE)
            const bIsSchema = isSchemaSide(bCir, rhsE)
            if (aIsSchema && bIsSchema) return cap(cap({ tag: "lit", t: mergeTree }, aCir), bCir)
            if (aIsSchema !== bIsSchema) {
              throw new Error(atSpan(e, "cannot combine an enum/effect schema with a non-schema using '+' — use '.schema' on both sides"))
            }
          }
          // 2. Rust-style value `.add` dispatch (`x + 1` on Nat fast-paths to `succ(x)`)
          if (!hasTypeSide()) {
            const vty = valueTypesOfPair()
            if ((vty.base === "Nat" || vty.base === null) && (isNumLit(lhsE, 1) || isNumLit(rhsE, 1))) {
              const succTree = sugarTree(lookupEntry, "succ")
              if (succTree) {
                const other = isNumLit(rhsE, 1) ? lhsE : rhsE
                return cap({ tag: "lit", t: succTree }, exprToCir(other, lookupEntry, resolveUse, sinks))
              }
            }
            const addTree = lookupOpMethod(vty, ["add"])
              ?? (vty.base === "Nat" || vty.base === null ? (lookupEntry("Nat.add")?.tree ?? lookupEntry("raw_nat_add")?.tree) : undefined)
            if (addTree) {
              return cap(
                cap({ tag: "lit", t: addTree }, exprToCir(lhsE, lookupEntry, resolveUse, sinks)),
                exprToCir(rhsE, lookupEntry, resolveUse, sinks),
              )
            }
            if (vty.direct != null) {
              throw new Error(atSpan(e, `'+' operator on '${vty.direct}': no '${vty.direct}.add'${vty.base && vty.base !== vty.direct ? ` or '${vty.base}.add'` : ""} method in scope`))
            }
          }
          // 3. Fall through to type-level `Either(lhs, rhs)`.
        } else if (opName === "Pair") {
          if (!hasTypeSide()) {
            const vty = valueTypesOfPair()
            const mulTree = lookupOpMethod(vty, ["mul"])
              ?? (vty.base === "Nat" || vty.base === null ? (lookupEntry("Nat.mul")?.tree ?? lookupEntry("raw_nat_mul")?.tree) : undefined)
            if (mulTree) {
              return cap(
                cap({ tag: "lit", t: mulTree }, exprToCir(lhsE, lookupEntry, resolveUse, sinks)),
                exprToCir(rhsE, lookupEntry, resolveUse, sinks),
              )
            }
            if (vty.direct != null) {
              throw new Error(atSpan(e, `'*' operator on '${vty.direct}': no '${vty.direct}.mul'${vty.base && vty.base !== vty.direct ? ` or '${vty.base}.mul'` : ""} method in scope`))
            }
          }
          // Fall through to type-level `Pair(lhs, rhs)`.
        } else if (opName === "op_sub") {
          const vty = valueTypesOfPair()
          if ((vty.base === "Nat" || vty.base === null) && isNumLit(rhsE, 1)) {
            const predTree = lookupEntry("nat_pred")?.tree ?? lookupEntry("Nat.pred")?.tree
            if (predTree) {
              return cap({ tag: "lit", t: predTree }, exprToCir(lhsE, lookupEntry, resolveUse, sinks))
            }
          }
          const subTree = lookupOpMethod(vty, ["sub"])
            ?? lookupEntry("Nat.sub")?.tree
            ?? lookupEntry("Nat.saturating_sub")?.tree
            ?? lookupEntry("raw_nat_sub")?.tree
          if (!subTree) {
            throw new Error(atSpan(e, `'-' operator: no '.sub' method or 'Nat.sub' / 'raw_nat_sub' in scope`))
          }
          return cap(
            cap({ tag: "lit", t: subTree }, exprToCir(lhsE, lookupEntry, resolveUse, sinks)),
            exprToCir(rhsE, lookupEntry, resolveUse, sinks),
          )
        } else if (opName === "op_lt" || opName === "op_le") {
          const isLt = opName === "op_lt"
          const vty = valueTypesOfPair()
          const cmpTree = lookupOpMethod(vty, isLt ? ["lt", "lt_u"] : ["le", "le_u"])
            ?? lookupEntry(isLt ? "nat_lt" : "nat_le")?.tree
            ?? lookupEntry(isLt ? "Nat.lt" : "Nat.le")?.tree
          if (!cmpTree) {
            throw new Error(atSpan(e, `'${isLt ? "<" : "<="}' operator: no '.${isLt ? "lt" : "le"}' or '${isLt ? "nat_lt" : "nat_le"}' in scope`))
          }
          return cap(
            cap({ tag: "lit", t: cmpTree }, exprToCir(lhsE, lookupEntry, resolveUse, sinks)),
            exprToCir(rhsE, lookupEntry, resolveUse, sinks),
          )
        } else if (opName === "op_append") {
          const vty = valueTypesOfPair()
          const nonListVty = {
            direct: vty.direct && vty.direct !== "List" ? vty.direct : null,
            base: vty.base && vty.base !== "List" ? vty.base : null,
          }
          const appTree = lookupOpMethod(nonListVty, ["append"])
            ?? lookupEntry("raw_append")?.tree
            ?? lookupOpMethod(vty, ["append"])
            ?? lookupEntry("append")?.tree
            ?? lookupEntry("List.append")?.tree
          if (!appTree) {
            throw new Error(atSpan(e, `'++' operator: no '.append', 'append', or 'raw_append' in scope`))
          }
          return cap(
            cap({ tag: "lit", t: appTree }, exprToCir(lhsE, lookupEntry, resolveUse, sinks)),
            exprToCir(rhsE, lookupEntry, resolveUse, sinks),
          )
        }
      }
      // Named / default / reorderable arguments: if the head has a tracked
      // signature and the first arg is a matching record, rewrite to the
      // canonical positional/partial call (see § named-arg resolution).
      const named = tryNamedCall(e, lookupEntry)
      if (named !== null) return exprToCir(named, lookupEntry, resolveUse, sinks)
      // a block `let` is a one-parameter lambda applied to its value: the binder takes the value's type
      const f = e.f.tag === "binder" && e.f.fat && e.f.params.length === 1 && e.f.params[0].type == null && e.f.params[0].doc == null
        ? { ...e.f, params: [{ ...e.f.params[0], doc: typeOf(e.x, lookupEntry) }] }
        : e.f
      return { tag: "app",
        f: exprToCir(f, lookupEntry, resolveUse, sinks),
        x: exprToCir(e.x, lookupEntry, resolveUse, sinks),
      }
    }
    case "ann": {
      // Block-let annotations (`let x : T := v`, tagged with `letName`) record
      // closed (type, value) claims for the module's deferred verify batch and
      // erase at runtime. Inline parenthesized ascriptions `(e : T)` compile
      // through the scope vocabulary (`as`) to `as(T, e)` whenever `as` is in
      // scope, and erase otherwise (raw / kernel-less scopes).
      const innerExpr = attachAnnParamTypes(e.expr, e.type)
      const inner = exprToCir(innerExpr, lookupEntry, resolveUse, sinks)
      if (e.letName && !e.isRec) {
        if (sinks?.recordAnn) {
          const vfv: string[] = []
          collectFreeVars(inner, new Set(), vfv, new Set())
          if (vfv.length === 0) {
            const tyCir = exprToCir(sugarTree(lookupEntry, "Pi") ? binderToPi(e.type) : e.type, lookupEntry, resolveUse, sinks)
            const tfv: string[] = []
            collectFreeVars(tyCir, new Set(), tfv, new Set())
            if (tfv.length === 0)
              sinks.recordAnn(e.letName, cirToTree(eliminateLams(tyCir)), cirToTree(eliminateLams(inner)))
          }
        }
        return inner
      }
      const asTree = sinks?.raw ? null : sugarTree(lookupEntry, "as")
      const twTree = sinks?.raw ? null : sugarTree(lookupEntry, "type_world")
      if (asTree || twTree) {
        const tyExpr = sugarTree(lookupEntry, "Pi") ? binderToPi(e.type) : e.type
        const tyCir = exprToCir(tyExpr, lookupEntry, resolveUse, sinks)
        if (twTree && sinks?.recordAnn) {
          const tfv: string[] = []
          collectFreeVars(tyCir, new Set(), tfv, new Set())
          if (tfv.length === 0)
            sinks.recordAnn("ascription (type)", twTree, cirToTree(eliminateLams(tyCir)))
        }
        if (asTree) return cap(cap({ tag: "lit", t: asTree }, tyCir), inner)
      }
      return inner
    }
    case "binder": {
      // A thin (->) binder IS a Pi type wherever it appears once the sugar
      // target resolves; value lambdas are fat (=>). Kernel-less scopes keep
      // the legacy lambda reading of thin binders.
      if (!e.fat && sugarTree(lookupEntry, "Pi")) {
        if (e.params.every(p => p.type != null))
          return exprToCir(binderToPi(e), lookupEntry, resolveUse, sinks)
        throw new Error("a '->' binder is a Pi type (every parameter needs ': T'); write value lambdas as '{x} => body'")
      }
      // Shadow binder params so they don't resolve to scope entries.
      // (Projection on a bound variable is the runtime §2.6 cut — no
      // compile-time field metadata is needed.)
      const paramNames = new Set(e.params.map((p, i) => p.name ?? `_anon${i}`))
      const shadowedLookup = (name: string): ScopeEntry | undefined => {
        if (paramNames.has(name)) return undefined
        return lookupEntry(name)
      }

      const locals = new Map(e.params.map((p, i) => [p.name ?? `_anon${i}`, p.doc ?? p.type ?? null]))
      let body = withLocals(locals, () => {
        const lowered = e.fat ? lowerTryBoundary(e.body, shadowedLookup) : e.body
        return exprToCir(lowered, shadowedLookup, resolveUse, sinks)
      })
      for (let i = e.params.length - 1; i >= 0; i--) {
        const name = e.params[i].name ?? `_anon${i}`
        body = { tag: "lam", x: name, body }
      }
      return body
    }
    case "recType": {
      const leafCir: Cir = { tag: "lit", t: elab.cs.leaf() }
      const forkCir = (a: Cir, b: Cir): Cir => cap(cap(leafCir, a), b)
      const descOf = (ty: Expr | null | undefined): Tree => {
        if (!ty) return stringToTree("Tree")
        if (ty.tag === "var") return stringToTree(ty.name.startsWith(SUGAR_PREFIX) ? ty.name.slice(SUGAR_PREFIX.length) : ty.name)
        if (ty.tag === "app") return elab.cs.fork(stringToTree("TApp"), elab.cs.fork(descOf(ty.f), descOf(ty.x)))
        if (ty.tag === "binder" && !ty.fat) {
          let cur = descOf(ty.body)
          for (let k = ty.params.length - 1; k >= 0; k--)
            cur = elab.cs.fork(stringToTree("TFn"), elab.cs.fork(descOf(ty.params[k].type), cur))
          return cur
        }
        return stringToTree("Tree")
      }
      // Archived live-kernel telescope mode: when `Telescope`, `proj_cell`, and `derive_cell`
      // are in scope (and not raw), lower to wait-form telescope cells as before.
      const TelescopeTree = sinks?.raw ? undefined : sugarTree(lookupEntry, "Telescope")
      const projCellTree = sinks?.raw ? undefined : sugarTree(lookupEntry, "proj_cell")
      const derivCellTree = sinks?.raw ? undefined : sugarTree(lookupEntry, "derive_cell")
      if (TelescopeTree && projCellTree && derivCellTree) {
        let teleCir: Cir = leafCir
        for (let i = e.fields.length - 1; i >= 0; i--) {
          const f = e.fields[i]
          const priorNames = new Set(e.fields.slice(0, i).map(p => p.name))
          const shadowed = (n: string): ScopeEntry | undefined =>
            priorNames.has(n) ? {} : lookupEntry(n)
          const nameCir: Cir = { tag: "lit", t: stringToTree(f.name) }
          const entryCir: Cir = f.value != null
            ? cap(cap({ tag: "lit", t: derivCellTree }, nameCir),
                  exprToCir(f.value, shadowed, resolveUse, sinks))
            : cap(cap({ tag: "lit", t: projCellTree }, nameCir),
                  exprToCir(
                    sugarTree(lookupEntry, "Pi") ? binderToPi(f.type ?? { tag: "var", name: "Tree" }) : (f.type ?? { tag: "var", name: "Tree" }),
                    shadowed, resolveUse, sinks))
          teleCir = cap(cap(leafCir, entryCir), { tag: "lam", x: f.name, body: teleCir })
        }
        return cap({ tag: "lit", t: TelescopeTree }, teleCir)
      }
      // Live kernel checked schema: carries `elab_settings`-resolved formers + compiled fields.
      // When any field type references an earlier field name, lowers to a dependent telescope
      // `CheckedDepRecSchema` (`Sigma` spine); otherwise keeps the fast positional `CheckedRecSchema`.
      const RecT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Record")
      const PiT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Pi")
      const TyT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Type")
      const ImpT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Implicit")
      const SigmaT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Sigma")
      // `{R, A} => A` where the scope has no `LiftTo` (a kernel without explicit universe lifting)
      const LiftToT = (sinks?.raw ? undefined : sugarTree(lookupEntry, "LiftTo")) ?? elab.cs.fork(elab.cs.leaf(), cirToTree({ tag: "I" }))
      if (RecT && PiT && TyT) {
        const isDependedOn = e.fields.map(() => false)
        let hasAnyDep = false
        for (let i = 1; i < e.fields.length; i++) {
          const fty = e.fields[i].type
          if (!fty) continue
          for (let j = 0; j < i; j++) {
            if (exprMentions(fty, e.fields[j].name)) {
              isDependedOn[j] = true
              hasAnyDep = true
            }
          }
        }
        const impCir: Cir = { tag: "lit", t: ImpT ?? elab.cs.leaf() }
        if (hasAnyDep && SigmaT) {
          // Disp Bool encoding: `true = leaf`, `false = stem(leaf)` (lib/prelude.disp)
          const trueCir: Cir = leafCir
          const falseCir: Cir = { tag: "lit", t: elab.cs.stem(elab.cs.leaf()) }
          let teleCir: Cir = leafCir
          for (let i = e.fields.length - 1; i >= 0; i--) {
            const f = e.fields[i]
            const nameCir: Cir = { tag: "lit", t: stringToTree(f.name) }
            const depCir: Cir = isDependedOn[i] ? trueCir : falseCir
            const priorNames = new Set(e.fields.slice(0, i).map(p => p.name))
            const priorLocals = new Map<string, Expr | null>(
              e.fields.slice(0, i).map(p => [p.name, p.type ?? null]),
            )
            const shadowed = (n: string): ScopeEntry | undefined =>
              priorNames.has(n) ? undefined : lookupEntry(n)
            const tyExpr = binderToPi(f.type ?? { tag: "var", name: "Tree" })
            let tyFamCir: Cir = withLocals(priorLocals, () => exprToCir(tyExpr, shadowed, resolveUse, sinks))
            for (let j = i - 1; j >= 0; j--)
              tyFamCir = { tag: "lam", x: e.fields[j].name, body: tyFamCir }
            teleCir = forkCir(forkCir(nameCir, forkCir(depCir, tyFamCir)), teleCir)
          }
          const payload = forkCir({ tag: "lit", t: SigmaT }, forkCir({ tag: "lit", t: PiT }, forkCir({ tag: "lit", t: LiftToT }, forkCir(impCir, teleCir))))
          return cap(leafCir, forkCir({ tag: "lit", t: stringToTree("CheckedDepRecSchema") }, payload))
        }
        let fieldsCir: Cir = leafCir
        for (let i = e.fields.length - 1; i >= 0; i--) {
          const f = e.fields[i]
          const nameCir: Cir = { tag: "lit", t: stringToTree(f.name) }
          const tyExpr = binderToPi(f.type ?? { tag: "var", name: "Tree" })
          const tyCir = exprToCir(tyExpr, lookupEntry, resolveUse, sinks)
          fieldsCir = forkCir(forkCir(nameCir, tyCir), fieldsCir)
        }
        const payload = forkCir({ tag: "lit", t: RecT }, forkCir({ tag: "lit", t: PiT }, forkCir({ tag: "lit", t: TyT }, forkCir(impCir, fieldsCir))))
        return cap(leafCir, forkCir({ tag: "lit", t: stringToTree("CheckedRecSchema") }, payload))
      }
      // Raw / kernel-less schema: stringified type descriptors without resolving unbound type names.
      let rawFields: Tree = elab.cs.leaf()
      for (let i = e.fields.length - 1; i >= 0; i--) {
        const f = e.fields[i]
        rawFields = elab.cs.fork(elab.cs.fork(stringToTree(f.name), descOf(f.type)), rawFields)
      }
      return { tag: "lit", t: elab.cs.stem(elab.cs.fork(stringToTree("RawRecSchema"), rawFields)) }
    }
    case "sumType": {
      const leafCir: Cir = { tag: "lit", t: elab.cs.leaf() }
      const consCir = (h: Cir, tl: Cir): Cir => cap(cap(leafCir, h), tl)
      const strListTree = (xs: string[]): Tree => {
        let cur: Tree = elab.cs.leaf()
        for (let k = xs.length - 1; k >= 0; k--) cur = elab.cs.fork(stringToTree(xs[k]), cur)
        return cur
      }
      const isEmptyBraces = (ex: Expr | null | undefined): boolean =>
        ex?.tag === "recValue" && ex.fields.length === 0 && (!(ex as any).members || (ex as any).members.length === 0)
      const classifyVariant = (v: typeof e.variants[number]): { kind: "pos" | "named" | "eff"; slots: Expr[]; fieldNames: string[]; ret?: Expr } => {
        if (v.types) return { kind: "pos", slots: v.types, fieldNames: [] }
        if (v.type == null) return { kind: "pos", slots: [], fieldNames: [] }
        if (v.type.tag === "recType") {
          return {
            kind: "named",
            slots: v.type.fields.map(f => f.type ?? { tag: "var", name: "Tree" }),
            fieldNames: v.type.fields.map(f => f.name),
          }
        }
        if (v.type.tag === "binder" && !v.type.fat) {
          if (v.type.params.length === 1 && v.type.params[0].name == null && isEmptyBraces(v.type.params[0].type))
            return { kind: "eff", slots: [], fieldNames: [], ret: v.type.body }
          if (v.type.params.length > 0 && v.type.params.every(p => p.name != null)) {
            return {
              kind: "eff",
              slots: v.type.params.map(p => p.type ?? { tag: "var", name: "Tree" }),
              fieldNames: v.type.params.map(p => p.name!),
              ret: v.type.body,
            }
          }
        }
        return { kind: "pos", slots: [v.type], fieldNames: [] }
      }
      const descOf = (ty: Expr | null | undefined): Tree => {
        if (!ty) return stringToTree("Tree")
        if (ty.tag === "var") return stringToTree(ty.name.startsWith(SUGAR_PREFIX) ? ty.name.slice(SUGAR_PREFIX.length) : ty.name)
        if (ty.tag === "app") return elab.cs.fork(stringToTree("TApp"), elab.cs.fork(descOf(ty.f), descOf(ty.x)))
        if (ty.tag === "binder" && !ty.fat) {
          let cur = descOf(ty.body)
          for (let k = ty.params.length - 1; k >= 0; k--)
            cur = elab.cs.fork(stringToTree("TFn"), elab.cs.fork(descOf(ty.params[k].type), cur))
          return cur
        }
        return stringToTree("Tree")
      }
      // Archived live-kernel coproduct mode: when `Coproduct` and `pair` are in scope (and not raw).
      const CoproductTree = sinks?.raw ? undefined : sugarTree(lookupEntry, "Coproduct")
      const pairTree = sinks?.raw ? undefined : sugarTree(lookupEntry, "pair")
      if (CoproductTree && pairTree) {
        const pairCir: Cir = { tag: "lit", t: pairTree }
        let variantsCir: Cir = leafCir
        for (let i = e.variants.length - 1; i >= 0; i--) {
          const v = e.variants[i]
          const nameCir: Cir = { tag: "lit", t: stringToTree(v.name) }
          const { slots } = classifyVariant(v)
          let argsCir: Cir = leafCir
          for (let k = slots.length - 1; k >= 0; k--)
            argsCir = consCir(
              exprToCir(sugarTree(lookupEntry, "Pi") ? binderToPi(slots[k]) : slots[k], lookupEntry, resolveUse, sinks),
              argsCir)
          variantsCir = consCir(cap(cap(pairCir, nameCir), argsCir), variantsCir)
        }
        return cap({ tag: "lit", t: CoproductTree }, variantsCir)
      }
      const enumTagMode = sugarTree(lookupEntry, "enum_tag")
      const wrapTagMode = (schemaCir: Cir): Cir =>
        enumTagMode != null
          ? cap(leafCir, consCir({ tag: "lit", t: stringToTree("TaggedSumSchema") }, consCir({ tag: "lit", t: enumTagMode }, schemaCir)))
          : schemaCir
      // Live kernel checked sum schema: carries `elab_settings`-resolved `(ADT, Implicit, Pi, Bool)` + compiled variants.
      const ADTT = sinks?.raw ? undefined : sugarTree(lookupEntry, "ADT")
      const ImpT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Implicit")
      const PiT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Pi")
      const BoolT = sinks?.raw ? undefined : sugarTree(lookupEntry, "Bool")
      if (ADTT && ImpT && PiT && BoolT) {
        let variantsCir: Cir = leafCir
        for (let i = e.variants.length - 1; i >= 0; i--) {
          const v = e.variants[i]
          const cv = classifyVariant(v)
          let headCir: Cir = { tag: "lit", t: stringToTree(v.name) }
          if (cv.kind === "named") {
            headCir = { tag: "lit", t: elab.cs.fork(stringToTree("Named"), elab.cs.fork(stringToTree(v.name), strListTree(cv.fieldNames))) }
          } else if (cv.kind === "eff") {
            const retCir = exprToCir(binderToPi(cv.ret!), lookupEntry, resolveUse, sinks)
            headCir = consCir(
              { tag: "lit", t: stringToTree("EffOp") },
              consCir({ tag: "lit", t: stringToTree(v.name) }, consCir({ tag: "lit", t: strListTree(cv.fieldNames) }, retCir)))
          }
          let argsCir: Cir = leafCir
          for (let k = cv.slots.length - 1; k >= 0; k--)
            argsCir = consCir(exprToCir(binderToPi(cv.slots[k]), lookupEntry, resolveUse, sinks), argsCir)
          variantsCir = consCir(consCir(headCir, argsCir), variantsCir)
        }
        const payload = consCir({ tag: "lit", t: ADTT }, consCir({ tag: "lit", t: ImpT }, consCir({ tag: "lit", t: PiT }, consCir({ tag: "lit", t: BoolT }, variantsCir))))
        return wrapTagMode(cap(leafCir, consCir({ tag: "lit", t: stringToTree("CheckedSumSchema") }, payload)))
      }
      // Raw / kernel-less sum schema: stringified slot descriptors without resolving unbound type names.
      let rawVariants: Tree = elab.cs.leaf()
      for (let i = e.variants.length - 1; i >= 0; i--) {
        const v = e.variants[i]
        const cv = classifyVariant(v)
        let headTree: Tree = stringToTree(v.name)
        if (cv.kind === "named") {
          headTree = elab.cs.fork(stringToTree("Named"), elab.cs.fork(stringToTree(v.name), strListTree(cv.fieldNames)))
        } else if (cv.kind === "eff") {
          headTree = elab.cs.fork(stringToTree("EffOp"), elab.cs.fork(stringToTree(v.name), elab.cs.fork(strListTree(cv.fieldNames), descOf(cv.ret))))
        }
        let rawArgs: Tree = elab.cs.leaf()
        for (let k = cv.slots.length - 1; k >= 0; k--)
          rawArgs = elab.cs.fork(descOf(cv.slots[k]), rawArgs)
        rawVariants = elab.cs.fork(elab.cs.fork(headTree, rawArgs), rawVariants)
      }
      const rawSchema = elab.cs.stem(elab.cs.fork(stringToTree("RawSumSchema"), rawVariants))
      if (enumTagMode != null) {
        return { tag: "lit", t: elab.cs.stem(elab.cs.fork(stringToTree("TaggedSumSchema"), elab.cs.fork(enumTagMode, rawSchema))) }
      }
      return { tag: "lit", t: rawSchema }
    }
    case "recValue": {
      // If this recValue has members (let/test/open alongside fields),
      // process them to build a scoped lookup before compiling fields.
      // test/open members are wired through `sinks`: tests forward
      // (lhs, rhs) to the driver's decls collector; opens splice fields
      // into the local lookup (and don't escape this scope).
      let fieldLookup = lookupEntry
      if (e.members && e.members.length > 0) {
        const localScope = new Map<string, ScopeEntry>()
        const rebind = (name: string, entry: ScopeEntry) => {
          localScope.set(name, entry)
          const prevLookup = fieldLookup
          fieldLookup = (n: string) => localScope.get(n) ?? prevLookup(n)
        }
        for (const m of e.members) {
          if (m.tag === "let") {
            const tree = compileExpr(m.body, fieldLookup, resolveUse, sinks)
            // Module metadata propagation (`let m = use "f"`) so an inline
            // `open m` still sees the export list.
            const record = resolveExprRecord(m.body, fieldLookup, resolveUse)
            rebind(m.name, { tree, fields: record?.fields, fieldTrees: record?.fieldTrees, fieldTypes: record?.fieldTypes })
          } else if (m.tag === "test") {
            // Q2: inline-block tests now flow to the driver via sinks.recordTest.
            // Without a sink we silently skip — same as the legacy behavior,
            // but only when there is no enclosing collector (e.g., during
            // inline elaboration of a typed binding, where tests would be
            // re-evaluated on every typecheck).
            if (sinks?.recordTest) {
              const lhs = compileExpr(equationLhs(m.lhs, fieldLookup), fieldLookup, resolveUse, sinks)
              const rhs = compileExpr(m.rhs, fieldLookup, resolveUse, sinks)
              sinks.recordTest(lhs, rhs)
            }
          } else if (m.tag === "open") {
            // Inline `open expr`: resolve fields and splice them into the
            // local lookup chain. Doesn't escape this recValue's scope.
            const record = resolveExprRecord(m.expr, fieldLookup, resolveUse)
              ?? recordFieldsFromTree(compileExpr(m.expr, fieldLookup, resolveUse, sinks), fieldLookup)
            if (!record || record.fields.length === 0)
              throw new Error("open (inline): expression has no known record fields")
            const targetTree = record.fieldTrees
              ? undefined
              : compileExpr(m.expr, fieldLookup, resolveUse, sinks)
            const n = record.fields.length
            for (let i = 0; i < n; i++) {
              const fieldTree = record.fieldTrees
                ? record.fieldTrees[i]
                : elab.cs.apply(targetTree!, accTree(record.fields[i]), B())
              const fieldType = record.fieldTypes?.[i] ?? null
              rebind(record.fields[i], { tree: fieldTree, type: fieldType })
            }
            sinks?.recordOpen?.()
          }
        }
      }
      // If this recValue carries a `trailing` expression (block-with-
      // trailing-expr that contained test/open members), evaluate the
      // trailing body in the local scope and return its value instead
      // of the Church-encoded record. fields[] is expected to be empty
      // in this case (parser invariant).
      if (e.trailing) {
        if (e.fields.length !== 0)
          throw new Error("recValue: 'trailing' is only valid when fields are empty")
        return exprToCir(lowerTryBoundary(e.trailing, fieldLookup), fieldLookup, resolveUse, sinks)
      }
      // §2.6 record: {x := a; y := b} → make_record ["x","y"] [list_const a, list_const b]
      // — a `prod` over a string-interned name header, read by name through the
      // cut. (make_record/list_const must be in scope, like `match` needs `prod`.)
      const recordValTree = sugarTree(lookupEntry, "make_record")
      const listConstTree = sugarTree(lookupEntry, "list_const")
      if (!recordValTree || !listConstTree)
        throw new Error("record literal '{ := }': 'make_record' and 'list_const' must be in scope (open the kernel prelude)")
      const recordVal: Cir = { tag: "lit", t: recordValTree }
      const listConst: Cir = { tag: "lit", t: listConstTree }
      // names header: a closed cons-chain of string tags.
      let namesTree: Tree = elab.cs.leaf()
      for (let i = e.fields.length - 1; i >= 0; i--)
        namesTree = elab.cs.fork(stringToTree(e.fields[i].name), namesTree)
      // Sequential field scope (telescope discipline): later fields see earlier
      // ones by name ({ a := 2; b := double a }). The record core references
      // each field as a var; each field wraps the rest as ((λname. rest) value),
      // with PRIOR names shadowed while compiling `value` — so a field's value
      // compiles before its own name binds (`respond := respond` resolves
      // outward, field puns included).
      const consCir = (h: Cir, tl: Cir): Cir => cap(cap({ tag: "lit", t: elab.cs.leaf() }, h), tl)
      // Computed keys (`(K) := v`) turn the name header into a Cir chain mixing
      // string literals with compiled key expressions; such fields bind no name,
      // so their values compile in place and skip the redex wrap below.
      let namesCir: Cir = { tag: "lit", t: namesTree }
      if (e.fields.some(f => f.keyExpr)) {
        namesCir = { tag: "lit", t: elab.cs.leaf() }
        for (let i = e.fields.length - 1; i >= 0; i--) {
          const f = e.fields[i]
          const keyCir: Cir = f.keyExpr
            ? exprToCir(f.keyExpr, fieldLookup, resolveUse, sinks)
            : { tag: "lit", t: stringToTree(f.name) }
          namesCir = cap(cap({ tag: "lit", t: elab.cs.leaf() }, keyCir), namesCir)
        }
      }
      let payloadCir: Cir = { tag: "lit", t: elab.cs.leaf() }
      for (let i = e.fields.length - 1; i >= 0; i--) {
        const f = e.fields[i]
        const vCir: Cir = f.keyExpr
          ? exprToCir(f.value, fieldLookup, resolveUse, sinks)
          : { tag: "var", name: f.name }
        payloadCir = consCir(cap(listConst, vCir), payloadCir)
      }
      let result: Cir = cap(cap(recordVal, namesCir), payloadCir)
      // A `#`-marked field is the record's FACE: the literal compiles through the
      // scope-bound `faced` former (`faced "name" record`), which builds a value
      // that behaves as that field when applied while the whole record rides as
      // readable metadata (the kernel's tagged-tree construction).
      const facedFields = e.fields.filter(f => f.faced)
      if (facedFields.length > 1)
        throw new Error(`record literal: at most one '#'-marked face field (got ${facedFields.map(f => f.name).join(", ")})`)
      if (facedFields.length === 1) {
        const facedTree = sugarTree(lookupEntry, "faced")
        if (!facedTree)
          throw new Error("record literal '#field': 'faced' must be in scope")
        const fk: Cir = facedFields[0].keyExpr
          ? exprToCir(facedFields[0].keyExpr, fieldLookup, resolveUse, sinks)
          : { tag: "lit", t: stringToTree(facedFields[0].name) }
        result = cap(cap({ tag: "lit", t: facedTree }, fk), result)
      }
      for (let i = e.fields.length - 1; i >= 0; i--) {
        if (e.fields[i].keyExpr) continue
        const priorNames = new Set(e.fields.slice(0, i).map(f => f.name))
        const shadowedLookup = (n: string): ScopeEntry | undefined =>
          priorNames.has(n) ? {} : fieldLookup(n)
        const vc = exprToCir(lowerTryBoundary(e.fields[i].value, shadowedLookup), shadowedLookup, resolveUse, sinks)
        result = cap({ tag: "lam", x: e.fields[i].name, body: result }, vc)
      }
      return result
    }
    case "use": {
      // A file resolves to a module tuple { record, typ } — see moduleTupleCir.
      // A file with declared givens must be filled (`use "f" { … }`, the app case
      // above); resolveUse errors here listing them (defaults permitting, a bare
      // use instantiates with the defaults).
      const entry = resolveUse(e.path, e.raw)
      return moduleTupleCir(entry, lookupEntry)
    }
    case "proj": {
      // .fst/.snd: pair projections in settings-bearing scopes (see pairAccessor).
      if (e.field === "fst" || e.field === "snd") {
        const acc = pairAccessor(lookupEntry, e.field)
        if (acc) return cap({ tag: "lit", t: acc }, exprToCir(e.target, lookupEntry, resolveUse, sinks))
      }
      // Statically-known module/record projection (`ListMonad.map`, `Spec.rev`) always wins over
      // method dispatch so module fields never collide with type methods sharing the same name.
      const record = resolveExprRecord(e.target, lookupEntry, resolveUse)
      if (record && record.fieldTrees) {
        const idx = record.fields.indexOf(e.field)
        if (idx >= 0) {
          const field = record.fieldExports?.[idx]
          if (field) sinks?.recordImport?.(field)
          return { tag: "lit", t: record.fieldTrees[idx] }
        }
      }
      // `Type.field` names a record accessor or type method itself; `x.field` picks by x's type (fields.ts)
      if (e.target.tag === "var") {
        const qname = qualified(e.target.name, e.field)
        if (isLocal(qname)) return { tag: "var", name: qname }
        if (!isLocal(e.target.name) && lookupEntry(e.target.name)?.fields == null) {
          const accessor = lookupEntry(qname)
          if (accessor?.tree) return { tag: "lit", t: accessor.tree }
        }
      }
      const targetTy = typeOf(e.target, lookupEntry)
      const targetType = typeName(targetTy)
      const baseTargetType = targetType != null ? underlyingTypeName(targetTy, lookupEntry) : null
      if (targetType != null && isLocal(qualified(targetType, e.field)))
        return cap({ tag: "var", name: qualified(targetType, e.field) }, exprToCir(e.target, lookupEntry, resolveUse, sinks))
      const owner = (baseTargetType && baseTargetType !== targetType
        ? pickOwner(targetType, e.field, lookupEntry, false) ?? pickOwner(baseTargetType, e.field, lookupEntry)
        : pickOwner(targetType, e.field, lookupEntry))
      if (owner)
        return cap({ tag: "lit", t: lookupEntry(qualified(owner, e.field))!.tree! }, exprToCir(e.target, lookupEntry, resolveUse, sinks))
      const target = exprToCir(e.target, lookupEntry, resolveUse, sinks)
      // Vocabulary hook (like `cond` for if, `prod` for match): a scope that
      // binds `dot` owns projection — `r.x` compiles to `dot "x" r`, so a world
      // can make its own values field-readable (e.g. the kernel's
      // wait-form-aware reader). Unbound, the §2.6 cut `r (acc x)` stands.
      const dotTree = sugarTree(lookupEntry, "dot")
      if (dotTree)
        return cap(cap({ tag: "lit", t: dotTree }, { tag: "lit", t: stringToTree(e.field) }), target)
      // Method-call fallback (UFCS): with no `dot` in scope, a projection whose
      // field names a MODULE-SCOPE binding is receiver-first application —
      // `x.f args` compiles as `f x args`. Resolves through lookupEntry only
      // (top-level bindings, never local binder params), and fires only where
      // the remaining meaning would be the bare cut, so dot-owning worlds (the
      // kernel) keep field semantics unchanged.
      const fnEntry = lookupEntry(e.field)
      if (fnEntry?.tree) return cap({ tag: "lit", t: fnEntry.tree }, target)
      return cap(target, { tag: "lit", t: accTree(e.field) })
    }
    case "index": {
      // xs[k]: a constant index unrolls to the projection chain (bit-identical
      // to the longhand spelling); a computed index runs the scope's idx.
      const target = exprToCir(e.target, lookupEntry, resolveUse, sinks)
      if (e.index.tag === "num") {
        const fst = sugarTree(lookupEntry, "pair_fst"), snd = sugarTree(lookupEntry, "pair_snd")
        if (!fst || !snd) throw new Error("index syntax: pair_fst and pair_snd must be in scope")
        let out = target
        for (let k = 0; k < e.index.value; k++) out = cap({ tag: "lit", t: snd }, out)
        return cap({ tag: "lit", t: fst }, out)
      }
      const idxTree = sugarTree(lookupEntry, "idx")
      if (!idxTree) throw new Error("index syntax with a computed index: 'idx' must be in scope")
      return cap(cap({ tag: "lit", t: idxTree }, exprToCir(e.index, lookupEntry, resolveUse, sinks)), target)
    }
    case "if": {
      // Desugar to closed-branch select-then-apply over `cond` (prelude):
      // `if c then e1 else e2` becomes
      // `cond c ({fvs...} -> e1) ({fvs...} -> e2) fv1 fv2 ... fvn`
      // where fvs is the union of free vars across both branches (only names
      // that aren't already closed top-level lits). Wrapping each branch in a
      // closure over its free vars defers evaluation (only the taken branch is
      // forced) AND keeps recursive bodies out of cirToTree's eager K-body
      // reduction (see tryRewriteSelectLazy).
      const condTree = sugarTree(lookupEntry, "cond")
      if (!condTree)
        throw new Error(atSpan(e, "if: 'cond' must be in scope (import prelude)"))

      const condCir = exprToCir(e.cond, lookupEntry, resolveUse, sinks)
      const thenCir = exprToCir(e.thenBody, lookupEntry, resolveUse, sinks)
      const elseCir = exprToCir(e.elseBody, lookupEntry, resolveUse, sinks)

      const fvs: string[] = []
      const seen = new Set<string>()
      collectFreeVars(thenCir, new Set(), fvs, seen)
      collectFreeVars(elseCir, new Set(), fvs, seen)

      const wrap = (body: Cir): Cir => {
        let b = body
        for (let i = fvs.length - 1; i >= 0; i--) b = { tag: "lam", x: fvs[i], body: b }
        return b
      }
      const branchThen = wrap(thenCir)
      const branchElse = wrap(elseCir)

      // cond c branchThen branchElse fv1 ... fvn — the Scott Bool picks a branch
      // closure, the trailing fvs re-supply the free vars it abstracted over.
      let out: Cir = cap(cap(cap({ tag: "lit", t: condTree }, condCir), branchThen), branchElse)
      for (const v of fvs) out = cap(out, { tag: "var", name: v })
      return out
    }
    case "match": {
      const condCir = exprToCir(e.cond, lookupEntry, resolveUse, sinks)
      const leafCir: Cir = { tag: "lit", t: elab.cs.leaf() }
      const scrutType = typeName(typeOf(e.cond, lookupEntry))

      // A lam param that must bind nothing: deterministic fresh name.
      const freshFor = (base: string, body: Cir): string => {
        let n = base
        while (containsFree(body, n)) n += "_"
        return n
      }

      // Check for tree-shape match (`Leaf`, `Stem(c)`, `Fork(l, r)` — only when
      // unannotated, unqualified, no registered variant shares the tag, and the
      // prelude shape predicates are in scope).
      const TREE_PATS = new Set(["Leaf", "Stem", "Fork"])
      const isLeafTree = sugarTree(lookupEntry, "is_leaf")
      const isStemTree = sugarTree(lookupEntry, "is_stem")
      const isForkTree = sugarTree(lookupEntry, "is_fork")
      const stemChildTree = sugarTree(lookupEntry, "stem_child")
      const pairFstTree = sugarTree(lookupEntry, "pair_fst")
      const pairSndTree = sugarTree(lookupEntry, "pair_snd")

      const namedRaw = e.arms.filter(a => a.pat !== "_")
      const hasRichPat = namedRaw.some(a => a.kind != null)
      const isTreeMatch = !e.matcher
        && !hasRichPat
        && namedRaw.length > 0
        && namedRaw.every(a => !a.enumType && TREE_PATS.has(a.pat) && !isRegisteredVariant(a.pat, lookupEntry))
        && isLeafTree != null && isStemTree != null && isForkTree != null
        && stemChildTree != null && pairFstTree != null && pairSndTree != null

      // Compile each arm body with its binders shadowed and typed from enum/data metadata.
      const arms = e.arms.map(a => {
        const bound = new Set(a.binders.filter(b => b !== "_"))
        const look = (n: string) => bound.has(n) ? undefined : lookupEntry(n)
        const condTy = typeOf(e.cond, lookupEntry)
        const listElemTy = condTy && condTy.tag === "app" && typeName(condTy.f) === "List" ? condTy.x : null
        const ftypes = a.kind === "natSucc"
          ? [{ tag: "var", name: "Nat" } as Expr]
          : a.kind === "listCons"
            ? a.binders.map((_b, idx): Expr | null => (idx === a.binders.length - 1 ? condTy : listElemTy))
            : isTreeMatch
              ? a.binders.map((): Expr => ({ tag: "var", name: "Tree" }))
              : lookupVariantFieldTypes(a.enumType ?? scrutType, a.pat)
        const locals = new Map<string, Expr | null>()
        for (let k = 0; k < a.binders.length; k++) {
          const b = a.binders[k]
          if (b !== "_") locals.set(b, ftypes?.[k] ?? null)
        }
        return {
          pat: a.pat,
          enumType: a.enumType ?? null,
          kind: a.kind,
          litVal: a.litVal,
          binders: a.binders,
          bound,
          bodyCir: withLocals(locals, () => exprToCir(a.body, look, resolveUse, sinks)),
        }
      })

      // Annotated match `match c : M { arms }` ⟶ (M arms-record) c: the arms
      // become a NAMED record (make_record encoding, the wildcard arm as its
      // "_" field) handed to the matcher former M (`case_of T B`).
      // Legacy `prod` cut (used by `archive/live-kernel`): kept when `prod` is
      // explicitly in scope on a non-`if let`, non-tree-shape match.
      const prodTree = !e.ifLet && !isTreeMatch && !hasRichPat ? sugarTree(lookupEntry, "prod") : undefined
      if (e.matcher || prodTree) {
        const fvs: string[] = []
        const seen = new Set<string>()
        for (const a of arms) collectFreeVars(a.bodyCir, a.bound, fvs, seen)

        const handlerCir = (a: typeof arms[number]): Cir => {
          const n = a.binders.length
          if (n <= 1) {
            const p = n === 1 && a.binders[0] !== "_" ? a.binders[0] : freshFor("__m", a.bodyCir)
            return { tag: "lam", x: p, body: a.bodyCir }
          }
          let inner: Cir = a.bodyCir
          for (let k = n - 1; k >= 0; k--) {
            const b = a.binders[k]
            inner = { tag: "lam", x: b === "_" ? freshFor(`__m${k}`, a.bodyCir) : b, body: inner }
          }
          const pairFst = exprToCir({ tag: "var", name: sugarVarName("pair_fst") }, lookupEntry, resolveUse, sinks)
          const pairSnd = exprToCir({ tag: "var", name: sugarVarName("pair_snd") }, lookupEntry, resolveUse, sinks)
          const pn = freshFor("__p", inner)
          let appd: Cir = inner
          for (let k = 0; k < n; k++) {
            let acc: Cir = { tag: "var", name: pn }
            for (let s = 0; s < k; s++) acc = cap(pairSnd, acc)
            appd = cap(appd, k < n - 1 ? cap(pairFst, acc) : acc)
          }
          return { tag: "lam", x: pn, body: appd }
        }

        if (e.matcher) {
          const recordValTree = sugarTree(lookupEntry, "make_record")
          const listConstTree = sugarTree(lookupEntry, "list_const")
          if (!recordValTree || !listConstTree)
            throw new Error(atSpan(e, "match ':' form: 'make_record' and 'list_const' must be in scope (open the kernel prelude)"))
          const matcherCir = exprToCir(e.matcher, lookupEntry, resolveUse, sinks)
          let annNames: Tree = elab.cs.leaf()
          for (let i = arms.length - 1; i >= 0; i--)
            annNames = elab.cs.fork(stringToTree(arms[i].pat), annNames)
          const listConst: Cir = { tag: "lit", t: listConstTree }
          const consAnn = (h: Cir, tl: Cir): Cir => cap(cap({ tag: "lit", t: elab.cs.leaf() }, h), tl)
          let armsCir: Cir = { tag: "lit", t: elab.cs.leaf() }
          for (let i = arms.length - 1; i >= 0; i--)
            armsCir = consAnn(cap(listConst, handlerCir(arms[i])), armsCir)
          const recordCir = cap(cap({ tag: "lit", t: recordValTree }, { tag: "lit", t: annNames }), armsCir)
          let annOut: Cir = cap(cap(matcherCir, recordCir), condCir)
          for (let i = fvs.length - 1; i >= 0; i--) annOut = { tag: "lam", x: fvs[i], body: annOut }
          for (const v of fvs) annOut = cap(annOut, { tag: "var", name: v })
          return annOut
        }

        // Legacy `prod` cut (when `prod` is bound in scope)
        const namedLegacy = arms.filter(a => a.pat !== "_")
        const wildcardLegacy = arms.find(a => a.pat === "_")
        let namesTree: Tree = elab.cs.leaf()
        for (let i = namedLegacy.length - 1; i >= 0; i--)
          namesTree = elab.cs.fork(stringToTree(namedLegacy[i].pat), namesTree)
        const handlerList = namedLegacy.map(handlerCir)
        if (wildcardLegacy) handlerList.push(handlerCir(wildcardLegacy))
        let handlersCir: Cir = leafCir
        for (let i = handlerList.length - 1; i >= 0; i--)
          handlersCir = cap(cap(leafCir, handlerList[i]), handlersCir)
        const table = cap(cap(leafCir, { tag: "lit", t: namesTree }), handlersCir)
        let out: Cir = cap(cap({ tag: "lit", t: prodTree! }, table), condCir)
        for (let i = fvs.length - 1; i >= 0; i--) out = { tag: "lam", x: fvs[i], body: out }
        for (const v of fvs) out = cap(out, { tag: "var", name: v })
        return out
      }

      // Bare `match` (and `if let`, which parses to a 2-arm `match`):
      // Lower to a lazy `if`-chain using `cond` (identical branch-closure wrapping
      // to `case "if"` so only the taken arm is evaluated and recursion stays safe).
      const condTree = sugarTree(lookupEntry, "cond")
      if (!condTree)
        throw new Error(atSpan(e, "match: 'cond' must be in scope (import prelude)"))

      const mkLazyIf = (cCir: Cir, tCir: Cir, eCir: Cir): Cir => {
        const fvs: string[] = []
        const seen = new Set<string>()
        collectFreeVars(tCir, new Set(), fvs, seen)
        collectFreeVars(eCir, new Set(), fvs, seen)
        const wrap = (body: Cir): Cir => {
          let b = body
          for (let i = fvs.length - 1; i >= 0; i--) b = { tag: "lam", x: fvs[i], body: b }
          return b
        }
        let out: Cir = cap(cap(cap({ tag: "lit", t: condTree }, cCir), wrap(tCir)), wrap(eCir))
        for (const v of fvs) out = cap(out, { tag: "var", name: v })
        return out
      }

      const named = arms.filter(a => a.pat !== "_")
      const wildcard = arms.find(a => a.pat === "_")

      // Reuse a plain variable scrutinee directly to avoid an extra beta-redex;
      // bind compound scrutinees once so they aren't re-evaluated per arm.
      const wrapScrut = condCir.tag !== "var"
      const allBodiesDummy: Cir = arms.reduce<Cir>((acc, a) => cap(acc, a.bodyCir), leafCir)
      const sVar = wrapScrut ? freshFor("__ms", allBodiesDummy) : condCir.name
      const sExpr: Cir = { tag: "var", name: sVar }

      if (named.length === 0) {
        const res = wildcard ? wildcard.bodyCir : leafCir
        return wrapScrut ? cap({ tag: "lam", x: sVar, body: res }, condCir) : res
      }

      // Tree-shape match: `Leaf`, `Stem(c)`, `Fork(l, r)`
      if (isTreeMatch) {
        const treeArmBody = (a: typeof arms[number]): Cir => {
          if (a.pat === "Leaf" || a.pat === "_") return a.bodyCir
          if (a.pat === "Stem") {
            const b = a.binders[0]
            if (!b || b === "_") return a.bodyCir
            return cap({ tag: "lam", x: b, body: a.bodyCir }, cap({ tag: "lit", t: stemChildTree! }, sExpr))
          }
          // Fork(l, r)
          const b0 = a.binders[0], b1 = a.binders[1]
          let res: Cir = a.bodyCir
          const has0 = b0 != null && b0 !== "_"
          const has1 = b1 != null && b1 !== "_"
          if (has1) res = { tag: "lam", x: b1, body: res }
          if (has0) res = { tag: "lam", x: b0, body: res }
          if (has0) res = cap(res, cap({ tag: "lit", t: pairFstTree! }, sExpr))
          if (has1) res = cap(res, cap({ tag: "lit", t: pairSndTree! }, sExpr))
          return res
        }
        const treeTest = (pat: string): Cir => {
          const pred = pat === "Leaf" ? isLeafTree! : pat === "Stem" ? isStemTree! : isForkTree!
          return cap({ tag: "lit", t: pred }, sExpr)
        }
        let chain: Cir = wildcard ? treeArmBody(wildcard) : treeArmBody(named[named.length - 1])
        const startIdx = wildcard ? named.length - 1 : named.length - 2
        for (let k = startIdx; k >= 0; k--) {
          chain = mkLazyIf(treeTest(named[k].pat), treeArmBody(named[k]), chain)
        }
        return wrapScrut ? cap({ tag: "lam", x: sVar, body: chain }, condCir) : chain
      }

      // Rich pattern match (`0`, `'a'`, `"Add"`, `[]`, `[h, ...t]`, `succ(k)`)
      if (hasRichPat) {
        const treeEqTree = sugarTree(lookupEntry, "tree_eq")
        if (!treeEqTree || !isLeafTree || !isForkTree || !pairFstTree || !pairSndTree) {
          throw new Error(atSpan(e, "match (literal/list/nat patterns): prelude primitives must be in scope"))
        }
        const treeEqLit: Cir = { tag: "lit", t: treeEqTree }
        const isLeafLit: Cir = { tag: "lit", t: isLeafTree }
        const isForkLit: Cir = { tag: "lit", t: isForkTree }
        const pairFstLit: Cir = { tag: "lit", t: pairFstTree }
        const pairSndLit: Cir = { tag: "lit", t: pairSndTree }
        const falseLit: Cir = { tag: "lit", t: lookupEntry("false")?.tree ?? elab.cs.stem(elab.cs.leaf()) }

        const richArmBody = (a: typeof arms[number]): Cir => {
          if (a.kind === "lit" || a.kind === "listNil" || a.pat === "_") return a.bodyCir
          if (a.kind === "natSucc") {
            const b = a.binders[0]
            if (!b || b === "_") return a.bodyCir
            return cap({ tag: "lam", x: b, body: a.bodyCir }, cap(pairSndLit, sExpr))
          }
          if (a.kind === "listCons") {
            // binders = [h0, h1, ..., h_{m-1}, tail]
            const m = a.binders.length - 1
            let res: Cir = a.bodyCir
            const active: { b: string; expr: Cir }[] = []
            for (let k = 0; k < m; k++) {
              const b = a.binders[k]
              if (b !== "_") {
                let cur: Cir = sExpr
                for (let s = 0; s < k; s++) cur = cap(pairSndLit, cur)
                active.push({ b, expr: cap(pairFstLit, cur) })
              }
            }
            const tb = a.binders[m]
            if (tb !== "_") {
              let cur: Cir = sExpr
              for (let s = 0; s < m; s++) cur = cap(pairSndLit, cur)
              active.push({ b: tb, expr: cur })
            }
            for (let idx = active.length - 1; idx >= 0; idx--) res = { tag: "lam", x: active[idx].b, body: res }
            for (const item of active) res = cap(res, item.expr)
            return res
          }
          return a.bodyCir
        }

        const richTest = (a: typeof arms[number]): Cir => {
          if (a.kind === "listNil") return cap(isLeafLit, sExpr)
          if (a.kind === "lit") {
            if (a.litVal?.tag === "num" && a.litVal.value === 0) return cap(isLeafLit, sExpr)
            return cap(cap(treeEqLit, sExpr), exprToCir(a.litVal!, lookupEntry, resolveUse, sinks))
          }
          if (a.kind === "natSucc") return cap(isForkLit, sExpr)
          if (a.kind === "listCons") {
            const m = a.binders.length - 1
            let cond: Cir = cap(isForkLit, sExpr)
            for (let k = 1; k < m; k++) {
              let cur: Cir = sExpr
              for (let s = 0; s < k; s++) cur = cap(pairSndLit, cur)
              cond = mkLazyIf(cond, cap(isForkLit, cur), falseLit)
            }
            return cond
          }
          const tagTree = lookupVariantTagTree(a.enumType ?? scrutType, a.pat, lookupEntry) ?? stringToTree(a.pat)
          return mkLazyIf(cap(isForkLit, sExpr), cap(cap(treeEqLit, cap(pairFstLit, sExpr)), { tag: "lit", t: tagTree }), falseLit)
        }

        let chain: Cir = wildcard ? richArmBody(wildcard) : richArmBody(named[named.length - 1])
        const startIdx = wildcard ? named.length - 1 : named.length - 2
        for (let k = startIdx; k >= 0; k--) {
          chain = mkLazyIf(richTest(named[k]), richArmBody(named[k]), chain)
        }
        return wrapScrut ? cap({ tag: "lam", x: sVar, body: chain }, condCir) : chain
      }

      // Tagged variant match: `Tag(b0, b1, ...) => body`
      const treeEqTree = sugarTree(lookupEntry, "tree_eq")
      if (!treeEqTree || !pairFstTree || !pairSndTree)
        throw new Error(atSpan(e, "match: 'tree_eq', 'pair_fst', and 'pair_snd' must be in scope (import prelude)"))
      const treeEqLit: Cir = { tag: "lit", t: treeEqTree }
      const pairFstLit: Cir = { tag: "lit", t: pairFstTree }
      const pairSndLit: Cir = { tag: "lit", t: pairSndTree }

      const countTopUses = (c: Cir, target: string, underLam = false): { count: number; underLam: boolean } => {
        switch (c.tag) {
          case "lit": return { count: 0, underLam: false }
          case "var": return c.name === target ? { count: 1, underLam } : { count: 0, underLam: false }
          case "app": {
            const l = countTopUses(c.f, target, underLam)
            const r = countTopUses(c.x, target, underLam)
            return { count: l.count + r.count, underLam: l.underLam || r.underLam }
          }
          case "lam":
            if (c.x === target) return { count: 0, underLam: false }
            return countTopUses(c.body, target, true)
        }
      }
      const substTop = (c: Cir, subs: Map<string, Cir>): Cir => {
        if (subs.size === 0) return c
        switch (c.tag) {
          case "lit": case "lam": return c
          case "var": return subs.get(c.name) ?? c
          case "app": return cap(substTop(c.f, subs), substTop(c.x, subs))
        }
      }

      const variantArmBody = (a: typeof arms[number]): Cir => {
        if (a.pat === "_") return a.bodyCir
        const active = a.binders.map((b, k) => ({ b, k })).filter(x => x.b !== "_")
        if (active.length === 0) return a.bodyCir
        const payload = cap(pairSndLit, sExpr)
        const projOf = (base: Cir, k: number): Cir => {
          let cur = base
          for (let step = 0; step < k; step++) cur = cap(pairSndLit, cur)
          if (k < a.binders.length - 1) cur = cap(pairFstLit, cur)
          return cur
        }
        // Inline single-use top-level projections directly (zero intermediate lambda / S-threading overhead).
        const pVar = freshFor("__mp", a.bodyCir)
        const pExpr: Cir = { tag: "var", name: pVar }
        const subs = new Map<string, Cir>()
        const remaining: { b: string; k: number }[] = []
        for (const item of active) {
          const u = countTopUses(a.bodyCir, item.b)
          if (u.count === 0) continue
          if (u.count === 1 && !u.underLam) subs.set(item.b, projOf(pExpr, item.k))
          else remaining.push(item)
        }
        let body = substTop(a.bodyCir, subs)
        if (remaining.length > 0) {
          let lam: Cir = body
          for (let idx = remaining.length - 1; idx >= 0; idx--)
            lam = { tag: "lam", x: remaining[idx].b, body: lam }
          let appd: Cir = lam
          for (const { k } of remaining) appd = cap(appd, projOf(pExpr, k))
          body = appd
        }
        const pUses = countTopUses(body, pVar)
        if (pUses.count === 0) return body
        if (!pUses.underLam && (pUses.count === 1 || pUses.count <= 6)) {
          return substTop(body, new Map([[pVar, payload]]))
        }
        return cap({ tag: "lam", x: pVar, body }, payload)
      }

      const tagEq = (arm: typeof arms[number]): Cir => {
        const tagTree = lookupVariantTagTree(arm.enumType ?? scrutType, arm.pat, lookupEntry) ?? stringToTree(arm.pat)
        return cap(cap(treeEqLit, cap(pairFstLit, sExpr)), { tag: "lit", t: tagTree })
      }

      let chain: Cir
      if (!wildcard) {
        // Exhaustive match: last arm is the final else branch (zero extra overhead).
        chain = variantArmBody(named[named.length - 1])
        for (let k = named.length - 2; k >= 0; k--) {
          chain = mkLazyIf(tagEq(named[k]), variantArmBody(named[k]), chain)
        }
      } else if (named.length === 1) {
        // Single-arm match with fallback (includes all `if let`):
        // guard tag test with `is_fork(s)` when in scope so stems (`pair_fst(t(x)) == x`) never false-match.
        const falseTree = lookupEntry("false")?.tree ?? elab.cs.leaf()
        const test = isForkTree
          ? mkLazyIf(cap({ tag: "lit", t: isForkTree }, sExpr), tagEq(named[0]), { tag: "lit", t: falseTree })
          : tagEq(named[0])
        chain = mkLazyIf(test, variantArmBody(named[0]), wildcard.bodyCir)
      } else {
        // Multi-arm match with fallback: hoist `is_fork(s)` once around the tag chain.
        const elseCir = wildcard.bodyCir
        if (isForkTree) {
          const tinyElse = elseCir.tag === "var" || elseCir.tag === "lit"
          if (tinyElse) {
            let inner: Cir = elseCir
            for (let k = named.length - 1; k >= 0; k--) {
              inner = mkLazyIf(tagEq(named[k]), variantArmBody(named[k]), inner)
            }
            chain = mkLazyIf(cap({ tag: "lit", t: isForkTree }, sExpr), inner, elseCir)
          } else {
            const fbFvs: string[] = []
            const fbSeen = new Set<string>()
            collectFreeVars(elseCir, new Set(), fbFvs, fbSeen)
            if (fbFvs.length === 0) {
              // Closed fallback: compile without an eager K-thunk (shared by hash-consing).
              let inner: Cir = elseCir
              for (let k = named.length - 1; k >= 0; k--) {
                inner = mkLazyIf(tagEq(named[k]), variantArmBody(named[k]), inner)
              }
              chain = mkLazyIf(cap({ tag: "lit", t: isForkTree }, sExpr), inner, elseCir)
            } else {
              // Open fallback: abstract over its free vars so `fbLam` is a closed combinator
              // (never eagerly evaluated before the match) and share it across both fallback sites.
              let fbLam: Cir = elseCir
              for (let i = fbFvs.length - 1; i >= 0; i--) fbLam = { tag: "lam", x: fbFvs[i], body: fbLam }
              const fbVar = freshFor("__fb", allBodiesDummy)
              let fbCall: Cir = { tag: "var", name: fbVar }
              for (const v of fbFvs) fbCall = cap(fbCall, { tag: "var", name: v })
              let inner: Cir = fbCall
              for (let k = named.length - 1; k >= 0; k--) {
                inner = mkLazyIf(tagEq(named[k]), variantArmBody(named[k]), inner)
              }
              const wrapped = mkLazyIf(cap({ tag: "lit", t: isForkTree }, sExpr), inner, fbCall)
              chain = cap({ tag: "lam", x: fbVar, body: wrapped }, fbLam)
            }
          }
        } else {
          chain = elseCir
          for (let k = named.length - 1; k >= 0; k--) {
            chain = mkLazyIf(tagEq(named[k]), variantArmBody(named[k]), chain)
          }
        }
      }

      return wrapScrut ? cap({ tag: "lam", x: sVar, body: chain }, condCir) : chain
    }
    case "path": {
      const pathTree = sugarTree(lookupEntry, "Path")
      if (!pathTree) throw new Error(atSpan(e, "'<->' requires 'Path' in scope"))
      const tyRaw = e.type ?? inferPathType(e.lhs, e.rhs, lookupEntry)
      if (!tyRaw) throw new Error(atSpan(e, "cannot infer type for '<->' — annotate a side or write 'a <->[T] b'"))
      const tyExpr = sugarTree(lookupEntry, "Pi") ? binderToPi(tyRaw) : tyRaw
      const tyCir = exprToCir(tyExpr, lookupEntry, resolveUse, sinks)
      const lhsCir = exprToCir(e.lhs, lookupEntry, resolveUse, sinks)
      const rhsCir = exprToCir(e.rhs, lookupEntry, resolveUse, sinks)
      return cap(cap(cap({ tag: "lit", t: pathTree }, tyCir), lhsCir), rhsCir)
    }
    case "try":
      return exprToCir(lowerTryBoundary(e, lookupEntry), lookupEntry, resolveUse, sinks)
  }
}

// Resolve MODULE export metadata known at compile time (for `open` splicing
// and projection on module values, whose fallback representation is a Church
// record the runtime cut can't read). Ordinary record values need none of
// this — projection on them is the §2.6 cut.
export function resolveExprRecord(
  e: Expr,
  lookupEntry: (name: string) => ScopeEntry | undefined,
  resolveUse: ResolveUseFn,
): { fields: string[]; fieldTrees?: Tree[]; fieldTypes?: (Tree | null)[]; fieldVerifiedBy?: (string | null)[]; fieldExports?: ScopeEntry["fieldExports"]; fieldTypeExprs?: (Expr | null)[]; fieldAliasExprs?: (Expr | null)[]; fieldGuards?: (Tree | null)[]; fieldCerts?: (LicenseCert | null)[]; fieldParams?: (SigParam[] | undefined)[]; fieldMethods?: (BundleMethodMeta | null)[]; fieldVariants?: (BundleVariantMeta | null)[] } | undefined {
  // fieldGuards/fieldCerts ride along so `open` can propagate a module export's
  // installed guard and license stamps (dropping them here silently un-guarded
  // opened names).
  if (e.tag === "var") {
    const entry = lookupEntry(e.name)
    return entry?.fields ? { fields: entry.fields, fieldTrees: entry.fieldTrees, fieldTypes: entry.fieldTypes, fieldVerifiedBy: entry.fieldVerifiedBy, fieldExports: entry.fieldExports, fieldTypeExprs: entry.fieldTypeExprs, fieldAliasExprs: entry.fieldAliasExprs, fieldGuards: entry.fieldGuards, fieldCerts: entry.fieldCerts, fieldParams: entry.fieldParams, fieldMethods: entry.fieldMethods, fieldVariants: entry.fieldVariants } : undefined
  }
  if (e.tag === "use") {
    const entry = resolveUse(e.path, e.raw)
    return entry.fields ? { fields: entry.fields, fieldTrees: entry.fieldTrees, fieldTypes: entry.fieldTypes, fieldVerifiedBy: entry.fieldVerifiedBy, fieldExports: entry.fieldExports, fieldTypeExprs: entry.fieldTypeExprs, fieldAliasExprs: entry.fieldAliasExprs, fieldGuards: entry.fieldGuards, fieldCerts: entry.fieldCerts, fieldParams: entry.fieldParams, fieldMethods: entry.fieldMethods, fieldVariants: entry.fieldVariants } : undefined
  }
  // A filled instantiation `use "f" { … }` resolves like a plain use — this is what
  // lets `open use "f" { … }` and module-metadata propagation see the instantiated
  // export list.
  if (e.tag === "app" && e.f.tag === "use" && e.x.tag === "recValue") {
    const { fills, fillEntries } = compileFills(e.x, lookupEntry, resolveUse)
    const entry = resolveUse(e.f.path, e.f.raw, fills, fillEntries)
    return entry.fields ? { fields: entry.fields, fieldTrees: entry.fieldTrees, fieldTypes: entry.fieldTypes, fieldVerifiedBy: entry.fieldVerifiedBy, fieldExports: entry.fieldExports, fieldTypeExprs: entry.fieldTypeExprs, fieldAliasExprs: entry.fieldAliasExprs, fieldGuards: entry.fieldGuards, fieldCerts: entry.fieldCerts, fieldParams: entry.fieldParams, fieldMethods: entry.fieldMethods, fieldVariants: entry.fieldVariants } : undefined
  }
  return undefined
}

export function compileExpr(
  e: Expr,
  lookupEntry: (name: string) => ScopeEntry | undefined,
  resolveUse: ResolveUseFn,
  sinks?: CompileSinks,
): Tree {
  return cirToTree(eliminateLams(exprToCir(lowerTryBoundary(e, lookupEntry), lookupEntry, resolveUse, sinks)))
}

// The lhs an equation actually compiles. The conventional `test` marker is peeled
// while `test` is unbound (host fallback of identical semantics — the prelude value
// is the identity) or pristine — peeling then ALSO restores the true application
// head, so head-keyed elaboration (named-argument calls: `test f { x := 1 } = …`)
// sees `f`, not `(test f)`. A shadowed `test` keeps the marker and runs.
export function equationLhs(lhs: Expr, lookupEntry: (name: string) => ScopeEntry | undefined): Expr {
  const bound = lookupEntry("test")?.tree
  if (bound != null && !isPristineVocab(elab.cs, "test", bound)) return lhs // shadowed: marker runs
  return peelTestMarker(lhs)
}

// isUniverseTree(t, Type): is the annotation `t` EXACTLY the universe `Type`?
// Uses full tree identity, not the root signature: when `Type` is the strict universe
// (a Telescope-shaped wait-form), its signature is SHARED by every Pi/Telescope type, so
// a root-sig match would wrongly treat any `: <Pi-type>` binding as universe-typed and
// compile its value (e.g. Pi's `{A,B} -> …`) as a type. Exact identity matches only the
// universe itself. (Hash-consing makes this O(1); revisit if universe levels `Type i` land.)
export function isUniverseTree(t: Tree, Type: Tree): boolean {
  return elab.cs.equal!(t, Type)
}

// compileType(e): compile an expression that denotes a TYPE to its tree. A
// type-position binder becomes a `Pi` (via binderToPi); every other shape is an
// ordinary expression whose tree IS the type. Falls back to plain compilation
// when `Pi` isn't in scope (non-kernel files carry no checkable types — a binder
// there is an ordinary value lambda).
export function compileType(
  e: Expr,
  lookupEntry: (name: string) => ScopeEntry | undefined,
  resolveUse: ResolveUseFn,
): Tree {
  const desugared = sugarTree(lookupEntry, "Pi") ? binderToPi(e) : e
  return compileExpr(desugared, lookupEntry, resolveUse)
}
