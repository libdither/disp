// Record fields picked by type. A `record` declaration binds each accessor under
// its qualified name `Type.field` (SYNTAX.typ § record), so two records may share
// a field name. `x.field` and a bare `field` resolve here: by the receiver's `::`
// type when it is known, by the only accessor in scope when there is one, and
// otherwise as an error asking for an annotation. Types come from annotations,
// which are never checked, so a type only ever breaks a tie.
import { isListLiteral, type Expr } from "../parse.js"
import type { Tree } from "../eval/eager.js"
import type { Session } from "../eval/types.js"
import { elab, type ScopeEntry } from "./state.js"
import { SUGAR_PREFIX } from "./vocab.js"

const bareName = (n: string): string => n.startsWith(SUGAR_PREFIX) ? n.slice(SUGAR_PREFIX.length) : n

type FieldInfo = {
  fieldType: Expr | null
  receiverType: Expr | null
  quantified: Set<string>
}

/// field name → record type name → declared field/method type info
const owners = new Map<string, Map<string, FieldInfo>>()

/// variant tag → enum type name → positional field types (for `match` / `if let` binder typing)
const variants = new Map<string, Map<string, (Expr | null)[]>>()

/// session-scoped variant tag → enum type name → runtime tag tree override (e.g. numerals `0, 1, ...`)
const variantTagsBySession = new WeakMap<Session<Tree>, Map<string, Map<string, Tree>>>()

/// Return all session-cached variant tag trees so `endScope` keeps them live.
export function variantTagRoots(s: Session<Tree>): Tree[] {
  const m = variantTagsBySession.get(s)
  if (!m) return []
  const out: Tree[] = []
  for (const byEnum of m.values()) for (const t of byEnum.values()) out.push(t)
  return out
}

export const qualified = (type: string, field: string): string => `${type}.${field}`

export function registerField(
  type: string,
  field: string,
  fieldType: Expr | null,
  fullType?: Expr | null,
): void {
  let byType = owners.get(field)
  if (!byType) owners.set(field, byType = new Map())
  const receiverType = fullType != null ? receiverTypeOf(fullType) : null
  const quantified = fullType != null ? collectQuantified(fullType) : new Set<string>()
  const prev = byType.get(type)
  if (!prev || fieldType != null || (receiverType != null && prev.receiverType == null)) {
    byType.set(type, {
      fieldType: fieldType ?? prev?.fieldType ?? null,
      receiverType: receiverType ?? prev?.receiverType ?? null,
      quantified: quantified.size > 0 ? quantified : (prev?.quantified ?? new Set<string>()),
    })
  }
}

export function lookupRegisteredFieldType(type: string, field: string): Expr | null {
  return owners.get(field)?.get(type)?.fieldType ?? null
}

export function hasRegisteredField(type: string, field: string): boolean {
  return Boolean(owners.get(field)?.has(type))
}

export function registerVariant(
  enumType: string,
  tag: string,
  fieldTypes: (Expr | null)[],
  tagTree?: Tree,
): void {
  let byEnum = variants.get(tag)
  if (!byEnum) variants.set(tag, byEnum = new Map())
  byEnum.set(enumType, fieldTypes)
  let sessMap = variantTagsBySession.get(elab.cs)
  if (tagTree != null) {
    if (!sessMap) variantTagsBySession.set(elab.cs, sessMap = new Map())
    let byTag = sessMap.get(tag)
    if (!byTag) sessMap.set(tag, byTag = new Map())
    byTag.set(enumType, tagTree)
  } else {
    sessMap?.get(tag)?.delete(enumType)
  }
}

/// Look up an enum variant's declared runtime tag tree override (e.g. numeral `0, 1, ...`),
/// or `null` when the variant uses the default string tag `stringToTree(tag)`.
export function lookupVariantTagTree(
  enumType: string | null,
  tag: string,
  lookupEntry: (name: string) => ScopeEntry | undefined,
): Tree | null {
  const byTag = variantTagsBySession.get(elab.cs)?.get(tag)
  const byField = variants.get(tag)
  if (enumType != null && (byTag?.has(enumType) || byField?.has(enumType))) {
    return byTag?.get(enumType) ?? null
  }
  const allEnums = new Set<string>()
  if (byField) for (const en of byField.keys()) allEnums.add(en)
  if (byTag) for (const en of byTag.keys()) allEnums.add(en)
  const hits: { en: string; tagTree: Tree | null }[] = []
  for (const en of allEnums) {
    if (lookupEntry(qualified(en, tag))?.tree != null) {
      hits.push({ en, tagTree: byTag?.get(en) ?? null })
    }
  }
  if (hits.length === 0) return null
  const first = hits[0].tagTree
  for (let i = 1; i < hits.length; i++) {
    const cur = hits[i].tagTree
    const same = first == null && cur == null
      ? true
      : first != null && cur != null && elab.cs.equal != null && elab.cs.equal(first, cur)
    if (!same) {
      throw new Error(
        `match: ambiguous variant '${tag}' across enums with different tag encodings (${hits.map(h => h.en).join(", ")}); qualify as '${hits[0].en}.${tag}'`,
      )
    }
  }
  return first
}

/// Look up an enum variant's declared field types by `(enumType, tag)`, falling back to
/// the unique registered enum declaring `tag` when `enumType` is unknown.
export function lookupVariantFieldTypes(enumType: string | null, tag: string): (Expr | null)[] | null {
  const byEnum = variants.get(tag)
  if (!byEnum) return null
  if (enumType != null && byEnum.has(enumType)) return byEnum.get(enumType) ?? null
  if (byEnum.size === 1) return [...byEnum.values()][0] ?? null
  return null
}

/// True when `tag` is registered as an enum/data variant constructor in the current scope.
export function isRegisteredVariant(tag: string, lookupEntry: (name: string) => ScopeEntry | undefined): boolean {
  const byEnum = variants.get(tag)
  if (!byEnum) return false
  for (const enumType of byEnum.keys()) {
    if (lookupEntry(qualified(enumType, tag))?.tree != null) return true
  }
  return false
}

/// the declared type of a qualified accessor, when one is registered
export function fieldTypeOf(type: string, field: string): Expr | null {
  return owners.get(field)?.get(type)?.fieldType ?? null
}

/// record types with an accessor for `field` in this scope
export function ownersInScope(field: string, lookupEntry: (name: string) => ScopeEntry | undefined): string[] {
  const byType = owners.get(field)
  if (!byType) return []
  return [...byType.keys()].filter(type => lookupEntry(qualified(type, field))?.tree != null)
}

// Local binders, innermost last: name → its annotated type, or null when unannotated.
const frames: Map<string, Expr | null>[] = []

export function withLocals<T>(locals: Map<string, Expr | null>, body: () => T): T {
  frames.push(locals)
  try { return body() } finally { frames.pop() }
}

/// undefined when the name is not a local binder
export function localType(name: string): Expr | null | undefined {
  for (let i = frames.length - 1; i >= 0; i--)
    if (frames[i].has(name)) return frames[i].get(name)
  return undefined
}

export const isLocal = (name: string): boolean => localType(name) !== undefined

/// Collect quantified type variable names from `Implicit({A} => ...)` / `Forall({A} => ...)` / `{A : Type} -> ...`.
function collectQuantified(ty: Expr | null | undefined): Set<string> {
  const out = new Set<string>()
  let cur = ty ?? null
  while (cur != null) {
    if (cur.tag === "app" && cur.f.tag === "var" && (bareName(cur.f.name) === "Implicit" || bareName(cur.f.name) === "Forall")
        && cur.x.tag === "binder" && cur.x.fat) {
      for (const p of cur.x.params) if (p.name) out.add(p.name)
      cur = cur.x.body
      continue
    }
    if (cur.tag === "binder" && !cur.fat && cur.params.length > 0) {
      const p0 = cur.params[0]
      if (p0.type?.tag === "var" && (p0.type.name === "Type" || p0.type.name === "TypeFam")) {
        if (p0.name) out.add(p0.name)
        cur = cur.params.length === 1 ? cur.body : { ...cur, params: cur.params.slice(1) }
        continue
      }
    }
    break
  }
  return out
}

/// Unwrap `Implicit({A} => ...)` / `Forall({A} => ...)` / `{A : Type} -> ...` quantification
/// around a type expression so `typeName` and `typeOf` see the underlying return/function shape.
export function unwrapTypeExpr(ty: Expr | null | undefined): Expr | null {
  let cur = ty ?? null
  while (cur != null) {
    if (cur.tag === "app" && cur.f.tag === "var" && (bareName(cur.f.name) === "Implicit" || bareName(cur.f.name) === "Forall")
        && cur.x.tag === "binder" && cur.x.fat) {
      cur = cur.x.body
      continue
    }
    if (cur.tag === "binder" && !cur.fat && cur.params.length > 0) {
      const p0 = cur.params[0]
      if (p0.type?.tag === "var" && (p0.type.name === "Type" || p0.type.name === "TypeFam")) {
        cur = cur.params.length === 1 ? cur.body : { ...cur, params: cur.params.slice(1) }
        continue
      }
    }
    break
  }
  return cur
}

/// Leading parameter type of a function type (`{x : R} -> B`, `R -> B`, or `PartialFn(R, B)`).
function receiverTypeOf(ty: Expr | null | undefined): Expr | null {
  const fn = unwrapTypeExpr(ty)
  if (fn == null) return null
  if (fn.tag === "binder" && !fn.fat && fn.params.length > 0) return fn.params[0].type ?? null
  if (fn.tag === "app" && fn.f.tag === "app" && fn.f.f.tag === "var" && fn.f.f.name === "PartialFn")
    return fn.f.x
  return null
}

/// Peel one function argument from a type expression (`A -> B` or `PartialFn(A, B)`).
function peelOneArg(ty: Expr | null | undefined): Expr | null {
  const fn = unwrapTypeExpr(ty)
  if (fn == null) return null
  if (fn.tag === "binder" && !fn.fat && fn.params.length > 0)
    return fn.params.length === 1 ? fn.body : { ...fn, params: fn.params.slice(1) }
  if (fn.tag === "app" && fn.f.tag === "app" && fn.f.f.tag === "var" && fn.f.f.name === "PartialFn")
    return fn.x
  return null
}

const isTypeVarName = (name: string, quantified: Set<string>): boolean =>
  quantified.has(name) || /^[A-Z][0-9']*$/.test(name)

/// Match a polymorphic parameter type pattern (`List(A)`) against a concrete argument type (`List(MFrame)`).
function matchTypePattern(
  pattern: Expr | null | undefined,
  actual: Expr | null | undefined,
  quantified: Set<string>,
  out: Map<string, Expr>,
): void {
  const p = unwrapTypeExpr(pattern)
  const a = unwrapTypeExpr(actual)
  if (!p || !a) return
  if (p.tag === "var") {
    if (isTypeVarName(p.name, quantified) && !out.has(p.name)) out.set(p.name, a)
    return
  }
  if (p.tag === "app" && a.tag === "app") {
    matchTypePattern(p.f, a.f, quantified, out)
    matchTypePattern(p.x, a.x, quantified, out)
    return
  }
  if (p.tag === "binder" && a.tag === "binder" && p.params.length === a.params.length) {
    for (let i = 0; i < p.params.length; i++)
      matchTypePattern(p.params[i].type, a.params[i].type, quantified, out)
    matchTypePattern(p.body, a.body, quantified, out)
  }
  if (p.tag === "path" && a.tag === "path") {
    matchTypePattern(p.lhs, a.lhs, quantified, out)
    matchTypePattern(p.rhs, a.rhs, quantified, out)
    if (p.type && a.type) matchTypePattern(p.type, a.type, quantified, out)
  }
}

/// Substitute bound type variables into a type expression.
function substTypeExpr(ty: Expr, subst: Map<string, Expr>): Expr {
  if (subst.size === 0) return ty
  switch (ty.tag) {
    case "var": return subst.get(ty.name) ?? ty
    case "app": return { tag: "app", f: substTypeExpr(ty.f, subst), x: substTypeExpr(ty.x, subst) }
    case "binder": {
      const nextSubst = new Map(subst)
      for (const p of ty.params) if (p.name) nextSubst.delete(p.name)
      return {
        ...ty,
        params: ty.params.map(p => ({ ...p, type: p.type ? substTypeExpr(p.type, subst) : null })),
        body: substTypeExpr(ty.body, nextSubst),
      }
    }
    case "ann": return { ...ty, expr: substTypeExpr(ty.expr, subst), type: substTypeExpr(ty.type, subst) }
    case "proj": return { tag: "proj", target: substTypeExpr(ty.target, subst), field: ty.field }
    case "path": return {
      tag: "path",
      lhs: substTypeExpr(ty.lhs, subst),
      rhs: substTypeExpr(ty.rhs, subst),
      ...(ty.type ? { type: substTypeExpr(ty.type, subst) } : {}),
    }
    default: return ty
  }
}

/// Strip the leading receiver parameter from a method's declared type (`Option(A) -> (A -> B) -> Option(B)`
/// → `(A -> B) -> Option(B)`), so chained dot calls (`x.map(f).unwrap_or(d)`) keep knowing the return type.
export function peelReceiverType(ty: Expr | null | undefined): Expr | null {
  return peelOneArg(ty)
}

/// a type's head constructor name (`Former`, `List(Nat)` → `"List"`, `Option(A)` → `"Option"`)
export const typeName = (ty: Expr | null | undefined): string | null => {
  let cur = unwrapTypeExpr(ty)
  while (cur != null && cur.tag === "app") cur = cur.f
  return cur != null && cur.tag === "var" ? bareName(cur.name) : null
}

/// Unfold `Refine(T, _)`, `The(T, _)`, `Lift(T)`, `LiftTo(_, T)`, and `Type`-annotated
/// type aliases (`Prob : Type := Refine(Nat, ...)`) to find the underlying carrier type.
export function resolveUnderlyingType(
  ty: Expr | null | undefined,
  lookupEntry: (name: string) => ScopeEntry | undefined,
): Expr | null {
  let cur = unwrapTypeExpr(ty)
  const seen = new Set<string>()
  for (let steps = 0; cur != null && steps < 16; steps++) {
    // Peel `Refine(A, P)`, `The(A, x)`, `Lift(A)`, `LiftTo(R, A)`
    if (cur.tag === "app") {
      if (cur.f.tag === "var" && bareName(cur.f.name) === "Lift") {
        cur = unwrapTypeExpr(cur.x)
        continue
      }
      if (cur.f.tag === "app" && cur.f.f.tag === "var") {
        const hd = bareName(cur.f.f.name)
        if (hd === "Refine" || hd === "The") {
          cur = unwrapTypeExpr(cur.f.x)
          continue
        }
        if (hd === "LiftTo") {
          cur = unwrapTypeExpr(cur.x)
          continue
        }
      }
    }
    // Unfold a plain or applied type alias (`Prob` or `GeNat(k)` where `aliasExpr` is tracked)
    let head: Expr = cur
    const args: Expr[] = []
    while (head.tag === "app") { args.unshift(head.x); head = head.f }
    if (head.tag === "var") {
      const name = bareName(head.name)
      if (!seen.has(name)) {
        const alias = lookupEntry(name)?.aliasExpr
        if (alias != null) {
          seen.add(name)
          if (args.length === 0) {
            cur = unwrapTypeExpr(alias)
            continue
          }
          if (alias.tag === "binder" && alias.fat && alias.params.length <= args.length) {
            const subst = new Map<string, Expr>()
            for (let i = 0; i < alias.params.length; i++) {
              const pn = alias.params[i].name
              if (pn) subst.set(pn, args[i])
            }
            let body = substTypeExpr(alias.body, subst)
            for (let i = alias.params.length; i < args.length; i++) {
              body = { tag: "app", f: body, x: args[i] }
            }
            cur = unwrapTypeExpr(body)
            continue
          }
        }
      }
    }
    break
  }
  return cur
}

/// Unwrap the payload type of a `?`-compatible carrier (`Option(A)` → `A`, `Result(T, E)` → `T`, `Either(L, R)` → `R`).
export function unwrapTryType(
  ty: Expr | null | undefined,
  lookupEntry: (name: string) => ScopeEntry | undefined,
): Expr | null {
  const cur = resolveUnderlyingType(ty, lookupEntry)
  if (!cur || cur.tag !== "app") return null
  if (cur.f.tag === "var" && bareName(cur.f.name) === "Option") return cur.x
  if (cur.f.tag === "app" && cur.f.f.tag === "var") {
    const hd = bareName(cur.f.f.name)
    if (hd === "Result") return cur.f.x
    if (hd === "Either") return cur.x
  }
  return null
}

/// Propagate declared `:` / `::` parameter types onto unannotated fat-lambda parameters
/// (and `fix` self-binders) as compile-time `doc` hints for operator / dot / `?` dispatch.
export function attachAnnParamTypes(body: Expr, type: Expr): Expr {
  const peelImplicit = (t: Expr): Expr => {
    let cur = t
    while (
      cur.tag === "app"
      && cur.f.tag === "var"
      && (cur.f.name === "Implicit" || cur.f.name === "@sugar:Implicit")
      && cur.x.tag === "binder" && cur.x.fat
    ) {
      cur = cur.x.body
    }
    return cur
  }
  const walk = (e: Expr, ty: Expr): Expr => {
    const t = peelImplicit(ty)
    if (e.tag === "app" && e.f.tag === "var" && e.f.name === "fix" && e.x.tag === "binder" && e.x.fat && e.x.params.length >= 1) {
      const selfP = e.x.params[0]
      const nextSelf = selfP.type == null && selfP.doc == null ? { ...selfP, doc: ty } : selfP
      if (e.x.params.length === 1) {
        return { ...e, x: { ...e.x, params: [nextSelf], body: walk(e.x.body, t) } }
      }
      const restBinder: Expr = { ...e.x, params: e.x.params.slice(1) }
      const walkedRest = walk(restBinder, t) as Extract<Expr, { tag: "binder" }>
      return { ...e, x: { ...walkedRest, params: [nextSelf, ...walkedRest.params] } }
    }
    if (e.tag !== "binder" || !e.fat) return e
    let curTy: Expr = t
    let changed = false
    const params = e.params.map(p => {
      curTy = peelImplicit(curTy)
      if (curTy.tag === "binder" && !curTy.fat && curTy.params.length > 0) {
        const pt = curTy.params[0].type
        curTy = curTy.params.length === 1 ? curTy.body : { ...curTy, params: curTy.params.slice(1) }
        if (pt != null && p.type == null && p.doc == null) {
          changed = true
          return { ...p, doc: pt }
        }
      }
      return p
    })
    const nextBody = walk(e.body, curTy)
    if (!changed && nextBody === e.body) return e
    return { ...e, params, body: nextBody }
  }
  return walk(body, type)
}

/// Underlying type name after unfolding `Refine`/`The`/`Lift` and type aliases.
export function underlyingTypeName(
  ty: Expr | null | undefined,
  lookupEntry: (name: string) => ScopeEntry | undefined,
): string | null {
  return typeName(resolveUnderlyingType(ty, lookupEntry))
}

const KNOWN_SMALL_TYPES = new Set(["Nat", "Bool", "Unit", "Empty"])
const KNOWN_TYPE_FORMERS_1 = new Set(["Option", "List"])
const KNOWN_TYPE_FORMERS_2 = new Set(["Either", "Result", "Pair"])

/// The declared type of an expression, as far as annotations tell: a local or top-level
/// annotation, a numeric literal (`Nat`), a field/method's declared type (with generic
/// receiver type params instantiated), Pair `.fst`/`.snd` element types, an applied
/// function type's result, or an ascription.
export function typeOf(e: Expr, lookupEntry: (name: string) => ScopeEntry | undefined): Expr | null {
  if (isListLiteral(e)) return { tag: "var", name: "List" }
  switch (e.tag) {
    case "var": {
      const name = bareName(e.name)
      const lt = localType(name)
      if (lt !== undefined) return lt
      const entryTy = lookupEntry(name)?.typeExpr ?? null
      if (entryTy != null) return entryTy
      if (name === "true" || name === "false") return { tag: "var", name: "Bool" }
      if (KNOWN_SMALL_TYPES.has(name)) return { tag: "var", name: "Type" }
      return null
    }
    case "num": return { tag: "var", name: "Nat" }
    case "ann": return e.type
    case "binder": return e.fat ? null : { tag: "var", name: "Type" }
    case "path": return { tag: "var", name: "Type" }
    case "try": return unwrapTryType(typeOf(e.expr, lookupEntry), lookupEntry)
    case "if": return typeOf(e.thenBody, lookupEntry) ?? typeOf(e.elseBody, lookupEntry)
    case "match": {
      for (const arm of e.arms) {
        const t = typeOf(arm.body, lookupEntry)
        if (t != null) return t
      }
      return null
    }
    case "proj": {
      if (e.field === "fst" || e.field === "snd") {
        const targetTy = unwrapTypeExpr(typeOf(e.target, lookupEntry))
        if (targetTy?.tag === "app" && targetTy.f.tag === "app"
            && targetTy.f.f.tag === "var" && bareName(targetTy.f.f.name) === "Pair") {
          return e.field === "fst" ? targetTy.f.x : targetTy.x
        }
      }
      if (e.target.tag === "var" && !isLocal(e.target.name) && lookupEntry(e.target.name)?.fields == null) {
        const direct = lookupEntry(qualified(e.target.name, e.field))
        if (direct?.typeExpr) return direct.typeExpr
      }
      const targetTy = typeOf(e.target, lookupEntry)
      const type = typeName(targetTy)
      const baseType = type != null ? underlyingTypeName(targetTy, lookupEntry) : null
      const owner = pickOwner(type, e.field, lookupEntry, false)
        ?? (baseType && baseType !== type ? pickOwner(baseType, e.field, lookupEntry, false) : null)
      if (!owner) {
        // Bare UFCS dot call (`xs.head`, `xs.reverse`, `xs.zip(ys)`): peel the
        // receiver parameter from the bare function's declared type so chained
        // calls (`levels.head.map(...)`, `levels.reverse.zip(levels.tail).map(...)`)
        // keep knowing the receiver type for dot-dispatch disambiguation.
        const fnTy = lookupEntry(e.field)?.typeExpr
        if (!fnTy) return null
        const retTy = peelOneArg(fnTy)
        if (!retTy) return null
        const paramTy = receiverTypeOf(fnTy)
        const q = collectQuantified(fnTy)
        if (targetTy && paramTy) {
          const subst = new Map<string, Expr>()
          matchTypePattern(paramTy, targetTy, q, subst)
          const res = substTypeExpr(retTy, subst)
          return res.tag === "var" && q.has(res.name) ? null : res
        }
        return retTy.tag === "var" && q.has(retTy.name) ? null : retTy
      }
      const info = owners.get(e.field)?.get(owner)
      if (!info?.fieldType) return null
      if (targetTy && info.receiverType) {
        const subst = new Map<string, Expr>()
        matchTypePattern(info.receiverType, targetTy, info.quantified, subst)
        const res = substTypeExpr(info.fieldType, subst)
        return res.tag === "var" && info.quantified.has(res.name) ? null : res
      }
      return info.fieldType.tag === "var" && info.quantified.has(info.fieldType.name) ? null : info.fieldType
    }
    case "app": {
      if (e.f.tag === "app" && e.f.f.tag === "var") {
        const hd = bareName(e.f.f.name)
        if (hd === "pair") {
          const ta = typeOf(e.f.x, lookupEntry)
          const tb = typeOf(e.x, lookupEntry)
          if (ta && tb) return { tag: "app", f: { tag: "app", f: { tag: "var", name: "Pair" }, x: ta }, x: tb }
        }
        if (hd === "tree_eq" || hd === "op_lt" || hd === "op_le") return { tag: "var", name: "Bool" }
        if (hd === "Either" || hd === "Pair" || hd === "op_sub") {
          const ta = typeOf(e.f.x, lookupEntry)
          const tb = typeOf(e.x, lookupEntry)
          const isUniv = (n: string | null) =>
            n === "Type" || n === "Type_0" || n === "Type_1" || n === "Type_2"
            || n === "SetType_0" || n === "TotalType_0" || n === "TypeFam"
          const tna = typeName(ta), tnb = typeName(tb)
          if (tna && !isUniv(tna)) return ta
          if (tnb && !isUniv(tnb)) return tb
          if (hd === "op_sub") return { tag: "var", name: "Nat" }
        }
        if (hd === "op_append") {
          return typeOf(e.f.x, lookupEntry) ?? typeOf(e.x, lookupEntry)
        }
      }
      if (e.f.tag === "var" && bareName(e.f.name) === "not") return { tag: "var", name: "Bool" }
      const fTy = typeOf(e.f, lookupEntry)
      const retTy = peelOneArg(fTy)
      if (retTy) {
        const q = collectQuantified(fTy)
        const paramTy = receiverTypeOf(fTy)
        if (paramTy) {
          const argTy = typeOf(e.x, lookupEntry)
          if (argTy) {
            const subst = new Map<string, Expr>()
            matchTypePattern(paramTy, argTy, q, subst)
            const res = substTypeExpr(retTy, subst)
            return res.tag === "var" && q.has(res.name) ? null : res
          }
        }
        return retTy.tag === "var" && q.has(retTy.name) ? null : retTy
      }
      if (e.f.tag === "var" && KNOWN_TYPE_FORMERS_1.has(bareName(e.f.name)))
        return { tag: "var", name: "Type" }
      if (e.f.tag === "app" && e.f.f.tag === "var" && KNOWN_TYPE_FORMERS_2.has(bareName(e.f.f.name)))
        return { tag: "var", name: "Type" }
      return null
    }
    default: return null
  }
}

function directType(e: Expr): Expr | null {
  if (e.tag === "ann") return e.type
  if (e.tag === "var") {
    const lt = localType(bareName(e.name))
    if (lt != null) return lt
  }
  return null
}

/// Infer the carrier type `T` for `lhs <-> rhs`, preferring an exact local/ascribed
/// type on either side before falling back to general `typeOf`.
export function inferPathType(lhs: Expr, rhs: Expr, lookupEntry: (name: string) => ScopeEntry | undefined): Expr | null {
  return directType(lhs) ?? directType(rhs) ?? typeOf(lhs, lookupEntry) ?? typeOf(rhs, lookupEntry)
}

/// The record whose accessor `field` reads a receiver of type `type`, or null when
/// no record in scope has the field (or a function of that name should win). With
/// `strict`, an unresolvable tie is an error instead of null; `bare` is a field
/// named on its own, with no receiver.
export function pickOwner(
  type: string | null, field: string,
  lookupEntry: (name: string) => ScopeEntry | undefined, strict = true, bare = false,
): string | null {
  const found = ownersInScope(field, lookupEntry)
  if (found.length === 0) return null
  if (type != null && found.includes(type)) return type
  const fnTree = lookupEntry(field)?.tree
  const fn = fnTree != null
  if (found.length === 1 && (!fn || elab.cs.equal!(lookupEntry(qualified(found[0], field))!.tree!, fnTree!))) return found[0]
  if (type != null && fn) return null
  if (!strict) return null
  const choices = found.map(t => `'${t}'`).join(", ")
  if (bare) throw new Error(`'${field}' is a field of ${choices}; write ${found.map(t => qualified(t, field)).join(" or ")}`)
  throw new Error(type == null
    ? `'.${field}' is ambiguous: ${fn ? `the function '${field}' or ` : ""}a field of ${choices}; annotate the receiver's type`
    : `'.${field}' on a '${type}': ${type} has no field '${field}', and it is a field of ${choices}`)
}
