// Value/identifier encoding: the lib's canonical Nat/String/accessor trees and
// their decoders, plus reading a SS2.6 record's field header off a compiled tree.

import type { Tree } from "../eval/eager.js"
import { elab, B, type ScopeEntry, type LicenseCert, type SigParam } from "./state.js"

// treePairFst(p): the left projection of a wait-form fork. A type is a
// wait-form; its left projection is the constant former-signature.
export function treePairFst(p: Tree): Tree | null {
  const c = elab.cs.classify!(p)
  return c.tag === "fork" ? c.left : null
}

// natLitTree(n): the lib's canonical Nat for `n` — zero = LEAF, succ(m) =
// `t t m` = fork(LEAF, m). Matches `succ`/`zero` applied in scope.
export function natLitTree(n: number): Tree {
  let result: Tree = elab.cs.leaf()
  for (let i = 0; i < n; i++) result = elab.cs.fork(elab.cs.leaf(), result)
  return result
}

// stringToTree(s): a string literal as a List of codepoint Nats (cons = fork,
// nil = LEAF) — bit-identical to the array literal `[c0, c1, …]` of its
// codepoints, so a string is a genuine String value and a deterministic,
// distinct tag per spelling. Reused to intern record field-name identifiers.
export function stringToTree(s: string): Tree {
  const codes = [...s].map(c => c.codePointAt(0)!)
  let result: Tree = elab.cs.leaf()
  for (let i = codes.length - 1; i >= 0; i--) result = elab.cs.fork(natLitTree(codes[i]), result)
  return result
}

// accTree(name): the §2.6 accessor for a field name — `acc name = inj name unit
// = fork(name, LEAF)`, with the name interned as a string tag. Applying a
// product (record) to it performs the cut and yields the named field.
export function accTree(name: string): Tree {
  return elab.cs.fork(stringToTree(name), elab.cs.leaf())
}

// treeToNat / treeToString: decode the lib encodings (Nat = nested fork(LEAF,·),
// String = a cons-chain of codepoint Nats) back to host values — the inverse of
// natLitTree / stringToTree. Used to read a record's field-name header.
export function treeToNat(t: Tree): number {
  let n = 0, cur = elab.cs.classify!(t)
  while (cur.tag === "fork") { n++; cur = elab.cs.classify!(cur.right) }
  return n
}
export function treeToString(t: Tree): string {
  const codes: number[] = []
  let cur = elab.cs.classify!(t)
  while (cur.tag === "fork") { codes.push(treeToNat(cur.left)); cur = elab.cs.classify!(cur.right) }
  return codes.length ? String.fromCodePoint(...codes) : ""
}

// recordFieldsFromTree(tree): if `tree` is a §2.6 record VALUE (a cut-rooted
// product — e.g. the output of `make_record` / `Enum`), read its field-name
// header and extract each field via the cut, so `open` works on a *computed*
// record, not only on statically-known `use` modules. Returns undefined for
// anything that isn't such a record — in particular library TYPES are
// recognizer-rooted (not cut-rooted), so they are correctly excluded.
// Needs the kernel in scope (`cut_sig`/`type_meta`/`pair_fst`); without
// it, returns undefined.
import type { BundleMethodMeta, BundleVariantMeta, ResolvedRecord } from "../core/frontend.js"
import type { Expr } from "../parse.js"

const classifyFork = (t: Tree): { left: Tree; right: Tree } | null => {
  const c = elab.cs.classify!(t)
  return c.tag === "fork" ? { left: c.left, right: c.right } : null
}

const isTaggedFork = (t: Tree, tag: string): Tree | null => {
  const f = classifyFork(t)
  if (!f) return null
  return elab.cs.equal!(f.left, stringToTree(tag)) ? f.right : null
}

/// Decode a Disp type-expression descriptor tree into a surface `Expr` for dot-method
/// dispatch and `match` binder typing:
///   - `t` (leaf)                  -> `null` (unknown)
///   - `pair("TName", "Foo")`      -> `var("Foo")`
///   - `pair("TApp", pair(f, x))`  -> `app(f, x)`
///   - `pair("TFn", pair(d, c))`   -> `d -> c`
///   - plain Disp string `"Foo"`   -> `var("Foo")`
export function decodeTypeDesc(t: Tree): Expr | null {
  if (elab.cs.classify!(t).tag === "leaf") return null
  const namePay = isTaggedFork(t, "TName")
  if (namePay) return { tag: "var", name: treeToString(namePay) }
  const appPay = isTaggedFork(t, "TApp")
  if (appPay) {
    const p = classifyFork(appPay)
    if (!p) return null
    const f = decodeTypeDesc(p.left)
    const x = decodeTypeDesc(p.right)
    return f && x ? { tag: "app", f, x } : null
  }
  const fnPay = isTaggedFork(t, "TFn")
  if (fnPay) {
    const p = classifyFork(fnPay)
    if (!p) return null
    const dom = decodeTypeDesc(p.left)
    const cod = decodeTypeDesc(p.right)
    return dom && cod ? { tag: "binder", fat: false, params: [{ name: null, type: dom }], body: cod } : null
  }
  const s = treeToString(t)
  return s.length > 0 ? { tag: "var", name: s } : null
}

const SCHEMA_TAGS = new Set(["RawSumSchema", "CheckedSumSchema", "TaggedSumSchema", "EnumSchema", "RecEnumSchema", "SchemaError"])

/// Recognize a stem-wrapped enum/effect schema value (`t(pair("<tag>", ...))`).
export function isSchemaTree(tree: Tree): boolean {
  const c = elab.cs.classify?.(tree)
  if (!c || c.tag !== "stem") return false
  const f = classifyFork(c.child)
  if (!f) return false
  const tag = treeToString(f.left)
  return tag !== undefined && SCHEMA_TAGS.has(tag)
}

/// Decode a native Disp declaration bundle:
///   `pair("Bundle", [pair(name, pair(value, pair(opt_type, meta_list))), ...])`
/// where:
///   - `opt_type` is `t` (none) or `pair("Some", typeTree)`
///   - `meta_list` entries are:
///       * `pair("Method", pair(ownerType, pair(fieldName, pair(recvDesc, retDesc))))`
///       * `pair("Variant", pair(enumType, pair(tag, fieldDescsList)))`
///       * `pair("TagVal", tagTree)` (optional runtime tag override for `match`, e.g. numeral `0, 1, ...`)
///       * `pair("TypeExpr", typeDesc)`
///       * `pair("Params", paramNamesList)`
///       * `pair("Guard", guardTree)`
export function bundleFromTree(tree: Tree): ResolvedRecord | undefined {
  const errMsg = isTaggedFork(tree, "BundleError")
  if (errMsg) throw new Error(treeToString(errMsg) ?? "export bundle error")
  const entries = isTaggedFork(tree, "Bundle")
  if (!entries) return undefined
  const fields: string[] = []
  const fieldTrees: Tree[] = []
  const fieldTypes: (Tree | null)[] = []
  const fieldTypeExprs: (Expr | null)[] = []
  const fieldGuards: (Tree | null)[] = []
  const fieldParams: (SigParam[] | undefined)[] = []
  const fieldMethods: (BundleMethodMeta | null)[] = []
  const fieldVariants: (BundleVariantMeta | null)[] = []

  let cur = classifyFork(entries)
  while (cur) {
    const e1 = classifyFork(cur.left)
    const e2 = e1 ? classifyFork(e1.right) : null
    const e3 = e2 ? classifyFork(e2.right) : null
    if (!e1 || !e2 || !e3) throw new Error("export/open bundle: malformed entry (expected 4-tuple (name, value, opt_type, meta))")
    const name = treeToString(e1.left)
    const value = e2.left
    const optType = isTaggedFork(e3.left, "Some")
    let typeExpr: Expr | null = null
    let guard: Tree | null = null
    let params: SigParam[] | undefined = undefined
    let method: BundleMethodMeta | null = null
    let variant: BundleVariantMeta | null = null
    let tagVal: Tree | undefined = undefined

    let mCur = classifyFork(e3.right)
    while (mCur) {
      const mItem = mCur.left
      const mMethod = isTaggedFork(mItem, "Method")
      const mVariant = isTaggedFork(mItem, "Variant")
      const mTagVal = isTaggedFork(mItem, "TagVal")
      const mTypeExpr = isTaggedFork(mItem, "TypeExpr")
      const mParams = isTaggedFork(mItem, "Params")
      const mGuard = isTaggedFork(mItem, "Guard")
      if (mMethod) {
        const mp1 = classifyFork(mMethod)
        const mp2 = mp1 ? classifyFork(mp1.right) : null
        const mp3 = mp2 ? classifyFork(mp2.right) : null
        if (mp1 && mp2 && mp3) {
          const recv = decodeTypeDesc(mp3.left)
          const ret = decodeTypeDesc(mp3.right)
          method = {
            type: treeToString(mp1.left),
            field: treeToString(mp2.left),
            fieldType: ret,
            fullType: recv && ret ? { tag: "binder", fat: false, params: [{ name: null, type: recv }], body: ret } : null,
          }
        }
      } else if (mVariant) {
        const vp1 = classifyFork(mVariant)
        const vp2 = vp1 ? classifyFork(vp1.right) : null
        if (vp1 && vp2) {
          const ftypes: (Expr | null)[] = []
          let fCur = classifyFork(vp2.right)
          while (fCur) {
            ftypes.push(decodeTypeDesc(fCur.left))
            fCur = classifyFork(fCur.right)
          }
          variant = { enumType: treeToString(vp1.left), tag: treeToString(vp2.left), fieldTypes: ftypes }
        }
      } else if (mTagVal) {
        tagVal = mTagVal
      } else if (mTypeExpr) {
        typeExpr = decodeTypeDesc(mTypeExpr)
      } else if (mParams) {
        const ps: SigParam[] = []
        let pCur = classifyFork(mParams)
        while (pCur) {
          ps.push({ name: treeToString(pCur.left), default: null })
          pCur = classifyFork(pCur.right)
        }
        if (ps.length > 0) params = ps
      } else if (mGuard) {
        guard = mGuard
      }
      mCur = classifyFork(mCur.right)
    }
    if (variant && tagVal != null) variant.tagTree = tagVal

    fields.push(name)
    fieldTrees.push(value)
    fieldTypes.push(optType)
    fieldTypeExprs.push(typeExpr)
    fieldGuards.push(guard)
    fieldParams.push(params)
    fieldMethods.push(method)
    fieldVariants.push(variant)
    cur = classifyFork(cur.right)
  }

  return fields.length > 0
    ? { fields, fieldTrees, fieldTypes, fieldTypeExprs, fieldGuards, fieldParams, fieldMethods, fieldVariants }
    : undefined
}

export function recordFieldsFromTree(
  tree: Tree,
  lookupEntry: (name: string) => ScopeEntry | undefined,
): ResolvedRecord | undefined {
  const bundle = bundleFromTree(tree)
  if (bundle) return bundle
  const cutSig = lookupEntry("cut_sig")?.tree
  const typeMeta = lookupEntry("type_meta")?.tree
  const pairFst = lookupEntry("pair_fst")?.tree
  if (!cutSig || !typeMeta || !pairFst) return undefined
  const sig = treePairFst(tree)
  if (!sig || !elab.cs.equal!(sig, cutSig)) return undefined
  // names = pair_fst (type_meta tree): a cons-chain of interned string tags.
  const namesTree = elab.cs.apply(pairFst, elab.cs.apply(typeMeta, tree, B()), B())
  const fields: string[] = []
  const fieldTrees: Tree[] = []
  let cur = elab.cs.classify!(namesTree)
  while (cur.tag === "fork") {
    const name = treeToString(cur.left)
    fields.push(name)
    fieldTrees.push(elab.cs.apply(tree, accTree(name), B()))
    cur = elab.cs.classify!(cur.right)
  }
  return fields.length > 0 ? { fields, fieldTrees } : undefined
}
