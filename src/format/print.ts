// Human decode of a value over the Session ABI (classify-based, so it works on
// JS trees and native handles alike). Display priority per node: leaf → `t`,
// nat chain → the number, codepoint cons-chain → "string", whole-subtree name
// match → the bound name, record shape → { f := v, … }, else structural
// t(…, …) under a printed-node budget (elided as …). Mirrors the playground
// worker's decoding (website/src/lib/disp/runner.ts) for the CLI.

import type { Session } from "../eval/types.js"

/// Name-map key: hash-cons id for JS trees, the handle itself for handle backends.
export const nameKey = (h: unknown): unknown =>
  h !== null && typeof h === "object" && "id" in (h as object) ? (h as { id: unknown }).id : h

export interface PrintValueOptions {
  names?: Map<unknown, string>
  /// Suppress this name on matches (a def's own root would print as itself).
  skipName?: string
  budget?: number
}

export function printValue<H>(session: Session<H>, root: H, opts: PrintValueOptions = {}): string {
  const classify = session.classify?.bind(session)
  if (!classify) return `<handle ${String(root)}>`
  let left = opts.budget ?? 400

  const decodeNat = (h: H): number | null => {
    let n = 0, cur = h
    for (;;) {
      const c = classify(cur)
      if (c.tag === "leaf") return n
      if (c.tag !== "fork" || classify(c.left).tag !== "leaf") return null
      n++
      cur = c.right
      if (n > 1_000_000) return null
    }
  }
  const decodeString = (h: H): string | null => {
    const codes: number[] = []
    let cur = h
    for (;;) {
      const c = classify(cur)
      if (c.tag === "leaf") break
      if (c.tag !== "fork") return null
      const code = decodeNat(c.left)
      if (code === null || code < 32 || code > 0x10ffff) return null
      codes.push(code)
      cur = c.right
      if (codes.length > 4096) return null
    }
    return codes.length > 0 ? String.fromCodePoint(...codes) : null
  }
  const decodeList = (h: H, max = 256): H[] | null => {
    const out: H[] = []
    let cur = h
    for (;;) {
      const c = classify(cur)
      if (c.tag === "leaf") return out
      if (c.tag !== "fork" || out.length >= max) return null
      out.push(c.left)
      cur = c.right
    }
  }
  /// Record VALUE shape: fork(string cons-list, cons-list of list_const-wrapped fields).
  const decodeRecord = (h: H): { names: string[]; vals: H[] } | null => {
    const c = classify(h)
    if (c.tag !== "fork") return null
    const nameHs = decodeList(c.left)
    if (nameHs === null || nameHs.length === 0) return null
    const names: string[] = []
    for (const nh of nameHs) {
      const s = decodeString(nh)
      if (s === null) return null
      names.push(s)
    }
    const valHs = decodeList(c.right)
    if (valHs === null || valHs.length !== names.length) return null
    const vals = valHs.map(v => {
      const vc = classify(v)
      return vc.tag === "fork" && classify(vc.left).tag === "leaf" ? vc.right : v
    })
    return { names, vals }
  }

  const sizeAtLeast = (h: H, min: number): boolean => {
    let count = 0
    const stack: H[] = [h]
    while (stack.length > 0) {
      const c = classify(stack.pop()!)
      if (++count >= min) return true
      if (c.tag === "stem") stack.push(c.child)
      else if (c.tag === "fork") stack.push(c.left, c.right)
    }
    return false
  }

  // Tiny trees coincide with combinator fragments (`t t` is both `false` and K),
  // so interior positions only decode atoms/names on subtrees big enough to be
  // meaningful; value roots (the binding itself, record fields) always decode.
  const go = (h: H, valueRoot: boolean): string => {
    const c = classify(h)
    if (c.tag === "leaf") return "t"
    const decodeHere = valueRoot || sizeAtLeast(h, 8)
    if (decodeHere) {
      const n = decodeNat(h)
      if (n !== null && n > 0) return String(n)
      const s = decodeString(h)
      if (s !== null) return JSON.stringify(s)
      const name = opts.names?.get(nameKey(h))
      if (name !== undefined && name !== opts.skipName) return name
    }
    if (left-- <= 0) return "…"
    const rec = decodeRecord(h)
    if (rec !== null)
      return `{ ${rec.names.map((f, i) => `${f} := ${go(rec.vals[i], true)}`).join(", ")} }`
    if (c.tag === "stem") return `t(${go(c.child, false)})`
    return `t(${go(c.left, false)}, ${go(c.right, false)})`
  }
  return go(root, true)
}

/// Human-readable formatter for kernel `why(T, v)` diagnostics (decodes string
/// reasons, `Fault`/`Err` pairs, universe levels, equality mismatches, and
/// boxed symbolic `Val` handles like `arg#0` / `f(x)` instead of raw `t(...)`).
export function formatWhy<H>(session: Session<H>, root: H, opts: PrintValueOptions = {}): string {
  const classify = session.classify?.bind(session)
  if (!classify) return `<handle ${String(root)}>`
  let budget = opts.budget ?? 80

  const decodeNat = (h: H): number | null => {
    let n = 0, cur = h
    for (;;) {
      const c = classify(cur)
      if (c.tag === "leaf") return n
      if (c.tag !== "fork" || classify(c.left).tag !== "leaf") return null
      n++
      cur = c.right
      if (n > 100_000) return null
    }
  }
  const decodeString = (h: H): string | null => {
    const codes: number[] = []
    let cur = h
    for (;;) {
      const c = classify(cur)
      if (c.tag === "leaf") break
      if (c.tag !== "fork") return null
      const code = decodeNat(c.left)
      if (code === null || code < 32 || code > 0x10ffff) return null
      codes.push(code)
      cur = c.right
      if (codes.length > 4096) return null
    }
    return codes.length > 0 ? String.fromCodePoint(...codes) : null
  }
  const isLeaf = (h: H): boolean => classify(h).tag === "leaf"
  const isStemLeaf = (h: H): boolean => {
    const c = classify(h)
    return c.tag === "stem" && isLeaf(c.child)
  }
  const symKind = (h: H): { kind: string; payload: H } | null => {
    const c = classify(h)
    if (c.tag !== "fork") return null
    const lc = classify(c.left)
    if (lc.tag !== "fork" || !isLeaf(lc.left)) return null
    const kind = decodeString(lc.right)
    return kind !== null ? { kind, payload: c.right } : null
  }
  const isBoxedRoot = (h: H): boolean => {
    if (symKind(h) !== null) return true
    const c = classify(h)
    return c.tag === "fork" && isStemLeaf(c.left) && classify(c.right).tag === "fork"
  }

  // Format an unboxed raw Disp tree (`Conc` payload or concrete value).
  const fmtRaw = (h: H, depth = 0): string => {
    if (budget-- <= 0 || depth > 10) return "…"
    const c = classify(h)
    if (c.tag === "leaf") return "0"
    const s = decodeString(h)
    if (s !== null) return JSON.stringify(s)
    const n = decodeNat(h)
    if (n !== null) return String(n)
    if (c.tag === "stem") {
      if (isLeaf(c.child)) return "false"
      return `t(${fmtRaw(c.child, depth + 1)})`
    }
    return `pair(${fmtRaw(c.left, depth + 1)}, ${fmtRaw(c.right, depth + 1)})`
  }

  // Format a `Val`-boxed symbolic tree (`Conc(x)=t(x)`, `StemV(c)=pair(t,c)`,
  // `ForkV(l,r)=pair(t(t),pair(l,r))`, `Sym(k,v)=pair(pair(t,k),v)`).
  const fmtBoxed = (h: H, depth = 0): string => {
    if (budget-- <= 0 || depth > 10) return "…"
    const c = classify(h)
    if (c.tag === "stem") return fmtRaw(c.child, depth + 1)
    if (c.tag === "leaf") return "0"
    const sym = symKind(h)
    if (sym !== null) {
      if (sym.kind === "U") {
        const pc = classify(sym.payload)
        if (pc.tag === "fork") {
          const pfx = decodeString(pc.left)
          const idx = decodeNat(pc.right)
          if (pfx !== null && idx !== null) return `${pfx}#${idx}`
          if (pfx === "p") {
            const inner = classify(pc.right)
            if (inner.tag === "fork") return `sub(${fmtBoxed(inner.left, depth + 1)})`
          }
        }
        return `var(${fmtRaw(sym.payload, depth + 1)})`
      }
      if (sym.kind === "C") {
        const args: H[] = []
        let cur: H = h
        for (;;) {
          const cs = symKind(cur)
          if (!cs || cs.kind !== "C") break
          const pc = classify(cs.payload)
          if (pc.tag !== "fork") break
          args.unshift(pc.right)
          cur = pc.left
          if (args.length > 16) break
        }
        const fnStr = fmtBoxed(cur, depth + 1)
        const head = fnStr.length > 24 ? "<fn>" : fnStr
        return `${head}(${args.map(a => fmtBoxed(a, depth + 1)).join(", ")})`
      }
      return `${sym.kind}(${fmtRaw(sym.payload, depth + 1)})`
    }
    if (isLeaf(c.left)) return `t(${fmtBoxed(c.right, depth + 1)})`
    if (isStemLeaf(c.left)) {
      const rc = classify(c.right)
      if (rc.tag === "fork") {
        if (isStemLeaf(rc.left)) return `succ(${fmtBoxed(rc.right, depth + 1)})`
        return `pair(${fmtBoxed(rc.left, depth + 1)}, ${fmtBoxed(rc.right, depth + 1)})`
      }
    }
    return fmtRaw(h, depth)
  }

  const fmtVal = (h: H): string => isBoxedRoot(h) ? fmtBoxed(h, 0) : fmtRaw(h, 0)

  const WORLD_REASONS: Record<string, string> = {
    Dynamic: "dynamic type",
    RecADT: "recursive ADT",
    UnknownFormer: "unknown type former",
    NoFnPi: "function type Pi",
    UnresPi: "unrestricted Fn (use LinearFn/AffineFn/GradedFn)",
    InfData: "infinite Data type",
    InfBase: "infinite base type",
  }
  const STUCK_REASONS: Record<string, string> = {
    App: "Stuck applying unknown",
    Triage: "Stuck triaging call",
    Cases: "Cannot derive cases",
    Family: "Family may not finish",
    SymHead: "Cannot apply symbolic fork head",
    Call: "Stuck checking call",
    ListCall: "Stuck checking list call",
    Abstract: "Cannot inspect abstract unknown",
  }
  const BAD_FORM_REASONS: Record<string, string> = {
    AdtPos: "ADT is not strictly positive",
    AdtLvl: "ADT field type above level 0",
    FiberLvl: "Family fiber above its base's universe level",
    DataLvl: "Data over a type above level 0",
    Gfix: "invalid guarded fixed point payload",
    S1Elim: "invalid S1 eliminator (endpoint or motive mismatch)",
    Glue: "invalid Glue type or term",
    Coe: "invalid Kan coercion (coe)",
    Hcom: "invalid Kan composition (hcom)",
  }
  const BARRIER_REASONS: Record<string, string> = {
    "Inspect:Abstract": "Inspects abstract value",
    "Apply:Abstract": "Applies abstract value",
    "Compare:Abstract": "Compares abstract value",
    "Inspect:AbsType": "Inspects abstract type",
    "Apply:AbsType": "Applies abstract type",
    "Compare:AbsType": "Compares abstract type",
    "Inspect:Later": "Inspects guarded Later value",
    "Apply:Later": "Forces guarded Later value without tick",
    "Compare:Later": "Compares guarded Later value",
    "Inspect:Dim": "Inspects cubical Interval dimension",
    "Apply:Dim": "Applies cubical Interval dimension",
    "Inspect:S1": "Inspects circle S1 value directly (use S1.elim)",
    "Apply:S1": "Applies circle S1 value",
    "Compare:S1": "Compares circle S1 values directly",
    "Inspect:Glue": "Inspects Glue value directly (use unglue)",
    "Apply:Glue": "Applies Glue value",
    "Compare:Glue": "Compares Glue values directly",
    "Inspect:Callback": "Inspects callback",
    "Compare:Callback": "Compares callback",
    "Inspect:Quot": "Breaks quotient abstraction",
    "Compare:Quot": "Compares quotient directly",
    "Check:NonData": "Not plain data",
    "Inspect:NonData": "Inspects non-data value",
    "Compare:NonData": "Compares non-data value",
  }

  const fmtCause = (cause: H): string => {
    const atom = decodeString(cause)
    if (atom !== null) {
      if (atom === "NonDec") return "Non-decreasing recursive call"
      if (atom === "PartialInTotal") return "Partial call in total context"
      return atom
    }
    const cc = classify(cause)
    if (cc.tag !== "fork") return `value rejected: ${fmtVal(cause)}`
    const kind = decodeString(cc.left)
    const data = cc.right
    if (kind === "Rejected") return `value rejected: ${fmtVal(data)}`
    if (kind === "OutOf") {
      const res = decodeString(data)
      if (res === "Fuel") return "Out of fuel"
      if (res === "Depth") return "Out of depth"
    }
    if (kind === "Stuck") {
      const where = decodeString(data)
      if (where !== null && STUCK_REASONS[where]) return STUCK_REASONS[where]
    }
    if (kind === "Barrier") {
      const bc = classify(data)
      if (bc.tag === "fork") {
        const op = decodeString(bc.left), tgt = decodeString(bc.right)
        if (op !== null && tgt !== null) return BARRIER_REASONS[`${op}:${tgt}`] ?? `${op} blocked on ${tgt}`
      }
    }
    if (kind === "Mismatch") {
      const mc = classify(data)
      if (mc.tag === "fork") {
        const rel = decodeString(mc.left)
        const pc = classify(mc.right)
        if (pc.tag === "fork") {
          if (rel === "The") return `value mismatch: got ${fmtVal(pc.left)}, expected ${fmtVal(pc.right)}`
          if (rel === "Eq" || rel === "Path") return `not equal: ${fmtVal(pc.left)} != ${fmtVal(pc.right)}`
          if (rel === "Quot") return `quotient violation: ${fmtVal(pc.left)} != ${fmtVal(pc.right)}`
        }
      }
    }
    if (kind === "NotType") return `expected a type, got ${fmtVal(data)}`
    if (kind === "LevelHigh") {
      const lc = classify(data)
      if (lc.tag === "fork") {
        const got = decodeNat(lc.left), max = decodeNat(lc.right)
        if (got !== null && max !== null) return `universe level too high (got Type_${got}, expected <= Type_${max})`
      }
      return "universe level too high"
    }
    if (kind === "BadForm") {
      const what = decodeString(data)
      if (what !== null && BAD_FORM_REASONS[what]) return BAD_FORM_REASONS[what]
    }
    if (kind === "UnknownCtor") return `unknown constructor ${fmtVal(data)}`
    if (kind === "NotAbstract") return `value does not match abstract type ${fmtVal(data)}`
    if (kind === "WorldForbids") {
      const wc = classify(data)
      if (wc.tag === "fork") {
        const wName = decodeString(wc.left)
        const rTag = decodeString(wc.right)
        if (wName !== null && rTag !== null) {
          return `forbidden in type world "${wName}": ${WORLD_REASONS[rTag] ?? rTag}`
        }
        return `forbidden in type world ${fmtVal(wc.left)}: ${fmtVal(wc.right)}`
      }
    }
    if (kind === "Usage") {
      const uc = classify(data)
      if (uc.tag === "fork") {
        const uKind = decodeString(uc.left)
        const n = isLeaf(uc.right) ? null : decodeNat(uc.right)
        if (uKind === "Exceeded") return n !== null ? `usage limit exceeded (used ${n})` : "Usage limit exceeded"
        if (uKind === "Unused") return n !== null ? `linear resource unused (used ${n})` : "Linear variable unused"
      }
    }
    if (kind === "StepCap") {
      const what = decodeString(data)
      if (what === "NotConc") return "Step bound not concrete"
      if (what === "Exceeded" || what === "Slow") return "Step cap exceeded"
    }
    if (kind === "Effect") {
      const ec = classify(data)
      if (ec.tag === "fork") {
        const effTag = decodeString(ec.left) ?? fmtVal(ec.left)
        const errStr = decodeString(ec.right)
        if (errStr === "BadStep") return `${effTag} error: effect transition did not return Ok/Err`
        return `${effTag} error: ${errStr ?? fmtVal(ec.right)}`
      }
    }
    if (kind === "EffectPost") return `effect postcondition failed in state ${fmtVal(data)}`
    if (kind === "Sensitivity") {
      const sc = classify(data)
      if (sc.tag === "fork") {
        const what = decodeString(sc.left)
        if (what === "Violated") {
          const pc = classify(sc.right)
          if (pc.tag === "fork") return `sensitivity violated on inputs (${fmtVal(pc.left)}, ${fmtVal(pc.right)})`
        }
        if (what === "UntrackedOp") return "Untracked sensitivity operand"
        if (what === "UntrackedRes") return "Untracked sensitivity result"
        if (what === "ExceedsGrade") return "Sensitivity exceeds grade"
      }
    }
    return `value rejected: ${fmtVal(cause)}`
  }

  // 1. Plain string reason (legacy or user-provided)
  const plain = decodeString(root)
  if (plain !== null) return fmtCause(root)

  const rc = classify(root)
  if (rc.tag === "fork") {
    const tag = decodeString(rc.left)
    if (tag === "Err") {
      const msg = decodeString(rc.right)
      return msg !== null ? msg : `error: ${fmtVal(rc.right)}`
    }
    if (tag === "Wall") {
      const wc = classify(rc.right)
      return fmtCause(wc.tag === "fork" ? wc.right : rc.right)
    }
    if (tag === "Fault" || tag === "Open") {
      return fmtCause(rc.right)
    }
  }
  return printValue(session, root, { ...opts, budget: opts.budget ?? 120 })
}
