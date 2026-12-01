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

  // 1. Plain string reason (e.g. "Non-decreasing recursive call", "Usage limit exceeded")
  const plain = decodeString(root)
  if (plain !== null) return plain

  const rc = classify(root)
  if (rc.tag === "fork") {
    const tag = decodeString(rc.left)
    if (tag === "Err") {
      const msg = decodeString(rc.right)
      return msg !== null ? msg : `error: ${fmtVal(rc.right)}`
    }
    if (tag === "Fault") {
      const fStr = decodeString(rc.right)
      if (fStr !== null) return fStr
      const fc = classify(rc.right)
      if (fc.tag === "fork") {
        const sub = decodeString(fc.left)
        if (sub === "Not abstract") return `value does not match abstract type ${fmtVal(fc.right)}`
        if (sub === "Not a type") return `expected a type, got ${fmtVal(fc.right)}`
        if (sub === "Unknown constructor") return `unknown constructor ${fmtVal(fc.right)}`
        if (sub === "Usage exceeded") {
          const n = decodeNat(fc.right)
          return n !== null ? `usage limit exceeded (used ${n})` : `usage limit exceeded`
        }
        if (sub === "Linear resource unused") {
          const n = decodeNat(fc.right)
          return n !== null ? `linear resource unused (used ${n})` : `linear resource unused`
        }
        if (sub === "Effect postcondition failed") return `effect postcondition failed in state ${fmtVal(fc.right)}`
        if (sub === "Universe level too high") {
          const uc = classify(fc.right)
          if (uc.tag === "fork") {
            const got = decodeNat(uc.left), exp = decodeNat(uc.right)
            if (got !== null && exp !== null) return `universe level too high (got Type_${got}, expected <= Type_${exp})`
          }
          return `universe level too high`
        }
        if (sub === "Not equal" || sub === "Quotient violation") {
          const ec = classify(fc.right)
          if (ec.tag === "fork") {
            const prefix = sub === "Not equal" ? "not equal" : "quotient violation"
            return `${prefix}: ${fmtVal(ec.left)} != ${fmtVal(ec.right)}`
          }
        }
        if (sub === "Value mismatch") {
          const vc = classify(fc.right)
          if (vc.tag === "fork") return `value mismatch: got ${fmtVal(vc.left)}, expected ${fmtVal(vc.right)}`
        }
        if (sub === "Sensitivity violated") {
          const sc = classify(fc.right)
          if (sc.tag === "fork") return `sensitivity violated on inputs (${fmtVal(sc.left)}, ${fmtVal(sc.right)})`
        }
        if (sub === "Forbidden in type world") {
          const wc = classify(fc.right)
          if (wc.tag === "fork") {
            const wName = decodeString(wc.left)
            const reason = decodeString(wc.right)
            if (wName !== null && reason !== null) return `forbidden in type world "${wName}": ${reason}`
            return `forbidden in type world ${fmtVal(wc.left)}: ${fmtVal(wc.right)}`
          }
        }
        // Effect error `pair(effectTag, errMsg)`
        if (sub !== null) {
          const em = decodeString(fc.right)
          if (em !== null) return `${sub} error: ${em}`
        }
      }
      return `value rejected: ${fmtVal(rc.right)}`
    }
  }
  return printValue(session, root, { ...opts, budget: opts.budget ?? 120 })
}
