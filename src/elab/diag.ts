// Untrusted diagnostic explainer for `core/kernel.disp` (`B`) rejections.
// NEVER participates in acceptance decisions — invoked ONLY after `b_check` /
// `b_check_module` has already returned `false`, to explain *why* an entry failed.

import type { Tree } from "../eval/eager.js"
import type { Session } from "../eval/types.js"

const PROBE_STEPS = 50_000

function safeApply(s: Session<Tree>, f: Tree, x: Tree, budget = PROBE_STEPS): Tree | null {
  try {
    return s.apply(f, x, { remaining: budget })
  } catch {
    return null
  }
}

function decodeNat(s: Session<Tree>, t: Tree, max = 32): number | null {
  if (!s.classify) return null
  let cur = t
  for (let n = 0; n <= max; n++) {
    const c = s.classify(cur)
    if (c.tag === "leaf") return n
    if (c.tag === "fork" && s.classify(c.left).tag === "leaf") {
      cur = c.right
      continue
    }
    return null
  }
  return null
}

function shapeOf(s: Session<Tree>, t: Tree): string {
  if (!s.classify) return "tree"
  const c = s.classify(t)
  if (c.tag === "leaf") return "leaf (0 / true / t)"
  if (c.tag === "stem") {
    const cc = s.classify(c.child)
    if (cc.tag === "leaf") return "false (stem(leaf))"
    return "stem"
  }
  const n = decodeNat(s, t, 16)
  if (n !== null) return `nat ${n}`
  return "fork"
}

function shortVal(s: Session<Tree>, t: Tree, depth = 2): string {
  if (!s.classify) return "…"
  const c = s.classify(t)
  if (c.tag === "leaf") return "t"
  if (c.tag === "stem") {
    const cc = s.classify(c.child)
    if (cc.tag === "leaf") return "false"
    if (depth <= 0) return "t(…)"
    return `t(${shortVal(s, c.child, depth - 1)})`
  }
  const n = decodeNat(s, t, 16)
  if (n !== null) return String(n)
  if (depth <= 0) return "pair(…)"
  return `pair(${shortVal(s, c.left, depth - 1)}, ${shortVal(s, c.right, depth - 1)})`
}

function isTrue(s: Session<Tree>, t: Tree): boolean {
  return !!s.classify && s.classify(t).tag === "leaf"
}

function isFalse(s: Session<Tree>, t: Tree): boolean {
  if (!s.classify) return false
  const c = s.classify(t)
  return c.tag === "stem" && s.classify(c.child).tag === "leaf"
}

export interface DiagFormers {
  eqH?: Tree | null
  sigmaH?: Tree | null
  piH?: Tree | null
  univH?: Tree | null
  wH?: Tree | null
}

/// Extract the wait-type handler `h` from a 1-arg or 2-arg constructor `F := ... => t(t(h), t(t, dat))`.
export function extractWaitHandler(s: Session<Tree>, ctor: Tree | null | undefined, arity = 2): Tree | null {
  if (!ctor || !s.classify) return null
  let sample: Tree | null = ctor
  for (let i = 0; i < arity; i++) {
    sample = safeApply(s, sample, s.leaf(), 10_000)
    if (!sample) return null
  }
  const sc = s.classify(sample)
  if (sc.tag !== "fork") return null
  const lc = s.classify(sc.left)
  return lc.tag === "stem" ? lc.child : null
}

function explainEqFailure(s: Session<Tree>, dat: Tree, val: Tree): string {
  const dc = s.classify!(dat)
  if (dc.tag !== "fork") return "malformed Eq type"
  if (s.classify!(val).tag !== "leaf") {
    return `Eq witness must be t (leaf), got ${shapeOf(s, val)}`
  }
  if (s.equal && !s.equal(dc.left, dc.right)) {
    return `Eq mismatch: ${shortVal(s, dc.left)} ≠ ${shortVal(s, dc.right)}`
  }
  return "Eq could not be proved"
}

function explainSigmaFailure(s: Session<Tree>, dat: Tree, val: Tree, depth: number, formers?: DiagFormers): string {
  const dc = s.classify!(dat)
  if (dc.tag !== "fork") return "malformed Sigma type"
  const vc = s.classify!(val)
  if (vc.tag !== "fork") return `expected pair for Sigma, got ${shapeOf(s, val)}`
  const fstReason = explainCoreFailure(s, dc.left, vc.left, depth - 1, formers)
  if (fstReason !== "ok") return `pair.fst: ${fstReason}`
  const sndTy = safeApply(s, dc.right, vc.left)
  if (!sndTy) return "Sigma codomain evaluation exceeded budget"
  const sndReason = explainCoreFailure(s, sndTy, vc.right, depth - 1, formers)
  if (sndReason !== "ok") return `pair.snd: ${sndReason}`
  return "ok"
}

function explainPiFailure(s: Session<Tree>, dat: Tree, val: Tree, depth: number, formers?: DiagFormers): string {
  const dc = s.classify!(dat)
  if (dc.tag !== "fork") return "malformed Pi type"
  const dom = dc.left
  const fam = dc.right
  const domC = s.classify!(dom)
  const domIsEff = domC.tag === "stem" || (
    domC.tag === "fork" && s.equal &&
    s.classify!(domC.left).tag === "stem" &&
    ((formers?.piH != null && s.equal((s.classify!(domC.left) as { tag: "stem"; child: Tree }).child, formers.piH)) ||
      (formers?.univH != null && s.equal((s.classify!(domC.left) as { tag: "stem"; child: Tree }).child, formers.univH)) ||
      (formers?.wH != null && s.equal((s.classify!(domC.left) as { tag: "stem"; child: Tree }).child, formers.wH)))
  )
  if (!domIsEff) {
    const samples: [string, Tree][] = [
      ["0/true/t", s.leaf()],
      ["false", s.stem(s.leaf())],
      ["1", s.fork(s.leaf(), s.leaf())],
    ]
    for (const [label, sample] of samples) {
      const ok = safeApply(s, dom, sample, 10_000)
      if (!ok || !isTrue(s, ok)) continue
      const out = safeApply(s, val, sample, PROBE_STEPS)
      if (!out) return `non-terminating or exceeded fuel on input ${label}`
      const cod = safeApply(s, fam, sample, PROBE_STEPS)
      if (!cod) continue
      const sub = explainCoreFailure(s, cod, out, depth - 1, formers)
      if (sub !== "ok") return `on input ${label}: ${sub}`
    }
  }
  return "function body failed symbolic Pi check"
}

function explainUnivFailure(s: Session<Tree>, dat: Tree, val: Tree, formers?: DiagFormers): string {
  const k = decodeNat(s, dat, 16)
  const vc = s.classify!(val)
  if (vc.tag === "fork" && formers?.univH != null && s.equal) {
    const lc = s.classify!(vc.left)
    const rc = s.classify!(vc.right)
    if (lc.tag === "stem" && s.equal(lc.child, formers.univH) && rc.tag === "fork" && s.classify!(rc.left).tag === "leaf") {
      const j = decodeNat(s, rc.right, 16)
      if (k !== null && j !== null && j >= k) {
        return `universe level Type_${j} does not fit in Type_${k}`
      }
    }
  }
  if (vc.tag === "stem") {
    const vi = s.classify!(vc.child)
    if (vi.tag === "fork" && decodeNat(s, vi.left, 8) === 3) {
      const j = decodeNat(s, vi.right, 16)
      if (k !== null && j !== null && j >= k) {
        return `universe level Type_${j} does not fit in Type_${k}`
      }
    }
  }
  return k !== null ? `value is not a valid Type_${k}` : "value is not a valid Universe"
}

function explainWFailure(s: Session<Tree>, ty: Tree, dat: Tree, val: Tree, depth: number, formers?: DiagFormers): string {
  const dc = s.classify!(dat)
  if (dc.tag !== "fork") return "malformed W type"
  const vc = s.classify!(val)
  if (vc.tag !== "fork") return `expected sup(a, f) pair for W, got ${shapeOf(s, val)}`
  const aReason = explainCoreFailure(s, dc.left, vc.left, depth - 1, formers)
  if (aReason !== "ok") return `W shape: ${aReason}`
  const bTy = safeApply(s, dc.right, vc.left)
  if (!bTy) return "W arity family evaluation exceeded budget"
  const kTy = formers?.piH != null
    ? s.fork(s.stem(formers.piH), s.fork(s.leaf(), s.fork(bTy, s.fork(s.leaf(), ty))))
    : s.stem(s.fork(s.fork(s.leaf(), s.fork(s.leaf(), s.leaf())), s.fork(bTy, s.fork(s.leaf(), ty))))
  const kReason = explainCoreFailure(s, kTy, vc.right, depth - 1, formers)
  if (kReason !== "ok") return `W children: ${kReason}`
  return "W value failed symbolic check"
}

/// Produce a short, human-readable explanation of why `val` failed to inhabit `ty`.
export function explainCoreFailure(
  s: Session<Tree>,
  ty: Tree,
  val: Tree,
  depth = 6,
  formers?: DiagFormers,
): string {
  if (!s.classify || depth <= 0) return "ok"
  const tc = s.classify(ty)

  // Callable wait-typed structured formers: `Eq`, `Sigma`, `Pi`, `Universe`, `W`
  if (tc.tag === "fork" && s.equal && formers != null) {
    const lc = s.classify(tc.left)
    const rc = s.classify(tc.right)
    if (lc.tag === "stem" && rc.tag === "fork" && s.classify(rc.left).tag === "leaf") {
      if (formers.eqH != null && s.equal(lc.child, formers.eqH)) {
        return explainEqFailure(s, rc.right, val)
      }
      if (formers.sigmaH != null && s.equal(lc.child, formers.sigmaH)) {
        return explainSigmaFailure(s, rc.right, val, depth, formers)
      }
      if (formers.piH != null && s.equal(lc.child, formers.piH)) {
        return explainPiFailure(s, rc.right, val, depth, formers)
      }
      if (formers.univH != null && s.equal(lc.child, formers.univH)) {
        return explainUnivFailure(s, rc.right, val, formers)
      }
      if (formers.wH != null && s.equal(lc.child, formers.wH)) {
        return explainWFailure(s, ty, rc.right, val, depth, formers)
      }
    }
  }

  // Legacy stem-tagged structured formers: 0=Eq, 1=Sigma, 2=Pi, 3=Univ, 4=W
  if (tc.tag === "stem") {
    const inner = s.classify(tc.child)
    if (inner.tag !== "fork") return "malformed type tag"
    const tag = decodeNat(s, inner.left, 8)
    const dat = inner.right

    if (tag === 0) return explainEqFailure(s, dat, val)
    if (tag === 1) return explainSigmaFailure(s, dat, val, depth, formers)
    if (tag === 2) return explainPiFailure(s, dat, val, depth, formers)
    if (tag === 3) return explainUnivFailure(s, dat, val, formers)
    if (tag === 4) return explainWFailure(s, ty, dat, val, depth, formers)

    return `unknown type tag ${tag ?? "?"}`
  }

  // Non-stem raw tree predicate: P(val) == true
  const res = safeApply(s, ty, val, PROBE_STEPS)
  if (!res) return "predicate evaluation diverged or exceeded fuel"
  if (isTrue(s, res)) return "ok"
  if (isFalse(s, res)) return `predicate rejected ${shapeOf(s, val)}`
  return `predicate returned non-Bool (${shapeOf(s, res)})`
}
