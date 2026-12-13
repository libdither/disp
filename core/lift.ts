// Lifts every compiled `seed.disp` definition to a host function ("model") with a checked
// derivation that the exported tree computes it. `export.ts` writes the result to
// `Lean/SeedLift.lean` and `Rocq/SeedLift.v`.
//
// The lifter is a symbolic big-step evaluator over the exported trees: it applies a tree to
// variables, follows the tree-calculus rules, and records one proof rule per step. Nothing
// here is trusted: Lean and Rocq re-check every emitted derivation.

import type { Tree } from "../src/core/tree.js"

export type LiftOptions = {
  always?: Set<string>
  ctor?: Set<string>
  skip?: Set<string>
  prelifted?: Set<string>
  extraLeanImports?: string[]
  extraRocqImports?: string[]
  explicit?: Record<string, { params: string[]; rec: number | null }>
  recArg?: Record<string, number>
  treeModule?: string
  liftModule?: string
  namespace?: string
  rocqTreePkg?: string
  rocqLibPkg?: string
  sourceLabel?: string
}

export type LiftCtx = {
  defs: { name: string; tree: Tree }[]
  source: string
  force: (t: Tree) => Tree
  hash: (t: Tree) => string
  nameOfHash: (h: string) => string | undefined
  sha: (s: string) => string
  /// `f` applied to the numeral `n`, evaluated concretely.
  applyNumeral: (f: Tree, n: number) => Tree
  opts?: LiftOptions
}

// ---------------------------------------------------------------- symbolic values

type Fn = {
  name: string        // printed name of the function this node applies
  lemma: string       // printed name of the lemma that steps this closure to the next stage
  next?: Fn           // the stage reached by one more argument (absent on a finished model)
  go?: boolean        // this stage takes a 1-arg function `go` (carried with its model and evidence)
  ho?: boolean        // this stage takes a 2-arg handler `h` (carried with hC1, hM, hh1, hh2)
  local?: { global: string; prefix: string[]; sub: string; varying?: boolean } // an induction hypothesis of a `rec` def
}
type MFun = { k: "mfun"; fn: Fn | null; name: string; args: Arg[]; proof: Proof; key: string }
type HFun = {
  k: "hfun"
  c1Name: string; c1Fn: Fn | null; mName: string; mFn: Fn | null
  args: Arg[]; proof1: Proof; proof2: Proof; key: string
}
type SV =
  | { k: "lit"; t: Tree; key: string; closed: true }
  | { k: "var"; name: string; key: string; closed: false }
  | { k: "leaf"; key: string; closed: boolean }
  | { k: "stem"; c: SV; key: string; closed: boolean }
  | { k: "fork"; l: SV; r: SV; key: string; closed: boolean }
  | { k: "fn"; f: Fn; args: Arg[]; key: string; closed: false }
  | { k: "sel"; c: SV; a: SV; b: SV; key: string; closed: false }
  | { k: "tri"; l: SV; cv: string; s: SV; uv: [string, string]; b: SV; x: SV; key: string; closed: false }
type Arg = SV | MFun | HFun
type Proof =
  | { r: string; a: (Proof | Arg | string)[] }
  | { lam: string[]; body: Proof }
type Res = { v: SV; p: Proof }

type Policy = "always" | "ctor" | "never" | "skip"
type DefInfo = {
  name: string
  tree: Tree
  params: string[]
  policy: Policy
  rec: number | null
  callbacks: Set<number>   // unary functions with evaluation evidence
  ho: boolean         // param 0 is a 2-arg handler `h(go, frame)`
  stages?: Fn[]
}

const ALWAYS = new Set([
  "test", "triage", "select", "cond", "pair", "and", "or", "not", "wait", "omega", "fix", "succ", "cons",
  "v_conc", "v_sym", "v_call", "TEq", "TSigma", "TPi", "TPair", "TFn",
  "LSubst", "LEq", "LBool", "LNat", "LTree", "LSigma", "LPi", "LRec", "FTo", "FRes", "FS", "MDone", "MRun",
  "RRun", "RChk", "RRet", "KRet", "KRun", "KChk", "KPi", "KRes", "KSplit",
])
const CTOR = new Set(["is_leaf", "is_stem", "is_fork", "pair_fst", "pair_snd"])
const SKIP = new Set(["seed_as_apply"])
const EXPLICIT: Record<string, { params: string[]; rec: number | null }> = {
  tree_eq: { params: ["a", "b"], rec: 0 },
}
const REC_ARG: Record<string, number> = { seed_check_module: 2 }
const RESERVED = new Set(["fun", "at", "end", "in", "fix", "as", "do", "return", "match", "with", "open", "from", "then", "else", "if", "let", "Type", "Prop", "Set", "next"])

export function generateLift(ctx: LiftCtx): { lean: string; rocq: string } {
  const { force, hash, sha } = ctx
  const opts = ctx.opts ?? {}
  const alwaysSet = opts.always ?? ALWAYS
  const ctorSet = opts.ctor ?? CTOR
  const skipSet = opts.skip ?? SKIP
  const preliftedSet = opts.prelifted ?? new Set<string>()
  const extraLeanImports = opts.extraLeanImports ?? []
  const extraRocqImports = opts.extraRocqImports ?? []
  const explicitMap = opts.explicit ?? EXPLICIT
  const recArgMap = opts.recArg ?? REC_ARG
  const treeMod = opts.treeModule ?? "SeedTree"
  const liftMod = opts.liftModule ?? "SeedLift"
  const ns = opts.namespace ?? "DispSeed"
  const rocqLibPkg = opts.rocqLibPkg ?? "DispSeed"
  const rocqTreePkg = opts.rocqTreePkg ?? rocqLibPkg
  const srcLabel = opts.sourceLabel ?? "seed.disp"

  // ---------- definitions and their parameters (read off the source text)
  const infos: DefInfo[] = []
  for (const d of ctx.defs) {
    let params: string[] = []
    let rec: number | null = null
    const ex = explicitMap[d.name]
    if (ex) { params = ex.params; rec = ex.rec }
    else {
      const m = new RegExp(`^[ \\t]*(?:raw\\s+)?(rec\\s+)?${d.name}(?:\\s*:[^:=\\n]+)?\\s*:=\\s*\\{([^}]*)\\}\\s*=>`, "m").exec(ctx.source)
      if (m) {
        params = m[2].split(",").map(s => s.trim()).filter(Boolean)
        if (m[1]) rec = recArgMap[d.name] ?? 0
      }
    }
    const policy: Policy =
      skipSet.has(d.name) ? "skip" : params.length === 0 || alwaysSet.has(d.name) ? "always" : ctorSet.has(d.name) ? "ctor" : "never"
    const clean = (p: string) => (p.startsWith("_") ? "u" + p : RESERVED.has(p) ? p + "_" : p)
    const cleaned = params.map(clean)
    infos.push({
      name: d.name,
      tree: force(d.tree),
      params: cleaned,
      policy,
      rec,
      callbacks: new Set(cleaned.flatMap((p, i) => p === "go" || p.startsWith("go_") ? [i] : [])),
      ho: cleaned[0] === "h",
    })
  }

  // ---------- value constructors
  const LEAF_H = sha("L")
  const mkLit = (t0: Tree): SV => {
    const t = force(t0)
    return { k: "lit", t, key: hash(t), closed: true }
  }
  const mkVar = (name: string): SV => ({ k: "var", name, key: "v:" + name, closed: false })
  const mkLeaf = (): SV => ({ k: "leaf", key: LEAF_H, closed: true })
  const mkStem = (c: SV): SV =>
    c.closed ? { k: "stem", c, key: sha("S:" + c.key), closed: true } : { k: "stem", c, key: `S(${c.key})`, closed: false }
  const mkFork = (l: SV, r: SV): SV =>
    l.closed && r.closed
      ? { k: "fork", l, r, key: sha("F:" + l.key + ":" + r.key), closed: true }
      : { k: "fork", l, r, key: `F(${l.key},${r.key})`, closed: false }
  const mkFn = (f: Fn, args: Arg[]): SV => ({ k: "fn", f, args, key: `${f.name}(${args.map(a => a.key).join(",")})`, closed: false })
  const mkSel = (c: SV, a: SV, b: SV): SV => ({ k: "sel", c, a, b, key: `sel(${c.key},${a.key},${b.key})`, closed: false })

  type View = { k: "leaf" } | { k: "stem"; c: SV } | { k: "fork"; l: SV; r: SV } | null
  const view = (v: SV): View => {
    if (v.k === "leaf") return { k: "leaf" }
    if (v.k === "stem") return { k: "stem", c: v.c }
    if (v.k === "fork") return { k: "fork", l: v.l, r: v.r }
    if (v.k === "lit") {
      const t = v.t
      if (t.tag === "leaf") return { k: "leaf" }
      if (t.tag === "stem") return { k: "stem", c: mkLit(t.child) }
      if (t.tag === "fork") return { k: "fork", l: mkLit(t.left), r: mkLit(t.right) }
    }
    return null
  }
  const isLeaf = (v: SV) => view(v)?.k === "leaf"
  const numeralSV = (n: number): SV => (n === 0 ? mkLeaf() : mkFork(mkLeaf(), numeralSV(n - 1)))

  // ---------- evaluator state (reset per lemma)
  const registry = new Map<string, { d: DefInfo; pre: SV[] }>()
  let memo = new Map<string, Res>()
  let evidence = new Map<string, MFun>()      // function evidence for a tree value (the `go` hypothesis)
  let hEvidence = new Map<string, HFun>()     // 2-arg handler evidence for a tree value (the `h` hypothesis)
  let ihRoot = new Map<string, Res>()          // induction hypotheses of the `rec` def being lifted
  let self: { hash: string; prefix: Fn | null; prefixArgs: string[]; varying?: Map<string, Fn> } | null = null
  let fresh = 0
  let steps = 0

  const stageApply = (f: Fn, args: Arg[], x: SV): Res => {
    const nx = f.next!
    let newArgs: Arg[]
    if (f.ho) {
      const hev = handlerEvidence(x)
      if (!hev) throw new Error(`lift: ${f.name} applied to an 'h' with no handler evidence (${x.key.slice(0, 60)})`)
      newArgs = [...args, x, hev]
    } else if (f.go) {
      const ev = funEvidence(x)
      if (!ev) throw new Error(`lift: ${f.name} applied to a 'go' with no evidence (${x.key.slice(0, 60)})`)
      newArgs = [...args, x, ev]
    } else newArgs = [...args, x]
    return { v: mkFn(nx, newArgs), p: { r: f.lemma, a: lemmaArgs(newArgs) } }
  }
  const lemmaArgs = (args: Arg[]): (Proof | Arg | string)[] => {
    const out: (Proof | Arg | string)[] = []
    for (const a of args) {
      if (a.k === "hfun") {
        out.push({ k: "mfun", fn: a.c1Fn, name: a.c1Name, args: a.args, proof: a.proof1, key: a.key + ":c1" })
        out.push({ k: "mfun", fn: a.mFn, name: a.mName, args: a.args, proof: a.proof2, key: a.key + ":m" })
        out.push(a.proof1, a.proof2)
      } else {
        out.push(a)
        if (a.k === "mfun") out.push(a.proof)
      }
    }
    return out
  }
  /// Evidence that a tree value behaves as a host function `Tree -> Tree`.
  const funEvidence = (v: SV): MFun | null => {
    const e = evidence.get(v.key)
    if (e) return e
    if (v.k === "fn" && v.f.next && !v.f.next.next) {
      const nx = v.f.next
      return { k: "mfun", fn: nx, name: nx.name, args: v.args, proof: { r: v.f.lemma, a: lemmaArgs(v.args) }, key: `M:${nx.name}(${v.args.map(a => a.key).join(",")})` }
    }
    return null
  }
  /// Evidence that a tree value behaves as a 2-arg handler `h(go, frame)`.
  const handlerEvidence = (v: SV): HFun | null => {
    const e = hEvidence.get(v.key)
    if (e) return e
    if (v.k === "fn" && v.f.go && v.f.next && v.f.next.next && !v.f.next.next.next) {
      const n1 = v.f.next
      const n2 = n1.next!
      const la = lemmaArgs(v.args)
      return {
        k: "hfun",
        c1Name: n1.name, c1Fn: n1,
        mName: n2.name, mFn: n2,
        args: v.args,
        proof1: { r: v.f.lemma, a: la },
        proof2: { r: n1.lemma, a: la },
        key: `H:${n2.name}(${v.args.map(a => a.key).join(",")})`,
      }
    }
    if (v.closed) {
      const reg = registry.get(v.key)
      if (reg && reg.d.stages) {
        const st = reg.d.stages[reg.pre.length]
        if (st && st.go && st.next && st.next.next && !st.next.next.next) {
          const n1 = st.next
          const n2 = n1.next!
          const la = lemmaArgs(reg.pre)
          return {
            k: "hfun",
            c1Name: n1.name, c1Fn: n1,
            mName: n2.name, mFn: n2,
            args: reg.pre,
            proof1: { r: st.lemma, a: la },
            proof2: { r: n1.lemma, a: la },
            key: `H:${n2.name}(${reg.pre.map(a => a.key).join(",")})`,
          }
        }
      }
    }
    return null
  }

  const apply = (f: SV, x: SV): Res => {
    const mk = f.key + "@" + x.key
    const hit = memo.get(mk)
    if (hit) return hit
    const r = applyRaw(f, x, false)
    memo.set(mk, r)
    return r
  }

  const applyRaw = (f: SV, x: SV, top: boolean): Res => {
    steps++
    const ih = ihRoot.get(f.key + "@" + x.key)
    if (ih) return ih
    const ev = evidence.get(f.key)
    if (ev) return { v: mkFn({ name: ev.name, lemma: "" }, [x]), p: { r: "@app", a: [ev.proof, x] } }
    const hev = hEvidence.get(f.key)
    if (hev) {
      const gev = funEvidence(x)
      if (!gev) throw new Error(`lift: handler ${f.key} applied to a 'go' with no evidence (${x.key.slice(0, 60)})`)
      const st2: Fn = { name: hev.mName, lemma: "" }
      const st1: Fn = { name: hev.c1Name, lemma: "hh2", next: st2 }
      return {
        v: mkFn(st1, [x, gev]),
        p: { r: "@app", a: [hev.proof1, x, gev, gev.proof] },
      }
    }
    if (self?.varying && f.k === "fn" && f.f === self.prefix?.next) {
      const ih = self.varying.get(x.key)
      if (!ih) throw new Error("lift: stateful recursion requires a strict subtree")
      return { v: mkFn(ih, f.args), p: { r: "h2_" + ih.local!.sub, a: f.args } }
    }
    if (f.k === "fn" && f.f.next) return stageApply(f.f, f.args, x)
    if (f.closed) {
      if (self && f.key === self.hash) {
        if (!top) {
          if (self.prefix && (self.varying || (x.k === "var" && x.name === self.prefixArgs[0]))) return stageApply(self.prefix, [], x)
          throw new Error(`lift: recursive call on an argument with no induction hypothesis: ${x.key.slice(0, 80)}`)
        }
      } else {
        const e = registry.get(f.key)
        if (e && (e.d.policy === "never" || (e.d.policy === "ctor" && view(x) === null))) {
          const st = e.d.stages![e.pre.length]
          if ((!st.go || funEvidence(x)) && (!st.ho || handlerEvidence(x))) return stageApply(st, e.pre, x)
        }
      }
    }
    if (f.k === "sel") {
      const ra = apply(f.a, x), rb = apply(f.b, x)
      return { v: mkSel(f.c, ra.v, rb.v), p: { r: "evals_sel_app", a: [ra.p, rb.p] } }
    }
    const vf = view(f)
    if (!vf) throw new Error(`lift: stuck applying an opaque value ${f.key.slice(0, 120)} to ${x.key.slice(0, 60)}`)
    if (vf.k === "leaf") return { v: mkStem(x), p: { r: "evals_leaf", a: ["_"] } }
    if (vf.k === "stem") return { v: mkFork(vf.c, x), p: { r: "evals_stem", a: ["_", "_"] } }
    const a = view(vf.l)
    if (!a) throw new Error(`lift: stuck on fork with opaque head ${vf.l.key.slice(0, 80)}`)
    if (a.k === "leaf") return { v: vf.r, p: { r: "evals_K", a: ["_", "_"] } }
    if (a.k === "stem") {
      const r1 = apply(a.c, x)
      const v1 = view(r1.v)
      if (v1 && v1.k === "fork" && isLeaf(v1.l)) return { v: v1.r, p: { r: "evals_S_K", a: [r1.p] } }
      const r2 = apply(vf.r, x)
      const r3 = apply(r1.v, r2.v)
      return { v: r3.v, p: { r: "evals_S", a: [r1.p, r2.p, r3.p] } }
    }
    // triage: f = fork(fork(l, s), b)
    const l = a.l, s = a.r, b = vf.r
    if (isLeaf(l) && isLeaf(s) && isLeaf(b)) return { v: x, p: { r: "evals_I", a: ["_"] } }
    const vx = view(x)
    if (vx) {
      if (vx.k === "leaf") return { v: l, p: { r: "evals_triage_leaf", a: ["_", "_", "_"] } }
      if (vx.k === "stem") {
        const r = apply(s, vx.c)
        return { v: r.v, p: { r: "evals_triage_stem", a: [r.p] } }
      }
      const r1 = apply(b, vx.l)
      const r2 = apply(r1.v, vx.r)
      return { v: r2.v, p: { r: "evals_triage_fork", a: [r1.p, r2.p] } }
    }
    const vs = view(s), vb = view(b)
    if (vs && vs.k === "fork" && isLeaf(vs.l) && vb && vb.k === "fork" && isLeaf(vb.l)) {
      const vb2 = view(vb.r)
      if (vb2 && vb2.k === "fork" && isLeaf(vb2.l) && vb2.r.key === vs.r.key)
        return { v: mkSel(x, l, vs.r), p: { r: "evals_sel", a: ["_", "_", "_"] } }
    }
    const n = fresh++
    const cv = `xc${n}`, uu = `xu${n}`, ww = `xw${n}`
    const rs = apply(s, mkVar(cv))
    const rb1 = apply(b, mkVar(uu))
    const rb2 = apply(rb1.v, mkVar(ww))
    const v: SV = { k: "tri", l, cv, s: rs.v, uv: [uu, ww], b: rb2.v, x, key: `tri(${l.key},${cv}.${rs.v.key},${uu}.${ww}.${rb2.v.key},${x.key})`, closed: false }
    return { v, p: { r: "evals_triT", a: [{ lam: [cv], body: rs.p }, { lam: [uu], body: rb1.p }, { lam: [uu, ww], body: rb2.p }] } }
  }

  // ---------- printing
  type Syn = { lean: boolean; leaf: string; stem: string; fork: string }
  const LEAN: Syn = { lean: true, leaf: "Tree.leaf", stem: "Tree.stem", fork: "Tree.fork" }
  const ROCQ: Syn = { lean: false, leaf: "TLeaf", stem: "TStem", fork: "TFork" }
  type Mode = { globalLocals: boolean }

  const natOf = (t0: Tree): number | null => {
    let n = 0
    let t = force(t0)
    while (t.tag === "fork" && force(t.left).tag === "leaf") { n++; t = force(t.right) }
    return t.tag === "leaf" ? n : null
  }
  /// The exported name of a tree, except that `stem <def>` (a quoted def) prints as such.
  const named = (h: string, childHash: string | null): string | undefined => {
    const nm = ctx.nameOfHash(h)
    if (nm && nm.startsWith("d_") && childHash && ctx.nameOfHash(childHash)?.startsWith("t_")) return undefined
    return nm
  }
  const pTree = (t0: Tree, syn: Syn): string => {
    const t = force(t0)
    if (t.tag === "leaf") return syn.leaf
    const n = natOf(t)
    if (n !== null && n > 8) return `(natToTree ${n})`
    const nm = n === null ? named(hash(t), t.tag === "stem" ? hash(t.child) : null) : undefined
    if (nm) return nm
    if (t.tag === "stem") return `(${syn.stem} ${pTree(t.child, syn)})`
    if (t.tag === "fork") return `(${syn.fork} ${pTree(t.left, syn)} ${pTree(t.right, syn)})`
    throw new Error("lift: unforced tree")
  }
  const pFnHead = (f: Fn, args: string[], mode: Mode): string => {
    if (f.local && mode.globalLocals) {
      if (f.local.varying) return par([f.local.global, ...args, f.local.sub])
      return par([f.local.global, ...f.local.prefix, f.local.sub, ...args])
    }
    return par([f.name, ...args])
  }
  const par = (xs: string[]) => (xs.length === 1 ? xs[0] : `(${xs.join(" ")})`)
  const pArg = (a: Arg, syn: Syn, mode: Mode): string => {
    if (a.k === "mfun") {
      const args = a.args.flatMap(x => pArgList(x, syn, mode))
      return a.fn ? pFnHead(a.fn, args, mode) : par([a.name, ...args])
    }
    if (a.k === "hfun") throw new Error("lift: unexpected bare hfun in pArg")
    return pSV(a, syn, mode)
  }
  const pArgList = (a: Arg, syn: Syn, mode: Mode): string[] => {
    if (a.k === "hfun") {
      const args = a.args.flatMap(x => pArgList(x, syn, mode))
      const c1 = a.c1Fn ? pFnHead(a.c1Fn, args, mode) : par([a.c1Name, ...args])
      const m = a.mFn ? pFnHead(a.mFn, args, mode) : par([a.mName, ...args])
      return [c1, m]
    }
    return [pArg(a, syn, mode)]
  }
  const numOfSV = (v: SV): number | null => {
    let n = 0
    let c = view(v)
    while (c && c.k === "fork" && isLeaf(c.l)) { n++; c = view(c.r) }
    return c && c.k === "leaf" ? n : null
  }
  const pSV = (v: SV, syn: Syn, mode: Mode): string => {
    if (v.closed && v.k !== "lit") {
      const n = numOfSV(v)
      if (n !== null && n > 8) return `(natToTree ${n})`
      if (n !== null) return n === 0 ? syn.leaf : `(${syn.fork} ${syn.leaf} ${pSV(numeralSV(n - 1), syn, mode)})`
    }
    switch (v.k) {
      case "lit": return pTree(v.t, syn)
      case "var": return v.name
      case "leaf": return syn.leaf
      case "stem": return (v.closed && named(v.key, v.c.key)) || `(${syn.stem} ${pSV(v.c, syn, mode)})`
      case "fork": return (v.closed && named(v.key, null)) || `(${syn.fork} ${pSV(v.l, syn, mode)} ${pSV(v.r, syn, mode)})`
      case "fn": return pFnHead(v.f, v.args.flatMap(a => pArgList(a, syn, mode)), mode)
      case "sel": return `(selT ${pSV(v.c, syn, mode)} ${pSV(v.a, syn, mode)} ${pSV(v.b, syn, mode)})`
      case "tri":
        return `(triT ${pSV(v.l, syn, mode)} (fun ${v.cv} => ${pSV(v.s, syn, mode)}) (fun ${v.uv[0]} ${v.uv[1]} => ${pSV(v.b, syn, mode)}) ${pSV(v.x, syn, mode)})`
    }
  }
  const HYP: Mode = { globalLocals: false }
  const GLB: Mode = { globalLocals: true }
  const pProof = (p: Proof | Arg | string, syn: Syn): string => {
    if (typeof p === "string") return p
    if ("lam" in p) return `(fun ${p.lam.join(" ")} => ${pProof(p.body, syn)})`
    if ("k" in p) return pArg(p, syn, HYP)
    if (p.r === "@app") return par(p.a.map(x => pProof(x, syn)))
    return par([p.r, ...p.a.map(x => pProof(x, syn))])
  }

  // ---------- emission
  const lean: string[] = []
  const rocq: string[] = []
  const binders = (names: string[], ty: string, syn: Syn) => (names.length ? `(${names.join(" ")} : ${ty})` : "")
  const arrowTy = (n: number, syn: Syn) => (syn.lean ? Array(n + 1).fill("Tree").join(" → ") : Array(n + 1).fill("Tree").join(" -> "))
  const evalsTo = (f: string, x: string, r: string) => `EvalsTo ${f} ${x} ${r}`
  const stats: string[] = []

  const resetEval = () => { memo = new Map(); evidence = new Map(); hEvidence = new Map(); ihRoot = new Map(); self = null; steps = 0 }

  /// Names of a def's closure after `i` arguments (the last one is the model).
  const stageName = (d: DefInfo, i: number) => (i === d.params.length ? `${d.name}_m` : `${d.name}_c${i}`)
  const buildStages = (d: DefInfo): Fn[] => {
    const fns: Fn[] = []
    for (let i = d.params.length; i >= 0; i--) {
      const f: Fn = {
        name: i === 0 ? `t_${d.name}` : stageName(d, i),
        lemma: `${d.name}_l${i + 1}`,
        next: fns[0],
        go: d.callbacks.has(i),
        ho: d.ho && i === 0,
      }
      fns.unshift(f)
    }
    return fns
  }
  const hC1Ty = (syn: Syn) => (syn.lean ? "Tree → (Tree → Tree) → Tree" : "Tree -> (Tree -> Tree) -> Tree")
  const hMTy = (syn: Syn) => (syn.lean ? "Tree → (Tree → Tree) → Tree → Tree" : "Tree -> (Tree -> Tree) -> Tree -> Tree")
  const hh1Ty = (syn: Syn) =>
    syn.lean
      ? "∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM)"
      : "forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM)"
  const hh2Ty = (syn: Syn) =>
    syn.lean
      ? "∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr)"
      : "forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr)"
  /// Formal parameters of stage `i` of `d` as printed binders: carries `hC1`/`hM` and/or `goM`.
  const defBinders = (d: DefInfo, i: number, syn: Syn): string => {
    const parts: string[] = []
    for (let k = 0; k < i; k++) {
      const p = d.params[k]
      if (d.ho && k === 0) parts.push(`(h : Tree) (hC1 : ${hC1Ty(syn)}) (hM : ${hMTy(syn)})`)
      else if (d.callbacks.has(k)) parts.push(`(${p} : Tree) (${p}M : ${arrowTy(1, syn)})`)
      else parts.push(`(${p} : Tree)`)
    }
    return parts.join(" ")
  }
  const defArgs = (d: DefInfo, i: number): string[] => {
    const out: string[] = []
    for (let k = 0; k < i; k++) {
      if (d.ho && k === 0) out.push("h", "hC1", "hM")
      else if (d.callbacks.has(k)) out.push(d.params[k], d.params[k] + "M")
      else out.push(d.params[k])
    }
    return out
  }
  const lemArgs = (d: DefInfo, i: number): string[] => {
    const out: string[] = []
    for (let k = 0; k < i; k++) {
      if (d.ho && k === 0) out.push("h", "hC1", "hM", "hh1", "hh2")
      else if (d.callbacks.has(k)) out.push(d.params[k], d.params[k] + "M", "h" + d.params[k])
      else out.push(d.params[k])
    }
    return out
  }
  const lemBinders = (d: DefInfo, i: number, syn: Syn): string => {
    const parts: string[] = []
    for (let k = 0; k < i; k++) {
      const p = d.params[k]
      if (d.ho && k === 0) {
        parts.push(`(h : Tree) (hC1 : ${hC1Ty(syn)}) (hM : ${hMTy(syn)}) (hh1 : ${hh1Ty(syn)}) (hh2 : ${hh2Ty(syn)})`)
      } else if (d.callbacks.has(k)) {
        const all = `${syn.lean ? "∀" : "forall"} r, EvalsTo ${p} r (${p}M r)`
        parts.push(`(${p} : Tree) (${p}M : ${arrowTy(1, syn)}) (h${p} : ${all})`)
      } else parts.push(`(${p} : Tree)`)
    }
    return parts.join(" ")
  }
  const setGo = (d: DefInfo) => {
    for (const k of d.callbacks) {
      const p = d.params[k]
      evidence.set("v:" + p, { k: "mfun", fn: null, name: p + "M", args: [], proof: ("h" + p) as unknown as Proof, key: "M:" + p + "M" })
    }
    if (d.ho) {
      hEvidence.set("v:h", {
        k: "hfun",
        c1Name: "hC1", c1Fn: null,
        mName: "hM", mFn: null,
        args: [],
        proof1: "hh1" as unknown as Proof,
        proof2: "hh2" as unknown as Proof,
        key: "H:hM",
      })
    }
  }
  const argSVs = (d: DefInfo, i: number): Arg[] => {
    const out: Arg[] = []
    for (let k = 0; k < i; k++) {
      const v = mkVar(d.params[k])
      if (d.ho && k === 0) out.push(v, hEvidence.get("v:h")!)
      else if (d.callbacks.has(k)) out.push(v, evidence.get(v.key)!)
      else out.push(v)
    }
    return out
  }

  const liftPlain = (d: DefInfo) => {
    resetEval()
    setGo(d)
    const fns = buildStages(d)
    let cur: SV = mkLit(d.tree)
    for (let i = 0; i < d.params.length; i++) {
      memo = new Map()
      const x = mkVar(d.params[i])
      const res = applyRaw(cur, x, true)
      const nm = stageName(d, i + 1)
      for (const syn of [LEAN, ROCQ]) {
        const out = syn.lean ? lean : rocq
        const prev = i === 0 ? `t_${d.name}` : par([stageName(d, i), ...defArgs(d, i)])
        const stmt = evalsTo(prev, d.params[i], par([nm, ...defArgs(d, i + 1)]))
        const db = defBinders(d, i + 1, syn), lb = lemBinders(d, i + 1, syn)
        if (syn.lean) {
          out.push(`def ${nm} ${db} : Tree :=\n  ${pSV(res.v, syn, HYP)}`)
          out.push(`theorem ${d.name}_l${i + 1} ${lb} : ${stmt} :=\n  ${pProof(res.p, syn)}`)
        } else {
          out.push(`Definition ${nm} ${db} : Tree :=\n  ${pSV(res.v, syn, HYP)}.`)
          out.push(`Lemma ${d.name}_l${i + 1} ${lb} : ${stmt}.\nProof. exact ${pProof(res.p, syn)}. Qed.`)
        }
        out.push("")
      }
      cur = res.v
    }
    d.stages = fns
    stats.push(`${d.name}: ${steps} steps`)
  }

  /// `rec` def: recursion on argument `r`, three constructor cases, hypotheses for each sub-tree.
  const liftRec = (d: DefInfo) => {
    const r = d.rec!
    const n = d.params.length
    const fns = buildStages(d)
    // A binary fold can vary its state on descent. Generalize the first
    // argument in both induction proofs, keeping the second strictly smaller.
    const varying = r === 1 && n === 2 && !d.ho && d.callbacks.size === 0
    const P = d.params.slice(0, r)
    const Q = d.params.slice(r + 1)
    // prefix stages 1..r: plain closure building, no recursion allowed
    resetEval()
    setGo(d)
    self = { hash: hash(d.tree), prefix: null, prefixArgs: P }
    let cur: SV = mkLit(d.tree)
    for (let i = 0; i < r; i++) {
      memo = new Map()
      const res = applyRaw(cur, mkVar(d.params[i]), true)
      const nm = stageName(d, i + 1)
      for (const syn of [LEAN, ROCQ]) {
        const out = syn.lean ? lean : rocq
        const prev = i === 0 ? `t_${d.name}` : par([stageName(d, i), ...defArgs(d, i)])
        const stmt = evalsTo(prev, d.params[i], par([nm, ...defArgs(d, i + 1)]))
        if (syn.lean) {
          out.push(`def ${nm} ${defBinders(d, i + 1, syn)} : Tree :=\n  ${pSV(res.v, syn, HYP)}`)
          out.push(`theorem ${d.name}_l${i + 1} ${lemBinders(d, i + 1, syn)} : ${stmt} :=\n  ${pProof(res.p, syn)}`)
        } else {
          out.push(`Definition ${nm} ${defBinders(d, i + 1, syn)} : Tree :=\n  ${pSV(res.v, syn, HYP)}.`)
          out.push(`Lemma ${d.name}_l${i + 1} ${lemBinders(d, i + 1, syn)} : ${stmt}.\nProof. exact ${pProof(res.p, syn)}. Qed.`)
        }
        out.push("")
      }
      cur = res.v
    }
    const base = cur
    const PDef = defArgs(d, r)
    const PLem = lemArgs(d, r)
    const baseHyp: SV = r === 0 ? mkLit(d.tree) : mkFn(fns[r], argSVs(d, r))
    const basePrint = (syn: Syn) => (r === 0 ? `t_${d.name}` : par([stageName(d, r), ...PDef]))

    type Case = { pat: (syn: Syn) => string; subs: string[]; patSV: SV; stages: Res[]; tag: string }
    const cases: Case[] = [
      { tag: "leaf", pat: syn => syn.leaf, subs: [], patSV: mkLeaf(), stages: [] },
      { tag: "stem", pat: syn => `(${syn.stem} xs)`, subs: ["xs"], patSV: mkStem(mkVar("xs")), stages: [] },
      { tag: "fork", pat: syn => `(${syn.fork} xl xr)`, subs: ["xl", "xr"], patSV: mkFork(mkVar("xl"), mkVar("xr")), stages: [] },
    ]
    const localFns = (sub: string): Fn[] => {
      // stages r+1..n of the hypothesis for `sub`
      const out: Fn[] = []
      for (let j = n; j >= r + 1; j--) {
        const f: Fn = {
          name: `${j === n ? "m" : "c" + j}_${sub}`, lemma: `h${j + 1}_${sub}`, next: out[0],
          local: { global: stageName(d, j), prefix: PDef, sub, varying },
        }
        out.unshift(f)
      }
      return out
    }
    for (const c of cases) {
      resetEval()
      setGo(d)
      self = { hash: hash(d.tree), prefix: r > 0 ? fns[0] : null, prefixArgs: P, varying: varying ? new Map() : undefined }
      for (const sub of c.subs) {
        const lf = localFns(sub)
        if (self.varying) self.varying.set(mkVar(sub).key, lf[0])
        else ihRoot.set(baseHyp.key + "@" + mkVar(sub).key, { v: mkFn(lf[0], []), p: { r: `h${r + 1}_${sub}`, a: [] } })
      }
      let cv: SV = base
      for (let j = r; j < n; j++) {
        memo = new Map()
        const x = j === r ? c.patSV : mkVar(d.params[j])
        const res = applyRaw(cv, x, true)
        c.stages.push(res)
        cv = res.v
      }
      stats.push(`${d.name}/${c.tag}: ${steps} steps`)
    }
    // dependency check: stage j may mention the hypotheses of stages <= j only (keeps the defs sequential)
    for (const syn of [LEAN, ROCQ]) {
      const out = syn.lean ? lean : rocq
      const fa = syn.lean ? "∀" : "forall"
      // per-case lemmas
      for (const c of cases) {
        const hyps: string[] = []
        for (const sub of c.subs) {
          for (let j = r + 1; j <= n; j++) {
            const nm = `${j === n ? "m" : "c" + j}_${sub}`
            hyps.push(`(${nm} : ${arrowTy(varying ? 1 : j - r - 1, syn)})`)
          }
          for (let j = r + 1; j <= n; j++) {
            const qs = varying ? P : Q.slice(0, j - r - 1)
            const prevNm = j === r + 1 ? basePrint(syn) : par([`c${j - 1}_${sub}`, ...qs.slice(0, -1)])
            const arg = j === r + 1 ? sub : qs[qs.length - 1]
            const cur = par([`${j === n ? "m" : "c" + j}_${sub}`, ...qs])
            hyps.push(`(h${j}_${sub} : ${qs.length ? `${fa} (${qs.join(" ")} : Tree), ` : ""}${evalsTo(prevNm, arg, cur)})`)
          }
        }
        const concl: string[] = []
        const proofs: string[] = []
        for (let j = r + 1; j <= n; j++) {
          const qs = Q.slice(0, j - r - 1)
          const prevE = j === r + 1 ? basePrint(syn) : pSV(c.stages[j - r - 2].v, syn, HYP)
          const arg = j === r + 1 ? c.pat(syn) : qs[qs.length - 1]
          const curE = pSV(c.stages[j - r - 1].v, syn, HYP)
          concl.push(`(${qs.length ? `${fa} (${qs.join(" ")} : Tree), ` : ""}${evalsTo(prevE, arg, curE)})`)
          const pr = pProof(c.stages[j - r - 1].p, syn)
          proofs.push(qs.length ? `(fun ${qs.join(" ")} => ${pr})` : pr)
        }
        const bind = [lemBinders(d, r, syn), binders(c.subs, "Tree", syn), ...hyps].filter(Boolean).join(" ")
        const and = syn.lean ? " ∧ " : " /\\ "
        if (syn.lean) {
          out.push(`theorem ${d.name}_case_${c.tag} ${bind} :\n    ${concl.join(and)} :=\n  ${proofs.length === 1 ? proofs[0] : `⟨${proofs.join(", ")}⟩`}`)
        } else {
          // each conjunct is checked against its own stated goal: `conj` would infer the big types bottom-up
          const holes = (m: number): string => (m === 1 ? "_" : `(conj _ ${holes(m - 1)})`)
          const split = proofs.length === 1 ? "" : `\n  refine ${holes(proofs.length)}.`
          out.push(`Lemma ${d.name}_case_${c.tag} ${bind} :\n    ${concl.join(and)}.\nProof.${split}\n${proofs.map(pr => `  - exact ${pr}.`).join("\n")}\nQed.`)
        }
        out.push("")
      }
      // recursive models; mutual when a closure stage carries a later stage's model, as `seed_engine` does
      const rv0 = d.params[r]
      const bodies: string[][] = []
      for (let j = r + 1; j <= n; j++) bodies.push(cases.map(c => pSV(c.stages[j - r - 1].v, syn, GLB)))
      const mutual = bodies.some((bs, i) => bs.some(b => bodies.some((_, i2) => i2 > i && b.includes(`(${stageName(d, r + 1 + i2)} `))))
      if (syn.lean && mutual) out.push("mutual")
      for (let j = r + 1; j <= n; j++) {
        const nm = stageName(d, j)
        const qs = Q.slice(0, j - r - 1)
        const bs = bodies[j - r - 1]
        const db = [defBinders(d, r, syn), binders([rv0, ...qs], "Tree", syn)].filter(Boolean).join(" ")
        if (syn.lean) {
          out.push(`def ${nm} ${db} : Tree :=\n  match ${rv0} with`)
          cases.forEach((c, ci) => out.push(`  | ${c.tag === "leaf" ? ".leaf" : c.tag === "stem" ? ".stem xs" : ".fork xl xr"} => ${bs[ci]}`))
          if (!mutual) out.push("")
        } else {
          out.push(`${mutual && j > r + 1 ? "with" : "Fixpoint"} ${nm} ${db} {struct ${rv0}} : Tree :=\n  match ${rv0} with`)
          cases.forEach((c, ci) => out.push(`  | ${c.tag === "leaf" ? "TLeaf" : c.tag === "stem" ? "TStem xs" : "TFork xl xr"} => ${bs[ci]}`))
          out.push(mutual && j < n ? "  end" : "  end.")
          if (!mutual) out.push("")
        }
      }
      if (syn.lean && mutual) out.push("end")
      if (mutual) out.push("")
      // induction
      const rv = d.params[r]
      const full: string[] = []
      for (let j = r + 1; j <= n; j++) {
        const qs = Q.slice(0, j - r - 1)
        const prevE = j === r + 1 ? basePrint(syn) : par([stageName(d, j - 1), ...PDef, rv, ...qs.slice(0, -1)])
        const arg = j === r + 1 ? rv : qs[qs.length - 1]
        full.push(`(${qs.length ? `${fa} (${qs.join(" ")} : Tree), ` : ""}${evalsTo(prevE, arg, par([stageName(d, j), ...PDef, rv, ...qs]))})`)
      }
      const k = n - r
      const ihParts = (h: string): string[] => {
        // projections of a right-nested conjunction with k components
        const out: string[] = []
        for (let i = 0; i < k; i++) {
          if (syn.lean) out.push(k === 1 ? h : i === k - 1 ? `${h}${".2".repeat(i)}` : `${h}${".2".repeat(i)}.1`)
          else out.push(k === 1 ? h : i === k - 1 ? `${"(proj2 ".repeat(i)}${h}${")".repeat(i)}` : `(proj1 ${"(proj2 ".repeat(i)}${h}${")".repeat(i)})`)
        }
        return out
      }
      const callCase = (c: Case, ihs: string[]): string => {
        const args: string[] = [...PLem, ...c.subs]
        c.subs.forEach((sub, si) => {
          for (let j = r + 1; j <= n; j++) args.push(varying ? `(fun s => ${stageName(d, j)} s ${sub})` : par([stageName(d, j), ...PDef, sub]))
          args.push(...ihParts(ihs[si]))
        })
        return par([`${d.name}_case_${c.tag}`, ...args])
      }
      const and = syn.lean ? " ∧ " : " /\\ "
      const lbP = lemBinders(d, r, syn)
      if (syn.lean) {
        out.push(`theorem ${d.name}_lift ${lbP} : ∀ ${rv} : Tree,\n    ${full.join(and)} := by`)
        out.push(`  intro ${rv}`)
        out.push(`  induction ${rv}${varying ? " generalizing " + P[0] : ""} with`)
        out.push(`  | leaf => exact ${callCase(cases[0], [])}`)
        out.push(`  | stem xs ih => exact ${callCase(cases[1], ["ih"])}`)
        out.push(`  | fork xl xr ihl ihr => exact ${callCase(cases[2], ["ihl", "ihr"])}`)
      } else {
        out.push(`Lemma ${d.name}_lift ${lbP} : forall ${rv} : Tree,\n    ${full.join(and)}.`)
        out.push(`Proof.`)
        out.push(varying ? `  intro ${rv}. revert ${P[0]}. induction ${rv} as [| xs ih | xl ihl xr ihr]; intro ${P[0]}.` : `  induction ${rv} as [| xs ih | xl ihl xr ihr].`)
        out.push(`  - exact ${callCase(cases[0], [])}.`)
        out.push(`  - exact ${callCase(cases[1], ["ih"])}.`)
        out.push(`  - exact ${callCase(cases[2], ["ihl", "ihr"])}.`)
        out.push(`Qed.`)
      }
      out.push("")
      // stage lemmas
      for (let j = r + 1; j <= n; j++) {
        const qs = Q.slice(0, j - r - 1)
        const prevE = j === r + 1 ? basePrint(syn) : par([stageName(d, j - 1), ...PDef, rv, ...qs.slice(0, -1)])
        const arg = j === r + 1 ? rv : qs[qs.length - 1]
        const stmt = evalsTo(prevE, arg, par([stageName(d, j), ...PDef, rv, ...qs]))
        const proj = ihParts(par([`${d.name}_lift`, ...PLem, rv]))[j - r - 1]
        const pr = par([proj, ...qs])
        const lbJ = [lbP, binders([rv, ...qs], "Tree", syn)].filter(Boolean).join(" ")
        if (syn.lean) out.push(`theorem ${d.name}_l${j} ${lbJ} : ${stmt} :=\n  ${pr}`)
        else out.push(`Lemma ${d.name}_l${j} ${lbJ} : ${stmt}.\nProof. exact ${pr}. Qed.`)
        out.push("")
      }
    }
    d.stages = fns
  }

  // ---------- driver
  lean.push(
    "/-",
    `  AUTO-GENERATED BY \`seed/export.ts\` (\`seed/lift.ts\`) — DO NOT EDIT BY HAND.`,
    `  One host function ("model") per compiled \`${srcLabel}\` definition, with a checked`,
    "  derivation that the exported tree computes it.",
    "-/",
    "import Tree",
    ...extraLeanImports.map(m => `import ${m}`),
    `import ${treeMod}`,
    "import Lift",
    "",
    "set_option maxRecDepth 100000",
    "set_option linter.unusedVariables false",
    "set_option maxHeartbeats 0",
    "",
    `namespace ${ns}`,
    `namespace ${liftMod}`,
    `open ${[...extraLeanImports, treeMod].join(" ")}`,
    "",
  )
  rocq.push(
    "(*",
    `  AUTO-GENERATED BY \`seed/export.ts\` (\`seed/lift.ts\`) — DO NOT EDIT BY HAND.`,
    `  One host function ("model") per compiled \`${srcLabel}\` definition, with a checked`,
    "  derivation that the exported tree computes it.",
    "*)",
    ...(rocqTreePkg === rocqLibPkg
      ? [`From ${rocqLibPkg} Require Import ${["Tree", ...extraRocqImports, treeMod, "Lift"].join(" ")}.`]
      : [`From ${rocqLibPkg} Require Import ${["Tree", ...extraRocqImports, "Lift"].join(" ")}.`, `From ${rocqTreePkg} Require Import ${treeMod}.`]),
    `Import ${[...extraRocqImports, treeMod].join(" ")}.`,
    "Set Warnings \"-non-recursive\".",
    "",
    `Module ${liftMod}.`,
    "",
  )
  // Recognise named numeral constants (`FOO := 16`) when scanning partial applications like `foo(FOO, ...)`
  const numeralConsts = new Map<string, number>()
  for (const m of ctx.source.matchAll(/^[ \t]*(?:raw\s+)?(?:let\s+)?([A-Z][A-Z0-9_]*)(?:\s*:[^:=\n]+)?\s*:=\s*(\d+)\b/gm)) {
    numeralConsts.set(m[1]!, Number(m[2]!))
  }
  for (const d of infos) {
    if (d.policy === "always" || d.policy === "skip") continue
    const h = hash(d.tree)
    if (registry.has(h)) continue
    if (preliftedSet.has(d.name)) {
      d.stages = buildStages(d)
      registry.set(h, { d, pre: [] })
      if (d.rec === 0 && d.params.length >= 2 && d.callbacks.size === 0 && !d.ho)
        for (const m of ctx.source.matchAll(new RegExp(`\\b${d.name}\\((\\d+|[A-Z][A-Z0-9_]*),`, "g"))) {
          const n = /^\d+$/.test(m[1]!) ? Number(m[1]!) : numeralConsts.get(m[1]!)
          if (n === undefined) continue
          const t = force(ctx.applyNumeral(d.tree, n))
          if (!registry.has(hash(t))) registry.set(hash(t), { d, pre: [numeralSV(n)] })
        }
      continue
    }
    if (d.rec !== null) liftRec(d)
    else liftPlain(d)
    registry.set(h, { d, pre: [] })
    // `foo(16)` is evaluated at compile time wherever the source writes it: recognise that closure
    if (d.rec === 0 && d.params.length >= 2 && d.callbacks.size === 0 && !d.ho)
      for (const m of ctx.source.matchAll(new RegExp(`\\b${d.name}\\((\\d+|[A-Z][A-Z0-9_]*),`, "g"))) {
        const n = /^\d+$/.test(m[1]!) ? Number(m[1]!) : numeralConsts.get(m[1]!)
        if (n === undefined) continue
        const t = force(ctx.applyNumeral(d.tree, n))
        if (!registry.has(hash(t))) registry.set(hash(t), { d, pre: [numeralSV(n)] })
      }
  }
  lean.push(`end ${liftMod}`, `end ${ns}`, "")
  rocq.push(`End ${liftMod}.`, "")
  if (process.env.SEED_LIFT_STATS) console.error(stats.join("\n"))
  return { lean: lean.join("\n"), rocq: rocq.join("\n") }
}
