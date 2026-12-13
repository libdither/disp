// The syntax-agnostic module driver: parseProgram — scope stack, `use`/`use raw`
// resolution with the per-session module cache, declaration/guard protocol,
// deferred end-of-parse auto-verification of typed exports through the kernel,
// and per-item stats reporting.
//
// Surface syntax (lexing, parsing, desugaring) lives behind `Frontend`
// (`src/core/frontend.ts`), defaulting to `dispFrontend` (`src/frontend/disp.ts`).

import { existsSync, readFileSync } from "node:fs"
import { dirname, resolve as pathResolve } from "node:path"
import { fileURLToPath } from "node:url"
import { type Tree, defaultSession } from "../eval/eager.js"
import type { Session, EvalStats } from "../eval/types.js"
import type { Frontend, FrontendModule, FrontendEnv, FrontendResolver, CoreItem, CoreGiven, BundleVariantMeta } from "../core/frontend.js"
import type { CoreExpr } from "../core/ir.js"
import { dispFrontend } from "../frontend/disp.js"
import { sexpFrontend } from "../frontend/sexp.js"
import { extractSyntaxHeader, makeDispHostedFrontend } from "../frontend/disp_hosted.js"
import { elab, B, verifiedModules, moduleCacheBySession, registerVocab, isPristineVocab, VOCAB_NAMES, internTreeId, verifiedFilledBySession, registerVerifiedRoots, type ScopeEntry, type CheckedExport, type CompileSinks, type LicenseCert, type SigParam } from "./state.js"
import { type Cir, cap, cirToTree, eliminateLams, coreToTree } from "./cir.js"
import { stringToTree, accTree, recordFieldsFromTree } from "./literals.js"
import { registerField, registerVariant, lookupRegisteredFieldType, hasRegisteredField, attachAnnParamTypes } from "./fields.js"
import { sugarTree } from "./vocab.js"
import { hashTreeHandle, sha256, type GraphStore } from "../graph/store.js"
import { computeTransitiveImportHashes, loadModuleSnapshot, saveModuleSnapshot } from "../graph/unison.js"
import {
  allowUnverifiedEnabled,
  buildVerificationReceipt,
  classifyProvenance,
  clearSessionHashMemo,
  computeVerifyKey,
  decodeSmallNat,
  encodeSmallNat,
  lookupVerifyCache,
  recordSessionProvenance,
  recordVerifyCache,
  resolveCustomRowHandlerStack,
  resolvePinnedHandlerStack,
  sessionHashTree,
  trustedEffRootHash,
  trustedKernelLocks,
  trustedSeedRootHash,
  trustedSeedRowRootHash,
  verifyCacheEnabled,
  verifyReplayEnabled,
  type ComputedVerifyKey,
  type HandlerStackProvenance,
  type ProvenanceTier,
  type ReceiptReplayMeta,
} from "./verify-cache.js"
import { isKernelTrusted, type ProvenanceRecord } from "../core/provenance.js"
import { printValue, formatWhy } from "../format/print.js"
import { explainCoreFailure, extractWaitHandler } from "./diag.js"
import type { Expr } from "../parse.js"

const DISP_REPO_ROOT = pathResolve(dirname(fileURLToPath(import.meta.url)), "../..")

function resolveModulePath(baseDir: string, reqPath: string): string {
  const local = pathResolve(baseDir, reqPath)
  if (existsSync(local)) return local
  if (/^(lib|core|std)\//.test(reqPath)) {
    const stdlib = pathResolve(DISP_REPO_ROOT, reqPath)
    if (existsSync(stdlib)) return stdlib
  }
  return local
}

// Parsed-module cache keyed by (frontend name, absolute path) for pure-JS frontends.
// Session-scoped frontends (Disp-hosted parsers whose CoreTreeExpr holds arena handles)
// bypass this cross-session cache.
const parsedModuleCache = new Map<string, { src: string; mod: FrontendModule<any> }>()
// Remember the session's `as_apply` combinator once seen, so raw <-> checked
// reconciliation in pure barrel modules (which don't open `surface.disp`) can
// still strip inline `as(T, e)` cuts.
const sessionAsApply = new WeakMap<Session<Tree>, Tree>()
function parseModuleSource(src: string, abs: string, fe: Frontend<any>): FrontendModule<any> {
  if (fe.sessionScoped) return fe.parse(src, abs)
  const key = `${fe.name}\0${abs}`
  const cached = parsedModuleCache.get(key)
  if (cached?.src === src) return cached.mod
  const mod = fe.parse(src, abs)
  parsedModuleCache.set(key, { src, mod })
  return mod
}

const defaultResolveFrontend: FrontendResolver = (absPath, current) =>
  absPath.endsWith(".disp") ? dispFrontend : current

export type Decl =
  | { kind: "Def"; name: string; tree: Tree; checkedExport?: CheckedExport; proofTree?: Tree; type?: Tree | null; typeExpr?: Expr | null; aliasExpr?: Expr | null; guard?: Tree | null; cert?: LicenseCert | null; params?: SigParam[]; variant?: BundleVariantMeta | null; verifiedBy?: string | null }
  // `line`/`endLine` are the equation's 1-based source extent (absent for tests
  // emitted by inline recValue blocks, which have no surface line of their own).
  | { kind: "Test"; lhs: Tree; rhs: Tree; line?: number; endLine?: number }

// The declaration protocol's vocabulary (`default_guard`, `let`, `test`, `given`) is
// registered and tested through state.ts's per-session vocabulary sets. Each name is
// an ordinary library value a kernel defines, and each check below fast-paths only
// while the name still means a kernel's own value:
//   default_guard — the fast path applies while the ambient default is pristine; a
//     scope that shadows it opts its unguarded names into the consulting path. (The
//     fast path mirrors the disp definition exactly, the tree_eq native-fast-path
//     discipline: the in-language definition is normative.)
//   let — a `let`-headed declaration takes the fast private path while `let` is
//     unbound (bootstrap: files before/without a kernel, the host fallback of
//     identical semantics) or pristine.
//   given — a `given`-headed declaration is a MODULE DEPENDENCY (MODULES.md) handled
//     by the driver directly while `given` is unbound or pristine; a shadowed one
//     routes the slow path, where a request arriving with `param := true` is rejected
//     (dynamic givens are unsupported — fills resolve against the syntactic pre-scan).

// Per-file elaboration context: the module dependencies (givens) declared by the
// file's pre-scan, the fills supplied at the use site, and bookkeeping.
// `abstract` is the FUNCTOR FACE mode (MODULES.md slice 2): a bare `use "f"` on a
// given-bearing module elaborates the file ONCE with each given bound to a fresh
// minted hyp; `givenHyps` collects them in binder order for the readback.
type FileCtx = {
  isRoot: boolean
  raw: boolean
  abs?: string
  fills: Map<string, Tree>
  fillEntries?: Map<string, ScopeEntry>
  givens: CoreGiven<any>[]
  givenSeen: Set<string>
  abstract?: boolean
  givenHyps?: { name: string; type: Tree; hyp: Tree }[]
  givenChecks?: { name: string; ty: Tree; val: Tree }[]
  localRefs?: Map<string, Map<string, Tree>>
}
const rootCtx = (): FileCtx =>
  ({ isRoot: true, raw: false, fills: new Map(), givens: [], givenSeen: new Set() })

// ── Functor-face readback (MODULES.md slice 2) ──
// Rebuild a tree as CIR with each given's minted hyp (matched by handle identity —
// hash-consing makes that tree identity) replaced by a variable. Subtrees free of
// every hyp stay shared `lit` nodes; a hyp-bearing spine is rebuilt as constructive
// leaf applications (`t a` = stem a, `t a b` = fork a b), so bracket-abstracting the
// result and applying it to fills reconstructs the substituted tree EXACTLY — replay
// equals template instantiation for exports that keep their dependencies under
// binders or in argument position (the parametric-module shape). A dependency
// applied to saturation at a value's top level reduces DURING the abstract pass (raw
// hyp application runs hyp_reduce, leaving an extension neutral), and replay keeps
// that structure rather than re-reducing — such modules should be used with fills.
// (`verify` is unaffected either way: it walks the lambda under param_apply, which
// interprets hyps properly.)
function hypContains(root: Tree, subst: Map<Tree, string>, memo: Map<Tree, boolean>): boolean {
  // Iterative post-order over the hash-consed DAG (host recursion would overflow on
  // deep kernel-value trees); memo shared across one face build.
  type F = { t: Tree; kids?: Tree[]; i: number }
  const stack: F[] = [{ t: root, i: 0 }]
  while (stack.length > 0) {
    const f = stack[stack.length - 1]
    if (memo.get(f.t) !== undefined) { stack.pop(); continue }
    if (subst.has(f.t)) { memo.set(f.t, true); stack.pop(); continue }
    if (f.kids === undefined) {
      const c = elab.cs.classify!(f.t, B())
      f.kids = c.tag === "leaf" ? [] : c.tag === "stem" ? [c.child] : [c.left, c.right]
    }
    let descended = false
    while (f.i < f.kids.length) {
      const k = f.kids[f.i]
      if (memo.get(k) === undefined && !subst.has(k)) { stack.push({ t: k, i: 0 }); f.i++; descended = true; break }
      f.i++
    }
    if (descended) continue
    memo.set(f.t, f.kids.some(k => subst.has(k) || memo.get(k) === true))
    stack.pop()
  }
  return subst.has(root) || memo.get(root) === true
}

// decodeExt: is `t` a hyp_reduce EXTENSION neutral (payload `Ext parent frame`)?
// A neutral is `fork(hyp_sig, fork(_, meta))` with `meta.payload = inj "Ext" (pair
// parent frame)`; the payload is read through the runtime cut (layout-agnostic).
// Used by substToCir to rebuild a hyp-bearing extension as the APPLICATION that
// created it — see the comment there.
function decodeExt(t: Tree, hypSig: Tree): { parent: Tree; frame: Tree } | null {
  const c = elab.cs.classify!(t, B())
  if (c.tag !== "fork" || !elab.cs.equal!(c.left, hypSig)) return null
  const r1 = elab.cs.classify!(c.right, B())
  if (r1.tag !== "fork") return null
  const payload = elab.cs.apply(r1.right, accTree("payload"), B())
  const p = elab.cs.classify!(payload, B())
  if (p.tag !== "fork" || !elab.cs.equal!(p.left, stringToTree("Ext"))) return null
  const pr = elab.cs.classify!(p.right, B())
  if (pr.tag !== "fork") return null
  return { parent: pr.left, frame: pr.right }
}

function substToCir(t: Tree, subst: Map<Tree, string>, containsMemo: Map<Tree, boolean>, cirMemo: Map<Tree, Cir>, hypSig: Tree | null): Cir {
  const hit = cirMemo.get(t)
  if (hit) return hit
  let r: Cir
  const v = subst.get(t)
  if (v != null) r = { tag: "var", name: v }
  else if (!hypContains(t, subst, containsMemo)) r = { tag: "lit", t }
  else {
    // A hyp-bearing EXTENSION neutral is rebuilt as the application that created
    // it (`parent frame`), not structurally: a dependency partially applied during
    // the abstract pass (`add start` under an η-exposed binder, a record-given
    // projection `ctx (acc name)`) raw-reduces to an extension of OUR hyp, and a
    // structural rebuild would freeze that stuck shape into the lambda — replay
    // with a real fill would keep a fake neutral where instantiation computes.
    // Rebuilt as an application, replay re-reduces against the fill and the
    // abstract check re-extends against the walker's own mints. Hyp-FREE neutrals
    // (user-built) are untouched (`lit`, via the containment guard above).
    const ext = hypSig != null ? decodeExt(t, hypSig) : null
    if (ext != null) {
      r = cap(substToCir(ext.parent, subst, containsMemo, cirMemo, hypSig), substToCir(ext.frame, subst, containsMemo, cirMemo, hypSig))
    } else {
      // Recursion depth is bounded by the hyp-bearing spine, which pruning keeps shallow.
      const c = elab.cs.classify!(t, B())
      if (c.tag === "stem") r = cap({ tag: "lit", t: elab.cs.leaf() }, substToCir(c.child, subst, containsMemo, cirMemo, hypSig))
      else if (c.tag === "fork") r = cap(cap({ tag: "lit", t: elab.cs.leaf() }, substToCir(c.left, subst, containsMemo, cirMemo, hypSig)), substToCir(c.right, subst, containsMemo, cirMemo, hypSig))
      else r = { tag: "lit", t } // leaf: cannot contain a hyp (unreachable via the guard above)
    }
  }
  cirMemo.set(t, r)
  return r
}

// buildFunctorFace: the module tuple { record, typ } of an ABSTRACTLY elaborated
// given-bearing module. record = λg1…gn. make_record names values′ (the readback
// lambda); typ = Pi T1′ (λg1. … Pi Tn′ (λgn. Record entries′)) built by APPLYING
// the in-scope Pi/Record values — the same route surface annotations take, so a
// matching written functor annotation shares the tree by hash-consing (the
// prototype pins that hand-assembled cells do NOT). `verify` of the tuple is then
// `param_apply typ record`: the one abstract check of the module.
function buildFunctorFace(
  givenHyps: { name: string; type: Tree; hyp: Tree }[],
  exports: { name: string; tree: Tree; type: Tree | null }[],
  formers: { Pi: Tree; Record: Tree; mkRecord: Tree; listConst: Tree; hypSig: Tree | null },
): Tree {
  const subst = new Map<Tree, string>()
  for (const g of givenHyps) subst.set(g.hyp, g.name)
  const containsMemo = new Map<Tree, boolean>()
  const cirMemo = new Map<Tree, Cir>()
  const lit = (t: Tree): Cir => ({ tag: "lit", t })
  const toCir = (t: Tree): Cir => substToCir(t, subst, containsMemo, cirMemo, formers.hypSig)
  const leafT = elab.cs.leaf()
  const cirFork = (a: Cir, b: Cir): Cir => cap(cap(lit(leafT), a), b)
  const cirConsList = (xs: Cir[]): Cir => xs.reduceRight<Cir>((acc, h) => cirFork(h, acc), lit(leafT))
  const consT = (xs: Tree[]): Tree => xs.reduceRight<Tree>((acc, h) => elab.cs.fork(h, acc), leafT)
  const wrapLams = (body: Cir): Cir => {
    let b = body
    for (let i = givenHyps.length - 1; i >= 0; i--) b = { tag: "lam", x: givenHyps[i].name, body: b }
    return b
  }
  const namesTree = consT(exports.map(e => stringToTree(e.name)))
  const recBody = cap(cap(lit(formers.mkRecord), lit(namesTree)),
    cirConsList(exports.map(e => cap(lit(formers.listConst), toCir(e.tree)))))
  const recordFace = cirToTree(eliminateLams(wrapLams(recBody)))
  const typEntries = exports.filter(e => e.type != null)
    .map(e => cirFork(lit(stringToTree(e.name)), toCir(e.type!)))
  let typCir: Cir = cap(lit(formers.Record), cirConsList(typEntries))
  for (let i = givenHyps.length - 1; i >= 0; i--)
    typCir = cap(cap(lit(formers.Pi), toCir(givenHyps[i].type)), { tag: "lam", x: givenHyps[i].name, body: typCir })
  const typFace = cirToTree(eliminateLams(typCir))
  const cw = (v: Tree): Tree => elab.cs.apply(formers.listConst, v, B())
  return elab.cs.apply(
    elab.cs.apply(formers.mkRecord, consT([stringToTree("record"), stringToTree("typ")]), B()),
    consT([cw(recordFace), cw(typFace)]), B())
}

export type ParseItemStats = {
  kind: "let" | "test" | "open" | "field" | "given"
  name?: string
  testIndex?: number
  sourcePath?: string
  depth: number
  // 1-based source extent of the item (absent for synthesized items, e.g.
  // sum-literal constructor auto-declarations) and, for bindings, the bound
  // tree — lets stream here too, so observers see PRIVATE bindings that never
  // become exported Defs (the playground's inline value display).
  line?: number
  endLine?: number
  tree?: Tree
  /// Leading parameters of a binding's value (its named-argument signature), when known.
  arity?: number
  stats: EvalStats
}

export type ParseCoreExprInfo = {
  name: string
  sourcePath?: string
  tree: Tree
  cir: CoreExpr
}

export type ParseProgramOptions = {
  onItem?: (item: ParseItemStats) => void
  /// Optional hook capturing evaluated argument tuples of top-level `test fn(a1, ...) = ...` calls (for profile trace capture).
  onTestCall?: (fnName: string, args: Tree[]) => void
  /// Optional hook receiving each value binding's lowered `CoreExpr` before bracket abstraction.
  onCoreExpr?: (info: ParseCoreExprInfo) => void
  /// Optional opt-in proof-hole synthesizer for `name : T := auto` declarations; returned `Expr`
  /// is compiled and verified normally by Disp's kernel (zero trust, zero cost when unset).
  resolveAutoHole?: (info: { name: string; typeExpr: Expr; sourcePath?: string }) => Expr | null
  // The evaluator session to run elaboration + verification on (any backend).
  // Defaults to the eager defaultSession.
  session?: Session<Tree>
  // Probe access to block internals: a def whose value is a `{ let … }` block
  // desugars to a spine of single-param redexes; when set, each local also
  // compiles standalone (its prefix lets re-wrapped) and binds as
  // `Parent__local` — printable and referenceable, CLI probing only.
  exposeLocals?: boolean
  // Surface syntax frontend for the root source (defaults to `dispFrontend`).
  frontend?: Frontend<any>
  // Choose which frontend parses each `use`d file (defaults to `.disp` -> dispFrontend, else current).
  resolveFrontend?: FrontendResolver
  /// Opt out of default provenance enforcement (permits `"unverified"` custom `check_module` checkers).
  allowUnverified?: boolean
  /// Force zero-trust replay of module verification receipts (ignores `.disp-cache/verify-cache.json` hits).
  verifyReplay?: boolean
  /// Optional content-addressed GraphStore for Unison-style persistent module/elaborator snapshots.
  graphStore?: GraphStore
  /// Optional callback invoked whenever `resolveUse` hydrates a module from `graphStore` without re-elaborating.
  onGraphCacheHit?: (absPath: string, snapshotId: string) => void
  /// Elaborate only `raw`-marked items of the root source (same filter as `use raw`, used by `core/export.ts`).
  raw?: boolean
  /// Also verify annotated bindings in the root file itself (not only `use`d modules).
  checkRoot?: boolean
}

// Extract static field-type Expr hints from `variant("Tag", [T1, T2, ...])` calls
// or `< Tag : [T1, T2], ... >` (`sumType`) subexpressions inside an `export` call AST,
// so native `Enum.new`/`Enum.for`/`enum_adt` calls get full dot-dispatch and `match`-binder
// type propagation without duplicating type names as strings.
function extractVariantAstHints(root: Expr): Map<string, Expr[]> {
  const out = new Map<string, Expr[]>()
  const readConsList = (e: Expr): Expr[] | null => {
    const xs: Expr[] = []
    let cur = e
    while (cur.tag === "app" && cur.f.tag === "app" && cur.f.f.tag === "leaf") {
      xs.push(cur.f.x)
      cur = cur.x
    }
    return cur.tag === "leaf" ? xs : null
  }
  const isEmptyBraces = (ex: Expr | null | undefined): boolean =>
    ex?.tag === "recValue" && ex.fields.length === 0 && (!(ex as any).members || (ex as any).members.length === 0)
  const isEffectCall = (e: Expr): boolean => {
    let hd: Expr = e
    while (hd.tag === "app") hd = hd.f
    return hd.tag === "proj" && hd.target.tag === "var" && hd.target.name === "Effect"
  }
  const visit = (node: unknown, inEffect: boolean): void => {
    if (!node || typeof node !== "object") return
    if (Array.isArray(node)) { for (const x of node) visit(x, inEffect); return }
    const e = node as Expr
    const eff = inEffect || isEffectCall(e)
    if (e.tag === "sumType") {
      for (const vr of e.variants) {
        let slots: Expr[]
        if (vr.types) {
          slots = vr.types
        } else if (vr.type == null) {
          slots = []
        } else if (vr.type.tag === "recType") {
          slots = vr.type.fields.map(f => f.type ?? { tag: "var", name: "Tree" })
        } else if (vr.type.tag === "binder" && !vr.type.fat) {
          if (vr.type.params.length === 1 && vr.type.params[0].name == null && isEmptyBraces(vr.type.params[0].type)) {
            slots = []
          } else if (vr.type.params.every(p => p.name != null) || eff) {
            slots = vr.type.params.map(p => p.type ?? { tag: "var", name: "Tree" })
          } else {
            slots = [vr.type]
          }
        } else {
          slots = [vr.type]
        }
        out.set(vr.name, slots)
      }
    } else if (
      e.tag === "app" && e.f.tag === "app"
      && e.f.f.tag === "var" && e.f.f.name === "variant"
      && e.f.x.tag === "str"
    ) {
      const elems = readConsList(e.x)
      if (elems && elems.every(el => el.tag !== "str")) out.set(e.f.x.value, elems)
    }
    for (const v of Object.values(node)) if (v && typeof v === "object") visit(v, eff)
  }
  visit(root, false)
  return out
}

// Extract static field-type Expr hints and default Exprs from `rfield("name", TypeExpr)`
// calls or `{ name : TypeExpr [:= dflt], ... }` (`recType`) subexpressions inside an
// `export` call AST, so `Record.new`/`record_def` calls get dot-dispatch propagation
// (e.g. `E.kit.val.conc`) and named-argument defaults without duplicating type strings.
function extractRecordFieldAstHints(root: Expr): { types: Map<string, Expr>; defaults: Map<string, Expr> } {
  const types = new Map<string, Expr>()
  const defaults = new Map<string, Expr>()
  const visit = (node: unknown): void => {
    if (!node || typeof node !== "object") return
    if (Array.isArray(node)) { for (const x of node) visit(x); return }
    const e = node as Expr
    if (e.tag === "recType") {
      for (const f of e.fields) {
        if (f.type) types.set(f.name, f.type)
        if (f.value) defaults.set(f.name, f.value)
      }
    } else if (
      e.tag === "app" && e.f.tag === "app"
      && e.f.f.tag === "var" && e.f.f.name === "rfield"
      && e.f.x.tag === "str" && e.x.tag !== "str"
    ) {
      types.set(e.f.x.value, e.x)
    }
    for (const v of Object.values(node)) if (v && typeof v === "object") visit(v)
  }
  visit(root)
  return { types, defaults }
}

// The disp definitions a backend may answer for natively: tree_eq (lib/prelude.disp),
// Machine.advance / m_advance (lib/machine.disp), and wasm_exec / Wasm.exec_raw
// (lib/wasm/eval.disp). Mapped to backend hook names.
const NATIVE_ALIASES: Record<string, string> = {
  tree_eq: "tree_eq",
  m_advance: "m_advance",
  "Machine.advance": "m_advance",
  wasm_exec: "wasm_exec",
  "Wasm.exec_raw": "wasm_exec",
}

/// A world's check may answer a rejection with its own report, a list of (name, reason) pairs
/// naming checked entries: show each reason. Null when the answer is not one.
function worldReport(v: Tree, entries: { name: string }[]): string[] | null {
  const cl = elab.cs.classify?.bind(elab.cs), eq = elab.cs.equal?.bind(elab.cs)
  if (!cl || !eq) return null
  const out: string[] = []
  let cur = cl(v)
  while (cur.tag === "fork") {
    const item = cl(cur.left)
    if (item.tag !== "fork") return null
    const e = entries.find(e => eq(stringToTree(e.name), item.left))
    if (!e) return null
    out.push(`${e.name} (${formatWhy(elab.cs, item.right, { budget: 120 })})`)
    cur = cl(cur.right)
  }
  return cur.tag === "leaf" && out.length > 0 ? out : null
}

/// A world's acceptance on assumptions: the pair ("Assumed", report), the report as worldReport reads it.
function assumedReport(v: Tree, entries: { name: string }[]): string[] | null {
  const c = elab.cs.classify?.(v)
  if (!c || c.tag !== "fork" || !elab.cs.equal?.(c.left, stringToTree("Assumed"))) return null
  return worldReport(c.right, entries)
}

// Receipt hits can defer proof search until an importer requests a field. Drop
// the elaborator closure as soon as the module has a materialized certificate.
function moduleCertificate(session: Session<Tree>, label: string) {
  let saved: Tree | undefined
  let restore: (() => Tree) | undefined
  let failedEntry: string | undefined
  return {
    fail(name: string) { failedEntry ??= name },
    defer(run: () => Tree) { restore = run },
    save(m: Tree) {
      saved = m
      restore = undefined
      registerVerifiedRoots(session, [m])
    },
    get() {
      if (restore) {
        const prev = elab.cs
        elab.cs = session
        try { restore() } finally { elab.cs = prev }
      }
      if (saved == null) {
        const entry = failedEntry == null ? "" : ` for '${failedEntry}'`
        throw new Error(`${label}: proof search failed${entry} while rebuilding a checked import`)
      }
      return saved
    },
  }
}

export function parseProgram(src: string, sourcePath?: string, options: ParseProgramOptions = {}): Decl[] {
  // Default to the shared eager defaultSession so callers that don't manage
  // sessions keep the single-global-session behavior — in particular the
  // elaborator-validation tests, which load the kernel here (recognizing
  // tree_eq) and then build trees on that same session. An explicit session
  // (run.ts, one per file; a non-eager backend) opts into its own state.
  const session = options.session ?? defaultSession
  const prev = elab.cs
  elab.cs = session
  try { return parseProgramBody(src, sourcePath, options) } finally { elab.cs = prev }
}

function parseProgramBody(src: string, sourcePath: string | undefined, options: ParseProgramOptions): Decl[] {
  // The whole elaboration pipeline in one closure. Layout, top to bottom:
  //   state                      — scope stack, decl sink, dir/source stacks,
  //                                the deferred-verification queue (below)
  //   lookupEntry/define         — scope access
  //   resolveUse                 — module loading: hermetic cache, givens/fills,
  //                                functor face, license replay
  //   compileParts…declareBinding — expression compilation + the declaration
  //                                protocol (guards); handleGiven = module deps
  //   runItem                    — per-item dispatch (field/let/test/open/given)
  //   tail (bottom of function)  — parse items, run each, force ALL deferred
  //                                verifications in one batch, return decls
  const stack: Map<string, ScopeEntry>[] = [new Map()]
  const decls: Decl[] = []
  const dirStack = [sourcePath ? dirname(pathResolve(sourcePath)) : process.cwd()]
  const sourceStack = [sourcePath ? pathResolve(sourcePath) : undefined]
  const loadedFiles = new Set<string>() // cycle detection
  let curFrontend: Frontend<any> = options.frontend ?? dispFrontend
  const resolveFrontend: FrontendResolver = options.resolveFrontend ?? defaultResolveFrontend
  const hostedFrontends = new Map<string, Frontend<any>>()
  let compiledTestIndex = 0
  // Deferred module verification: instead of forcing each module's `param_apply
  // typ record` verdict at its `use` site, build it LAZILY (a suspended computation,
  // via the backend's applyLazy) and force them ALL at once at the end of the parse.
  // Lazy is acceptance-equivalent here (the verdict is fully forced against `Ok true`,
  // so confluence gives the same NF as eager), and the single end-of-parse force is
  // where work-sharing — and, later, parallel reduction — applies. `scheduled` dedups
  // a module across its many `use` sites; the global `verifiedModules` dedups across
  // files. DISP_EAGER_VERIFY=1 forces eager build (an A/B + debug escape hatch).
  // Entries are module-export checks (marked verified in markSet on success) and
  // given-fill checks (`param_apply T fill`, the well-typed-linking half — no memo:
  // the instantiation cache already dedups them per fill).
  // `entries`/`formers` power the failure diagnostic: on a red batch verdict the
  // force loop re-verifies each typed export individually and names the failers
  // (zero cost on the green path — the refs are already alive).
  const pendingVerifications: {
    label: string; verdict: Tree; okTT: Tree; markKey?: string; markSet?: Set<string>
    entries?: { name: string; ty: Tree; val: Tree }[]
    formers?: {
      checkModule: Tree; mkRecord: Tree; listConst: Tree; tt: Tree
      eqFn?: Tree | null; sigmaFn?: Tree | null; piFn?: Tree | null; univFn?: Tree | null; wFn?: Tree | null
    }
    failedSearch?: Set<number>
    directOne?: (oneEntryList: Tree) => Tree
    verifyKey?: ComputedVerifyKey | null
    provenanceTier?: ProvenanceTier
    rootLockHash?: string
    certChain?: string[]
    handlerStack?: HandlerStackProvenance
    certGeneratorHash?: string
    replay?: ReceiptReplayMeta
    cacheRoots?: Tree[]
  }[] = []
  const pendingGraphSaves: (() => void)[] = []
  const allowUnverified = options.allowUnverified === true || allowUnverifiedEnabled()
  const verifyReplay = options.verifyReplay === true || verifyReplayEnabled()
  const scheduledForVerification = new Set<string>()
  // Checked block-let annotations collected while the CURRENT file's items compile
  // (expr.ts "ann" via sinks.recordAnn); folded into that file's verify batch as
  // pseudo-entries. Stack-disciplined across nested loads (save/restore).
  type PrivateEntry = { name: string; ty: Tree; val: Tree; proof?: Tree; before: number }
  let currentLetAnns: PrivateEntry[] | null = null
  // Lazy verification is OPT-IN (DISP_LAZY_VERIFY=1), eager by default. It is
  // acceptance-equivalent (the verdict is fully forced against `Ok true`, so confluence
  // gives eager's NF — see project_eager_normative_is_scaffolding), but EMPIRICALLY
  // the M1 lazy reducer OOMs on kernel verification: it materializes every suspended
  // sub-application as a node and has no reachability GC, so the fully-demanded walk
  // allocates far more than eager's in-place reduction + apply-memo. Lazy verification
  // becomes viable once the lazy path gains GC (the deferred §Costs-of-δⁿ cost) or an
  // NF-level memo; until then eager is the measured winner. The deferred-batch below
  // is backend-agnostic and is the seam where a future parallel backend fans out.
  const lazyVerify = process.env.DISP_LAZY_VERIFY === "1"
  const vApply = (f: Tree, x: Tree): Tree => {
    const al = elab.cs.applyLazy
    return lazyVerify && al ? al.call(elab.cs, f, x) : elab.cs.apply(f, x, B())
  }

  const importEdges = (imports: Set<CheckedExport>): Tree => {
    const list = (xs: Tree[]) => xs.reduceRight<Tree>((tail, h) => elab.cs.fork(h, tail), elab.cs.leaf())
    const selected = new Map<CheckedExport["certificate"], Set<number>>()
    for (const { certificate, index, uses } of imports) {
      if (!selected.has(certificate)) selected.set(certificate, new Set())
      const indices = selected.get(certificate)!
      for (const i of uses ?? []) indices.add(i)
      indices.add(index)
    }
    return list([...selected].map(([get, indices]) =>
      elab.cs.fork(get(), list([...indices].map(i => encodeSmallNat(elab.cs, i))))))
  }

  // Search can only propose proof trees. Replay always uses the driver's entries and edges.
  const verifyViaEffRoot = (
    cmFormers: { seedEffRoot: Tree | null; seedModRoot: Tree | null; seedCertGen: Tree | null; seedImportGen: Tree | null },
    stackTree: Tree,
    rowTree: Tree,
    dTree: Tree,
    fTree: Tree,
    entriesList: Tree,
    okTT: Tree,
    explicitProofs?: (Tree | undefined)[],
    rawEntries?: { name: string; ty: Tree; val: Tree }[],
    link?: { edges: Tree; save: (m: Tree) => void; fail?: (index: number) => void },
  ): Tree => {
    const scoped = elab.cs as Session<Tree> & { beginScope?(): void; endScope?(keep: Tree[]): void }
    const useScope = !lazyVerify && Boolean(scoped.beginScope && scoped.endScope)
    const profile = process.env.DISP_PROFILE_VERIFY === "1"
    const hasExplicit = explicitProofs != null && rawEntries != null && explicitProofs.some(p => p != null)
    let certificate: Tree | undefined
    let prior = okTT
    const search = (batch: Tree): Tree => {
      if (link && cmFormers.seedImportGen && (prior !== okTT || !elab.cs.equal!(link.edges, okTT))) {
        return [rowTree, dTree, fTree, link.edges, prior, batch].reduce(vApply, cmFormers.seedImportGen)
      }
      return [rowTree, dTree, fTree, batch].reduce(vApply, cmFormers.seedCertGen!)
    }
    // Share the search memo across adjacent entries, releasing large traces
    // before replay. Only proofs survive, never assumptions supplied by search.
    const synthesize = (): Tree | undefined => {
      const keep: Tree[] = []
      if (useScope) scoped.beginScope!()
      try {
        if (!rawEntries || !(hasExplicit || (link && useScope && rawEntries.length > 1))) {
          const c = elab.cs.classify?.(search(entriesList))
          if (c?.tag !== "stem") {
            if (rawEntries?.length === 1) link?.fail?.(0)
            return
          }
          keep.push(c.child)
          return c.child
        }
        const liveNodes = () => {
          const stats = scoped.stats?.()
          return stats ? stats.nodes - stats.free : 0
        }
        let startNodes = liveNodes()
        for (const [i, e] of rawEntries.entries()) {
          let pf = explicitProofs?.[i]
          if (pf == null) {
            const start = profile ? performance.now() : 0
            const single = elab.cs.fork(elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val)), okTT)
            const oc = elab.cs.classify?.(search(single))
            if (profile) process.stderr.write(`[search] ${((performance.now() - start) / 1000).toFixed(2)}s ${e.name} (${oc?.tag === "stem" ? "ok" : "FAIL"})\n`)
            const list = oc?.tag === "stem" ? elab.cs.classify?.(oc.child) : undefined
            if (list?.tag !== "fork") {
              if (!link?.fail) return
              // Continue diagnostics without assuming a rejected entry.
              link.fail(i)
            } else pf = list.left
          }
          if (pf != null) {
            keep.push(pf)
            if (link) prior = elab.cs.fork(elab.cs.fork(e.ty, e.val), prior)
          }
          if (useScope && i + 1 < rawEntries.length && liveNodes() - startNodes > 1_500_000) {
            clearSessionHashMemo(elab.cs)
            scoped.endScope!([...keep, prior])
            scoped.beginScope!()
            startNodes = liveNodes()
          }
        }
        if (keep.length !== rawEntries.length) return
        const proofs = keep.reduceRight<Tree>((acc, h) => elab.cs.fork(h, acc), okTT)
        keep.push(proofs)
        return proofs
      } finally {
        if (useScope) {
          clearSessionHashMemo(elab.cs)
          scoped.endScope!(keep)
        }
      }
    }
    const runUnscoped = (): Tree => {
      const proofsTree = synthesize()
      if (proofsTree == null) return elab.cs.stem(okTT)
      if (link) {
        certificate = elab.cs.fork(rowTree, elab.cs.fork(link.edges, elab.cs.fork(entriesList, proofsTree)))
        link.save(certificate)
        return vApply(cmFormers.seedModRoot!, certificate)
      }
      return vApply(vApply(vApply(cmFormers.seedEffRoot!, stackTree), entriesList), proofsTree)
    }
    if (!useScope) return runUnscoped()
    let verdict: Tree = okTT
    scoped.beginScope!()
    try {
      verdict = runUnscoped()
    } finally {
      clearSessionHashMemo(elab.cs)
      scoped.endScope!(certificate == null ? [verdict] : [verdict, certificate])
    }
    return verdict
  }

  const lookupEntry = (name: string): ScopeEntry | undefined => {
    for (let i = stack.length - 1; i >= 0; i--) {
      const e = stack[i].get(name)
      if (e !== undefined) return e
    }
    return undefined
  }
  const define = (name: string, entry: ScopeEntry) => {
    if (name === "as_apply" && entry.tree) {
      sessionAsApply.set(elab.cs, entry.tree)
      registerVerifiedRoots(elab.cs, [entry.tree])
    }
    stack[stack.length - 1].set(name, entry)
  }
  let referenced: Set<CheckedExport> | undefined
  const makeEnv = (sinks?: CompileSinks): FrontendEnv => ({
    lookup(name) {
      const binding = lookupEntry(name)
      if (binding?.checkedExport) referenced?.add(binding.checkedExport)
      else if (binding?.tree != null && binding.type != null) sinks?.localRefs?.set(name, binding.tree)
      return binding
    },
    resolveUse, sinks: { ...sinks, recordImport: (field) => referenced?.add(field) },
  })
  const compileExpr = (e: unknown, sinks?: CompileSinks): Tree =>
    coreToTree(curFrontend.lowerExpr(e, makeEnv(sinks)))
  const compileExprWithCir = (name: string, e: unknown, sinks?: CompileSinks): Tree => {
    const cir = curFrontend.lowerExpr(e, makeEnv(sinks))
    const tree = coreToTree(cir)
    options.onCoreExpr?.({ name, sourcePath: sourceStack[sourceStack.length - 1], tree, cir })
    return tree
  }
  const compileType = (e: unknown): Tree =>
    coreToTree((curFrontend.lowerType ?? curFrontend.lowerExpr)(e, makeEnv()))

  /// Resolve an optional `#syntax "<spec>"` file header into its active Frontend and
  /// line-preserving source body. Built-in names (`"disp"`, `"sexp"`) use host fast-paths;
  /// any path loads that Disp module hermetically and wraps its exported `parse` tree.
  function resolveHeaderFrontend(rawSrc: string, baseDir: string, fallback: Frontend<any>): { fe: Frontend<any>; body: string } {
    const hdr = extractSyntaxHeader(rawSrc)
    if (!hdr) return { fe: fallback, body: rawSrc }
    if (hdr.spec === "disp") return { fe: dispFrontend, body: hdr.body }
    if (hdr.spec === "sexp") return { fe: sexpFrontend, body: hdr.body }
    const syntaxAbs = pathResolve(baseDir, hdr.spec)
    let fe = hostedFrontends.get(syntaxAbs)
    if (!fe) {
      dirStack.push(baseDir)
      let mod: ScopeEntry
      try { mod = resolveUse(hdr.spec, false) } finally { dirStack.pop() }
      const parseIdx = mod.fields?.indexOf("parse") ?? -1
      const parseTree = parseIdx >= 0 ? mod.fieldTrees?.[parseIdx] : undefined
      if (!parseTree) throw new Error(`#syntax "${hdr.spec}": syntax module must export 'parse'`)
      fe = makeDispHostedFrontend(`syntax(${hdr.spec})`, parseTree)
      hostedFrontends.set(syntaxAbs, fe)
    }
    return { fe, body: hdr.body }
  }

  function resolveUse(path: string, raw = false, fills?: Map<string, Tree>, fillEntries?: Map<string, ScopeEntry>): ScopeEntry {
    const abs = resolveModulePath(dirStack[dirStack.length - 1], path)
    const rawSrc = readFileSync(abs, "utf-8")
    const fallbackFe = resolveFrontend(abs, curFrontend)
    const { fe: childFrontend, body: childSrc } = resolveHeaderFrontend(rawSrc, dirname(abs), fallbackFe)
    const mod = parseModuleSource(childSrc, abs, childFrontend)
    const items = mod.items
    // Uniform `raw` filtering: `use raw` loads ONLY `raw`-marked items/givens;
    // normal `use` loads everything (both `raw` and non-`raw`).
    const activeItems = raw ? items.filter(it => it.raw) : items
    // Module dependencies (MODULES.md): validate the supplied fills against the
    // file's declared givens BEFORE elaborating. Fills are explicit; a missing
    // fill without a default is an error (raw binds nothing for a missing given —
    // the name is absent from scope; kernel givens are annotation-only and raw drops annotations).
    const givens = raw ? mod.givens.filter(g => g.raw) : mod.givens
    // A given-bearing module used WITHOUT a context (MODULES.md slice 2): a bare
    // CHECKED `use "f"` denotes the FUNCTOR FACE — the file elaborated once with
    // each given bound to a fresh minted hyp, read back as the module lambda, with
    // `typ` the Pi-into-Record over the given telescope. Filling stays explicit
    // (`use "f" { … }`, `{}` for the empty context with defaults). A bare RAW use
    // still errors: raw drops annotations, so there is no typ and no hyp to mint —
    // the value layer needs its context spelled out.
    const abstract = givens.length > 0 && fills === undefined && !raw
    if (givens.length > 0 && fills === undefined && raw)
      throw new Error(`use raw ${path}: this module declares given(s) ${givens.map(g => g.name).join(", ")} — pass a context explicitly: use raw ${JSON.stringify(path)} { … } ({} passes the empty context)`)
    const supplied = fills ?? new Map<string, Tree>()
    for (const k of supplied.keys())
      if (!givens.some(g => g.name === k))
        throw new Error(`use ${path}: unknown fill '${k}' (givens: ${givens.map(g => g.name).join(", ") || "none"})`)
    if (!raw && !abstract) {
      const missing = givens.filter(g => !supplied.has(g.name) && g.dflt == null).map(g => g.name)
      if (missing.length > 0)
        throw new Error(`use ${path}: unfilled given(s) ${missing.join(", ")} — supply them: use "${path}" { ${missing.map(n => `${n} := …`).join(", ")} }`)
    }
    // (Raw tolerates missing fills by BINDING NOTHING: the given name is simply
    // absent from the module's scope — nothing implicit flows — and a value
    // referencing it errors as unbound, naming this file. The kernel bootstrap
    // rides this: fragment givens are annotation-only, and raw drops annotations.)
    // Instantiation key: one component per given — explicit fill = session intern
    // id of the fill tree, default = "d" (per-file constant), raw-unbound = "u".
    // The functor face is one more instantiation, keyed by a sentinel no fill key
    // can collide with (real keys are #id/d/u joined by commas).
    const fillKey = abstract ? "FUNCTOR" : givens.map(g =>
      supplied.has(g.name) ? `#${internTreeId(elab.cs, supplied.get(g.name)!)}` : (g.dflt != null ? "d" : "u")).join(",")
    // Module cache (per session): return the already-elaborated instantiation if
    // present. Checked BEFORE cycle detection on purpose — a cached module is fully
    // loaded, so returning it can't mask a real cycle (a module still mid-load is
    // not yet cached, so it still trips the loadedFiles guard below).
    let modCache = moduleCacheBySession.get(elab.cs)
    if (!modCache) { modCache = new Map(); moduleCacheBySession.set(elab.cs, modCache) }
    // A long-lived session may outlast an edit. Bind hydrated and freshly
    // elaborated exports to the same source revision, including transitive uses.
    const graphImports = options.graphStore ? computeTransitiveImportHashes(abs, rawSrc) : undefined
    const revision = sha256(JSON.stringify([rawSrc, graphImports]))
    const cacheKey = `${childFrontend.name}\0${abs}\0${raw ? "raw" : ""}\0${fillKey}\0${revision}`
    const hit = modCache.get(cacheKey)
    if (hit) return hit
    // Persistent Unison module snapshot lookup in GraphStore (session-independent Merkle key).
    // Bypassed when `--verify-replay` (`verifyReplay`) is active so zero-trust replay never trusts cached blobs,
    // and bypassed for `raw` modules when `onCoreExpr` needs their `CoreExpr` IR (while checked imports still hit cache).
    let graphFillSig: string | null = null
    if (options.graphStore && !abstract && elab.cs.classify && !verifyReplay && (!options.onCoreExpr || !raw)) {
      graphFillSig = givens.map(g =>
        supplied.has(g.name) ? `#${hashTreeHandle(elab.cs, supplied.get(g.name)!)}` : (g.dflt != null ? "d" : "u"),
      ).join(",")
      const snapHit = loadModuleSnapshot(options.graphStore, elab.cs, {
        absPath: abs,
        sourceText: rawSrc,
        importElabIds: graphImports,
        frontendName: childFrontend.name,
        raw,
        fillSignature: graphFillSig,
        allowUnverified,
        expectedRootLockHash: trustedEffRootHash() ?? trustedSeedRootHash(),
      })
      if (snapHit) {
        const entry = snapHit.entry
        const fs = entry.fields ?? []
        const fts = entry.fieldTrees ?? []
        for (let i = 0; i < fs.length; i++) {
          const nm = fs[i]!, ft = fts[i]!
          if (NATIVE_ALIASES[nm]) elab.cs.recognizeNative?.(NATIVE_ALIASES[nm], ft)
          if (VOCAB_NAMES.has(nm)) registerVocab(elab.cs, nm, ft)
          const vm = entry.fieldVariants?.[i]
          if (vm) registerVariant(vm.enumType, vm.tag, vm.fieldTypes, vm.tagTree)
          const fm = entry.fieldMethods?.[i]
          if (fm) {
            registerField(fm.type, fm.field, fm.fieldType, fm.fullType)
          } else {
            const dot = nm.indexOf(".")
            if (dot > 0 && entry.fieldTypeExprs?.[i]) {
              registerField(nm.slice(0, dot), nm.slice(dot + 1), null, entry.fieldTypeExprs[i])
            }
          }
          if (options.onItem) {
            options.onItem({
              kind: "field",
              name: nm,
              sourcePath: abs,
              depth: sourceStack.length,
              tree: ft,
              arity: entry.fieldParams?.[i]?.length,
              stats: elab.cs.stats!(),
            })
          }
        }
        modCache.set(cacheKey, entry)
        options.onGraphCacheHit?.(abs, snapHit.snapshot.id)
        return entry
      }
    }
    const loadKey = `${abs}\0${raw ? "raw" : "checked"}`
    if (loadedFiles.has(loadKey)) throw new Error(`use: circular dependency on ${abs}`)
    loadedFiles.add(loadKey)
    dirStack.push(dirname(abs))
    sourceStack.push(abs)
    // Hermetic scoping (MODULES.md): the used file elaborates against a FRESH
    // stack — its own definitions, its own opens, its givens — never the use
    // site's ambient scope. This is what makes the instantiation cache sound
    // (a module is a pure function of its content and fills), keeps policy
    // shadowing (`let`/`test`/`default_guard`) file-local, and turns silent
    // capture into an unbound-variable error naming the file that forgot an
    // import.
    const savedFrames = stack.splice(0, stack.length, new Map())
    const savedFrontend = curFrontend
    curFrontend = childFrontend
    const fileDecls: Decl[] = []
    // A file that exports nothing of its own (no non-`let` fields — e.g. the kernel
    // barrel, which is pure `open`s) re-exports what it opens; a field-bearing file
    // exports only its fields. (The old legacy mode where top-level lets exported is
    // gone: `let` marks the write private everywhere.)
    const hasFields = raw
      ? activeItems.some(it => (it.tag === "declare" && it.headName !== "let" && it.headName !== "given") || it.tag === "export")
      : mod.hasExports
    const ctx: FileCtx = { isRoot: false, raw, abs, fills: supplied, fillEntries, givens, givenSeen: new Set(), abstract, givenHyps: abstract ? [] : undefined, givenChecks: [] }
    // The module auto-verify hook, captured while the module's own scope is still on
    // the stack (popped in `finally`). ONE convention for every world: a scope that
    // binds `check_module` gets its annotated exports (and checked block-lets)
    // batched into `check_module [(name, typ)…] (make_record names values)`, expected
    // to reduce to the scope's bare `true`. When `elab_settings` carries a verified
    // `seed_root` matching `core/kernel.lock.json`'s pinned SHA-256, the driver invokes
    // that exact `T_0` tree directly (`t0-root` provenance).
    let cmFormers: {
      checkModule: Tree; mkRecord: Tree; listConst: Tree; tt: Tree; typeWorld: Tree | null
      seedModRoot: Tree | null; seedImportGen: Tree | null
      seedEffRoot: Tree | null; seedHandlerStack: Tree | null; seedStackOfRow: Tree | null; seedCertGen: Tree | null
      seedRoot: Tree | null; seedRootRow: Tree | null; seedRow: Tree | null; seedCert: Tree | null
      seedDepth: Tree | null; seedFuel: Tree | null
      piFn: Tree | null; eqFn: Tree | null; sigmaFn: Tree | null; univFn: Tree | null; wFn: Tree | null
      anyFn: Tree | null; boolFn: Tree | null
      condFn: Tree | null; isLeafFn: Tree | null; rowFull: Tree | null
    } | null = null
    // Formers for the functor face (abstract mode), captured from the MODULE's own
    // scope: the typ must be built by applying ITS Pi/Record (the surface route).
    // hyp_sig drives the extension-neutral decode in readback (null = skip it).
    let fFormers: { Pi: Tree; Record: Tree; mkRecord: Tree; listConst: Tree; hypSig: Tree | null } | null = null
    const outerReferences = referenced
    const imports = new Set<CheckedExport>()
    referenced = raw || abstract ? undefined : imports
    if (referenced) ctx.localRefs = new Map()
    const savedLetAnns = currentLetAnns
    currentLetAnns = []
    let letAnns: PrivateEntry[] = []
    let localCheckModuleOverride = false
    try {
      for (const it of activeItems) {
        if (it.tag === "declare" && it.name === "check_module") localCheckModuleOverride = true
        try {
          runItem(it, fileDecls, !hasFields, ctx)
        } catch (err) {
          // Attach the file to elaboration errors (hermetic scoping makes a missing
          // import an unbound-variable error naming the file that forgot it).
          const msg = err instanceof Error ? err.message : String(err)
          if (msg.startsWith("in ")) throw err // already attributed by a nested use
          const name = it.tag === "declare" ? ` (at '${it.name}')` : it.tag === "open" ? " (at an open)" : ""
          throw new Error(`in ${abs}${name}: ${msg}`)
        }
      }
      const cm = lookupEntry("check_module")?.tree
      const mkr = lookupEntry("make_record")?.tree, lc = lookupEntry("list_const")?.tree
      const tt = lookupEntry("true")?.tree
      const tw = sugarTree(lookupEntry, "type_world") ?? null
      const seff = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_eff_root") ?? null)
      const shs = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_handler_stack") ?? null)
      const ssor = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_stack_of_row") ?? null)
      const scg = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_cert_gen") ?? null)
      const sr = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_root") ?? null)
      const srr = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_root_row") ?? null)
      const srow = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_row") ?? null)
      const scert = localCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_cert") ?? null)
      const sd = sugarTree(lookupEntry, "seed_depth") ?? null
      const sf = sugarTree(lookupEntry, "seed_fuel") ?? null
      const piFn = lookupEntry("Pi")?.tree ?? null
      const eqFn = lookupEntry("Eq")?.tree ?? lookupEntry("TEq")?.tree ?? null
      const sigmaFn = lookupEntry("Sigma")?.tree ?? lookupEntry("TSigma")?.tree ?? null
      const univFn = lookupEntry("Universe")?.tree ?? null
      const wFn = lookupEntry("W")?.tree ?? null
      const anyFn = lookupEntry("Any")?.tree ?? null
      const boolFn = lookupEntry("Bool")?.tree ?? null
      const condFn = lookupEntry("cond")?.tree ?? null
      const isLeafFn = lookupEntry("is_leaf")?.tree ?? null
      const rowFull = lookupEntry("ROW_FULL")?.tree ?? null
      if (cm && mkr && lc && tt) {
        cmFormers = {
          checkModule: cm, mkRecord: mkr, listConst: lc, tt, typeWorld: tw,
          seedModRoot: sugarTree(lookupEntry, "seed_mod_root") ?? null,
          seedImportGen: sugarTree(lookupEntry, "seed_import_gen") ?? null,
          seedEffRoot: seff, seedHandlerStack: shs, seedStackOfRow: ssor, seedCertGen: scg,
          seedRoot: sr, seedRootRow: srr, seedRow: srow, seedCert: scert,
          seedDepth: sd, seedFuel: sf, piFn, eqFn, sigmaFn, univFn, wFn, anyFn, boolFn, condFn, isLeafFn, rowFull,
        }
      }
      if (abstract) {
        const pi = lookupEntry("Pi")?.tree
        const rec = lookupEntry("Record")?.tree
        if (!pi || !rec || !mkr || !lc || !elab.cs.classify || !elab.cs.equal)
          throw new Error(`in ${abs}: the functor face needs Pi, Record, make_record, and list_const in the module's scope (open the kernel prelude)`)
        fFormers = { Pi: pi, Record: rec, mkRecord: mkr, listConst: lc, hypSig: lookupEntry("hyp_sig")?.tree ?? null }
      }
    } catch (err) {
      if (!abstract) throw err
      // The functor face couldn't be built (e.g. a self-typed given like the
      // kernel's `given Type : Type` cannot mint without its fill, or the module
      // relies on a filled value at elaboration time). Filling remains the way in.
      const msg = err instanceof Error ? err.message : String(err)
      throw new Error(`use ${path}: cannot build the functor face (${msg}) — pass a context explicitly: use ${JSON.stringify(path)} { … } ({} passes the empty context)`)
    } finally {
      referenced = outerReferences
      letAnns = currentLetAnns ?? []
      currentLetAnns = savedLetAnns
      curFrontend = savedFrontend
      stack.splice(0, stack.length, ...savedFrames)
      dirStack.pop()
      sourceStack.pop()
      loadedFiles.delete(loadKey)
    }
    // Collect the file's top-level defs as a record.
    const fieldNames: string[] = []
    const fieldTrees: Tree[] = []
    const fieldExports: (CheckedExport | undefined)[] = []
    const fieldProofTrees: (Tree | null)[] = []
    const fieldTypes: (Tree | null)[] = []
    const fieldVerifiedBy: (string | null)[] = []
    const fieldTypeExprs: (Expr | null)[] = []
    const fieldAliasExprs: (Expr | null)[] = []
    const fieldGuards: (Tree | null)[] = []
    const fieldCerts: (LicenseCert | null)[] = []
    const fieldParams: (SigParam[] | undefined)[] = []
    const fieldMethods: (import("../core/frontend.js").BundleMethodMeta | null)[] = []
    const fieldVariants: (BundleVariantMeta | null)[] = []
    for (const d of fileDecls) {
      if (d.kind === "Def") {
        fieldParams.push(d.params)
        const dot = d.name.indexOf(".")
        if (dot > 0) {
          const tyName = d.name.slice(0, dot)
          const fldName = d.name.slice(dot + 1)
          const regFieldType = lookupRegisteredFieldType(tyName, fldName)
          fieldMethods.push(regFieldType != null || d.typeExpr != null || hasRegisteredField(tyName, fldName)
            ? { type: tyName, field: fldName, fieldType: regFieldType, fullType: d.typeExpr ?? null }
            : null)
        } else {
          fieldMethods.push(null)
        }
        fieldVariants.push(d.variant ?? null)
        fieldNames.push(d.name)
        fieldTrees.push(d.tree)
        fieldExports.push(raw ? undefined : d.checkedExport)
        fieldProofTrees.push(d.proofTree ?? null)
        fieldTypes.push(d.type ?? null)
        fieldVerifiedBy.push(d.verifiedBy ?? null)
        fieldTypeExprs.push(d.typeExpr ?? null)
        fieldAliasExprs.push(d.aliasExpr ?? null)
        fieldGuards.push(d.guard ?? null)
        fieldCerts.push(d.cert ?? null)
      }
    }
    // A module's inline tests run at its first NON-raw load: propagate its Test
    // decls to the root program. Raw loads skip (probes stay cheap; raw = values
    // only), and the module cache dedupes re-opens within a session.
    if (!raw) for (const d of fileDecls) if (d.kind === "Test") decls.push(d)
    // The functor face (abstract mode): read the module lambda back off the
    // hyp-closed exports and return the tuple { record, typ }. No verification is
    // scheduled — the abstract check runs only when someone calls `verify` on the
    // tuple (`param_apply typ record`), and instantiations keep their own per-fill
    // checks. The entry carries no field metadata: `use "f"` is the tuple VALUE
    // (projections go through the runtime cut / the tuple's own record header).
    if (abstract) {
      const tuple = buildFunctorFace(
        ctx.givenHyps!,
        fieldNames.map((n, i) => ({ name: n, tree: fieldTrees[i], type: fieldTypes[i] })),
        fFormers!)
      const entry: ScopeEntry = { tree: tuple }
      modCache.set(cacheKey, entry)
      return entry
    }
    // Auto-verification: check the module's typed exports through the kernel
    // (`verify mod` = `param_apply typ record`), so an export that doesn't inhabit
    // its declared type is a COMPILE error rather than a silent advisory. Runs under
    // the walker (param_apply), so the parametricity guards apply. Skipped for raw
    // imports (annotations dropped) and for files without the kernel in scope (no
    // checkable annotations). The scope is already popped, so a throw here is clean.
    // A FILLED instantiation verifies per fill; its memo is per session (fill intern
    // ids are session-scoped), while fill-free files keep the process-global memo.
    const filled = givens.length > 0
    const verKey = filled ? `${abs}\0${fillKey}` : abs
    let verSet: Set<string>
    if (filled) {
      let s = verifiedFilledBySession.get(elab.cs)
      if (!s) { s = new Set(); verifiedFilledBySession.set(elab.cs, s) }
      verSet = s
    } else verSet = verifiedModules
    const locks = trustedKernelLocks()
    const t0EffHash = trustedEffRootHash()
    const t0Hash = trustedSeedRootHash()
    const t0RowHash = trustedSeedRowRootHash()
    const effRootHash = (!raw && cmFormers?.seedEffRoot != null) ? sessionHashTree(elab.cs, cmFormers.seedEffRoot) : null
    const srHash = (!raw && cmFormers?.seedRoot != null) ? sessionHashTree(elab.cs, cmFormers.seedRoot) : null
    const srrHash = (!raw && cmFormers?.seedRootRow != null) ? sessionHashTree(elab.cs, cmFormers.seedRootRow) : null

    // Resolve the active algebraic-effect handler stack tree (either from `seed_row` via pinned
    // `stack_of_row`, or directly from `seed_handler_stack`) and verify EVERY handler against `core/kernel.lock.json`!
    let effStackTree: Tree | null = null
    let effPinnedStack: HandlerStackProvenance | null = null
    if (!raw && cmFormers?.seedEffRoot != null && t0EffHash != null && effRootHash === t0EffHash) {
      let viaPinnedStackOfRow = false
      if (cmFormers.seedRow != null && cmFormers.seedStackOfRow != null && locks &&
          sessionHashTree(elab.cs, cmFormers.seedStackOfRow) === locks.defs.stack_of_row) {
        effStackTree = vApply(cmFormers.seedStackOfRow, cmFormers.seedRow)
        viaPinnedStackOfRow = true
      } else if (cmFormers.seedHandlerStack != null) {
        effStackTree = cmFormers.seedHandlerStack
      }
      if (effStackTree != null) {
        const sHash = sessionHashTree(elab.cs, effStackTree)
        if (sHash) {
          effPinnedStack = resolvePinnedHandlerStack(sHash)
          if (!effPinnedStack && viaPinnedStackOfRow && cmFormers.seedRow != null) {
            const capIndices: number[] = []
            let cur: Tree = cmFormers.seedRow
            for (let i = 0; i < 32; i++) {
              const cls = elab.cs.classify?.(cur)
              if (!cls || cls.tag !== "fork") break
              const hCls = elab.cs.classify?.(cls.left)
              if (hCls && hCls.tag === "fork") {
                const tag = decodeSmallNat(elab.cs, hCls.left, -1, 16)
                if (tag >= 0) capIndices.push(tag)
              }
              cur = cls.right
            }
            effPinnedStack = resolveCustomRowHandlerStack(sHash, capIndices)
          }
        }
      }
    }
    const isDirectT0Eff =
      cmFormers?.seedEffRoot != null &&
      t0EffHash != null &&
      effRootHash === t0EffHash &&
      effStackTree != null &&
      effPinnedStack != null &&
      cmFormers.seedCertGen != null
    const modRoot = cmFormers?.seedModRoot
    const linked = cmFormers != null && isDirectT0Eff && modRoot != null && locks != null &&
      sessionHashTree(elab.cs, modRoot) === locks.defs.check_mod &&
      cmFormers.seedStackOfRow != null && sessionHashTree(elab.cs, cmFormers.seedStackOfRow) === locks.defs.stack_of_row &&
      (cmFormers.seedRow ?? cmFormers.rowFull) != null &&
      elab.cs.equal!(effStackTree!, vApply(cmFormers.seedStackOfRow, (cmFormers.seedRow ?? cmFormers.rowFull)!))
    const isDirectT0 = cmFormers?.seedRoot != null && t0Hash != null && srHash === t0Hash
    const isDirectT0Row = cmFormers?.seedRow != null && cmFormers?.seedRootRow != null && t0RowHash != null && srrHash === t0RowHash

    // Validate a `T_1+` certified module checker (`SeedCertDirect` or `SeedCertWrap`) by checking
    // its soundness theorem directly under the pinned `T_0` root (`core/kernel.lock.json`).
    type ValidatedSeedCert = {
      checkerTree: Tree
      checkerHash: string
      rootLockHash: string
      certChain: string[]
      handlerStack?: HandlerStackProvenance
      cacheRoots: Tree[]
    }
    const validateSeedCert = (certTree: Tree, label: string, depthLeft = 16): ValidatedSeedCert => {
      if (!cmFormers || (!isDirectT0Eff && !isDirectT0) || !locks || !elab.cs.classify || !elab.cs.equal) {
        throw new Error(`${label}: seed_cert requires pinned T_0 root (core/kernel.lock.json)`)
      }
      const piT = cmFormers.piFn, eqT = cmFormers.eqFn, anyT = cmFormers.anyFn, boolT = cmFormers.boolFn
      const condT = cmFormers.condFn, isLeafT = cmFormers.isLeafFn
      if (
        !piT || !eqT || !anyT || !boolT || !condT || !isLeafT ||
        sessionHashTree(elab.cs, piT) !== locks.defs.Pi ||
        sessionHashTree(elab.cs, eqT) !== locks.defs.Eq ||
        sessionHashTree(elab.cs, anyT) !== locks.defs.Any ||
        sessionHashTree(elab.cs, boolT) !== locks.defs.Bool ||
        sessionHashTree(elab.cs, condT) !== locks.defs.cond ||
        sessionHashTree(elab.cs, isLeafT) !== locks.defs.is_leaf
      ) {
        throw new Error(`${label}: seed_cert rejected — Pi/Eq/Any/Bool do not match pinned core/kernel.lock.json`)
      }
      const cTop = elab.cs.classify(certTree)
      if (cTop.tag !== "fork") throw new Error(`${label}: malformed seed_cert (expected tagged fork)`)
      const isDirectTag = elab.cs.equal(cTop.left, stringToTree("SeedCertDirect"))
      const isWrapTag = elab.cs.equal(cTop.left, stringToTree("SeedCertWrap"))
      if (!isDirectTag && !isWrapTag) {
        throw new Error(`${label}: malformed seed_cert (expected 'SeedCertDirect' or 'SeedCertWrap')`)
      }
      const p1 = elab.cs.classify(cTop.right)
      if (p1.tag !== "fork") throw new Error(`${label}: malformed seed_cert payload`)
      const parentRef = p1.left
      const p2 = elab.cs.classify(p1.right)
      if (p2.tag !== "fork") throw new Error(`${label}: malformed seed_cert (expected (fn, proof))`)
      const fnTree = p2.left
      const proofTree = p2.right

      // Resolve parent checker back to a pinned T_0 root.
      // Never consult unpinned `cmFormers.seedRoot` (`b_check_module`): under `isDirectT0Eff`,
      // synthesize the parent checker directly from pure tree-calculus `triage`, pinned
      // `check_module_eff` (`cmFormers.seedEffRoot`), and a lockfile-pinned handler stack.
      const buildPinnedEffParentChecker = (
        stackTree: Tree,
        rowTree: Tree,
        depthTree: Tree,
        fuelTree: Tree,
      ): Tree => {
        const leafT = elab.cs.leaf()
        const falseT = elab.cs.stem(leafT)
        const litT = (t: Tree): Cir => ({ tag: "lit", t })
        const eVar: Cir = { tag: "var", name: "__entries" }
        const cVar: Cir = { tag: "var", name: "__c" }
        const onLeaf = litT(falseT)
        const onStem: Cir = {
          tag: "lam",
          x: "__c",
          body: cap(cap(cap(litT(cmFormers!.seedEffRoot!), litT(stackTree)), eVar), cVar),
        }
        const onFork: Cir = {
          tag: "lam",
          x: "_l",
          body: { tag: "lam", x: "_r", body: litT(falseT) },
        }
        const certOptCir = cap(cap(cap(cap(litT(cmFormers!.seedCertGen!), litT(rowTree)), litT(depthTree)), litT(fuelTree)), eVar)
        const triageHead = cap(cap(litT(leafT), cap(cap(litT(leafT), onLeaf), onStem)), onFork)
        return cirToTree(eliminateLams({ tag: "lam", x: "__entries", body: cap(triageHead, certOptCir) }))
      }
      const pr = elab.cs.classify(parentRef)
      if (pr.tag !== "fork") throw new Error(`${label}: malformed seed_cert parentRef`)
      let parentChecker: Tree
      let parentChain: string[]
      let rootLockHash: string
      const extraRoots: Tree[] = [certTree, fnTree, proofTree]
      if (elab.cs.equal(pr.left, stringToTree("T0"))) {
        const df = elab.cs.classify(pr.right)
        if (df.tag !== "fork") throw new Error(`${label}: malformed ParentT0(depth, fuel)`)
        if (isDirectT0Eff) {
          const rowFullTree = cmFormers.rowFull
          if (!rowFullTree || sessionHashTree(elab.cs, rowFullTree) !== locks.defs.ROW_FULL) {
            throw new Error(`${label}: ParentT0 rejected — ROW_FULL does not match pinned core/kernel.lock.json`)
          }
          let hFullTree: Tree | null = effPinnedStack?.name === "H_FULL" ? effStackTree : null
          if (!hFullTree && cmFormers.seedStackOfRow && sessionHashTree(elab.cs, cmFormers.seedStackOfRow) === locks.defs.stack_of_row) {
            const candidate = vApply(cmFormers.seedStackOfRow, rowFullTree)
            if (sessionHashTree(elab.cs, candidate) === locks.stacks.H_FULL?.sha256) hFullTree = candidate
          }
          if (!hFullTree) {
            throw new Error(`${label}: ParentT0 rejected — H_FULL handler stack does not match pinned core/kernel.lock.json`)
          }
          parentChecker = buildPinnedEffParentChecker(hFullTree, rowFullTree, df.left, df.right)
          extraRoots.push(df.left, df.right, rowFullTree, hFullTree, parentChecker)
        } else if (isDirectT0) {
          parentChecker = vApply(vApply(cmFormers.seedRoot!, df.left), df.right)
          extraRoots.push(df.left, df.right, parentChecker)
        } else {
          throw new Error(`${label}: ParentT0 requires pinned T_0 root (core/kernel.lock.json)`)
        }
        parentChain = [locks.rootSha256]
        rootLockHash = locks.rootSha256
      } else if (elab.cs.equal(pr.left, stringToTree("T0Row"))) {
        const rdf = elab.cs.classify(pr.right)
        if (rdf.tag !== "fork") throw new Error(`${label}: malformed ParentT0Row(row, depth, fuel)`)
        const df = elab.cs.classify(rdf.right)
        if (df.tag !== "fork") throw new Error(`${label}: malformed ParentT0Row(row, depth, fuel)`)
        if (isDirectT0Eff) {
          if (!cmFormers.seedStackOfRow || sessionHashTree(elab.cs, cmFormers.seedStackOfRow) !== locks.defs.stack_of_row) {
            throw new Error(`${label}: ParentT0Row requires pinned stack_of_row in scope`)
          }
          const rowStackTree = vApply(cmFormers.seedStackOfRow, rdf.left)
          const rowStackHash = sessionHashTree(elab.cs, rowStackTree)
          let rowStackProv = rowStackHash ? resolvePinnedHandlerStack(rowStackHash) : null
          if (!rowStackProv && rowStackHash) {
            const capIndices: number[] = []
            let cur: Tree = rdf.left
            for (let i = 0; i < 32; i++) {
              const cls = elab.cs.classify?.(cur)
              if (!cls || cls.tag !== "fork") break
              const hCls = elab.cs.classify?.(cls.left)
              if (hCls && hCls.tag === "fork") {
                const tag = decodeSmallNat(elab.cs, hCls.left, -1, 16)
                if (tag >= 0) capIndices.push(tag)
              }
              cur = cls.right
            }
            rowStackProv = resolveCustomRowHandlerStack(rowStackHash, capIndices)
          }
          if (!rowStackProv) {
            throw new Error(`${label}: ParentT0Row rejected — row did not resolve to a pinned handler stack`)
          }
          parentChecker = buildPinnedEffParentChecker(rowStackTree, rdf.left, df.left, df.right)
          extraRoots.push(rdf.left, df.left, df.right, rowStackTree, parentChecker)
        } else if (isDirectT0Row) {
          parentChecker = vApply(vApply(vApply(cmFormers.seedRootRow!, rdf.left), df.left), df.right)
          extraRoots.push(rdf.left, df.left, df.right, parentChecker)
        } else {
          throw new Error(`${label}: ParentT0Row requires pinned T_0 root and stack_of_row`)
        }
        parentChain = [locks.rootSha256]
        rootLockHash = locks.rootSha256
      } else if (elab.cs.equal(pr.left, stringToTree("Cert"))) {
        if (depthLeft <= 0) throw new Error(`${label}: seed_cert chain exceeded maximum depth`)
        const parentRes = validateSeedCert(pr.right, label, depthLeft - 1)
        parentChecker = parentRes.checkerTree
        parentChain = parentRes.certChain
        rootLockHash = parentRes.rootLockHash
        extraRoots.push(...parentRes.cacheRoots)
      } else {
        throw new Error(`${label}: unknown seed_cert parentRef tag (expected T0, T0Row, or Cert)`)
      }

      // Build exact soundness types using the pinned core formers (`Pi`, `Eq`, `Any`, `Bool`, `true = leaf`).
      const lit = (t: Tree): Cir => ({ tag: "lit", t })
      const leafCir: Cir = lit(elab.cs.leaf())
      const mkPi = (dom: Cir, x: string, cod: Cir): Cir => cap(cap(lit(piT), dom), { tag: "lam", x, body: cod })
      const mkFn = (dom: Cir, cod: Cir): Cir => mkPi(dom, "_u", cod)
      const mkEq = (a: Cir, b: Cir): Cir => cap(cap(lit(eqT), a), b)
      const anyToBool = mkFn(lit(anyT), lit(boolT))

      let checkerTy: Tree
      let soundTy: Tree
      let checkerTree: Tree
      if (isDirectTag) {
        checkerTy = cirToTree(eliminateLams(anyToBool))
        const eVar: Cir = { tag: "var", name: "__entries" }
        const hVar: Cir = { tag: "var", name: "__e" }
        const deferredCod = cap(
          cap(
            cap(cap(lit(condT), cap(lit(isLeafT), hVar)), {
              tag: "lam",
              x: "__entries",
              body: mkEq(cap(lit(parentChecker), eVar), leafCir),
            }),
            { tag: "lam", x: "__entries", body: lit(anyT) },
          ),
          eVar,
        )
        const soundCir = mkPi(
          lit(anyT),
          "__entries",
          mkPi(mkEq(cap(lit(fnTree), eVar), leafCir), "__e", deferredCod),
        )
        soundTy = cirToTree(eliminateLams(soundCir))
        checkerTree = fnTree
      } else {
        checkerTy = cirToTree(eliminateLams(mkFn(anyToBool, anyToBool)))
        const pVar: Cir = { tag: "var", name: "__P" }
        const eVar: Cir = { tag: "var", name: "__entries" }
        const soundCir = mkPi(
          anyToBool,
          "__P",
          mkPi(
            lit(anyT),
            "__entries",
            mkFn(
              mkEq(cap(cap(lit(fnTree), pVar), eVar), leafCir),
              mkEq(cap(pVar, eVar), leafCir),
            ),
          ),
        )
        soundTy = cirToTree(eliminateLams(soundCir))
        checkerTree = vApply(fnTree, parentChecker)
      }

      // Verify `(checkerTy, fnTree)` and `(soundTy, proofTree)` directly under pinned `T_0` (`check_module_eff`).
      const okTT = elab.cs.leaf()
      const certDepthN = Math.max(cmFormers.seedDepth ? decodeSmallNat(elab.cs, cmFormers.seedDepth, 5) : 5, 5)
      const certFuelN = Math.max(cmFormers.seedFuel ? decodeSmallNat(elab.cs, cmFormers.seedFuel, 16384) : 16384, 16384)
      const certDTree = encodeSmallNat(elab.cs, certDepthN)
      const certFTree = encodeSmallNat(elab.cs, certFuelN)
      const certEntries = elab.cs.fork(
        elab.cs.fork(stringToTree("checker"), elab.cs.fork(checkerTy, fnTree)),
        elab.cs.fork(elab.cs.fork(stringToTree("sound"), elab.cs.fork(soundTy, proofTree)), okTT),
      )
      const verifyChecker = isDirectT0Eff ? cmFormers.seedEffRoot! : cmFormers.seedRoot!
      const verifyArgs = isDirectT0Eff
        ? elab.cs.fork(effStackTree!, elab.cs.fork(certDTree, certFTree))
        : elab.cs.fork(certDTree, certFTree)
      const certVKey = computeVerifyKey(elab.cs, verifyChecker, verifyArgs, certEntries, okTT)
      const certCacheHit = certVKey ? lookupVerifyCache(certVKey.verifyKey, undefined, { replay: verifyReplay }) : null
      if (!certCacheHit) {
        const res = isDirectT0Eff
          ? verifyViaEffRoot(cmFormers!, effStackTree!, cmFormers.rowFull ?? elab.cs.fork(okTT, elab.cs.fork(okTT, okTT)), certDTree, certFTree, certEntries, okTT)
          : vApply(vApply(vApply(cmFormers.seedRoot!, certDTree), certFTree), certEntries)
        if (!elab.cs.equal(res, okTT)) {
          throw new Error(`${label}: seed_cert soundness proof rejected by pinned T_0 root`)
        }
        if (certVKey) {
          recordVerifyCache(certVKey.verifyKey, buildVerificationReceipt({
            verifyKey: certVKey.verifyKey,
            checkerHash: certVKey.checkerHash,
            typListHash: certVKey.typListHash,
            recordValHash: certVKey.recordValHash,
            okTTHash: certVKey.okTTHash,
            tier: "t0-root",
            rootLockHash: locks.rootSha256,
            certChain: [locks.rootSha256],
            ...(effPinnedStack ? { handlerStack: effPinnedStack } : {}),
            replay: {
              kind: isDirectT0Eff ? "t0-eff" : "t0-direct",
              depth: certDepthN,
              fuel: certFuelN,
              ...(effPinnedStack ? { handlerStack: effPinnedStack } : {}),
              certChain: [locks.rootSha256],
            },
          }))
        }
        extraRoots.push(certDTree, certFTree, certEntries, res)
      }
      const certHash = sessionHashTree(elab.cs, certTree)!
      const checkerHash = sessionHashTree(elab.cs, checkerTree)!
      extraRoots.push(checkerTree)
      return {
        checkerTree,
        checkerHash,
        rootLockHash,
        certChain: [...parentChain, certHash, checkerHash],
        ...(effPinnedStack ? { handlerStack: effPinnedStack } : {}),
        cacheRoots: extraRoots,
      }
    }

    let validatedCert: ValidatedSeedCert | null = null
    if (!raw && cmFormers?.seedCert != null) {
      validatedCert = validateSeedCert(cmFormers.seedCert, `module ${abs}`)
    }
    const rowAppliedHash = isDirectT0Row
      ? sessionHashTree(elab.cs, vApply(cmFormers!.seedRootRow!, cmFormers!.seedRow!))
      : null
    const currentCheckerHash: string | null = (!raw && cmFormers)
      ? (validatedCert ? validatedCert.checkerHash
        : isDirectT0Eff ? effPinnedStack!.stackHash
        : isDirectT0Row ? rowAppliedHash
        : isDirectT0 ? srHash!
        : sessionHashTree(elab.cs, cmFormers.checkModule))
      : null
    let moduleProvenance: ProvenanceRecord | null = null
    if (!raw && cmFormers) {
      if (validatedCert) {
        moduleProvenance = {
          tier: "t1-certified",
          certChain: validatedCert.certChain,
          rootLockHash: validatedCert.rootLockHash,
        }
      } else if (isDirectT0Eff) {
        const cgh = sessionHashTree(elab.cs, cmFormers.seedCertGen!) ?? undefined
        moduleProvenance = {
          tier: "t0-root",
          certChain: linked ? [effRootHash!, locks!.defs.check_mod, effPinnedStack!.stackHash] : [effRootHash!, effPinnedStack!.stackHash],
          rootLockHash: effRootHash!,
          handlerStack: effPinnedStack!,
          ...(cgh ? { certGeneratorHash: cgh } : {}),
        }
      } else if (isDirectT0Row) {
        moduleProvenance = { tier: "t0-root", certChain: [srrHash!], rootLockHash: srrHash! }
      } else if (isDirectT0) {
        moduleProvenance = { tier: "t0-root", certChain: [srHash!], rootLockHash: srHash! }
      } else {
        const prov = currentCheckerHash ? classifyProvenance(currentCheckerHash) : { tier: "unverified" as ProvenanceTier }
        moduleProvenance = {
          tier: prov.tier,
          certChain: prov.certChain ?? [],
          ...(prov.rootLockHash ? { rootLockHash: prov.rootLockHash } : {}),
        }
      }
    }
    if (!raw && !cmFormers) {
      const hasAnnotatedItems =
        fieldTypes.some(Boolean) ||
        letAnns.length > 0 ||
        (ctx.givenChecks?.length ?? 0) > 0 ||
        activeItems.some(it => it.tag === "declare" && it.type != null)
      if (hasAnnotatedItems && !allowUnverified) {
        throw new Error(
          `unverified annotated module ${abs}: module has type annotations without 'check_module' in scope. ` +
          `Open a verified surface (e.g. 'open use "surface.disp"'), import with 'use raw', ` +
          `or opt out explicitly with --allow-unverified / DISP_ALLOW_UNVERIFIED=1.`,
        )
      }
    }
    if (!raw && cmFormers && (linked || !verSet.has(verKey)) && !scheduledForVerification.has(verKey)) {
      const typEntries: Tree[] = []
      const checkedEntries: { name: string; ty: Tree; val: Tree; proof?: Tree }[] = []
      const batchNames: string[] = [], batchTrees: Tree[] = []
      const usedBatch = new Set<string>()
      // Prepend filled `given` checks (promoted kernel) so earlier givens verify in order
      // and promote as certified lemmas for later givens, laws, and module exports.
      for (const g of ctx.givenChecks ?? []) {
        let gn = `given '${g.name}'`
        for (let k = 2; usedBatch.has(gn); k++) gn = `given '${g.name}'__${k}`
        usedBatch.add(gn)
        batchNames.push(gn)
        batchTrees.push(g.val)
        typEntries.push(elab.cs.fork(stringToTree(gn), g.ty))
        checkedEntries.push({ name: gn, ty: g.ty, val: g.val })
      }
      for (const name of fieldNames) usedBatch.add(name)
      // Checked block-let annotations join the same batch as pseudo-entries
      // (names uniquified against exports; the values are NOT exported).
      // Legacy record checkers expect private entries after the exported fields.
      let nextPrivate = 0
      for (let i = 0; i <= fieldNames.length; i++) {
        while (nextPrivate < letAnns.length && (i === fieldNames.length || (linked && letAnns[nextPrivate].before <= i))) {
          const a = letAnns[nextPrivate++]
          let n = a.name
          for (let k = 2; usedBatch.has(n); k++) n = `${a.name}__${k}`
          usedBatch.add(n)
          batchNames.push(n)
          batchTrees.push(a.val)
          typEntries.push(elab.cs.fork(stringToTree(n), a.ty))
          checkedEntries.push({ name: n, ty: a.ty, val: a.val, ...(a.proof ? { proof: a.proof } : {}) })
        }
        if (i === fieldNames.length) break
        const checkVal = fieldTrees[i]
        batchNames.push(fieldNames[i])
        batchTrees.push(checkVal)
        const alreadyVerified = currentCheckerHash != null && fieldVerifiedBy[i] === currentCheckerHash
        if (fieldTypes[i] && (!alreadyVerified || cmFormers.typeWorld != null)) {
          typEntries.push(elab.cs.fork(stringToTree(fieldNames[i]), fieldTypes[i]!))
          checkedEntries.push({ name: fieldNames[i], ty: fieldTypes[i]!, val: checkVal, ...(fieldProofTrees[i] ? { proof: fieldProofTrees[i]! } : {}) })
        }
      }
      // If the module's scope sets `type_world` (via `elab_settings` or binding),
      // validate every declared annotation's type `T` against `type_world` before
      // checking value inhabitation.
      if (cmFormers.typeWorld && checkedEntries.length > 0) {
        const tw = cmFormers.typeWorld
        const origEntries = checkedEntries.slice()
        const worldTypEntries: Tree[] = []
        const worldChecked: { name: string; ty: Tree; val: Tree }[] = []
        for (const e of origEntries) {
          if (/ \(type\)(?:__\d+)?$/.test(e.name)) continue
          let wn = `${e.name} (type)`
          for (let k = 2; usedBatch.has(wn); k++) wn = `${e.name} (type)__${k}`
          usedBatch.add(wn)
          batchNames.push(wn)
          batchTrees.push(e.ty)
          worldTypEntries.push(elab.cs.fork(stringToTree(wn), tw))
          worldChecked.push({ name: wn, ty: tw, val: e.ty })
        }
        typEntries.unshift(...worldTypEntries)
        checkedEntries.unshift(...worldChecked)
      }
      if (typEntries.length > 0) {
        const consList = (xs: Tree[]): Tree => xs.reduceRight<Tree>((acc, h) => elab.cs.fork(h, acc), elab.cs.leaf())
        const label = `module ${abs}`
        const decodeRowFlags = (rowT: Tree): { pi: boolean; univ: boolean; w: boolean } | undefined => {
          if (!elab.cs.classify) return undefined
          const c1 = elab.cs.classify(rowT)
          if (c1.tag !== "fork") return undefined
          const c2 = elab.cs.classify(c1.right)
          if (c2.tag !== "fork") return undefined
          return {
            pi: elab.cs.classify(c1.left).tag === "leaf",
            univ: elab.cs.classify(c2.left).tag === "leaf",
            w: elab.cs.classify(c2.right).tag === "leaf",
          }
        }
        const runDirectScoped = (
          runEntry: (singleList: Tree) => Tree,
          runFull: () => Tree,
          okTT: Tree,
        ): Tree => {
          const scoped = elab.cs as Session<Tree> & { beginScope?(): void; endScope?(keep: Tree[]): void; stats?(): { nodes?: number; free?: number } }
          const profileVerify = process.env.DISP_PROFILE_VERIFY === "1"
          if (!lazyVerify && scoped.beginScope && scoped.endScope && scoped.stats) {
            const liveNodes = () => {
              const st = scoped.stats!()
              return (st.nodes ?? 0) - (st.free ?? 0)
            }
            const RECLAIM_DELTA = 10_000_000
            let scopeLive = liveNodes()
            let verdict: Tree = okTT
            scoped.beginScope()
            try {
              for (let idx = 0; idx < checkedEntries.length; idx++) {
                const e = checkedEntries[idx]!
                const t0 = profileVerify ? performance.now() : 0
                const single = elab.cs.fork(elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val)), okTT)
                const ev = runEntry(single)
                const ok = elab.cs.equal!(ev, okTT)
                const curLive = liveNodes()
                const reclaimed = ok && idx + 1 < checkedEntries.length && (curLive - scopeLive) >= RECLAIM_DELTA
                if (reclaimed) {
                  clearSessionHashMemo(elab.cs)
                  scoped.endScope([ev])
                  scoped.beginScope()
                  scopeLive = liveNodes()
                }
                if (profileVerify) {
                  const after = reclaimed ? scopeLive : curLive
                  process.stderr.write(`[verify] ${((performance.now() - t0) / 1000).toFixed(2)}s ${abs.split("/").pop()}:${e.name} (${ok ? "ok" : "FAIL"}, live=${(after / 1e6).toFixed(1)}M${reclaimed ? ", reclaimed" : ""})\n`)
                }
                if (!ok) {
                  verdict = ev
                  break
                }
              }
            } finally {
              clearSessionHashMemo(elab.cs)
              scoped.endScope([verdict])
            }
            return verdict
          }
          return runFull()
        }

        if (validatedCert) {
          // Unforgeable `T_1+` certified checker dispatch: soundness proof was verified under pinned `T_0`.
          const seedEntries = consList(checkedEntries.map(e =>
            elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val))))
          const okTT = elab.cs.leaf()
          const vKey = computeVerifyKey(elab.cs, validatedCert.checkerTree, okTT, seedEntries, okTT)
          const cached = vKey ? lookupVerifyCache(vKey.verifyKey, undefined, { replay: verifyReplay }) : null
          if (vKey && cached && cached.tier === "t1-certified") {
            verSet.add(verKey)
            recordSessionProvenance(elab.cs, {
              label,
              tier: "t1-certified",
              checkerHash: validatedCert.checkerHash,
              verifyKey: vKey.verifyKey,
              fromCache: true,
              certChain: validatedCert.certChain,
              provenance: { tier: "t1-certified", certChain: validatedCert.certChain, rootLockHash: validatedCert.rootLockHash },
            })
          } else {
            const verdict = vApply(validatedCert.checkerTree, seedEntries)
            const ck = validatedCert.checkerTree
            pendingVerifications.push({
              label, verdict, okTT, markKey: verKey, markSet: verSet,
              entries: checkedEntries, formers: cmFormers,
              directOne: (one) => elab.cs.apply(ck, one, B()),
              verifyKey: vKey, provenanceTier: "t1-certified",
              rootLockHash: validatedCert.rootLockHash,
              certChain: validatedCert.certChain,
              replay: { kind: "t1-certified", certChain: validatedCert.certChain },
              cacheRoots: [...validatedCert.cacheRoots, seedEntries, verdict],
            })
            scheduledForVerification.add(verKey)
          }
        } else if (isDirectT0Eff) {
          // Unforgeable direct `T_0` algebraic-effect dispatch:
          //   1. UNTRUSTED cert-generator (`seed_cert_gen`) synthesizes `(name, (T, (v, pf)))`
          //   2. PINNED `T_0` kernel (`check_module_eff` + pinned `effPinnedStack`) verifies every `pf`!
          const depthN = cmFormers.seedDepth ? decodeSmallNat(elab.cs, cmFormers.seedDepth, 5) : 5
          const fuelN = cmFormers.seedFuel ? decodeSmallNat(elab.cs, cmFormers.seedFuel, 16384) : 16384
          const dTree = encodeSmallNat(elab.cs, depthN)
          const fTree = encodeSmallNat(elab.cs, fuelN)
          const okTT = elab.cs.leaf()
          const rowTree = cmFormers.seedRow ?? cmFormers.rowFull ?? elab.cs.fork(okTT, elab.cs.fork(okTT, okTT))
          const seedEntries = consList(checkedEntries.map(e =>
            elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val))))
          const explicitProofs = checkedEntries.map(e => e.proof)
          const hasExplicitProofs = explicitProofs.some(p => p != null)
          const proofHintTree = hasExplicitProofs
            ? consList(explicitProofs.map(p => (p != null ? elab.cs.stem(p) : okTT)))
            : null
          const argsTree = proofHintTree != null
            ? elab.cs.fork(effStackTree!, elab.cs.fork(elab.cs.fork(dTree, fTree), proofHintTree))
            : elab.cs.fork(effStackTree!, elab.cs.fork(dTree, fTree))
          const edges = linked ? importEdges(imports) : okTT
          const chain = linked ? [effRootHash!, locks!.defs.check_mod, effPinnedStack!.stackHash] : [effRootHash!, effPinnedStack!.stackHash]
          const vKey = computeVerifyKey(elab.cs, linked ? modRoot! : cmFormers.seedEffRoot!,
            linked ? elab.cs.fork(rowTree, elab.cs.fork(edges, argsTree)) : argsTree, seedEntries, okTT)
          const failedSearch = new Set<number>()
          const cert = linked ? moduleCertificate(elab.cs, label) : undefined
          const verify = () => verifyViaEffRoot(cmFormers!, effStackTree!, rowTree, dTree, fTree, seedEntries, okTT,
            explicitProofs, checkedEntries, cert && {
              edges, save: cert.save,
              fail(i) { failedSearch.add(i); cert.fail(checkedEntries[i]!.name) },
            })
          if (cert) {
            const certificate = cert.get
            for (const [index, e] of checkedEntries.entries()) {
              const i = fieldNames.indexOf(e.name)
              if (i < 0 || fieldTypes[i] !== e.ty || fieldTrees[i] !== e.val) continue
              // Unfolding an export can call earlier public definitions in its body.
              // Only select those exact bindings from this same certificate.
              const uses: number[] = []
              for (const [name, tree] of ctx.localRefs?.get(e.name) ?? []) {
                const j = fieldNames.indexOf(name)
                const dep = fieldExports[j]
                if (dep?.certificate === certificate && fieldTrees[j] === tree) uses.push(dep.index)
              }
              fieldExports[i] = { certificate, index, ...(uses.length && { uses }) }
            }
          }
          const certGenHash = sessionHashTree(elab.cs, cmFormers.seedCertGen!) ?? undefined
          const cached = vKey ? lookupVerifyCache(vKey.verifyKey, undefined, { replay: verifyReplay }) : null
          if (vKey && cached && cached.tier === "t0-root") {
            if (cert) {
              cert.defer(verify)
              registerVerifiedRoots(elab.cs, [edges, seedEntries, rowTree, dTree, fTree, modRoot!, effStackTree!,
                cmFormers.seedCertGen!, ...(cmFormers.seedImportGen ? [cmFormers.seedImportGen] : []),
                ...(proofHintTree ? [proofHintTree] : [])])
            }
            verSet.add(verKey)
            recordSessionProvenance(elab.cs, {
              label, tier: "t0-root", checkerHash: vKey.checkerHash, verifyKey: vKey.verifyKey, fromCache: true,
              certChain: chain,
              handlerStack: effPinnedStack!,
              certGeneratorHash: certGenHash,
              provenance: {
                tier: "t0-root",
                certChain: chain,
                rootLockHash: effRootHash!,
                handlerStack: effPinnedStack!,
                ...(certGenHash ? { certGeneratorHash: certGenHash } : {}),
              },
            })
          } else {
            const stTree = effStackTree!
            const verdict = verify()
            const entryByName = new Map(checkedEntries.map(e => [e.name, e]))
            pendingVerifications.push({
              label, verdict, okTT, markKey: verKey, markSet: verSet,
              entries: checkedEntries, formers: cmFormers, failedSearch,
              directOne: (one) => {
                if (hasExplicitProofs) {
                  const oc = elab.cs.classify?.(one)
                  const hd = oc?.tag === "fork" ? elab.cs.classify?.(oc.left) : undefined
                  if (hd?.tag === "fork") {
                    for (const [nm, ent] of entryByName) {
                      if (ent.proof != null && elab.cs.equal!(hd.left, stringToTree(nm))) {
                        return vApply(vApply(vApply(cmFormers!.seedEffRoot!, stTree), one), elab.cs.fork(ent.proof, okTT))
                      }
                    }
                  }
                }
                return verifyViaEffRoot(cmFormers!, stTree, rowTree, dTree, fTree, one, okTT)
              },
              verifyKey: vKey, provenanceTier: "t0-root",
              rootLockHash: effRootHash!,
              certChain: chain,
              handlerStack: effPinnedStack!,
              certGeneratorHash: certGenHash,
              replay: {
                kind: "t0-eff",
                depth: depthN,
                fuel: fuelN,
                row: decodeRowFlags(rowTree),
                handlerStack: effPinnedStack!,
                ...(certGenHash ? { certGeneratorHash: certGenHash } : {}),
                certChain: chain,
              },
              cacheRoots: [edges, ...(linked ? [modRoot!] : []), cmFormers.seedEffRoot!, stTree, cmFormers.seedCertGen!, rowTree, dTree, fTree, seedEntries, verdict],
            })
            scheduledForVerification.add(verKey)
          }
        } else if (isDirectT0Row) {
          // Unforgeable direct `T_0` row-gated dispatch: pinned `b_check_module_row` from `core/kernel.lock.json`.
          const depthN = cmFormers.seedDepth ? decodeSmallNat(elab.cs, cmFormers.seedDepth, 6) : 6
          const fuelN = cmFormers.seedFuel ? decodeSmallNat(elab.cs, cmFormers.seedFuel, 512) : 512
          const dTree = encodeSmallNat(elab.cs, depthN)
          const fTree = encodeSmallNat(elab.cs, fuelN)
          const rowTree = cmFormers.seedRow!
          const seedEntries = consList(checkedEntries.map(e =>
            elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val))))
          const okTT = elab.cs.leaf()
          const argsTree = elab.cs.fork(rowTree, elab.cs.fork(dTree, fTree))
          const vKey = computeVerifyKey(elab.cs, cmFormers.seedRootRow!, argsTree, seedEntries, okTT)
          const cached = vKey ? lookupVerifyCache(vKey.verifyKey, undefined, { replay: verifyReplay }) : null
          if (vKey && cached && cached.tier === "t0-root") {
            verSet.add(verKey)
            recordSessionProvenance(elab.cs, {
              label, tier: "t0-root", checkerHash: srrHash!, verifyKey: vKey.verifyKey, fromCache: true, certChain: [srrHash!],
              provenance: { tier: "t0-root", certChain: [srrHash!], rootLockHash: srrHash! },
            })
          } else {
            const s0 = vApply(cmFormers.seedRootRow!, rowTree)
            const s1 = vApply(s0, dTree)
            const s2 = vApply(s1, fTree)
            const verdict = runDirectScoped((single) => vApply(s2, single), () => vApply(s2, seedEntries), okTT)
            const rr = cmFormers.seedRootRow!
            pendingVerifications.push({
              label, verdict, okTT, markKey: verKey, markSet: verSet,
              entries: checkedEntries, formers: cmFormers,
              directOne: (one) => elab.cs.apply(elab.cs.apply(elab.cs.apply(elab.cs.apply(rr, rowTree, B()), dTree, B()), fTree, B()), one, B()),
              verifyKey: vKey, provenanceTier: "t0-root", rootLockHash: srrHash!, certChain: [srrHash!],
              replay: { kind: "t0-row", depth: depthN, fuel: fuelN, row: decodeRowFlags(rowTree), certChain: [srrHash!] },
              cacheRoots: [rr, rowTree, dTree, fTree, seedEntries, s0, s1, s2, verdict],
            })
            scheduledForVerification.add(verKey)
          }
        } else if (isDirectT0) {
          // Unforgeable direct `T_0` dispatch: invoke the exact pinned `b_check_module`
          // tree verified against `core/kernel.lock.json` on the plain `(name, (T, v))` list.
          const depthN = cmFormers.seedDepth ? decodeSmallNat(elab.cs, cmFormers.seedDepth, 6) : 6
          const fuelN = cmFormers.seedFuel ? decodeSmallNat(elab.cs, cmFormers.seedFuel, 512) : 512
          const dTree = encodeSmallNat(elab.cs, depthN)
          const fTree = encodeSmallNat(elab.cs, fuelN)
          const seedEntries = consList(checkedEntries.map(e =>
            elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val))))
          const okTT = elab.cs.leaf()
          const vKey = computeVerifyKey(elab.cs, cmFormers.seedRoot!, elab.cs.fork(dTree, fTree), seedEntries, okTT)
          const cached = vKey ? lookupVerifyCache(vKey.verifyKey, undefined, { replay: verifyReplay }) : null
          if (vKey && cached && cached.tier === "t0-root") {
            verSet.add(verKey)
            recordSessionProvenance(elab.cs, {
              label, tier: "t0-root", checkerHash: srHash!, verifyKey: vKey.verifyKey, fromCache: true, certChain: [srHash!],
              provenance: { tier: "t0-root", certChain: [srHash!], rootLockHash: srHash! },
            })
          } else {
            const s1 = vApply(cmFormers.seedRoot!, dTree)
            const s2 = vApply(s1, fTree)
            const verdict = runDirectScoped((single) => vApply(s2, single), () => vApply(s2, seedEntries), okTT)
            const sr = cmFormers.seedRoot!
            pendingVerifications.push({
              label, verdict, okTT, markKey: verKey, markSet: verSet,
              entries: checkedEntries, formers: cmFormers,
              directOne: (one) => elab.cs.apply(elab.cs.apply(elab.cs.apply(sr, dTree, B()), fTree, B()), one, B()),
              verifyKey: vKey, provenanceTier: "t0-root", rootLockHash: srHash!, certChain: [srHash!],
              replay: { kind: "t0-direct", depth: depthN, fuel: fuelN, certChain: [srHash!] },
              cacheRoots: [sr, dTree, fTree, seedEntries, s1, s2, verdict],
            })
            scheduledForVerification.add(verKey)
          }
        } else {
          const recordVal = elab.cs.apply(elab.cs.apply(cmFormers.mkRecord, consList(batchNames.map(stringToTree)), B()),
                                     consList(batchTrees.map(v => elab.cs.apply(cmFormers.listConst, v, B()))), B())
          const typList = consList(typEntries)
          const okTT = cmFormers.tt
          const vKey = computeVerifyKey(elab.cs, cmFormers.checkModule, typList, recordVal, okTT)
          const prov = vKey ? classifyProvenance(vKey.checkerHash) : { tier: "unverified" as ProvenanceTier }
          if (!isKernelTrusted(prov.tier) && !allowUnverified) {
            const hashPreview = vKey?.checkerHash?.slice(0, 16) ?? "unknown"
            throw new Error(
              `unverified checker provenance for ${label} (checker ${hashPreview}… is not rooted in core/kernel.lock.json). ` +
              `Use a pinned T_0 checker (seed_root/seed_row), supply a certified checker (seed_cert), ` +
              `or opt out explicitly with --allow-unverified / DISP_ALLOW_UNVERIFIED=1.`,
            )
          }
          const cached = vKey ? lookupVerifyCache(vKey.verifyKey, undefined, { replay: verifyReplay }) : null
          if (vKey && cached && cached.tier === prov.tier) {
            verSet.add(verKey)
            const chain = prov.certChain ?? []
            recordSessionProvenance(elab.cs, {
              label, tier: prov.tier, checkerHash: vKey.checkerHash, verifyKey: vKey.verifyKey, fromCache: true, certChain: prov.certChain,
              provenance: { tier: prov.tier, certChain: chain, ...(prov.rootLockHash ? { rootLockHash: prov.rootLockHash } : {}) },
            })
          } else {
            const checkStep1 = vApply(cmFormers.checkModule, typList)
            const verdict = vApply(checkStep1, recordVal)
            pendingVerifications.push({
              label, verdict, okTT, markKey: verKey, markSet: verSet,
              entries: checkedEntries, formers: cmFormers,
              verifyKey: vKey, provenanceTier: prov.tier, rootLockHash: prov.rootLockHash, certChain: prov.certChain,
              replay: { kind: prov.tier === "t0-root" ? "t0-direct" : "unverified", certChain: prov.certChain },
              cacheRoots: [cmFormers.checkModule, typList, checkStep1, recordVal, verdict],
            })
            scheduledForVerification.add(verKey)
          }
        }
      }
    }
    // Church-encode: \sel. sel v1 v2 ... vn
    const n = fieldTrees.length
    if (n === 0) {
      const empty: ScopeEntry = { tree: elab.cs.leaf(), fields: [] }
      modCache.set(cacheKey, empty)
      return empty
    }
    // Build as Cir, then compile
    const selName = "__use_sel"
    let body: Cir = { tag: "var", name: selName }
    for (const ft of fieldTrees) body = cap(body, { tag: "lit", t: ft })
    const cir: Cir = { tag: "lam", x: selName, body }
    const tree = cirToTree(eliminateLams(cir))
    const outVerifiedBy = fieldTypes.map((t, i) => (t != null && !raw && currentCheckerHash != null ? currentCheckerHash : (fieldVerifiedBy[i] ?? null)))
    const record: ScopeEntry = { tree, fields: fieldNames, fieldTrees, fieldTypes, fieldExports, fieldVerifiedBy: outVerifiedBy, fieldTypeExprs, fieldAliasExprs, fieldGuards, fieldCerts, fieldParams, fieldMethods, fieldVariants }
    modCache.set(cacheKey, record)
    if (options.graphStore && !abstract && elab.cs.classify) {
      const store = options.graphStore
      const cs = elab.cs
      const saveFillSig = graphFillSig ?? ""
      const saveCheckerHash = currentCheckerHash
      const saveProvenance = moduleProvenance
      // Defer persisting into GraphStore until ALL pendingVerifications succeed so
      // ill-typed/rejected modules are NEVER cached as valid snapshots!
      pendingGraphSaves.push(() => {
        // An edit during elaboration must never attach an old proof to new sources.
        if (JSON.stringify(graphImports) !== JSON.stringify(computeTransitiveImportHashes(abs, rawSrc))) return
        saveModuleSnapshot(store, cs, {
          absPath: abs,
          sourceText: rawSrc,
          importElabIds: graphImports,
          frontendName: childFrontend.name,
          raw,
          fillSignature: saveFillSig,
          entry: record,
          verifiedCheckerHash: saveCheckerHash,
          provenance: saveProvenance,
        })
      })
    }
    return record
  }

  function recordItem(
    kind: "let" | "test" | "open" | "field" | "given",
    name?: string,
    testIndex?: number,
    extra?: { line?: number; endLine?: number; tree?: Tree; arity?: number },
  ): void {
    options.onItem?.({
      kind,
      name,
      testIndex,
      sourcePath: sourceStack[sourceStack.length - 1],
      depth: sourceStack.length - 1,
      line: extra?.line,
      endLine: extra?.endLine,
      tree: extra?.tree,
      arity: extra?.arity,
      stats: elab.cs.stats!(),
    })
  }

  // compileParts: compile a binding's value (and annotation) WITHOUT touching scope.
  // The declaration pipeline (declareBinding) decides what actually gets bound — for
  // guarded names the bound tree may differ from the compiled value (the guard's Bind).
  function compileParts(
    _name: string,
    type: unknown | null | undefined,
    body: unknown,
    sinks?: CompileSinks,
    raw = false,
  ): { tree: Tree; type: Tree | null } {
    let tree: Tree, inferredType: Tree | null = null
    const Type = lookupEntry("Type")?.tree
    const env = makeEnv(sinks)

    // `raw` (a `use raw "…"` import) drops annotation *verification*: the
    // declared type is discarded and the body compiled directly. This breaks
    // the bootstrap cycle — a file's own annotations can reference names the
    // file is still defining — at the cost of the module's `typ`.
    const isTypeAlias = type != null && (curFrontend.isTypeUniverseAnnotation?.(type, env) ?? false)
    const canCompileType = type != null && (
      curFrontend.shouldCompileTypeAnnotation
        ? curFrontend.shouldCompileTypeAnnotation(type, env)
        : Boolean(Type || lookupEntry("Pi")?.tree || lookupEntry("check_module")?.tree)
    )
    if (!raw && canCompileType) {
      // Optional `:= auto` hole synthesis: invoked only when `resolveAutoHole` is explicitly provided.
      let effectiveBody = body
      if (
        options.resolveAutoHole &&
        body != null &&
        typeof body === "object" &&
        (body as Expr).tag === "var" &&
        (body as { name?: string }).name === "auto"
      ) {
        const synthesized = options.resolveAutoHole({
          name: _name,
          typeExpr: type as Expr,
          sourcePath: sourceStack[sourceStack.length - 1],
        })
        if (synthesized) effectiveBody = synthesized
      }
      // Build the annotation's type tree; if the annotation is the universe `Type`,
      // compile the body in type mode as well. Verifying the value inhabits the
      // type is the in-language kernel's job, never the host's.
      const type_tree = compileType(type)
      const isUniv = Boolean(Type && elab.cs.equal!(type_tree, Type))
      if (!isUniv) effectiveBody = attachAnnParamTypesMaybe(effectiveBody, type)
      tree = isUniv
        ? compileType(effectiveBody)
        : (options.onCoreExpr ? compileExprWithCir(_name, effectiveBody, sinks) : compileExpr(effectiveBody, sinks))
      inferredType = type_tree
    } else if (raw && isTypeAlias) {
      // Raw load of a `: Type := …` alias: still run type-mode lowering on the body,
      // so a `: Type := <arrow>` alias compiles to the same tree raw or checked.
      tree = compileType(body)
    } else {
      // Untyped, raw value, or no kernel — plain value compilation.
      const effectiveBody = type != null ? attachAnnParamTypesMaybe(body, type) : body
      tree = options.onCoreExpr ? compileExprWithCir(_name, effectiveBody, sinks) : compileExpr(effectiveBody, sinks)
    }
    return { tree, type: inferredType }
  }

  /// Propagate declared `:` / `::` parameter types onto unannotated fat-lambda parameters
  /// (and `fix` self-binders) as compile-time `doc` hints for operator / dot / `?` dispatch.
  function attachAnnParamTypesMaybe(body: unknown, type: unknown): unknown {
    if (!body || typeof body !== "object" || !("tag" in (body as Record<string, unknown>))) return body
    if (!type || typeof type !== "object" || !("tag" in (type as Record<string, unknown>))) return body
    return attachAnnParamTypes(body as Expr, type as Expr)
  }

  // finishDefine: bind a tree in scope with its metadata. `body` is the source
  // expression when the tree came straight from one (fast path / idempotent rebind),
  // else null (a guard-produced tree: record metadata is read off the tree itself and
  // the named-arg signature is dropped).
  function finishDefine(
    name: string,
    tree: Tree,
    typeTree: Tree | null,
    body: unknown | null,
    typeExpr: unknown | null | undefined,
    guard: Tree | undefined,
  ): void {
    // Module metadata propagation (`let m = use "f"`): `open m` and projection
    // on the module's Church-record fallback need the export list. Falls back to
    // reading the field header off the compiled tree, so a binding whose value is
    // a record value is `open`-able and projects at compile time.
    const record = (body != null ? curFrontend.resolveRecord?.(body, makeEnv()) : undefined) ?? recordFieldsFromTree(tree, lookupEntry)
    let params = body != null ? curFrontend.extractParams?.(body, typeExpr ?? null) : undefined
    if (!params && body != null) {
      const expr = body as Expr
      if (expr.tag === "var") params = lookupEntry(expr.name)?.params
      else if (expr.tag === "proj" && expr.target.tag === "var") params = lookupEntry(`${expr.target.name}.${expr.field}`)?.params
    }
    const aliasExpr = extractTypeAliasExpr(name, (typeExpr as Expr | null | undefined) ?? null, body)
    define(name, { tree, type: typeTree, typeExpr: (typeExpr as Expr | null | undefined) ?? null, aliasExpr, fields: record?.fields, fieldTrees: record?.fieldTrees, fieldExports: record?.fieldExports, fieldTypes: record?.fieldTypes, fieldVerifiedBy: record?.fieldVerifiedBy, fieldTypeExprs: record?.fieldTypeExprs, fieldAliasExprs: record?.fieldAliasExprs, fieldGuards: record?.fieldGuards, fieldMethods: record?.fieldMethods, fieldVariants: record?.fieldVariants, params, guard })
  }

  function extractTypeAliasExpr(name: string, typeExpr: Expr | null, body: unknown | null): Expr | null {
    if (!body || typeof body !== "object" || !("tag" in (body as Record<string, unknown>))) return null
    const expr = body as Expr
    if (expr.tag === "var" && expr.name === name) return null
    const isUnivReturn = (ty: Expr | null): boolean => {
      let cur = ty
      while (cur != null && cur.tag === "binder" && !cur.fat) cur = cur.body
      if (!cur || cur.tag !== "var") return false
      return cur.name === "Type" || cur.name === "Type_0" || cur.name === "Type_1" || cur.name === "Type_2"
        || cur.name === "SetType_0" || cur.name === "TotalType_0" || cur.name === "TypeFam"
    }
    if (isUnivReturn(typeExpr)) return expr
    // Also capture unannotated `Refine`/`The`/`Lift` aliases (`let PosNat := Refine(Nat, ...)`, `GeNat := {k} => Refine(Nat, ...)`)
    let inner = expr
    while (inner.tag === "binder" && inner.fat) inner = inner.body
    if (inner.tag === "app") {
      let hd: Expr = inner
      while (hd.tag === "app") hd = hd.f
      if (hd.tag === "var" && (hd.name === "Refine" || hd.name === "The" || hd.name === "Lift" || hd.name === "LiftTo")) {
        return expr
      }
    }
    return null
  }

  function compileBinding(
    name: string,
    type: unknown | null | undefined,
    body: unknown,
    sinks?: CompileSinks,
    raw = false,
    docType?: unknown,
  ): { tree: Tree; type?: Tree | null } {
    const r = compileParts(name, type, body, sinks, raw)
    finishDefine(name, r.tree, r.type, body, type ?? docType, lookupEntry(name)?.guard)
    return r
  }

  // buildBaseRequest: the base request record (`base v` in surface.disp) — public,
  // non-param. Shared by declareBinding (which may wrap it in a head decorator)
  // and the open splice's guard consult. Null when the kernel isn't in scope.
  function buildBaseRequest(valueTree: Tree | null, typeTree: Tree | null, incumbent?: ScopeEntry): Tree | null {
    const S = elab.cs
    const mkr = lookupEntry("make_record")?.tree, lc = lookupEntry("list_const")?.tree
    const ff = lookupEntry("false")?.tree
    if (!mkr || !lc || !ff) return null
    const opt = (x: Tree | null): Tree => (x == null ? S.leaf() : S.stem(x))
    const consList = (xs: Tree[]): Tree => xs.reduceRight<Tree>((acc, h) => S.fork(h, acc), S.leaf())
    const keys = ["value", "ty", "guard", "private", "param"]
    const values = [opt(valueTree), opt(typeTree), S.leaf(), ff, ff]
    // Only the incumbent can authorize a rebind. Give it selected import proofs
    // and preceding local annotations, never assumptions about unchecked values.
    if (incumbent?.guard && referenced) {
      if (incumbent.checkedExport) referenced.add(incumbent.checkedExport)
      const locals = (currentLetAnns ?? []).map(e => S.fork(stringToTree(e.name), S.fork(e.ty, e.val)))
      keys.push("context")
      values.push(S.fork(importEdges(referenced), consList(locals)))
    }
    const names = consList(keys.map(stringToTree))
    const payload = consList(values.map(v => S.apply(lc, v, B())))
    return S.apply(S.apply(mkr, names, B()), payload, B())
  }

  // consultGuardAtOpen: run an incumbent guard against an incoming open field —
  // the same in-language check a declaration runs, with the incoming export as
  // the request value (under license_guard that value is the { new, proof }
  // payload). Throws on rejection; returns the guard's action.
  function consultGuardAtOpen(name: string, guardTree: Tree, oldTree: Tree | undefined, incoming: Tree): { tree?: Tree; guard?: Tree } {
    const S = elab.cs
    const request = buildBaseRequest(incoming, null)
    if (!request)
      throw new Error(`open: '${name}' is guarded — consulting its guard needs the kernel prelude in scope`)
    const oldOpt = oldTree != null ? S.stem(oldTree) : S.leaf()
    const scoped = S as Session<Tree> & { beginScope?(): void; endScope?(keep: Tree[]): void }
    let gOld: Tree = oldOpt
    let answer: Tree = oldOpt
    if (scoped.beginScope && scoped.endScope) {
      scoped.beginScope()
      try {
        gOld = S.apply(guardTree, oldOpt, B())
        answer = S.apply(gOld, request, B())
      } finally {
        clearSessionHashMemo(S)
        scoped.endScope([gOld, answer])
      }
    } else {
      gOld = S.apply(guardTree, oldOpt, B())
      answer = S.apply(gOld, request, B())
    }
    const top = S.classify!(answer)
    if (top.tag !== "fork" || !S.equal!(top.left, stringToTree("Ok")))
      throw new Error(`open: rebind of '${name}' rejected by its guard`)
    registerVerifiedRoots(S, [guardTree, oldOpt, gOld, request, answer])
    const act = S.classify!(top.right)
    if (act.tag !== "fork")
      throw new Error(`open: rebind of '${name}': guard returned a malformed action`)
    if (S.equal!(act.left, stringToTree("Bind"))) return { tree: act.right }
    if (S.equal!(act.left, stringToTree("Install"))) return { guard: act.right }
    if (S.equal!(act.left, stringToTree("Both"))) {
      const p = S.classify!(act.right)
      if (p.tag !== "fork")
        throw new Error(`open: rebind of '${name}': guard returned a malformed Both action`)
      return { tree: p.left, guard: p.right }
    }
    throw new Error(`open: rebind of '${name}': guard returned an unknown action`)
  }

  // declareBinding: the declaration pipeline (the declaration protocol; SYNTAX.typ
  // § record members, vocabulary in surface.disp). Fast path = the pre-guard behavior, taken when there is no head (or
  // the head is the pristine/unbound `let` decorator), no installed guard on the
  // name, and the ambient default_guard is pristine (or the kernel isn't loaded
  // yet). Slow path builds the request record, applies the head decorator, consults
  // the incumbent guard, and applies its GuardAction.
  function declareBinding(
    name: string,
    typeE: unknown | null | undefined,
    valueE: unknown | null,
    headE: unknown | undefined,
    headName: string | undefined,
    sinks: CompileSinks,
    raw: boolean,
    docE?: unknown,
  ): { pushDef: boolean; tree?: Tree; type?: Tree | null; guard?: Tree; viaFast: boolean; priv?: boolean; cert?: LicenseCert } {
    const S = elab.cs
    const existing = lookupEntry(name)
    const letHeaded = headName === "let"
    const dg = lookupEntry("default_guard")?.tree
    const ambientShadowed = dg != null && !isPristineVocab(S, "default_guard", dg)
    // A `let` head fast-paths while it means a library decorator verbatim: unbound
    // (bootstrap fallback of identical semantics) or tree-identical to some kernel's
    // registered `let`. A shadowed `let` falls through to the slow path, where the
    // head compiles to the shadowing decorator and actually runs.
    const letTree = letHeaded ? lookupEntry("let")?.tree : undefined
    const letPristine = letHeaded && (letTree == null || isPristineVocab(S, "let", letTree))
    if ((raw || ((!headE || letPristine) && !existing?.guard && !ambientShadowed)) && valueE != null) {
      // Fast path. (The parser guarantees headless declarations carry a value;
      // a valueless decorated declaration always consults, below.)
      const r = compileBinding(name, typeE, valueE, sinks, raw, docE)
      return { pushDef: true, tree: r.tree, type: r.type, guard: existing?.guard, viaFast: true, priv: letHeaded || undefined }
    }
    // Slow path: compile the pieces.
    let valueTree: Tree | null = null
    let typeTree: Tree | null = null
    if (valueE != null) {
      const p = compileParts(name, typeE, valueE, sinks, raw)
      valueTree = p.tree
      typeTree = p.type
    } else if (typeE != null) {
      typeTree = compileType(typeE)
    }
    // Rebinds inherit the incumbent's contract: an un-annotated declaration on an
    // already-bound name carries the existing type in its request, and onto the new
    // Def, which re-verifies the incoming tree at it. Custom request decorators may
    // inspect that inherited annotation when choosing a policy.
    if (typeTree == null && existing?.type != null) typeTree = existing.type
    // Idempotence: a headless, tree-identical rebind changes nothing — no consultation.
    if (!headE && valueTree != null && existing?.tree != null && S.equal!(existing.tree, valueTree)) {
      finishDefine(name, valueTree, typeTree, valueE, typeE ?? null, existing.guard)
      return { pushDef: true, tree: valueTree, type: typeTree, guard: existing.guard, viaFast: false }
    }
    const tt = lookupEntry("true")?.tree
    const g = existing?.guard ?? dg
    // The base request is public and non-param (`private := false; param := false`),
    // matching `base(v)` in surface.disp; privacy and param are the head's job (the
    // `let` and `given` decorators set them).
    const base = buildBaseRequest(valueTree, typeTree, existing)
    if (!tt || !g || base == null)
      throw new Error(`declaration of '${name}': guarded declarations need the kernel prelude in scope`)
    let request = base
    if (headE !== undefined) {
      const headTree = compileExpr(headE, sinks)
      request = S.apply(headTree, request, B())
    }
    // Privacy is declarer intent, so it is read off the FINAL request (a head like
    // `let` may set it), not off the guard's answer. Read through the scope's own
    // `field` so any kernel's record dialect works (the live kernel's field is the
    // acc-application, so this is behavior-identical there); acc stays the fallback.
    const fieldT = lookupEntry("field")?.tree
    const readReq = (n: string): Tree =>
      fieldT ? S.apply(S.apply(fieldT, request, B()), stringToTree(n), B()) : S.apply(request, accTree(n), B())
    const privTree = readReq("private")
    const isPrivate = S.equal!(privTree, tt)
    // A param request arriving through a CUSTOM decorator: dynamic givens are
    // unsupported — fills resolve against the syntactic pre-scan (modscan.ts).
    const paramTree = readReq("param")
    if (S.equal!(paramTree, tt))
      throw new Error(`declaration of '${name}': the decorator produced a param (given) request — dynamic givens are unsupported; declare with a literal 'given' head`)
    const oldOpt = existing?.tree != null ? S.stem(existing.tree) : S.leaf()
    const scoped = S as Session<Tree> & { beginScope?(): void; endScope?(keep: Tree[]): void }
    let gOld: Tree = oldOpt
    let answer: Tree = oldOpt
    if (scoped.beginScope && scoped.endScope) {
      scoped.beginScope()
      try {
        gOld = S.apply(g, oldOpt, B())
        answer = S.apply(gOld, request, B())
      } finally {
        clearSessionHashMemo(S)
        scoped.endScope([gOld, answer])
      }
    } else {
      gOld = S.apply(g, oldOpt, B())
      answer = S.apply(gOld, request, B())
    }
    const top = S.classify!(answer)
    if (top.tag !== "fork" || !S.equal!(top.left, stringToTree("Ok")))
      throw new Error(`declaration of '${name}': rejected by its guard`)
    if (existing?.tree != null) registerVerifiedRoots(S, [g, oldOpt, gOld, request, answer])
    const act = S.classify!(top.right)
    if (act.tag !== "fork")
      throw new Error(`declaration of '${name}': guard returned a malformed action`)
    // A guard-approved rebind gets a driver-stamped cert: (old tree, approved
    // request value). The open splice uses these stamps to reconcile a licensed
    // export with the original it replaced (licensed-collision rules below).
    const stamp = (bound: Tree): LicenseCert | undefined =>
      existing?.tree != null && valueTree != null && !S.equal!(existing.tree, bound)
        ? { old: existing.tree, payload: valueTree }
        : undefined
    if (S.equal!(act.left, stringToTree("Bind"))) {
      const cert = stamp(act.right)
      finishDefine(name, act.right, typeTree, null, typeE ?? null, existing?.guard)
      if (cert) define(name, { ...lookupEntry(name)!, cert })
      return { pushDef: true, tree: act.right, type: typeTree, guard: existing?.guard, viaFast: false, priv: isPrivate, cert }
    }
    if (S.equal!(act.left, stringToTree("Install"))) {
      define(name, { ...(existing ?? {}), guard: act.right })
      return { pushDef: false, guard: act.right, viaFast: false }
    }
    if (S.equal!(act.left, stringToTree("Both"))) {
      const p = S.classify!(act.right)
      if (p.tag !== "fork")
        throw new Error(`declaration of '${name}': guard returned a malformed Both action`)
      const cert = stamp(p.left)
      finishDefine(name, p.left, typeTree, null, typeE ?? null, p.right)
      if (cert) define(name, { ...lookupEntry(name)!, cert })
      return { pushDef: true, tree: p.left, type: typeTree, guard: p.right, viaFast: false, priv: isPrivate, cert }
    }
    throw new Error(`declaration of '${name}': guard returned an unknown action`)
  }

  // Build a CompileSinks for the given target/decl array. Tests emitted by
  // inline recValue blocks (`{ ... test x = y ... }`) flow through this
  // sink — they're pushed into the same `target` array as top-level tests
  // and reported via recordItem so --stats-detail sees them.
  function makeSinks(target: Decl[], raw?: boolean): CompileSinks {
    return {
      raw,
      recordTest(lhs, rhs) {
        compiledTestIndex++
        target.push({ kind: "Test", lhs, rhs })
        recordItem("test", undefined, compiledTestIndex)
      },
      recordOpen() { recordItem("open") },
      // Raw loads drop annotations by design, so no ann sink there.
      ...(raw ? {} : { recordAnn(name: string, ty: Tree, val: Tree) { currentLetAnns?.push({ name, ty, val, before: target.filter(d => d.kind === "Def").length }) } }),
    }
  }

  // handleGiven: a module dependency declaration (MODULES.md). Not a bind request —
  // a binder introduction the driver interprets directly: bind the fill (explicit
  // beats default; raw binds nothing for a missing one), and schedule the well-typed-
  // linking check `param_apply T fill` into the deferred batch (skipped raw, and
  // gradual when the kernel is not in this module's scope, like annotations).
  function handleGiven(it: Extract<CoreItem<any>, { tag: "declare" }>, sinks: CompileSinks, ctx: FileCtx): void {
    if (ctx.isRoot)
      throw new Error(`given '${it.name}': the root module cannot declare dependencies (givens are filled at a use site)`)
    if (ctx.givenSeen.has(it.name))
      throw new Error(`given '${it.name}': duplicate dependency`)
    ctx.givenSeen.add(it.name)
    if (stack[stack.length - 1].has(it.name))
      throw new Error(`given '${it.name}': the name is already bound in this module`)
    if (lookupEntry(it.name)?.guard)
      throw new Error(`given '${it.name}': collides with a guarded name`)
    if (it.type == null && !ctx.raw)
      throw new Error(`given '${it.name}': a dependency needs a type annotation`)
    // Abstract mode (the functor face): no fill — bind the given to a FRESH minted
    // hyp of its declared type. The type compiles in the scope so far, so a later
    // given's annotation may use earlier hyps (dependent givens); a SELF-typed
    // given (`given Type : Type`) cannot compile without its fill and lands in the
    // face-build fallback error. Hyp id = pair(<abs path>, <ordinal string>) —
    // collision-proof against user smallint ids and walker mints.
    if (ctx.abstract) {
      const typeTree = compileType(it.type!)
      const makeHyp = lookupEntry("make_hyp")?.tree
      if (makeHyp == null)
        throw new Error(`given '${it.name}': 'make_hyp' is not in scope (open the kernel prelude before the givens)`)
      const id = elab.cs.fork(stringToTree(ctx.abs ?? "?"), stringToTree(String(ctx.givenHyps!.length)))
      const hyp = elab.cs.apply(elab.cs.apply(makeHyp, typeTree, B()), id, B())
      define(it.name, { tree: hyp, type: typeTree })
      ctx.givenHyps!.push({ name: it.name, type: typeTree, hyp })
      return
    }
    let fill = ctx.fills.get(it.name)
    let fillEntry: ScopeEntry | undefined = ctx.fillEntries?.get(it.name)
    if (fill == null && it.value != null) {
      fill = compileExpr(it.value, sinks) // the default, in module scope (raw included: defaults are values)
      const rec = curFrontend.resolveRecord?.(it.value, makeEnv(sinks))
      if (rec) fillEntry = { ...rec, tree: fill }
    }
    if (fill == null) {
      if (!ctx.raw) throw new Error(`given '${it.name}': unfilled`) // pre-checked in resolveUse; defensive
      // Raw, no fill, no default: bind NOTHING. The dependency is simply not in
      // scope (fills are explicit; nothing flows implicitly) — a value that
      // references it errors as unbound, attributed to this file.
      return
    }
    const baseEntry: ScopeEntry = fillEntry
      ? { ...fillEntry, tree: fill, typeExpr: (it.type as Expr | null | undefined) ?? null }
      : { tree: fill, typeExpr: (it.type as Expr | null | undefined) ?? null }
    // The fill binds BEFORE the annotation compiles, so a given's type may reference
    // the given itself (the self-typed universe dependency `given Type : Type`
    // checks the fill against itself, which is R6) as well as earlier givens.
    define(it.name, baseEntry)
    const typeTree = !ctx.raw && it.type != null ? compileType(it.type) : null
    if (typeTree != null) define(it.name, { ...baseEntry, type: typeTree })
    if (!ctx.raw && typeTree != null) {
      // Legacy `param_apply` given-check fast path is only allowed under explicit
      // `--allow-unverified` when no pinned `seed_eff_root` is in scope (archived live-kernel tests).
      // All normal/verified modules route `given` checks into `ctx.givenChecks` -> pinned `check_module_eff`.
      const seff = sugarTree(lookupEntry, "seed_eff_root")
      const hasPinnedEff = seff != null && trustedEffRootHash() != null && sessionHashTree(elab.cs, seff) === trustedEffRootHash()
      const pa = (allowUnverified && !hasPinnedEff) ? lookupEntry("param_apply")?.tree : undefined
      const ok = pa ? lookupEntry("Ok")?.tree : undefined
      const tt = pa ? lookupEntry("true")?.tree : undefined
      if (pa && ok && tt) {
        const pa1 = vApply(pa, typeTree)
        const verdict = vApply(pa1, fill)
        pendingVerifications.push({
          label: `given '${it.name}' of ${ctx.abs}`,
          verdict,
          okTT: elab.cs.apply(ok, tt, B()),
          cacheRoots: [pa, typeTree, pa1, fill, verdict],
        })
      } else {
        ctx.givenChecks?.push({ name: it.name, ty: typeTree, val: fill })
      }
    }
  }

  function runItem(it: CoreItem<any>, target: Decl[], isExport: boolean, ctx: FileCtx): void {
    const sinks = makeSinks(target, ctx.raw)
    const raw = ctx.raw
    switch (it.tag) {
      case "declare": {
        // A `given`-headed declaration is a module dependency, interpreted by the
        // driver while `given` is unbound or pristine; a shadowed `given` falls
        // through to the request machinery, where a param request is rejected.
        if (it.headName === "given") {
          const g = lookupEntry("given")?.tree
          if (g == null || isPristineVocab(elab.cs, "given", g)) {
            handleGiven(it, sinks, ctx)
            recordItem("given", it.name)
            return
          }
        }
        if (ctx.localRefs && it.type != null) sinks.localRefs = new Map()
        const r = declareBinding(it.name, it.type, it.value, it.head, it.headName, sinks, raw, it.docType)
        if (sinks.localRefs && !r.priv) ctx.localRefs!.set(it.name, sinks.localRefs)
        sinks.localRefs = undefined
        const proofTree = (!raw && it.proof != null && r.type != null) ? compileExpr(it.proof, sinks) : undefined
        if (!raw && r.priv && r.pushDef && r.type != null && r.tree != null) {
          currentLetAnns?.push({ name: it.name, ty: r.type, val: r.tree, proof: proofTree, before: target.filter(d => d.kind === "Def").length })
        }
        if (r.pushDef && !r.priv) {
          // Redefinition of an exported field is guard-mediated (a rebind): the final
          // binding wins. An UNGUARDED (fast-path) duplicate is still the old accident
          // error, relocated here from the parser (the parser can't see guards).
          const idx = target.findIndex(d => d.kind === "Def" && d.name === it.name)
          const declTypeExpr = ((it.type ?? it.docType) as Expr | null | undefined) ?? null
          const declAliasExpr = lookupEntry(it.name)?.aliasExpr ?? null
          const decl: Decl = { kind: "Def", name: it.name, tree: r.tree!, ...(proofTree != null ? { proofTree } : {}), type: r.type, typeExpr: declTypeExpr, aliasExpr: declAliasExpr, guard: r.guard ?? null, cert: r.cert ?? null, params: lookupEntry(it.name)?.params }
          if (idx >= 0) {
            const prev = target[idx] as Extract<Decl, { kind: "Def" }>
            if (r.viaFast && !(prev.type == null && decl.type != null && elab.cs.equal!(prev.tree, r.tree!)))
              throw new Error(`duplicate exported field '${it.name}'`)
            // A rebind without its own annotation keeps the name's contract: the
            // original Def's type survives (and re-verifies against the new tree).
            target[idx] = { ...decl, type: decl.type ?? prev.type, typeExpr: decl.typeExpr ?? prev.typeExpr, aliasExpr: decl.aliasExpr ?? prev.aliasExpr }
          } else target.push(decl)
        }
        // Register a standard native's canonical tree id with the runtime fast-path on
        // first definition (also when bound privately via `let`).
        if (NATIVE_ALIASES[it.name] && r.pushDef && r.tree != null) elab.cs.recognizeNative?.(NATIVE_ALIASES[it.name], r.tree)
        // The declaration protocol's vocabulary, registered per MODULE (state.ts):
        // a session can hold several kernels, so each one's definition is pristine
        // and only a ROOT-file binding of these names counts as a shadow.
        if (!ctx.isRoot && r.tree != null && VOCAB_NAMES.has(it.name)) registerVocab(elab.cs, it.name, r.tree)
        const arity = lookupEntry(it.name)?.params?.length ?? curFrontend.declaredArity?.(it.value, it.type, it.docType)
        recordItem(it.headName === "let" ? "let" : "field", it.name, undefined, { line: it.line, endLine: it.endLine, tree: r.tree ?? undefined, arity })
        curFrontend.onDeclared?.(it, {
          pushed: r.pushDef,
          raw,
          exposeLocals: !!options.exposeLocals,
          env: makeEnv(sinks),
          define,
          declareValue: (name, value) => declareBinding(name, null, value, undefined, undefined, sinks, raw),
          emitDef: (name, tree, type = null, guard = null) => target.push({ kind: "Def", name, tree, type, guard }),
          recordFieldItem: (name, tree) => recordItem("field", name, undefined, { tree }),
        })
        return
      }
      case "test": {
        // Abstract mode compiles no equations: tests are instantiation-time
        // obligations (they discharge per fill), and with givens bound to hyps a
        // saturated lhs would reduce symbolically at compile time for no value.
        if (ctx.abstract) return
        compiledTestIndex++
        const lhsE = curFrontend.preprocessTestLhs ? curFrontend.preprocessTestLhs(it.lhs, makeEnv(sinks)) : it.lhs
        if (options.onTestCall) {
          try {
            let callE: Expr = lhsE
            // Unwrap `tree_eq(call, expected)` when `test a == b` is written as a boolean test
            if (callE.tag === "app" && callE.f.tag === "app" && callE.f.f.tag === "var" &&
                (callE.f.f.name === "tree_eq" || callE.f.f.name.endsWith("tree_eq"))) {
              callE = callE.f.x
            }
            const argExprs: Expr[] = []
            while (callE.tag === "app") {
              argExprs.push(callE.x)
              callE = callE.f
            }
            argExprs.reverse()
            if (argExprs.length > 0) {
              const fnName =
                callE.tag === "var" ? callE.name
                  : callE.tag === "proj" && callE.target.tag === "var" ? `${callE.target.name}.${callE.field}`
                  : null
              if (fnName && !fnName.startsWith("__") && !fnName.startsWith("$")) {
                const argTrees = argExprs.map(a => compileExpr(a, sinks))
                options.onTestCall(fnName, argTrees)
              }
            }
          } catch {}
        }
        target.push({
          kind: "Test",
          lhs: compileExpr(lhsE, sinks),
          rhs: compileExpr(it.rhs, sinks),
          line: it.line,
          endLine: it.endLine,
        })
        recordItem("test", undefined, compiledTestIndex, { line: it.line, endLine: it.endLine })
        return
      }
      case "open": {
        // Abstract mode: `open <given>` on a RECORD-typed given splices the fields
        // as sanctioned projections of the hyp — `hyp (acc name)` runs hyp_reduce
        // through the record type's respond, yielding a field-typed extension
        // neutral.
        if (ctx.abstract) {
          const absOpen = curFrontend.openAbstractGiven?.(it.expr, ctx.givens)
          if (absOpen) {
            const g = ctx.givenHyps?.find(h => h.name === absOpen.name)
            if (g) {
              for (const f of absOpen.fields)
                define(f, { tree: elab.cs.apply(g.hyp, accTree(f), B()) })
              recordItem("open")
              return
            }
          }
        }
        const record = curFrontend.resolveRecord?.(it.expr, makeEnv(sinks))
          ?? recordFieldsFromTree(compileExpr(it.expr, sinks), lookupEntry)
        if (!record || record.fields.length === 0)
          throw new Error("open: expression has no known record fields")
        const tree = record.fieldTrees ? undefined : compileExpr(it.expr, sinks)
        const n = record.fields.length
        for (let i = 0; i < n; i++) {
          const fieldTree = record.fieldTrees ? record.fieldTrees[i] : elab.cs.apply(tree!, accTree(record.fields[i]), B())
          const name = record.fields[i]
          const fieldType = record.fieldTypes?.[i] ?? null
          const fieldTypeExpr = record.fieldTypeExprs?.[i] ?? null
          const fieldAliasExpr = record.fieldAliasExprs?.[i] ?? null
          const inGuard = record.fieldGuards?.[i] ?? undefined
          const inCert = record.fieldCerts?.[i] ?? undefined
          const inParams = record.fieldParams?.[i]
          const inVerifiedBy = record.fieldVerifiedBy?.[i] ?? null
          // Licensed-collision resolution. Certs are DRIVER-STAMPED: written only by
          // this driver on a successful guard consult in this session, never read from
          // module-declared data — so rules (2)/(3) are the driver consulting its own
          // memo, and rule (4) runs the incumbent's guard right here. An import still
          // cannot silently shadow anything: unguarded conflicts stay hard errors.
          const stripAsNode = (t: Tree): Tree => {
            const asApply = lookupEntry("as_apply")?.tree ?? lookupEntry("b_as_apply")?.tree ?? sessionAsApply.get(elab.cs)
            if (!asApply || !elab.cs.classify) return t
            const asHead = elab.cs.stem(asApply)
            const memo = new Map<Tree, Tree>()
            type Frame =
              | { node: Tree; tag: "visit" }
              | { node: Tree; tag: "stem"; child: Tree }
              | { node: Tree; tag: "fork"; left: Tree; right: Tree }
              | { node: Tree; tag: "as"; inner: Tree }
            const work: Frame[] = [{ node: t, tag: "visit" }]
            while (work.length > 0) {
              const f = work.pop()!
              if (f.tag === "visit") {
                if (memo.has(f.node)) continue
                const c = elab.cs.classify!(f.node)
                if (c.tag === "leaf") {
                  memo.set(f.node, f.node)
                } else if (c.tag === "stem") {
                  work.push({ node: f.node, tag: "stem", child: c.child })
                  if (!memo.has(c.child)) work.push({ node: c.child, tag: "visit" })
                } else {
                  if (elab.cs.equal!(c.left, asHead)) {
                    const rc = elab.cs.classify!(c.right)
                    if (rc.tag === "fork" && elab.cs.classify!(rc.left).tag === "leaf") {
                      const pc = elab.cs.classify!(rc.right)
                      if (pc.tag === "fork") {
                        work.push({ node: f.node, tag: "as", inner: pc.right })
                        if (!memo.has(pc.right)) work.push({ node: pc.right, tag: "visit" })
                        continue
                      }
                    }
                  }
                  work.push({ node: f.node, tag: "fork", left: c.left, right: c.right })
                  if (!memo.has(c.right)) work.push({ node: c.right, tag: "visit" })
                  if (!memo.has(c.left)) work.push({ node: c.left, tag: "visit" })
                }
              } else if (f.tag === "stem") {
                const sc = memo.get(f.child)!
                memo.set(f.node, elab.cs.equal!(sc, f.child) ? f.node : elab.cs.stem(sc))
              } else if (f.tag === "as") {
                memo.set(f.node, memo.get(f.inner)!)
              } else {
                const sl = memo.get(f.left)!
                const sr = memo.get(f.right)!
                memo.set(f.node, (elab.cs.equal!(sl, f.left) && elab.cs.equal!(sr, f.right)) ? f.node : elab.cs.fork(sl, sr))
              }
            }
            return memo.get(t)!
          }
          const collide = (incumbent: ScopeEntry): boolean => {
            const adoptMeta = () => {
              const fm = record.fieldMethods?.[i]
              if (fm) registerField(fm.type, fm.field, fm.fieldType, fm.fullType)
              const fv = record.fieldVariants?.[i]
              if (fv) registerVariant(fv.enumType, fv.tag, fv.fieldTypes, fv.tagTree)
            }
            // (1) same tree — dedupe, but ADOPT a late-arriving guard/cert (an
            //     owner's policy travels with its export; the dedupe must not
            //     strip it, or open order would decide whether a name is owned).
            if (incumbent.tree != null && elab.cs.equal!(incumbent.tree, fieldTree)) {
              adoptMeta()
              const evidence = incumbent.checkedExport ?? (incumbent.type == null || incumbent.type === fieldType ? record.fieldExports?.[i] : undefined)
              if (evidence !== incumbent.checkedExport || (inGuard && !incumbent.guard) || (inCert && !incumbent.cert) || (fieldTypeExpr && !incumbent.typeExpr) || (fieldAliasExpr && !incumbent.aliasExpr) || (fieldType && !incumbent.type) || (inParams && !incumbent.params)) {
                const mergedGuard = incumbent.guard ?? inGuard
                const mergedCert = incumbent.cert ?? inCert
                const mergedType = incumbent.type ?? fieldType
                const mergedTypeExpr = incumbent.typeExpr ?? fieldTypeExpr
                const mergedAliasExpr = incumbent.aliasExpr ?? fieldAliasExpr
                const mergedParams = incumbent.params ?? inParams
                define(name, { ...incumbent, checkedExport: evidence, type: mergedType, guard: mergedGuard, cert: mergedCert, typeExpr: mergedTypeExpr, aliasExpr: mergedAliasExpr, params: mergedParams })
                const idx = target.findIndex(d => d.kind === "Def" && d.name === name)
                if (idx >= 0) {
                  const prev = target[idx] as Extract<Decl, { kind: "Def" }>
                  // A raw open can precede its checked owner in a barrel. The
                  // checker stamp belongs to the same (type, value) as its proof.
                  // Legacy bootstrap opens supply local annotation metadata
                  // without exporting a checked claim for the raw declaration.
                  const verifiedBy = evidence && mergedType === fieldType ? prev.verifiedBy ?? inVerifiedBy : prev.verifiedBy
                  target[idx] = { ...prev, verifiedBy, checkedExport: evidence, type: evidence ? mergedType : prev.type, guard: prev.guard ?? mergedGuard ?? null, cert: prev.cert ?? mergedCert ?? null, typeExpr: prev.typeExpr ?? mergedTypeExpr ?? null, aliasExpr: prev.aliasExpr ?? mergedAliasExpr ?? null, params: prev.params ?? mergedParams }
                }
              }
              return true
            }
            // (1b) raw <-> checked reconciliation for unified modules: inline `(e : T)`
            //      erases under `use raw` and compiles to `as(T, e)` under `use`. When
            //      two trees are identical modulo `as(T, e)` cuts, prefer the checked /
            //      cut-bearing copy and keep guards/certs intact.
            if (incumbent.tree) {
              const incStripped = stripAsNode(incumbent.tree)
              const inStripped = stripAsNode(fieldTree)
              if (elab.cs.equal!(incStripped, inStripped)) {
                adoptMeta()
                const incHasAs = !elab.cs.equal!(incStripped, incumbent.tree)
                const inHasAs = !elab.cs.equal!(inStripped, fieldTree)
                const upgrade = !incumbent.guard && ((fieldType != null && incumbent.type == null) || (inHasAs && !incHasAs))
                if (upgrade) {
                  const mergedParams = inParams ?? incumbent.params
                  define(name, { ...incumbent, checkedExport: record.fieldExports?.[i], tree: fieldTree, type: fieldType ?? incumbent.type, guard: inGuard ?? incumbent.guard, cert: inCert ?? incumbent.cert, typeExpr: fieldTypeExpr ?? incumbent.typeExpr, params: mergedParams })
                  const idx = target.findIndex(d => d.kind === "Def" && d.name === name)
                  if (idx >= 0) {
                    const prev = target[idx] as Extract<Decl, { kind: "Def" }>
                    target[idx] = { ...prev, verifiedBy: inVerifiedBy, checkedExport: record.fieldExports?.[i], tree: fieldTree, type: record.fieldExports?.[i] ? fieldType : prev.type, guard: inGuard ?? prev.guard ?? null, cert: inCert ?? prev.cert ?? null, typeExpr: fieldTypeExpr ?? prev.typeExpr ?? null, params: mergedParams }
                  }
                } else if ((fieldTypeExpr && !incumbent.typeExpr) || (inParams && !incumbent.params)) {
                  const mergedTypeExpr = incumbent.typeExpr ?? fieldTypeExpr
                  const mergedParams = incumbent.params ?? inParams
                  define(name, { ...incumbent, typeExpr: mergedTypeExpr, params: mergedParams })
                }
                return true
              }
            }
            // (2) the incumbent was licensed over exactly this incoming tree (the
            //     kernel original arriving after the optimized module) — keep it.
            if (incumbent.tree && incumbent.cert && elab.cs.equal!(incumbent.cert.old, fieldTree)) return true
            // (3) the incoming export was licensed over exactly the incumbent tree
            //     (the optimized module arriving after the kernel) — the licensed
            //     upgrade replaces the original, stamps and guard riding along;
            //     an already-pushed re-export (a barrel's, or an own field) follows.
            if (incumbent.tree && inCert && elab.cs.equal!(inCert.old, incumbent.tree)) {
              define(name, { tree: fieldTree, type: fieldType ?? incumbent.type, typeExpr: fieldTypeExpr ?? incumbent.typeExpr, guard: inGuard, cert: inCert })
              const idx = target.findIndex(d => d.kind === "Def" && d.name === name)
              if (idx >= 0) {
                const prev = target[idx] as Extract<Decl, { kind: "Def" }>
                target[idx] = { kind: "Def", name, tree: fieldTree, type: fieldType ?? prev.type, typeExpr: fieldTypeExpr ?? prev.typeExpr, guard: inGuard ?? null, cert: inCert }
              }
              return true
            }
            // (4) the opener owns the name — consult the incumbent guard with the
            //     incoming value as the request (under license_guard: a { new, proof }
            //     payload). On Bind the rebind also updates this file's export.
            if (incumbent.guard) {
              const r = consultGuardAtOpen(name, incumbent.guard, incumbent.tree, fieldTree)
              const newGuard = r.guard ?? incumbent.guard
              if (r.tree != null) {
                const cert = incumbent.tree != null && !elab.cs.equal!(incumbent.tree, r.tree)
                  ? { old: incumbent.tree, payload: fieldTree }
                  : undefined
                define(name, { ...incumbent, tree: r.tree, guard: newGuard, cert })
                const idx = target.findIndex(d => d.kind === "Def" && d.name === name)
                if (idx >= 0) {
                  const prev = target[idx] as Extract<Decl, { kind: "Def" }>
                  target[idx] = { kind: "Def", name, tree: r.tree, type: prev.type, typeExpr: prev.typeExpr, guard: newGuard, cert: cert ?? null }
                }
              } else define(name, { ...incumbent, guard: newGuard })
              return true
            }
            return false
          }
          const existing = stack[stack.length - 1].get(name)
          if (existing) {
            if (!collide(existing)) throw new Error(`open: name '${name}' already in scope with different value`)
            continue
          }
          // A guarded binding in an OUTER frame may not be silently shadowed by an
          // import: the same licensed rules apply, else the rebind must be explicit.
          const outer = lookupEntry(name)
          if (outer?.guard && !(outer.tree != null && elab.cs.equal!(outer.tree, fieldTree))) {
            if (!collide(outer)) throw new Error(`open: '${name}' is guarded; rebind it explicitly through its guard`)
            continue
          }
          const fieldMethod = record.fieldMethods?.[i]
          if (fieldMethod) registerField(fieldMethod.type, fieldMethod.field, fieldMethod.fieldType, fieldMethod.fullType)
          const fieldVariant = record.fieldVariants?.[i]
          if (fieldVariant) registerVariant(fieldVariant.enumType, fieldVariant.tag, fieldVariant.fieldTypes, fieldVariant.tagTree)
          define(name, { tree: fieldTree, type: fieldType, typeExpr: fieldTypeExpr, aliasExpr: fieldAliasExpr, guard: inGuard, cert: inCert, params: inParams, checkedExport: record.fieldExports?.[i] })
          if (isExport) {
            // Barrel re-export: guard, cert, and checker hash ride along, so an owned/licensed
            // name keeps its policy and skips re-checking only under the same checker.
            target.push({ kind: "Def", name, tree: fieldTree, type: fieldType, typeExpr: fieldTypeExpr, aliasExpr: fieldAliasExpr, guard: inGuard ?? null, cert: inCert ?? null, params: inParams, variant: fieldVariant ?? null, verifiedBy: inVerifiedBy, checkedExport: record.fieldExports?.[i] })
          }
        }
        recordItem("open")
        return
      }
      case "export": {
        const record = curFrontend.resolveRecord?.(it.expr, makeEnv(sinks))
          ?? recordFieldsFromTree(compileExpr(it.expr, sinks), lookupEntry)
        if (!record || record.fields.length === 0)
          throw new Error("export: expression did not evaluate to a non-empty declaration bundle or record")
        // Optional AST hint extraction: if a native bundle call like `enum_for("Machine", Machine, [variant("Run", [Pair(Tree, Tree), List(MFrame)])])`
        // passed real type trees (so runtime Variant metadata has null descriptors), recover the field type Exprs from the call AST for dot-dispatch.
        const variantAstHints = extractVariantAstHints(it.expr as Expr)
        const { types: recordFieldAstHints, defaults: recordFieldDefaults } = extractRecordFieldAstHints(it.expr as Expr)
        const recordOwnerType = record.fieldMethods?.find(m => m != null)?.type ?? null
        const tree = record.fieldTrees ? undefined : compileExpr(it.expr, sinks)
        const n = record.fields.length
        for (let i = 0; i < n; i++) {
          const fieldTree = record.fieldTrees ? record.fieldTrees[i] : elab.cs.apply(tree!, accTree(record.fields[i]), B())
          const name = record.fields[i]
          const fieldType = raw ? null : (record.fieldTypes?.[i] ?? null)
          const fieldGuard = raw ? null : (record.fieldGuards?.[i] ?? null)
          let fieldTypeExpr = record.fieldTypeExprs?.[i] ?? null
          const rawParams = record.fieldParams?.[i]
          const fieldVariant = record.fieldVariants?.[i]
          const fieldParams = rawParams?.map(p => ({ name: p.name, default: p.default ?? (fieldVariant ? null : recordFieldDefaults.get(p.name)) ?? null }))
          const fieldMethod = record.fieldMethods?.[i]
          if (fieldMethod) {
            const hintedRet = fieldMethod.fieldType ?? recordFieldAstHints.get(fieldMethod.field) ?? null
            const recvExpr: Expr = { tag: "var", name: fieldMethod.type }
            const fullTy = fieldMethod.fullType
              ?? (hintedRet ? { tag: "binder", fat: false, params: [{ name: null, type: recvExpr }], body: hintedRet } : null)
            registerField(fieldMethod.type, fieldMethod.field, hintedRet, fullTy)
            if (fieldTypeExpr == null && fullTy != null) fieldTypeExpr = fullTy
          } else if (fieldParams && fieldTypeExpr == null && recordOwnerType && !fieldVariant) {
            const retTy: Expr = { tag: "var", name: recordOwnerType }
            fieldTypeExpr = fieldParams.length === 0
              ? retTy
              : { tag: "binder", fat: false, params: fieldParams.map(p => ({ name: p.name, type: recordFieldAstHints.get(p.name) ?? null })), body: retTy }
          }
          if (fieldVariant) {
            const hinted = variantAstHints.get(fieldVariant.tag)
            const fieldTypes = fieldVariant.fieldTypes.map((ft, k) => ft ?? hinted?.[k] ?? null)
            registerVariant(fieldVariant.enumType, fieldVariant.tag, fieldTypes, fieldVariant.tagTree)
            if (fieldTypeExpr == null) {
              const retTy: Expr = { tag: "var", name: fieldVariant.enumType }
              fieldTypeExpr = fieldTypes.length === 0
                ? retTy
                : { tag: "binder", fat: false, params: fieldTypes.map((ft, k) => ({ name: fieldParams?.[k]?.name ?? `_${k}`, type: ft })), body: retTy }
            }
          }
          const existing = stack[stack.length - 1].get(name)
          if (existing?.tree && !elab.cs.equal!(existing.tree, fieldTree)) {
            throw new Error(`export: duplicate exported field '${name}' with different value`)
          }
          define(name, {
            tree: fieldTree,
            type: fieldType ?? existing?.type ?? null,
            typeExpr: fieldTypeExpr ?? existing?.typeExpr ?? null,
            guard: fieldGuard ?? existing?.guard,
            cert: existing?.cert,
            params: fieldParams ?? existing?.params,
          })
          const idx = target.findIndex(d => d.kind === "Def" && d.name === name)
          const decl: Decl = {
            kind: "Def",
            name,
            tree: fieldTree,
            type: fieldType,
            typeExpr: fieldTypeExpr,
            guard: fieldGuard,
            cert: null,
            params: fieldParams,
            variant: fieldVariant ?? null,
          }
          if (idx >= 0) {
            const prev = target[idx] as Extract<Decl, { kind: "Def" }>
            if (!elab.cs.equal!(prev.tree, fieldTree)) throw new Error(`duplicate exported field '${name}'`)
            target[idx] = {
              ...decl,
              type: decl.type ?? prev.type,
              typeExpr: decl.typeExpr ?? prev.typeExpr,
              guard: decl.guard ?? prev.guard,
              cert: prev.cert,
              params: decl.params ?? prev.params,
            }
          } else {
            target.push(decl)
          }
          if (options.onCoreExpr && fieldVariant && fieldVariant.fieldTypes.length >= 1) {
            const arity = fieldVariant.fieldTypes.length
            const tagLit: CoreExpr = { tag: "lit", t: fieldVariant.tagTree ?? stringToTree(fieldVariant.tag) }
            const leafLit: CoreExpr = { tag: "lit", t: elab.cs.leaf() }
            const mkPair = (l: CoreExpr, r: CoreExpr): CoreExpr => ({
              tag: "app",
              f: { tag: "app", f: leafLit, x: l },
              x: r,
            })
            let payload: CoreExpr = { tag: "var", name: `__v${arity - 1}` }
            for (let k = arity - 2; k >= 0; k--) {
              payload = mkPair({ tag: "var", name: `__v${k}` }, payload)
            }
            let cir: CoreExpr = mkPair(tagLit, payload)
            for (let k = arity - 1; k >= 0; k--) {
              cir = { tag: "lam", x: `__v${k}`, body: cir }
            }
            if (elab.cs.equal!(coreToTree(cir), fieldTree)) {
              options.onCoreExpr({ name, sourcePath: sourceStack[sourceStack.length - 1], tree: fieldTree, cir })
            }
          }
          if (NATIVE_ALIASES[name]) elab.cs.recognizeNative?.(NATIVE_ALIASES[name], fieldTree)
          if (!ctx.isRoot && VOCAB_NAMES.has(name)) registerVocab(elab.cs, name, fieldTree)
          recordItem("field", name, undefined, { line: it.line, endLine: it.endLine, tree: fieldTree })
        }
        return
      }
    }
  }

  const { fe: rootFe, body: rootBody } = resolveHeaderFrontend(src, dirStack[0], curFrontend)
  curFrontend = rootFe
  const rootMod = curFrontend.parse(rootBody, sourceStack[0])
  const rootRaw = Boolean(options.raw)
  const rootItems = rootRaw ? rootMod.items.filter(it => it.raw) : rootMod.items
  const hasFields = rootRaw
    ? rootItems.some(it => (it.tag === "declare" && it.headName !== "let" && it.headName !== "given") || it.tag === "export")
    : rootMod.hasExports
  const rc = { ...rootCtx(), raw: rootRaw }
  const savedRootLetAnns = currentLetAnns
  const rootImports = new Set<CheckedExport>()
  if (options.checkRoot && !rootRaw) {
    currentLetAnns = []
    referenced = rootImports
  }
  let rootLocalCheckModuleOverride = false
  let rootLetAnns: PrivateEntry[] = []
  try {
    for (const it of rootItems) {
      if (it.tag === "declare" && it.name === "check_module") rootLocalCheckModuleOverride = true
      runItem(it, decls, !hasFields, rc)
    }
    if (options.checkRoot && !rootRaw) rootLetAnns = currentLetAnns ?? []
  } finally {
    referenced = undefined
    currentLetAnns = savedRootLetAnns
  }
  if (options.checkRoot && !rootRaw) {
    const rootChecked: { name: string; ty: Tree; val: Tree; proof?: Tree }[] = []
    const seenRoot = new Set<string>()
    let nextPrivate = 0
    const rootDefs = decls.filter(d => d.kind === "Def")
    for (let i = 0; i <= rootDefs.length; i++) {
      while (nextPrivate < rootLetAnns.length && rootLetAnns[nextPrivate].before <= i) {
        const a = rootLetAnns[nextPrivate++]
        let nm = a.name
        for (let k = 2; seenRoot.has(nm); k++) nm = `${a.name}__${k}`
        seenRoot.add(nm)
        rootChecked.push({ name: nm, ty: a.ty, val: a.val, ...(a.proof != null ? { proof: a.proof } : {}) })
      }
      const d = rootDefs[i]
      if (d?.type != null) {
        let nm = d.name
        for (let k = 2; seenRoot.has(nm); k++) nm = `${d.name}__${k}`
        seenRoot.add(nm)
        rootChecked.push({ name: nm, ty: d.type, val: d.tree, ...(d.proofTree != null ? { proof: d.proofTree } : {}) })
      }
    }
    const rootHasUncheckedAnns = rootChecked.length === 0 && rootItems.some(it => it.tag === "declare" && it.type != null)
    if (rootHasUncheckedAnns && !lookupEntry("check_module")?.tree && !allowUnverified) {
      throw new Error(
        `unverified annotated root ${sourceStack[0] ?? "<root>"}: file has type annotations without 'check_module' in scope. ` +
        `Open a verified surface (e.g. 'open use "surface.disp"') or opt out with --allow-unverified.`,
      )
    }
    if (rootChecked.length > 0) {
      const label = `root ${sourceStack[0] ?? "<root>"}`
      const cm = lookupEntry("check_module")?.tree
      const mkr = lookupEntry("make_record")?.tree
      const lc = lookupEntry("list_const")?.tree
      const tt = lookupEntry("true")?.tree
      if (!cm || !mkr || !lc || !tt) {
        if (!allowUnverified) {
          throw new Error(
            `unverified annotated ${label}: file has type annotations without 'check_module' in scope. ` +
            `Open a verified surface (e.g. 'open use "surface.disp"') or opt out with --allow-unverified.`,
          )
        }
      } else {
        const locks = trustedKernelLocks()
        const t0EffHash = trustedEffRootHash()
        const seff = rootLocalCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_eff_root") ?? null)
        const shs = rootLocalCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_handler_stack") ?? null)
        const ssor = rootLocalCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_stack_of_row") ?? null)
        const scg = rootLocalCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_cert_gen") ?? null)
        const srow = rootLocalCheckModuleOverride ? null : (sugarTree(lookupEntry, "seed_row") ?? null)
        const sd = sugarTree(lookupEntry, "seed_depth") ?? null
        const sf = sugarTree(lookupEntry, "seed_fuel") ?? null
        const rowFull = lookupEntry("ROW_FULL")?.tree ?? null
        const effRootHash = seff != null ? sessionHashTree(elab.cs, seff) : null
        let effStackTree: Tree | null = null
        let effPinnedStack: HandlerStackProvenance | null = null
        if (seff != null && t0EffHash != null && effRootHash === t0EffHash) {
          let viaPinnedStackOfRow = false
          if (srow != null && ssor != null && locks && sessionHashTree(elab.cs, ssor) === locks.defs.stack_of_row) {
            effStackTree = vApply(ssor, srow)
            viaPinnedStackOfRow = true
          } else if (shs != null) {
            effStackTree = shs
          }
          if (effStackTree != null) {
            const sHash = sessionHashTree(elab.cs, effStackTree)
            if (sHash) {
              effPinnedStack = resolvePinnedHandlerStack(sHash)
              if (!effPinnedStack && viaPinnedStackOfRow && srow != null) {
                const capIndices: number[] = []
                let cur: Tree = srow
                for (let i = 0; i < 32; i++) {
                  const cls = elab.cs.classify?.(cur)
                  if (!cls || cls.tag !== "fork") break
                  const hCls = elab.cs.classify?.(cls.left)
                  if (hCls && hCls.tag === "fork") {
                    const tag = decodeSmallNat(elab.cs, hCls.left, -1, 16)
                    if (tag >= 0) capIndices.push(tag)
                  }
                  cur = cls.right
                }
                effPinnedStack = resolveCustomRowHandlerStack(sHash, capIndices)
              }
            }
          }
        }
        const consList = (xs: Tree[]): Tree => xs.reduceRight<Tree>((acc, h) => elab.cs.fork(h, acc), elab.cs.leaf())
        const rootFormers = {
          checkModule: cm, mkRecord: mkr, listConst: lc, tt,
          piFn: lookupEntry("Pi")?.tree ?? null,
          eqFn: lookupEntry("Eq")?.tree ?? lookupEntry("TEq")?.tree ?? null,
          sigmaFn: lookupEntry("Sigma")?.tree ?? lookupEntry("TSigma")?.tree ?? null,
          univFn: lookupEntry("Universe")?.tree ?? null,
          wFn: lookupEntry("W")?.tree ?? null,
        }
        if (seff != null && t0EffHash != null && effRootHash === t0EffHash && effStackTree != null && effPinnedStack != null && scg != null) {
          const depthN = sd ? decodeSmallNat(elab.cs, sd, 5) : 5
          const fuelN = sf ? decodeSmallNat(elab.cs, sf, 16384) : 16384
          const dTree = encodeSmallNat(elab.cs, depthN)
          const fTree = encodeSmallNat(elab.cs, fuelN)
          const okTT = elab.cs.leaf()
          const rowTree = srow ?? rowFull ?? elab.cs.fork(okTT, elab.cs.fork(okTT, okTT))
          const seedEntries = consList(rootChecked.map(e => elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val))))
          const rootExplicit = rootChecked.map(e => e.proof)
          const rootHasExplicit = rootExplicit.some(p => p != null)
          const seedModRoot = sugarTree(lookupEntry, "seed_mod_root") ?? null
          const seedImportGen = sugarTree(lookupEntry, "seed_import_gen") ?? null
          const generators = { seedEffRoot: seff, seedCertGen: scg, seedModRoot, seedImportGen }
          const linked = seedModRoot != null && locks && sessionHashTree(elab.cs, seedModRoot) === locks.defs.check_mod &&
            ssor != null && sessionHashTree(elab.cs, ssor) === locks.defs.stack_of_row &&
            elab.cs.equal!(effStackTree, vApply(ssor, rowTree))
          const edges = linked ? importEdges(rootImports) : okTT
          const chain = linked ? [effRootHash, locks!.defs.check_mod, effPinnedStack.stackHash] : [effRootHash, effPinnedStack.stackHash]
          const runOne = (one: Tree) => verifyViaEffRoot(generators, effStackTree!, rowTree, dTree, fTree, one, okTT)
          const rootProofHintTree = rootHasExplicit
            ? consList(rootExplicit.map(p => (p != null ? elab.cs.stem(p) : okTT)))
            : null
          const argsTree = rootProofHintTree != null
            ? elab.cs.fork(effStackTree, elab.cs.fork(elab.cs.fork(dTree, fTree), rootProofHintTree))
            : elab.cs.fork(effStackTree, elab.cs.fork(dTree, fTree))
          const vKey = computeVerifyKey(elab.cs, linked ? seedModRoot! : seff,
            linked ? elab.cs.fork(rowTree, elab.cs.fork(edges, argsTree)) : argsTree, seedEntries, okTT)
          const certGenHash = sessionHashTree(elab.cs, scg) ?? undefined
          const failedSearch = new Set<number>()
          const verdict = verifyViaEffRoot(generators, effStackTree, rowTree, dTree, fTree, seedEntries, okTT,
            rootExplicit, rootChecked, linked ? { edges, save() {}, fail(i) { failedSearch.add(i) } } : undefined)
          const rootEntryByName = new Map(rootChecked.map(e => [e.name, e]))
          pendingVerifications.push({
            label, verdict, okTT,
            entries: rootChecked, formers: rootFormers, failedSearch,
            directOne: (one) => {
              if (rootHasExplicit) {
                const oc = elab.cs.classify?.(one)
                const hd = oc?.tag === "fork" ? elab.cs.classify?.(oc.left) : undefined
                if (hd?.tag === "fork") {
                  for (const [nm, ent] of rootEntryByName) {
                    if (ent.proof != null && elab.cs.equal!(hd.left, stringToTree(nm))) {
                      return vApply(vApply(vApply(seff, effStackTree!), one), elab.cs.fork(ent.proof, okTT))
                    }
                  }
                }
              }
              return runOne(one)
            },
            verifyKey: vKey, provenanceTier: "t0-root",
            rootLockHash: effRootHash,
            certChain: chain,
            handlerStack: effPinnedStack,
            certGeneratorHash: certGenHash,
            replay: { kind: "t0-eff", depth: depthN, fuel: fuelN, handlerStack: effPinnedStack, ...(certGenHash ? { certGeneratorHash: certGenHash } : {}), certChain: chain },
            cacheRoots: [seff, effStackTree, scg, rowTree, dTree, fTree, seedEntries, verdict],
          })
        } else {
          const typList = consList(rootChecked.map(e => elab.cs.fork(stringToTree(e.name), e.ty)))
          const recordVal = elab.cs.apply(
            elab.cs.apply(mkr, consList(rootChecked.map(e => stringToTree(e.name))), B()),
            consList(rootChecked.map(e => elab.cs.apply(lc, e.val, B()))),
            B(),
          )
          const vKey = computeVerifyKey(elab.cs, cm, typList, recordVal, tt)
          const prov = vKey ? classifyProvenance(vKey.checkerHash) : { tier: "unverified" as ProvenanceTier }
          if (!isKernelTrusted(prov.tier) && !allowUnverified) {
            throw new Error(
              `unverified checker provenance for ${label}: checker is not rooted in core/kernel.lock.json (pass --allow-unverified to opt out).`,
            )
          }
          const checkStep1 = vApply(cm, typList)
          const verdict = vApply(checkStep1, recordVal)
          pendingVerifications.push({
            label, verdict, okTT: tt,
            entries: rootChecked, formers: rootFormers,
            verifyKey: vKey, provenanceTier: prov.tier, rootLockHash: prov.rootLockHash, certChain: prov.certChain,
            replay: { kind: prov.tier === "t0-root" ? "t0-direct" : "unverified", certChain: prov.certChain },
            cacheRoots: [cm, typList, checkStep1, recordVal, verdict],
          })
        }
      }
    }
  }
  // Force ALL deferred verifications at once (module exports + given fills). On a
  // lazy backend this is where the kernel verification walks actually run — one
  // end-of-parse batch over a shared hash-consed arena, so identical sub-checks
  // across modules share work (and a future parallel backend can fan the independent
  // verdicts out). `equal` forces each verdict to NF and compares to `Ok true` — a
  // closed force, so the result equals eager's.
  for (const p of pendingVerifications) {
    // a world may accept on assumptions it names: the module loads, and the note says on what
    const assumed = p.entries ? assumedReport(p.verdict, p.entries) : null
    if (assumed) console.warn(`note: ${p.label} loads on assumptions: ${assumed.join(", ")}`)
    else if (!elab.cs.equal!(p.verdict, p.okTT)) {
      // Name the failers: re-verify each typed export as its own single-entry
      // batch (same construction as the whole-record verdict, so the same judge
      // runs). Only reached on failure, so the cost is free on green loads.
      let detail = ""
      const report = p.entries ? worldReport(p.verdict, p.entries) : null
      if (report) detail = ` — failing entr${report.length === 1 ? "y" : "ies"}: ${report.join(", ")}`
      else if (p.entries && p.directOne) {
        const bad: string[] = []
        const diagFormers = p.formers ? {
          eqH: extractWaitHandler(elab.cs, p.formers.eqFn, 2),
          sigmaH: extractWaitHandler(elab.cs, p.formers.sigmaFn, 2),
          piH: extractWaitHandler(elab.cs, p.formers.piFn, 2),
          univH: extractWaitHandler(elab.cs, p.formers.univFn, 1),
          wH: extractWaitHandler(elab.cs, p.formers.wFn, 2),
        } : undefined
        // Search already tested each entry with imports and earlier lemmas.
        // Standalone checks can misdiagnose missing hints.
        for (const [i, e] of p.entries.entries()) {
          if (p.failedSearch?.size && !p.failedSearch.has(i)) continue
          const one = elab.cs.fork(elab.cs.fork(stringToTree(e.name), elab.cs.fork(e.ty, e.val)), elab.cs.leaf())
          const v = p.failedSearch?.size ? p.verdict : p.directOne(one)
          if (!elab.cs.equal!(v, p.okTT)) {
            bad.push(`${e.name} (${explainCoreFailure(elab.cs, e.ty, e.val, 6, diagFormers)})`)
          }
        }
        detail = bad.length > 0
          ? ` — failing entr${bad.length === 1 ? "y" : "ies"}: ${bad.join(", ")}`
          : " — every entry passes individually (cross-entry interaction)"
      }
      else if (p.entries && p.formers) {
        const bad: string[] = []
        const diagFormers = {
          eqH: extractWaitHandler(elab.cs, p.formers.eqFn, 2),
          sigmaH: extractWaitHandler(elab.cs, p.formers.sigmaFn, 2),
          piH: extractWaitHandler(elab.cs, p.formers.piFn, 2),
          univH: extractWaitHandler(elab.cs, p.formers.univFn, 1),
          wH: extractWaitHandler(elab.cs, p.formers.wFn, 2),
        }
        for (const e of p.entries) {
          const typ = elab.cs.fork(elab.cs.fork(stringToTree(e.name), e.ty), elab.cs.leaf())
          const rec = elab.cs.apply(elab.cs.apply(p.formers.mkRecord, elab.cs.fork(stringToTree(e.name), elab.cs.leaf()), B()),
            elab.cs.fork(elab.cs.apply(p.formers.listConst, e.val, B()), elab.cs.leaf()), B())
          const v = elab.cs.apply(elab.cs.apply(p.formers.checkModule, typ, B()), rec, B())
          if (!elab.cs.equal!(v, p.okTT)) {
            bad.push(`${e.name} (${explainCoreFailure(elab.cs, e.ty, e.val, 6, diagFormers)})`)
          }
        }
        detail = bad.length > 0
          ? ` — failing entr${bad.length === 1 ? "y" : "ies"}: ${bad.join(", ")}`
          : " — every entry passes individually (cross-entry interaction)"
      }
      throw new Error(`type check failed for ${p.label}: the value does not inhabit its declared type (the verdict is not the accepting one)${detail}`)
    }
    if (!assumed && p.verifyKey) {
      const tier = p.provenanceTier ?? "unverified"
      const chain = p.certChain ?? []
      const receipt = buildVerificationReceipt({
        verifyKey: p.verifyKey.verifyKey,
        checkerHash: p.verifyKey.checkerHash,
        typListHash: p.verifyKey.typListHash,
        recordValHash: p.verifyKey.recordValHash,
        okTTHash: p.verifyKey.okTTHash,
        tier,
        rootLockHash: p.rootLockHash,
        certChain: chain,
        handlerStack: p.handlerStack,
        certGeneratorHash: p.certGeneratorHash,
        replay: p.replay,
      })
      recordVerifyCache(p.verifyKey.verifyKey, receipt)
      recordSessionProvenance(elab.cs, {
        label: p.label,
        tier,
        checkerHash: p.verifyKey.checkerHash,
        verifyKey: p.verifyKey.verifyKey,
        fromCache: false,
        certChain: p.certChain,
        handlerStack: p.handlerStack,
        certGeneratorHash: p.certGeneratorHash,
        provenance: receipt.provenance,
      })
    }
    if (p.cacheRoots) registerVerifiedRoots(elab.cs, p.cacheRoots)
    if (p.markKey && p.markSet) p.markSet.add(p.markKey)
  }
  // Persist elaborated module snapshots into GraphStore ONLY after all pending kernel checks pass.
  for (const save of pendingGraphSaves) save()
  return decls
}
