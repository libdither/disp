// Driver: load a .disp file, parse + compile, run tests.
// Tests pass iff lhs.id === rhs.id (hash-cons identity).

import { readFileSync, writeFileSync } from "node:fs"
import { join, resolve } from "node:path"
import { parseProgram, collectSessionRoots, type Decl, type ParseItemStats } from "./compile.js"
import { prettyTree, type Tree } from "./eval/eager.js"
import type { Session, EvalStats } from "./eval/types.js"
import { getBackend, defaultBackendName, isCI } from "./eval/registry.js"
import type { WasmEvalSession } from "./eval/wasm-eval.js"
import { encodeWasmProgram, isWFunc, isWModule } from "./eval/wasm-ast.js"
import { loadMemoCache, primaryMemoCacheDir, saveMemoCache } from "./eval/memo-cache.js"
import { emitBlob } from "./format/export.js"
import { printValue, nameKey } from "./format/print.js"
import { driveMain, findMain } from "./driver.js"
import { ALL_IO_CAPS, DEFAULT_STDIO_CAPS, RecordingIoHost, ReplayIoHost, type IoCapabilities, type IoHost, type IoTraceEntry } from "./io/index.js"
import { createNodeIoHost } from "./io/node.js"
import { parseProgramNative } from "./frontend/native_driver.js"
import { RefinementStore, computeKernelHash, hashTreeHandle, objectiveScorer, resolveReadStoreDir, type ObjectiveId, type StoredView } from "./opt/store.js"
import { createFastBundleInstaller, type FastBundleMode } from "./opt/fast-bundle.js"
import { DEFAULT_PROFILE_CACHE_PATH, mergeProfileSnapshot, recordProfileTraces } from "./opt/profile-cache.js"
import {
  GraphStore,
  auditGraph,
  isX86ViewCode,
  materializeToDisp,
  satisfiesPolicy,
  seedRepoGraph,
  type TrustPolicy,
} from "./graph/index.js"

/// High-leverage engine loops that warrant a one-line stderr hint when missing from the cache.
const HOT_WATCHED_ENGINE_NAMES = new Set(["eff_engine", "m_steps_env_go", "b_engine"])

export interface OptInstaller {
  onParseItem: (item: ParseItemStats) => void
  installed: string[]
  skippedStrict: string[]
  missedWatched: string[]
  /// Handles of installed Wasm programs (keep alive across `endScope` in shared-session tests).
  keepHandles: () => Tree[]
}

/// Build an `onParseItem` hook that installs verified Tier-2 `wasm-0` and native `x86-64` views
/// from `RefinementStore` by Merkle SHA-256 (`hashTreeHandle`) as bindings elaborate. Returns `null`
/// when the session is not a `WasmEvalSession`, `objective` is empty, or the store has no recorded
/// specs (unless `warnMissingHot` is set so watched hot engines can still report cache misses).
export function createOptInstaller(
  session: Session<Tree> | undefined,
  opts: {
    objective?: string
    target?: "wasm-0" | "x86-64" | "any"
    storeDir?: string
    requireExisting?: boolean
    warnMissingHot?: boolean
    requireKernelHash?: string
    trustPolicy?: TrustPolicy
    fastBundleMode?: FastBundleMode
    fastBundleLockPath?: string
    fastBundleDir?: string
    repoRoot?: string
  } = {},
): OptInstaller | null {
  if (!session || !opts.objective || !("registerWasmMorphism" in session)) return null
  const wasmSess = session as unknown as WasmEvalSession
  const x86Available = Boolean(wasmSess.x86Supported?.() && wasmSess.registerX86Morphism)
  const requestedTarget = opts.target ?? (opts.objective === "x86-cycles" ? "x86-64" : "any")
  const allowedTargets = new Set<string>()
  if (requestedTarget === "wasm-0" || requestedTarget === "any") allowedTargets.add("wasm-0")
  if ((requestedTarget === "x86-64" || requestedTarget === "any") && x86Available) allowedTargets.add("x86-64")
  const allowFastBundle =
    allowedTargets.has("x86-64") &&
    (opts.fastBundleMode !== undefined || opts.fastBundleDir !== undefined || opts.storeDir === undefined)
  const fast = allowFastBundle
    ? createFastBundleInstaller(wasmSess, {
        mode: opts.fastBundleMode,
        root: opts.repoRoot,
        lockPath: opts.fastBundleLockPath,
        bundleDir: opts.fastBundleDir,
      })
    : null
  const dir = resolveReadStoreDir(opts.storeDir)
  const store = new RefinementStore(dir)
  const storeEmpty = store.stats().specs === 0
  if (opts.requireExisting && storeEmpty && !fast && !opts.warnMissingHot) return null
  const expectedKernelHash = opts.requireKernelHash ?? (wasmSess.strictKernel ? computeKernelHash() : undefined)
  const policy: TrustPolicy | null = opts.trustPolicy ?? null
  const scoreFn = objectiveScorer(opts.objective as ObjectiveId)
  const hashMemo = new Map<number, string>()
  const seen = new Set<number>()
  const installed: string[] = fast ? [...fast.installed] : []
  const skippedStrict: string[] = []
  const missedWatched: string[] = []
  const progHandles: number[] = []
  const onParseItem = (item: ParseItemStats) => {
    if ((item.kind !== "let" && item.kind !== "field") || !item.name || item.tree === undefined) return
    const handle = item.tree as unknown as number
    if (seen.has(handle)) return
    seen.add(handle)
    if (fast) {
      const before = fast.installed.length
      fast.onParseItem(item)
      if (fast.installed.length > before) {
        installed.push(fast.installed[fast.installed.length - 1]!)
        return
      }
    }
    if (storeEmpty) {
      if (HOT_WATCHED_ENGINE_NAMES.has(item.name) && !missedWatched.includes(item.name)) {
        missedWatched.push(item.name)
      }
      return
    }
    const specHash = hashTreeHandle(wasmSess, handle, hashMemo)
    const allTier2 = store.viewsFor(specHash, { tier: 2 }).filter(v => allowedTargets.has(v.target))
    if (allTier2.length === 0) {
      if (HOT_WATCHED_ENGINE_NAMES.has(item.name) && !missedWatched.includes(item.name)) {
        missedWatched.push(item.name)
      }
      return
    }
    const qualified = store.viewsFor(specHash, {
      tier: 2,
      strictKernel: wasmSess.strictKernel || policy?.strictKernel,
      requireKernelHash: expectedKernelHash ?? policy?.requireKernelHash,
    }).filter(v => allowedTargets.has(v.target))
    let best: { view: StoredView; score: number } | null = null
    for (const v of qualified) {
      const s = scoreFn(v)
      if (s === null || !Number.isFinite(s)) continue
      if (!best || s < best.score) best = { view: v, score: s }
    }
    if (!best) {
      if (wasmSess.strictKernel || policy?.strictKernel) skippedStrict.push(item.name)
      return
    }
    const { view } = best
    if (policy) {
      const refEdge = store.graph.edgesFrom(view.viewHash, { kind: "refines", dst: specHash })[0]
      if (refEdge && !satisfiesPolicy(store.graph, refEdge.id, policy).ok) {
        skippedStrict.push(item.name)
        return
      }
    }
    if (view.target === "x86-64") {
      if (!isX86ViewCode(view.code) || !wasmSess.registerX86Morphism) return
      const bytes = new Uint8Array(Buffer.from(view.code.bytesB64, "base64"))
      const tconsts = (view.code.tconstsTernary ?? []).map(t => wasmSess.loadTernary(t))
      if (wasmSess.registerX86Morphism(handle, bytes, tconsts, view.arity, {
        isTree: view.code.kind === "x86-64-tree",
        memWords: view.code.memWords ?? 0,
        certKind: view.proof.kind,
      })) {
        progHandles.push(...tconsts)
        installed.push(`${item.name}(${view.viewHash.slice(0, 8)}@x86)`)
      } else {
        skippedStrict.push(item.name)
      }
      return
    }
    if (!isWModule(view.code) && !isWFunc(view.code)) return
    const progHandle = encodeWasmProgram(wasmSess, view.code)
    if (wasmSess.registerWasmMorphism(handle, progHandle, view.arity, view.proof.kind)) {
      progHandles.push(progHandle)
      installed.push(`${item.name}(${view.viewHash.slice(0, 8)})`)
    } else {
      skippedStrict.push(item.name)
    }
  }
  return {
    onParseItem,
    installed,
    skippedStrict,
    missedWatched,
    keepHandles: () => [...(fast ? fast.keepHandles() : []), ...(progHandles as unknown as Tree[])],
  }
}

interface RunResult { defs: number; tests: number; passed: number; failed: { i: number; msg: string; line?: number }[] }
interface RunOptions { onParseItem?: (item: ParseItemStats) => void; onTestCall?: (fnName: string, args: Tree[]) => void; session?: Session<Tree>; onDecls?: (decls: Decl[]) => void; exposeLocals?: boolean; frontendMode?: "ts" | "native"; allowUnverified?: boolean; verifyReplay?: boolean; checkRoot?: boolean; graphStore?: GraphStore }

export function runFile(path: string, options: RunOptions = {}): RunResult {
  // One fresh session per file: isolates the apply memo / stats (replacing the
  // old clearApplyCache/reset sprinkles). Callers may pass their own (any backend,
  // e.g. --evaluator) to read its stats afterward. The default tracks the registry
  // (rust-eager when built, else eager) so the test harness gets rust-eager's OOM headroom.
  const session = options.session ?? (getBackend(defaultBackendName).createSession() as unknown as Session<Tree>)
  const abs = resolve(path)
  const decls = options.frontendMode === "native"
    ? parseProgramNative(abs, session)
    : parseProgram(readFileSync(abs, "utf-8"), abs, {
        onItem: options.onParseItem,
        onTestCall: options.onTestCall,
        session,
        exposeLocals: options.exposeLocals,
        allowUnverified: options.allowUnverified,
        verifyReplay: options.verifyReplay,
        checkRoot: options.checkRoot,
        graphStore: options.graphStore,
      })
  options.onDecls?.(decls)
  // Name registry: map each definition's tree (hash-cons id / handle) to its
  // name (first definition wins on collisions — many atoms share one leaf id).
  // Includes opened/imported names, which land in `decls` as Defs in legacy mode.
  const names = new Map<unknown, string>()
  for (const d of decls) {
    if (d.kind === "Def" && !names.has(nameKey(d.tree))) names.set(nameKey(d.tree), d.name)
  }
  // Failure printer. prettyTree expects a JS Tree (eager backend); handle
  // backends (e.g. rust-eager-native) decode via the Session ABI's classify
  // with nat/string/record/name sugar (format/print.ts).
  const pretty = (h: Tree): string =>
    (h !== null && typeof h === "object" && "id" in (h as object))
      ? prettyTree(h, names as Map<number, string>)
      : printValue(session, h, { names })
  const result: RunResult = { defs: 0, tests: 0, passed: 0, failed: [] }
  let testIdx = 0
  for (const d of decls) {
    if (d.kind === "Def") {
      result.defs++
    } else {
      result.tests++; testIdx++
      if (session.equal!(d.lhs, d.rhs)) {
        result.passed++
      } else {
        result.failed.push({
          i: testIdx,
          line: d.line,
          msg: `mismatch:\n    lhs = ${pretty(d.lhs)}\n    rhs = ${pretty(d.rhs)}`,
        })
      }
    }
  }
  return result
}

if (process.argv[1] && process.argv[1].endsWith("run.ts")) {
  const args = process.argv.slice(2)
  const valOf = (name: string): string | undefined => {
    const f = args.find(a => a === `--${name}` || a.startsWith(`--${name}=`))
    return f && f.includes("=") ? f.split("=")[1] : undefined
  }
  // Subcommand: `tsx src/run.ts graph <audit|ls|export-json|materialize> [--graph-dir=<dir>] [--seed]`
  if (args[0] === "graph") {
    const sub = args[1] ?? "audit"
    const dir = resolveReadStoreDir(valOf("graph-dir") ?? valOf("opt-store"))
    const store = new GraphStore(dir)
    if (args.includes("--seed")) seedRepoGraph(store)
    if (sub === "audit") {
      const rep = auditGraph(store)
      console.log(JSON.stringify(rep, null, 2))
      process.exit(rep.acyclic ? 0 : 1)
    } else if (sub === "ls") {
      console.log(JSON.stringify({ dir, stats: store.stats(), names: store.listNames(), files: store.listFiles() }, null, 2))
      process.exit(0)
    } else if (sub === "export-json") {
      const outPath = args.slice(2).find(a => !a.startsWith("--"))
      const payload = {
        dir,
        stats: store.stats(),
        audit: auditGraph(store),
        names: store.listNames(),
        files: store.listFiles(),
        nodes: store.allNodes(),
        edges: store.allEdges(),
      }
      const text = JSON.stringify(payload, null, 2) + "\n"
      if (outPath) {
        writeFileSync(resolve(outPath), text)
        console.error(`wrote ${outPath} (${payload.nodes.length} nodes, ${payload.edges.length} edges)`)
      } else {
        process.stdout.write(text)
      }
      process.exit(0)
    } else if (sub === "materialize") {
      const namesArg = args.slice(2).find(a => !a.startsWith("--"))
      if (!namesArg) { console.error("usage: tsx src/run.ts graph materialize <name1,name2,...> [--graph-dir=<dir>]"); process.exit(1) }
      const sess = getBackend(defaultBackendName).createSession() as unknown as Session<Tree>
      try {
        const bindings = namesArg.split(",").map(n => n.trim()).filter(Boolean).map(name => {
          const id = store.getName(name)
          if (!id) throw new Error(`graph materialize: unknown name '${name}'`)
          return { name: name.replace(/[^a-zA-Z0-9_]/g, "_"), termId: id }
        })
        process.stdout.write(materializeToDisp(store, sess, { bindings, includeDispRefinements: true }))
      } finally {
        sess.dispose?.()
      }
      process.exit(0)
    } else {
      console.error(`unknown graph subcommand '${sub}' (expected: audit | ls | export-json | materialize)`)
      process.exit(1)
    }
  }
  const showStats = args.includes("--stats")
  const showStatsDetail = args.includes("--stats-detail")
  const showStatsAll = args.includes("--stats-all")
  const showStatsDefs = args.includes("--stats-defs")
  const verifyReplay = args.includes("--verify-replay") || process.env.DISP_VERIFY_REPLAY === "1"
  const noGraphCache = args.includes("--no-graph-cache") || process.env.DISP_GRAPH_CACHE === "0"
  const graphCacheEnabled = !noGraphCache && !verifyReplay
  const graphDir = valOf("graph-dir") ?? valOf("opt-store")
  const backendName = valOf("evaluator") ?? defaultBackendName
  const frontendArg = valOf("frontend") ?? "ts"
  if (frontendArg !== "ts" && frontendArg !== "native") {
    console.error(`unknown --frontend=${frontendArg} (expected 'ts' or 'native')`)
    process.exit(1)
  }
  const frontendMode: "ts" | "native" = frontendArg
  const emitName = valOf("emit")
  const printSpec = valOf("print")
  // Block-internal probing (Def__local bindings): always on under --print, and
  // opt-in via --locals for plain runs of probe files that reference internals.
  const exposeLocals = printSpec != null || args.includes("--locals")
  // Conformance: run the standard natives (tree_eq, m_advance, wasm_exec) in-language.
  const noNativeIntercept = args.includes("--no-native-intercept")
  // Strict kernel verification: refuse uncertified runtime Wasm morphisms (`bounded-exhaustive`).
  const strictKernel = args.includes("--strict-kernel")
  // Provenance opt-out & zero-trust receipt replay flags.
  const allowUnverified = args.includes("--allow-unverified")
  const checkRoot = args.includes("--check-root")
  // Optimization store: install verified Tier-2 Wasm-0/1 views from `.disp-cache/refinements/`.
  // Enabled by default on `wasm-eval` (`x86-latency`); opt out via `--opt-objective=none`,
  // `DISP_OPT_OBJECTIVE=none`, `--no-native-intercept`, or `--verify-replay`.
  const optObjectiveFlag = valOf("opt-objective") || undefined
  const optObjectiveEnv = process.env.DISP_OPT_OBJECTIVE || undefined
  const optDisabled = optObjectiveFlag === "none" || (!optObjectiveFlag && optObjectiveEnv === "none") || verifyReplay
  const explicitOptObjective = optDisabled ? undefined : (optObjectiveFlag ?? optObjectiveEnv)
  const optTargetRaw = valOf("opt-target") ?? (process.env.DISP_OPT_TARGET || undefined)
  if (optTargetRaw !== undefined && optTargetRaw !== "wasm-0" && optTargetRaw !== "x86-64" && optTargetRaw !== "any") {
    console.error(`unknown --opt-target=${optTargetRaw} (expected 'wasm-0', 'x86-64', or 'any')`)
    process.exit(1)
  }
  const optTarget: "wasm-0" | "x86-64" | "any" | undefined = optTargetRaw
  const optStoreDir = valOf("opt-store")
  const file = args.find((arg: string) => !arg.startsWith("--"))
  if (!file) { console.error("usage: tsx src/run.ts [--evaluator=<name>] [--emit=<binding>] [--print=<name,glob*,Def__local>] [--locals] [--no-native-intercept] [--strict-kernel] [--allow-unverified] [--verify-replay] [--opt-objective=<x86-latency|x86-cycles|wasm-compact|wasm-ops|none>] [--opt-target=<wasm-0|x86-64|any>] [--opt-store=<dir>] [--save-cache[=<path>]] [--stats] [--stats-detail] [--stats-all] [--stats-defs] <file.disp>"); process.exit(1) }
  // Files targeting the archived live kernel use its dedicated snapshot (`memo-archive.bin`).
  let isArchiveKernel = false
  try { isArchiveKernel = readFileSync(resolve(file), "utf-8").includes("archive/live-kernel/") } catch {}
  const defaultCacheName = isArchiveKernel ? "memo-archive.bin" : "memo-1of1.bin"
  // Opt-in snapshot write (`--save-cache[=<path>]` or `DISP_MEMO_SAVE=1`) for single-workload
  // cold_equiv baselines; default stays read-only so probes never bloat the shared cache.
  const saveCacheArg = args.find(a => a === "--save-cache" || a.startsWith("--save-cache="))
  const saveCachePath = saveCacheArg?.includes("=")
    ? resolve(saveCacheArg.slice("--save-cache=".length))
    : (saveCacheArg || process.env.DISP_MEMO_SAVE === "1")
      ? join(primaryMemoCacheDir(), defaultCacheName)
      : undefined
  try {
    const session = getBackend(backendName).createSession({ noNativeIntercept, strictKernel }) as unknown as Session<Tree>
    // Warm start from the test harness's persistent reduction cache when present
    // (memo entries are calculus-level facts; the stamp pins the evaluator build).
    // Read-only by default — probes load warmth; pass --save-cache to persist.
    const cacheLoad = loadMemoCache(session, {
      ...(isArchiveKernel ? { exactName: "memo-archive.bin" } : {}),
      recordCosts: Boolean(saveCachePath),
    })
    if (cacheLoad.loaded) console.error(`[memo] warm: ${cacheLoad.path}`)
    // Always write GraphStore snapshots to the local checkout (or explicit `--graph-dir`),
    // never into a parent worktree's `.disp-cache/refinements/`.
    const activeGraphStore = graphCacheEnabled ? new GraphStore(graphDir ? resolve(graphDir) : undefined) : undefined
    // --emit=<binding>: compile the file and print the binding's self-contained
    // ternary blob (definitions inline by construction; see EVALUATOR.md), then exit.
    if (emitName) {
      const abs = resolve(file)
      const decls = parseProgram(readFileSync(abs, "utf-8"), abs, { session, allowUnverified, verifyReplay, graphStore: activeGraphStore })
      const def = decls.find(d => d.kind === "Def" && d.name === emitName)
      if (!def || def.kind !== "Def") { console.error(`emit: binding '${emitName}' not found in ${file}`); process.exit(1) }
      console.log(emitBlob(session, def.tree))
      process.exit(0)
    }
    // Install verified Tier-2 Wasm-0/1 and native x86-64 views from RefinementStore as bindings elaborate.
    const optObjective = explicitOptObjective
      ?? (!optDisabled && !noNativeIntercept && "registerWasmMorphism" in session
        ? (optTarget === "x86-64" ? "x86-cycles" : "x86-latency")
        : undefined)
    const optInstaller = optObjective
      ? createOptInstaller(session, {
        objective: optObjective,
        target: optTarget,
        storeDir: optStoreDir,
        requireExisting: !explicitOptObjective,
        warnMissingHot: !isCI && !noNativeIntercept,
      })
      : null
    if (explicitOptObjective && !optInstaller) console.error(`--opt-objective: the ${backendName} backend does not support native/Wasm morphisms`)
    // --print=<specs>: decoded human output for bindings — comma-separated names,
    // `*` globs, and `Def__local` block-internal probes (any `__` in the spec
    // turns on exposeLocals; see ParseProgramOptions).
    if (printSpec) {
      const abs = resolve(file)
      // Bindings come from the item stream (imported defs and private lets
      // included — decls carries only the root file's exports), then decls-only
      // extras (the exposeLocals pseudo-defs). Same order feeds the name map.
      const defs: { name: string; tree: Tree }[] = []
      const onParseItem = (item: ParseItemStats) => {
        if ((item.kind === "field" || item.kind === "let") && item.name && item.tree !== undefined)
          defs.push({ name: item.name, tree: item.tree })
        optInstaller?.onParseItem(item)
      }
      const decls = parseProgram(readFileSync(abs, "utf-8"), abs, { session, exposeLocals, onItem: onParseItem, allowUnverified, verifyReplay, graphStore: activeGraphStore })
      for (const d of decls) {
        if (d.kind === "Def" && !defs.some(x => x.name === d.name)) defs.push({ name: d.name, tree: d.tree })
      }
      const names = new Map<unknown, string>()
      for (const d of defs) {
        if (!names.has(nameKey(d.tree))) names.set(nameKey(d.tree), d.name)
      }
      // Globs match only the probe file's own bindings (its defs and, under
      // exposeLocals, its block internals); exact names still reach imports.
      const rootNames = new Set<string>()
      for (const d of decls) if (d.kind === "Def") rootNames.add(d.name)
      let missing = false
      const seen = new Set<string>()
      for (const spec of printSpec.split(",").map(s => s.trim()).filter(Boolean)) {
        const re = new RegExp(`^${spec.split("*").map(p => p.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")).join(".*")}$`)
        const pool = spec.includes("*") ? defs.filter(d => rootNames.has(d.name)) : defs
        const matches = pool.filter(d => re.test(d.name) && !seen.has(d.name))
        if (matches.length === 0 && !spec.includes("*")) { console.error(`print: binding '${spec}' not found in ${file}`); missing = true }
        for (const m of matches) {
          seen.add(m.name)
          console.log(`${m.name} = ${printValue(session, m.tree, { names, skipName: m.name })}`)
        }
      }
      process.exit(missing ? 1 : 0)
    }
    const itemStats: ParseItemStats[] = []
    // --stats-defs / --record-profile: label every binding's handle as it is declared (first name wins).
    const recordProfileArg = args.find(a => a === "--record-profile" || a.startsWith("--record-profile="))
    const recordProfilePath = recordProfileArg?.includes("=")
      ? resolve(recordProfileArg.slice("--record-profile=".length))
      : (recordProfileArg || process.env.DISP_RECORD_PROFILE === "1")
        ? DEFAULT_PROFILE_CACHE_PATH
        : undefined
    const wantDefProfile = showStatsDefs || Boolean(recordProfilePath)
    const centres: string[] = ["(no definition)"]
    const centreMeta: { name: string; sourcePath?: string }[] = [{ name: "(no definition)" }]
    const labelled = new Set<unknown>()
    if (wantDefProfile && !session.profileLabel) console.error(`--stats-defs: the ${backendName} backend has no cost centres`)
    const labelItem = (item: ParseItemStats) => {
      if ((item.kind !== "let" && item.kind !== "field") || !item.name || item.tree === undefined || labelled.has(item.tree)) return
      // wait's partials are fix's recursion knots: unlabelled, an anonymous loop is charged to the definition around it
      if (item.name === "wait") return
      labelled.add(item.tree)
      const where = item.sourcePath ? item.sourcePath.slice(item.sourcePath.lastIndexOf("/") + 1) : "?"
      session.profileLabel!(item.tree, centres.length, item.arity ?? 1)
      centres.push(`${item.name} (${where})`)
      centreMeta.push({ name: item.name, sourcePath: item.sourcePath })
    }
    const onParseItem = showStatsDetail || (wantDefProfile && session.profileLabel) || optInstaller
      ? (item: ParseItemStats) => {
        if (showStatsDetail) itemStats.push(item)
        if (wantDefProfile && session.profileLabel) labelItem(item)
        optInstaller?.onParseItem(item)
      }
      : undefined
    const capturedTraces = new Map<string, string[][]>()
    const onTestCall = recordProfilePath && (session as unknown as { dumpTernary?: (h: Tree) => string }).dumpTernary
      ? (fnName: string, argTrees: Tree[]) => {
          const list = capturedTraces.get(fnName) ?? []
          if (list.length >= 8) return
          try {
            const dump = (session as unknown as { dumpTernary: (h: Tree) => string })
            const tup = argTrees.map(a => dump.dumpTernary(a))
            if (tup.every(s => s.length <= 16384)) {
              list.push(tup)
              capturedTraces.set(fnName, list)
            }
          } catch {}
        }
      : undefined
    let decls: Decl[] = []
    const scoped = session as Session<Tree> & { beginScope?(): void; endScope?(keep: Tree[]): void }
    if (saveCachePath) scoped.beginScope?.()
    const r = runFile(file, { session, exposeLocals, frontendMode, onDecls: ds => { decls = ds }, onParseItem, onTestCall, allowUnverified, verifyReplay, checkRoot, graphStore: activeGraphStore })
    if (optInstaller && optObjective && (explicitOptObjective || optInstaller.installed.length > 0 || optInstaller.skippedStrict.length > 0)) {
      const skipNote = optInstaller.skippedStrict.length > 0 ? `, skipped-strict=${optInstaller.skippedStrict.length}` : ""
      console.error(`[opt] objective=${optObjective}: installed ${optInstaller.installed.length} view(s)${skipNote}${optInstaller.installed.length > 0 ? ` [${optInstaller.installed.join(", ")}]` : ""}`)
    }
    if (optInstaller && optInstaller.missedWatched.length > 0 && !strictKernel) {
      console.error(`[opt] hint: no cached JIT view matched ${optInstaller.missedWatched.join(", ")} — run \`npm run opt:build\` to refresh .disp-cache/refinements/`)
    }
    console.log(`defs: ${r.defs}, tests: ${r.tests}, passed: ${r.passed}, failed: ${r.failed.length} [${backendName}]`)
    if (showStats) {
      const s = (session.stats?.() ?? { steps: 0 }) as EvalStats
      // steps = this run's actual (warm) fork-dispatches; cold_equiv = the PREDICTED-COLD
      // count (steps + the exact cold cost of the run's reduction-cache hits), equal to steps
      // with no snapshot. Compare cold_equiv across kernel edits — warm steps drop as an edit
      // reuses more of the cache, so they are not comparable; cold_equiv is.
      const coldEquiv = session.coldEquiv?.() ?? s.steps
      // A backend reports only the counters it keeps; the rest print as "-".
      const n = (v: number | undefined) => v ?? "-"
      const triage = s.triageLeafRules === undefined ? undefined : s.triageLeafRules + s.triageStemRules + s.triageForkRules
      console.log(
        `stats: steps=${s.steps}, cold_equiv=${coldEquiv}, calls=${n(s.calls)}, maxStack=${n(s.maxStack)}, ` +
        `uniqueNodes=${n(s.uniqueNodes)}, memoEntries=${n(s.cacheEntries)}`,
      )
      console.log(
        `rules: K=${n(s.kRules)}, S=${n(s.sRules)}, triage=${n(triage)}, ` +
        `treeEq=${n(s.treeEqRules)}, leaf=${n(s.leafRules)}, stem=${n(s.stemRules)}`,
      )
      console.log(`memo: hits=${n(s.memoHits)}, misses=${n(s.memoMisses)}, writes=${n(s.memoWrites)}, ` +
        `frozen_hits=${n(s.frozenHits)}, first_hits=${n(s.firstHits)}`)
    }
    if (showStatsDetail) {
      let prev: EvalStats = {
        steps: 0, calls: 0, uniqueNodes: 0, memoWrites: 0,
        kRules: 0, sRules: 0, triageLeafRules: 0, triageStemRules: 0, triageForkRules: 0, treeEqRules: 0,
      }
      const deltas: string[] = []
      for (const item of itemStats) {
        const s = item.stats
        const triage = (s.triageLeafRules + s.triageStemRules + s.triageForkRules) -
          (prev.triageLeafRules + prev.triageStemRules + prev.triageForkRules)
        const label = item.kind === "let" ? `let ${item.name}` :
          item.kind === "test" ? `test ${item.testIndex}` :
          item.kind === "given" ? `given ${item.name}` :
          item.kind === "field" ? `field ${item.name}` : "open"
        const source = item.sourcePath ? item.sourcePath.replace(process.cwd() + "/", "") : "<anonymous>"
        deltas.push(
          `item: ${source} ${label} steps=${s.steps - prev.steps}, calls=${s.calls - prev.calls}, ` +
          `uniqueNodes=${s.uniqueNodes - prev.uniqueNodes}, memoWrites=${s.memoWrites - prev.memoWrites}, ` +
          `S=${s.sRules - prev.sRules}, K=${s.kRules - prev.kRules}, triage=${triage}, treeEq=${s.treeEqRules - prev.treeEqRules}`,
        )
        prev = s
      }
      const selected = showStatsAll
        ? deltas
        : [...deltas].sort((a, b) => {
          const aSteps = Number(a.match(/steps=(-?\d+)/)?.[1] ?? 0)
          const bSteps = Number(b.match(/steps=(-?\d+)/)?.[1] ?? 0)
          return bSteps - aSteps
        }).slice(0, 20)
      console.log(showStatsAll ? "items:" : "top-items:")
      for (const line of selected) console.log(line)
    }
    if (showStatsDefs && session.profileReport) {
      const flat = session.profileReport()
      const rows = centres.map((name, c) => ({ name, incl: flat[4 * c] ?? 0, self: flat[4 * c + 1] ?? 0, hits: flat[4 * c + 2] ?? 0, misses: flat[4 * c + 3] ?? 0 }))
      const total = (session.stats?.() ?? { steps: 0 }).steps
      if (session.frozenHits?.()) console.log("defs: warm run, cache hits hide their steps (DISP_MEMO_CACHE=0 for cold counts)")
      const pct = (n: number) => total > 0 ? `${(100 * n / total).toFixed(1).padStart(5)}%` : ""
      const show = (title: string, key: "incl" | "self") => {
        console.log(`${title} (of ${total} steps):`)
        console.log(`  ${"inclusive".padStart(12)} ${"".padStart(6)} ${"self".padStart(12)} ${"".padStart(6)} ${"hits".padStart(9)} ${"misses".padStart(9)}  definition`)
        for (const d of rows.filter(d => d[key] > 0).sort((a, b) => b[key] - a[key]).slice(0, 20))
          console.log(`  ${String(d.incl).padStart(12)} ${pct(d.incl)} ${String(d.self).padStart(12)} ${pct(d.self)} ${String(d.hits).padStart(9)} ${String(d.misses).padStart(9)}  ${d.name}`)
      }
      show("defs by inclusive steps", "incl")
      show("defs by self steps", "self")
    }
    if (recordProfilePath && session.profileReport) {
      const flat = session.profileReport()
      const counts = new Map<string, { calls: number; inclusiveSteps: number; selfSteps: number; sourcePath?: string }>()
      const cwdPrefix = process.cwd().replace(/\/+$/, "") + "/"
      for (let c = 1; c < centreMeta.length; c++) {
        const m = centreMeta[c]!
        const incl = flat[4 * c] ?? 0
        const self = flat[4 * c + 1] ?? 0
        const calls = (flat[4 * c + 2] ?? 0) + (flat[4 * c + 3] ?? 0)
        if (calls > 0 || incl > 0) {
          const relSource = m.sourcePath && m.sourcePath.startsWith(cwdPrefix)
            ? m.sourcePath.slice(cwdPrefix.length)
            : m.sourcePath
          counts.set(m.name, { calls, inclusiveSteps: incl, selfSteps: self, sourcePath: relSource })
        }
      }
      if (counts.size > 0) mergeProfileSnapshot(`run:${file}`, counts, recordProfilePath)
      for (const [fnName, tups] of capturedTraces) {
        if (tups.length > 0) recordProfileTraces(fnName, tups, { path: recordProfilePath })
      }
    }
    for (const f of r.failed) console.error(`  [${f.line != null ? `${file}:${f.line}` : `test ${f.i}`}] ${f.msg}`)
    if (saveCachePath) {
      if (scoped.endScope) {
        const keep = collectSessionRoots(session)
        if (optInstaller) keep.push(...optInstaller.keepHandles())
        for (const d of decls) if (d.kind === "Def") { keep.push(d.tree); if (d.type != null) keep.push(d.type) }
        scoped.endScope(keep)
      }
      const saved = saveMemoCache(session, saveCachePath)
      const word = saved.outcome === 1 ? `saved (${saved.ms}ms)` : saved.outcome === 0 ? "unchanged" : "save failed"
      console.error(`[memo] ${word}: ${saved.path}`)
    }
    // Cross-platform IO capability & record/replay flags for `main : Eff io_row X`.
    const allowAllIo = args.includes("--allow-all-io")
    const allowReadVal = valOf("allow-read")
    const allowWriteVal = valOf("allow-write")
    const allowEnvVal = valOf("allow-env")
    const allowNetVal = valOf("allow-net")
    const allowExecVal = valOf("allow-exec")
    const allowRand = args.includes("--allow-rand")
    const recordIoPath = valOf("record-io")
    const replayIoPath = valOf("replay-io")
    const ioCaps: IoCapabilities = allowAllIo
      ? ALL_IO_CAPS
      : {
          ...DEFAULT_STDIO_CAPS,
          fs:
            allowReadVal != null || allowWriteVal != null
              ? {
                  readRoots: allowReadVal ? allowReadVal.split(",").filter(Boolean) : undefined,
                  writeRoots: allowWriteVal ? allowWriteVal.split(",").filter(Boolean) : undefined,
                  allowAllRead: args.includes("--allow-read"),
                  allowAllWrite: args.includes("--allow-write"),
                }
              : undefined,
          env:
            allowEnvVal != null || args.includes("--allow-env")
              ? {
                  allowVars: allowEnvVal ? allowEnvVal.split(",").filter(Boolean) : "*",
                  allowArgs: true,
                  allowCwd: true,
                }
              : undefined,
          rand: allowRand ? { allowRandom: true } : undefined,
          net:
            allowNetVal != null || args.includes("--allow-net")
              ? { allowHosts: allowNetVal ? allowNetVal.split(",").filter(Boolean) : "*" }
              : undefined,
          proc:
            allowExecVal != null || args.includes("--allow-exec")
              ? { allowCommands: allowExecVal ? allowExecVal.split(",").filter(Boolean) : "*" }
              : undefined,
        }

    // The impure driver: a file exporting `main : Eff io_row X` runs after
    // its tests pass (the annotation itself was already kernel-verified at
    // load; the driver enforces the operational half — see src/driver.ts).
    if (r.failed.length === 0 && findMain(decls)) {
      let host: IoHost = replayIoPath
        ? new ReplayIoHost(JSON.parse(readFileSync(resolve(replayIoPath), "utf8")) as IoTraceEntry[])
        : createNodeIoHost(ioCaps, { profilePath: recordProfilePath ?? DEFAULT_PROFILE_CACHE_PATH })
      const recorder = recordIoPath ? new RecordingIoHost(host) : null
      if (recorder) host = recorder
      driveMain(session, decls, { host }).then(
        res => {
          if (recorder && recordIoPath) {
            writeFileSync(resolve(recordIoPath), JSON.stringify(recorder.trace, null, 2) + "\n")
          }
          process.exit(res.exitCode)
        },
        e => { console.error(`driver error: ${(e as Error).message}`); process.exit(1) },
      )
    } else {
      process.exit(r.failed.length > 0 ? 1 : 0)
    }
  } catch (e) {
    console.error(`error: ${(e as Error).message}`)
    process.exit(1)
  }
}
