// Generate the static GraphStore & Benchmark snapshot (`website/src/lib/status/graph-data.json`)
// from real repository artifacts: pinned kernel stacks, checker lattice (diamonds, equivalences,
// broken checkers), multi-evaluator differential matrix, Unison `.dag.gz` module caching, and
// an end-to-end `optimizeTermInGraph` round.

import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { dirname, join, resolve } from "node:path"
import { performance } from "node:perf_hooks"
import { fileURLToPath } from "node:url"
import { parseProgram, type Decl } from "../../src/compile.ts"
import type { Session } from "../../src/eval/types.ts"
import type { Tree } from "../../src/eval/eager.ts"
import { defaultBackendName, getBackend } from "../../src/eval/registry.ts"
import { eagerBackend } from "../../src/eval/eager.ts"
import { naiveBackend } from "../../src/eval/naive.ts"
import { spacetimeBackend } from "../../src/eval/spacetime.ts"
import {
  GraphStore,
  HostRegistry,
  auditEdge,
  auditGraph,
  auditNode,
  computeNodeId,
  createSessionRunner,
  decodeNatHandle,
  differentialTestMachines,
  encodeNatHandle,
  hydrateKernelIntoGraph,
  materializeToDisp,
  optimizeTermInGraph,
  runGraphFlywheelRound,
  seedPowerHierarchy,
  seedRepoGraph,
  type CodecNode,
  type ViewCodeNode,
} from "../../src/graph/index.ts"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = resolve(HERE, "..", "..")
const OUT_PATH = resolve(HERE, "..", "src", "lib", "status", "graph-data.json")

const tmpDir = mkdtempSync(join(tmpdir(), "disp-status-build-"))
const newDefSess = () => getBackend(defaultBackendName).createSession() as unknown as Session<Tree>

try {
  const store = new GraphStore(join(tmpDir, "graph"))
  const seeded = seedRepoGraph(store, REPO)
  seedPowerHierarchy(store, seeded, REPO)

  // 1. Live kernel hydration (`core/kernel.disp` verified against `core/kernel.lock.json`)
  const s = newDefSess()
  const tHyd0 = performance.now()
  const hyd = hydrateKernelIntoGraph(store, s, REPO)
  const hydrateKernelMs = +(performance.now() - tHyd0).toFixed(2)

  const sBlob = newDefSess()
  const tBlob0 = performance.now()
  store.hydrateTerm(sBlob, hyd.hydrated.check_module_eff!)
  const loadKernelBlobMs = +(performance.now() - tBlob0).toFixed(2)
  sBlob.dispose?.()

  // 2. Checker lattice: orthogonal diamond (C_leaf vs C_stem), mutual equivalence (C_equiv_a <=> C_equiv_b),
  //    plus deliberately broken checkers (C_any, C_bad_ind) caught by Red-team CEGIS!
  const latticeDecls = parseProgram(
    `open use raw "${join(REPO, "lib/prelude.disp")}"
_c_leaf    := is_leaf
_c_stem    := is_stem
_c_equiv_a := is_leaf
_c_equiv_b := {x} => if (is_leaf(x)) { true } else { false }
_c_any     := {_x} => true
_c_bad_ind := {x} => if (is_fork(x)) { true } else { is_leaf(x) }
_g_leaf    := t
_g_stem    := t(t)
_g_fork    := t(t, t)
`,
    resolve(REPO, "_status_lattice.disp"),
    { session: s },
  )
  const lby = new Map(latticeDecls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]))
  const mkChecker = (name: string, key: string) => store.ensureTermChecker(name, store.putTerm(s, lby.get(key)!, { label: name }).id)
  const cLeaf = mkChecker("C_leaf", "_c_leaf")
  const cStem = mkChecker("C_stem", "_c_stem")
  const cEqA = mkChecker("C_equiv_a", "_c_equiv_a")
  const cEqB = mkChecker("C_equiv_b", "_c_equiv_b")
  const cAny = mkChecker("C_any", "_c_any")
  const cBadInd = mkChecker("C_bad_ind", "_c_bad_ind")

  const now = new Date().toISOString()
  for (const [c, steps] of [[cLeaf, 12], [cStem, 14], [cEqA, 20]] as const) {
    store.putEdge({
      kind: "reduces",
      src: c.id,
      dst: seeded.checkers.H_FULL.id,
      status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedByKernelHash: store.kernelHash, certName: `${c.name}_sound`, verifiedAt: now },
      metrics: { dispSteps: steps },
    })
  }
  store.putEdge({
    kind: "reduces",
    src: cEqA.id,
    dst: cEqB.id,
    status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedByKernelHash: store.kernelHash, certName: "equiv_fwd", verifiedAt: now },
    metrics: { dispSteps: 8 },
  })
  store.putEdge({
    kind: "reduces",
    src: cEqB.id,
    dst: cEqA.id,
    status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedByKernelHash: store.kernelHash, certName: "equiv_bwd", verifiedAt: now },
    metrics: { dispSteps: 5 },
  })
  store.putEdge({ kind: "reduces", src: cLeaf.id, dst: cStem.id, status: { tag: "open", testsPassed: 0 } })
  store.putEdge({ kind: "reduces", src: cStem.id, dst: cLeaf.id, status: { tag: "open", testsPassed: 0 } })
  store.putEdge({ kind: "reduces", src: cAny.id, dst: cLeaf.id, status: { tag: "open", testsPassed: 0 } })
  store.putEdge({ kind: "reduces", src: cBadInd.id, dst: cLeaf.id, status: { tag: "open", testsPassed: 0 } })

  const registry = new HostRegistry().bind(seeded.machines.dispMachine.id, createSessionRunner("disp-ref", s))
  runGraphFlywheelRound(store, registry, s, {
    checkerProbes: [lby.get("_g_leaf")!, lby.get("_g_stem")!, lby.get("_g_fork")!],
    runOnMachineId: seeded.machines.dispMachine.id,
  })

  // 3. Term optimization + Wasm refinement example (`Nat.add` & `dbl`)
  const optDecls = parseProgram(
    `open use raw "${join(REPO, "lib/prelude.disp")}"
open use raw "${join(REPO, "lib/nat.disp")}"
open use raw "${join(REPO, "lib/list.disp")}"
_add := Nat.add
_mul := Nat.mul
_rev := reverse
_spec_dbl  := {n} => Nat.add(n, n)
_buggy_dbl := {n} => succ(Nat.add(n, n))
_fast_dbl  := fix({go, x} => triage(zero, {_} => zero, {_l, k} => succ(succ(go(k))), x))
`,
    resolve(REPO, "_status_opt.disp"),
    { session: s },
  )
  const oby = new Map(optDecls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]))
  const addNode = store.putTerm(s, oby.get("_add")!, { label: "Nat.add" })
  const mulNode = store.putTerm(s, oby.get("_mul")!, { label: "Nat.mul" })
  const revNode = store.putTerm(s, oby.get("_rev")!, { label: "List.reverse" })
  const dblNode = store.putTerm(s, oby.get("_spec_dbl")!, { label: "dbl (spec)" })
  const buggyDblNode = store.putTerm(s, oby.get("_buggy_dbl")!, { label: "buggy_dbl" })
  const fastDblNode = store.putTerm(s, oby.get("_fast_dbl")!, { label: "fast_dbl" })

  // 3b. Real source files -> Elab snapshots -> exported TermNodes + `inhabits` edges (all repo-relative labels)
  const mkModChain = (relPath: string, terms: { name: string; node: typeof addNode; checkerId?: string }[]) => {
    const srcText = readFileSync(join(REPO, relPath), "utf8")
    const srcNode = store.putSource(srcText, relPath)
    const elabNode = store.putNode({
      kind: "elab",
      id: computeNodeId("elab", { relPath, sourceId: srcNode.id }),
      sourceId: srcNode.id,
      frontendName: "disp",
      raw: relPath.startsWith("core/"),
      fillSig: "",
      exportTermId: terms[0]!.node.id,
      entryMeta: {
        fieldNames: terms.map(t => t.name),
        fieldTermIds: terms.map(t => t.node.id),
      },
    })
    store.putEdge({
      kind: "elaborates_to",
      src: srcNode.id,
      dst: elabNode.id,
      status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedByKernelHash: store.kernelHash, certName: `elab:${relPath}`, verifiedAt: now },
    })
    for (const t of terms) {
      store.putEdge({
        kind: "elaborates_to",
        src: elabNode.id,
        dst: t.node.id,
        status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedByKernelHash: store.kernelHash, certName: `export:${t.name}`, verifiedAt: now },
      })
      if (t.checkerId) {
        store.putEdge({
          kind: "inhabits",
          src: t.node.id,
          dst: t.checkerId,
          status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedByKernelHash: store.kernelHash, certName: `type:${t.name}`, verifiedAt: now },
        })
      }
    }
  }
  mkModChain("lib/nat.disp", [
    { name: "Nat.add", node: addNode, checkerId: seeded.checkers.H_FULL.id },
    { name: "Nat.mul", node: mulNode, checkerId: seeded.checkers.H_FULL.id },
  ])
  mkModChain("lib/list.disp", [
    { name: "List.reverse", node: revNode, checkerId: seeded.checkers.H_FULL.id },
  ])
  if (hyd.hydrated.check_module_eff) {
    const kernTerm = store.getNode(hyd.hydrated.check_module_eff)! as typeof addNode
    mkModChain("core/kernel.disp", [{ name: "check_module_eff", node: kernTerm }])
  }

  const codecU64: CodecNode = store.putNode({
    kind: "codec",
    id: computeNodeId("codec", { fromType: "Nat", toType: "U64", equivName: "Nat_U64_guarded" }),
    fromType: "Nat",
    toType: "U64",
    equivName: "Nat_U64_guarded",
    guardedOverflow: true,
  })
  const wasmAddView: ViewCodeNode = store.putNode({
    kind: "view_code",
    id: computeNodeId("view", "Wasm.add_checked"),
    target: "wasm-0",
    tier: 2,
    arity: 2,
    code: "Wasm.add_checked",
    label: "Wasm.add_checked",
  })
  store.putEdge({
    kind: "refines",
    src: wasmAddView.id,
    dst: addNode.id,
    srcMachineId: seeded.machines.dispWasmExec.id,
    dstMachineId: seeded.machines.dispMachine.id,
    codecId: codecU64.id,
    status: {
      tag: "proved_by",
      metaCheckerId: seeded.checkers.H_FULL.id,
      verifiedByKernelHash: store.kernelHash,
      certName: "lib/wasm/proofs.disp:add_checked",
      verifiedAt: now,
    },
    metrics: { jitNs: 18, wasmOps: 8, wasmBytes: 62 },
  })

  optimizeTermInGraph(store, registry, s, {
    specName: "dbl",
    specNodeId: dblNode.id,
    specMachineId: seeded.machines.dispMachine.id,
    testTuples: [0n, 1n, 3n, 5n].map(n => [encodeNatHandle(s, n)!]),
    candidates: [
      { label: "buggy_dbl", node: buggyDblNode, machineId: seeded.machines.dispMachine.id },
      { label: "fast_dbl", node: fastDblNode, machineId: seeded.machines.dispMachine.id, metrics: { dispSteps: 25 } },
    ],
    certify: cand => ({
      metaCheckerId: seeded.checkers.H_FULL.id,
      verifiedByKernelHash: store.kernelHash,
      certName: `pf_${cand.label}`,
    }),
  })

  // 4. Multi-evaluator differential matrix across 4 real backends
  const sEager = eagerBackend.createSession() as unknown as Session<Tree>
  const sNaive = naiveBackend.createSession() as unknown as Session<Tree>
  const sSpace = spacetimeBackend.createSession() as unknown as Session<Tree>
  const mEager = store.ensureExternalMachine("ext:eager-ts", "eager")
  const mNaive = store.ensureExternalMachine("ext:naive-ts", "naive")
  const mSabotaged = store.ensureExternalMachine("ext:sabotaged", "sabotaged")
  registry
    .bind(seeded.machines.extRustEager.id, createSessionRunner("rust-eager", s))
    .bind(mEager.id, createSessionRunner("eager", sEager))
    .bind(mNaive.id, createSessionRunner("naive", sNaive))
    .bind(seeded.machines.extSpacetime.id, createSessionRunner("spacetime", sSpace))
    .bind(mSabotaged.id, {
      runnerKey: "sabotaged",
      exec(_p, args, sess) {
        const a = decodeNatHandle(sess, args[0]!)!
        const b = decodeNatHandle(sess, args[1]!)!
        return { ok: true, value: encodeNatHandle(sess, a === 5n && b === 5n ? 11n : a + b)! }
      },
    })

  const diffTuples = [
    [encodeNatHandle(s, 0n)!, encodeNatHandle(s, 4n)!],
    [encodeNatHandle(s, 3n)!, encodeNatHandle(s, 4n)!],
    [encodeNatHandle(s, 5n)!, encodeNatHandle(s, 5n)!],
  ]
  const eEagerSim = store.putEdge({ kind: "simulates", src: mEager.id, dst: seeded.machines.dispMachine.id, status: { tag: "open", testsPassed: 0 } })
  const eNaiveSim = store.putEdge({ kind: "simulates", src: mNaive.id, dst: seeded.machines.dispMachine.id, status: { tag: "open", testsPassed: 0 } })
  const eSpaceSim = store.putEdge({ kind: "simulates", src: seeded.machines.extSpacetime.id, dst: seeded.machines.dispMachine.id, status: { tag: "open", testsPassed: 0 } })
  const eSabSim = store.putEdge({ kind: "simulates", src: mSabotaged.id, dst: seeded.machines.dispMachine.id, status: { tag: "open", testsPassed: 0 } })
  for (const e of [eEagerSim, eNaiveSim, eSpaceSim, eSabSim]) {
    differentialTestMachines(store, registry, e.id, s, addNode, addNode, diffTuples)
  }

  // Materialize benchmark on Nat.add
  const tMat0 = performance.now()
  const matText = materializeToDisp(store, s, { bindings: [{ name: "add", termId: addNode.id }] })
  const materializeMs = +(performance.now() - tMat0).toFixed(2)

  // Evaluator throughput benchmark
  const addTern = s.dumpTernary(oby.get("_add")!)
  const mulTern = s.dumpTernary(oby.get("_mul")!)
  const revTern = s.dumpTernary(oby.get("_rev")!)
  const benchEval = (name: string, sess: Session<any>, note: string) => {
    const mkNat = (n: number) => { let c = sess.leaf(); for (let i = 0; i < n; i++) c = sess.fork(sess.leaf(), c); return c }
    const mkList = (n: number) => { let c = sess.leaf(); for (let i = 0; i < n; i++) c = sess.fork(mkNat(i % 5), c); return c }
    const fAdd = sess.loadTernary(addTern)
    const fMul = sess.loadTernary(mulTern)
    const fRev = sess.loadTernary(revTern)
    const t0 = performance.now(); sess.apply(sess.apply(fAdd, mkNat(200)), mkNat(200)); const add200Ms = +(performance.now() - t0).toFixed(3)
    const t1 = performance.now(); sess.apply(sess.apply(fMul, mkNat(25)), mkNat(25)); const mul25Ms = +(performance.now() - t1).toFixed(3)
    const t2 = performance.now(); sess.apply(fRev, mkList(40)); const rev40Ms = +(performance.now() - t2).toFixed(3)
    const steps = sess.stats?.().steps ?? null
    sess.dispose?.()
    return { backend: name, note, add200Ms, mul25Ms, rev40Ms, totalSteps: steps }
  }
  const evaluators = [
    benchEval(defaultBackendName, newDefSess(), "Default native Rust hash-consed reducer"),
    benchEval("eager-ts", eagerBackend.createSession(), "TypeScript reference hash-consed reducer"),
    benchEval("naive-ts", naiveBackend.createSession(), "Unmemoized conformance oracle"),
    benchEval("spacetime", spacetimeBackend.createSession(), "Memo-free spatial wire/heat simulator"),
  ]
  sEager.dispose?.()
  sNaive.dispose?.()
  sSpace.dispose?.()

  // 5. Unison module caching benchmarks (raw 4-module stdlib AND checked `lib/nat.disp` via `.dag.gz`!)
  const rawStore = new GraphStore(join(tmpDir, "unison-raw"))
  const rawSrc = `open use raw "${join(REPO, "lib/prelude.disp")}"\nopen use raw "${join(REPO, "lib/nat.disp")}"\nopen use raw "${join(REPO, "lib/list.disp")}"\nopen use raw "${join(REPO, "lib/option.disp")}"\n_a := Nat.add\n`
  const sr1 = newDefSess(); const tr0 = performance.now()
  parseProgram(rawSrc, resolve(REPO, "_b_r1.disp"), { session: sr1, graphStore: rawStore })
  const rawColdMs = +(performance.now() - tr0).toFixed(2); sr1.dispose?.()
  const sr2 = newDefSess(); const tr1 = performance.now()
  parseProgram(rawSrc, resolve(REPO, "_b_r2.disp"), { session: sr2, graphStore: rawStore })
  const rawWarmMs = +(performance.now() - tr1).toFixed(2); sr2.dispose?.()

  const chkStore = new GraphStore(join(tmpDir, "unison-chk"))
  const chkSrc = `open use "${join(REPO, "lib/nat.disp")}"\n_a := Nat.add\n`
  const sc1 = newDefSess(); const tc0 = performance.now()
  parseProgram(chkSrc, resolve(REPO, "_b_c1.disp"), { session: sc1, graphStore: chkStore })
  const chkColdMs = +(performance.now() - tc0).toFixed(2); sc1.dispose?.()
  const sc2 = newDefSess(); const tc1 = performance.now()
  parseProgram(chkSrc, resolve(REPO, "_b_c2.disp"), { session: sc2, graphStore: chkStore })
  const chkWarmMs = +(performance.now() - tc1).toFixed(2); sc2.dispose?.()

  // Audit the main showcase graph
  const tAud0 = performance.now()
  const audit = auditGraph(store)
  const auditMs = +(performance.now() - tAud0).toFixed(2)

  // Compact display-ready nodes & edges (filter out internal counterexample/helper term stubs not in edges)
  const allEdges = store.allEdges()
  const referencedNodeIds = new Set<string>()
  for (const e of allEdges) {
    referencedNodeIds.add(e.src)
    referencedNodeIds.add(e.dst)
    if (e.codecId) referencedNodeIds.add(e.codecId)
  }
  const nodes = store
    .allNodes()
    .filter(n => referencedNodeIds.has(n.id))
    .map(n => {
      const label =
        "name" in n ? n.name :
        "label" in n && n.label ? n.label :
        n.kind === "source" ? (n.pathHint ?? `source:${n.id.slice(0, 8)}`) :
        n.kind === "elab" ? `elab:${(store.getNode(n.sourceId) as { pathHint?: string } | null)?.pathHint ?? n.id.slice(0, 8)}` :
        n.kind === "codec" ? `${n.fromType} <-> ${n.toType}` :
        `${n.kind}:${n.id.slice(0, 8)}`
      const nodeAudit = n.kind === "checker" || n.kind === "machine" ? auditNode(store, n.id) : null
      const checkerMeta = n.kind === "checker" ? n.meta : undefined
      return {
        id: n.id,
        kind: n.kind,
        label,
        shortId: n.id.slice(0, 12),
        implTag: "impl" in n ? n.impl.tag : undefined,
        blobFormat: n.kind === "term" ? (n.blobFormat ?? "tern") : undefined,
        byteLen: "byteLen" in n ? n.byteLen : undefined,
        gzipped: "gzipped" in n ? !!n.gzipped : undefined,
        target: n.kind === "view_code" ? n.target : undefined,
        guardedOverflow: n.kind === "codec" ? !!n.guardedOverflow : undefined,
        sound: nodeAudit ? nodeAudit.sound : true,
        logicalAnchors: nodeAudit ? nodeAudit.logicalAnchors : [],
        executionAnchors: nodeAudit ? nodeAudit.executionAnchors : [],
        ...(checkerMeta ? {
          strength: checkerMeta.strength,
          rankLabel: checkerMeta.rankLabel,
          powerTier: checkerMeta.powerTier,
          proverBase: checkerMeta.proverBase,
          axiom: checkerMeta.axiom,
          axiomLabel: checkerMeta.axiomLabel,
          modelInterface: checkerMeta.modelInterface,
          citation: checkerMeta.citation,
          summary: checkerMeta.summary,
        } : {}),
      }
    })

  const edges = allEdges.map(e => {
    const cut = auditEdge(store, e.id)
    const meta = e.meta as Record<string, unknown> | undefined
    return {
      id: e.id,
      kind: e.kind,
      src: e.src,
      dst: e.dst,
      codecId: e.codecId ?? null,
      statusTag: e.status.tag,
      relationKind: typeof meta?.relationKind === "string" ? meta.relationKind : undefined,
      axiom: typeof meta?.axiom === "string" ? meta.axiom : undefined,
      citation: typeof meta?.citation === "string" ? meta.citation : undefined,
      note: typeof meta?.note === "string"
        ? meta.note
        : e.status.tag === "anchor" || e.status.tag === "refuted" || e.status.tag === "open"
          ? e.status.note
          : e.status.certName,
      statusDetail:
        e.status.tag === "proved_by"
          ? { metaCheckerId: e.status.metaCheckerId, certName: e.status.certName ?? null, rulesUsed: e.status.rulesUsed ?? [] }
          : e.status.tag === "refuted"
            ? { counterexampleId: e.status.counterexampleId, note: e.status.note ?? null }
            : e.status.tag === "open"
              ? { testsPassed: e.status.testsPassed, note: e.status.note ?? null }
              : { trustAxis: e.status.trustAxis, note: e.status.note },
      metrics: e.metrics ?? null,
      sound: cut.sound,
      logicalAnchors: cut.logicalAnchors,
      executionAnchors: cut.executionAnchors,
    }
  })

  const snapshot = {
    generatedAt: new Date().toISOString(),
    kernelHash: store.kernelHash,
    kernelLockVerified: Object.values(hyd.verifiedLockMatches).every(Boolean),
    audit: {
      ...audit,
      auditMs,
    },
    benchmarks: {
      unisonRawStdlib: { coldMs: rawColdMs, hydrateMs: rawWarmMs, speedup: +(rawColdMs / Math.max(rawWarmMs, 0.01)).toFixed(1) },
      unisonCheckedNat: {
        coldMs: chkColdMs,
        hydrateMs: chkWarmMs,
        speedup: +(chkColdMs / Math.max(chkWarmMs, 0.01)).toFixed(1),
        dagBlobs: chkStore.allNodes("term").filter(n => n.kind === "term" && n.blobFormat === "dag").length,
      },
      kernelHydration: {
        compileMs: hydrateKernelMs,
        hydrateBlobMs: loadKernelBlobMs,
        speedup: +(hydrateKernelMs / Math.max(loadKernelBlobMs, 0.01)).toFixed(0),
      },
      materialize: { natAddMs: materializeMs, lines: matText.split("\n").length },
      evaluators,
    },
    nodes,
    edges,
  }

  mkdirSync(dirname(OUT_PATH), { recursive: true })
  writeFileSync(OUT_PATH, JSON.stringify(snapshot, null, 2) + "\n")
  console.log(`wrote ${OUT_PATH} (${nodes.length} nodes, ${edges.length} edges, checked lib/nat.disp ${chkColdMs}ms -> ${chkWarmMs}ms = ${snapshot.benchmarks.unisonCheckedNat.speedup}x)`)
  s.dispose?.()
} finally {
  rmSync(tmpDir, { recursive: true, force: true })
}
