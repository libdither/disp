/// Tests for the unified content-addressed GraphStore (`src/graph/`) and migrated `RefinementStore`:
///   Phase 1: Content-addressed nodes/edges/blobs (`.tern` + gzip), atomic rebuild, Gödel–Löb acyclicity & anchor cut
///   Phase 2: Repo seeding (`core/kernel.lock.json` + machines), TrustPolicy-gated spotwise execution
///            (Cranelift Wasm JIT + guarded U64 overflow fallback + differential testing)
///   Phase 3: Unison module/elaborator snapshot persistence (`parseProgram({ graphStore })`), cache hits,
///            and comment/rename hash stability preserving downstream `Refines` edges
///   Phase 4: Graph Flywheel Red-team (CEGIS falsification) + Blue-team (acyclic certification) loop
///            + transparent legacy v1 RefinementStore migration

import { describe, it, expect, afterEach } from "vitest"
import { existsSync, mkdirSync, mkdtempSync, rmSync, unlinkSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import { W, type WFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  auditEdge,
  auditGraph,
  blueTeamCertifyEdge,
  computeNodeId,
  createSessionRunner,
  createWasmJitRunner,
  decodeNatHandle,
  differentialTestMachines,
  encodeNatHandle,
  GraphStore,
  hashTreeHandle,
  HostRegistry,
  queryOpenFrontier,
  replayEdge,
  runGraphFlywheelRound,
  satisfiesPolicy,
  seedRepoGraph,
  spotwiseApply,
  type CodecNode,
  type TrustPolicy,
  type ViewCodeNode,
} from "../src/graph/index.js"
import { RefinementStore } from "../src/opt/store.js"

const tmpDirs: string[] = []
function makeTempDir(prefix = "disp-graph-"): string {
  const d = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(d)
  return d
}

afterEach(() => {
  while (tmpDirs.length > 0) {
    rmSync(tmpDirs.pop()!, { recursive: true, force: true })
  }
})

function newSession(): Session<Tree> {
  return getBackend(defaultBackendName).createSession() as unknown as Session<Tree>
}

function loadDefs(session: Session<Tree>, src: string, tag: string, graphStore?: GraphStore): Map<string, Tree> {
  const decls = parseProgram(src, resolve(`_graph_${tag}.disp`), { session, graphStore })
  return new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]),
  )
}

describe("Phase 1: GraphStore persistence, blobs, and Gödel–Löb trust auditor", () => {
  it("stores and hydrates .tern + gzipped blobs, Unison names, and deterministically rebuilds index.json", () => {
    const dir = makeTempDir()
    const s1 = newSession()
    const s2 = newSession()
    try {
      const store = new GraphStore(dir)
      const defs = loadDefs(s1, `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\n_add := Nat.add\n`, "p1")
      const addNode = store.putTerm(s1, defs.get("_add")!, { label: "Nat.add" })
      store.setName("Nat.add", addNode.id)

      // Exercise large-blob transparent gzip path (> 8 KB ternary string)
      const bigTern = "2".repeat(12_000) + "0".repeat(12_001)
      const bigMeta = store.putTernaryBlob(bigTern)
      expect(bigMeta.gzipped).toBe(true)
      expect(store.getTernaryBlob(bigMeta.blobRef)).toBe(bigTern)

      // Delete index.json and reopen from disk: GraphStore must rebuild identically from nodes/ + edges/
      unlinkSync(store.indexPath)
      expect(existsSync(store.indexPath)).toBe(false)

      const reopened = new GraphStore(dir)
      expect(reopened.getName("Nat.add")).toBe(addNode.id)
      const hydrated = reopened.hydrateTerm(s2, addNode.id)
      expect(hydrated).not.toBeNull()
      expect(hashTreeHandle(s2, hydrated!)).toBe(addNode.id)
    } finally {
      s1.dispose?.()
      s2.dispose?.()
    }
  })

  it("detects circular trust cycles (Gödel–Löb invariant) and computes separate logical vs execution anchor cuts", () => {
    const dir = makeTempDir()
    const store = new GraphStore(dir)
    const seeded = seedRepoGraph(store)

    // Healthy repo seed must be strictly acyclic with Lean 4 + Rocq 9 as logical anchors
    const rep = auditGraph(store)
    expect(rep.acyclic).toBe(true)
    expect(rep.cycles).toEqual([])
    expect(rep.logicalAnchors).toContain(seeded.checkers.lean4.id)
    expect(rep.logicalAnchors).toContain(seeded.checkers.rocq9.id)
    expect(rep.executionAnchors).toContain(seeded.machines.extWasmCranelift.id)
    expect(rep.executionAnchors).toContain(seeded.machines.extRustEager.id)

    // Add a self-certifying checker `C_lob` claiming `C_lob reduces to H_FULL` proved by `C_lob` itself!
    const lobTermId = computeNodeId("test-term", "C_lob")
    const cLob = store.ensureTermChecker("C_lob", lobTermId)
    const badEdge = store.putEdge({
      kind: "reduces",
      src: cLob.id,
      dst: seeded.checkers.H_FULL.id,
      status: {
        tag: "proved_by",
        metaCheckerId: cLob.id, // circular self-certification!
        verifiedAt: new Date().toISOString(),
      },
    })

    const cut = auditEdge(store, badEdge.id)
    expect(cut.sound).toBe(false)
    expect(cut.cycles.length).toBeGreaterThan(0)
    expect(cut.cycles[0]).toContain(cLob.id)
    expect(auditGraph(store).acyclic).toBe(false)
  })

  it("transparently migrates a legacy v1 RefinementStore directory into GraphStore", () => {
    const dir = makeTempDir("disp-legacy-v1-")
    const objectsDir = join(dir, "objects")
    mkdirSync(objectsDir, { recursive: true })
    const specHash = "a".repeat(64)
    const viewHash = "b".repeat(24)
    writeFileSync(
      join(objectsDir, `${viewHash}.json`),
      JSON.stringify({
        schemaVersion: 1,
        viewHash,
        specName: "Legacy.add",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 2,
        code: "legacy_add_code",
        proof: { kind: "kernel-certified", verifiedByKernelHash: "deadbeef1234567890abcdef" },
        metrics: { jitNs: 42, wasmBytes: 64 },
        createdAt: "2026-01-01T00:00:00.000Z",
      }),
    )
    writeFileSync(
      join(dir, "index.json"),
      JSON.stringify({
        schemaVersion: 1,
        kernelHash: "deadbeef1234567890abcdef",
        entries: { [specHash]: { specName: "Legacy.add", views: [viewHash] } },
      }),
    )

    const store = new RefinementStore(dir)
    const vs = store.viewsFor(specHash)
    expect(vs.length).toBe(1)
    expect(vs[0]!.viewHash).toBe(viewHash)
    expect(vs[0]!.metrics.jitNs).toBe(42)
    expect(store.graph.getName("Legacy.add")).toBe(specHash)
    expect(store.graph.allEdges({ kind: "refines" }).length).toBe(1)
  })
})

const wasmAddChecked: WFunc = W.func(2, 1, 0, [
  W.lget(0), W.lget(1), W.bin("Add"),
  W.ltee(2), W.lget(0), W.bin("LtU"),
  W.if([W.trap], []),
  W.lget(2),
])

describe("Phase 2: HostRegistry, spotwise external execution, and differential machine testing", () => {
  it("runs spotwise via TrustPolicy-gated 2-hop (refines + simulates), respects policy denial, and catches buggy runners", () => {
    const dir = makeTempDir()
    const s = newSession()
    try {
      const store = new GraphStore(dir)
      const seeded = seedRepoGraph(store)
      const defs = loadDefs(s, `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\n_add := Nat.add\n`, "spot")
      const addHandle = defs.get("_add")!
      const addNode = store.putTerm(s, addHandle, { label: "Nat.add" })

      // Build a fast mock runner + a deliberately buggy runner to test policy gating & differential refutation
      const fastMachine = store.ensureExternalMachine("ext:mock-fast-add", "mock-fast-add")
      const buggyMachine = store.ensureExternalMachine("ext:buggy-add", "buggy-add")
      const viewNode: ViewCodeNode = store.putNode({
        kind: "view_code",
        id: computeNodeId("view", "mock-fast-add-v1"),
        target: "wasm-0",
        tier: 2,
        arity: 2,
        code: "mock-fast-add",
        label: "Nat.add@mock",
      })
      const codec: CodecNode = store.putNode({
        kind: "codec",
        id: computeNodeId("codec", { fromType: "Nat", toType: "U64", guardedOverflow: true }),
        fromType: "Nat",
        toType: "U64",
        equivName: "Nat_U64_guarded",
        guardedOverflow: true,
      })

      // Hop 1: ViewCode @ disp:Wasm.exec —refines(Nat<->U64)—> Nat.add (ProvedBy H_FULL!)
      store.putEdge({
        kind: "refines",
        src: viewNode.id,
        dst: addNode.id,
        srcMachineId: seeded.machines.dispWasmExec.id,
        dstMachineId: seeded.machines.dispMachine.id,
        codecId: codec.id,
        status: {
          tag: "proved_by",
          metaCheckerId: seeded.checkers.H_FULL.id,
          verifiedByKernelHash: store.kernelHash,
          certName: "pf_add_checked",
          verifiedAt: new Date().toISOString(),
        },
        metrics: { jitNs: 15 },
      })

      // Hop 2: fastMachine —simulates—> disp:Wasm.exec (Open with 0 tests initially)
      const fastSimEdge = store.putEdge({
        kind: "simulates",
        src: fastMachine.id,
        dst: seeded.machines.dispWasmExec.id,
        status: { tag: "open", testsPassed: 0 },
      })

      // Buggy machine —simulates—> disp:Machine (Open; differential testing must refute it!)
      const buggySimEdge = store.putEdge({
        kind: "simulates",
        src: buggyMachine.id,
        dst: seeded.machines.dispMachine.id,
        status: { tag: "open", testsPassed: 0 },
      })

      let fastCalls = 0
      const registry = new HostRegistry()
        .bind(seeded.machines.dispMachine.id, createSessionRunner("disp-ref", s))
        .bind(fastMachine.id, {
          runnerKey: "mock-fast-add",
          exec(_prog, args, sess) {
            fastCalls++
            const a = decodeNatHandle(sess, args[0]!)!
            const b = decodeNatHandle(sess, args[1]!)!
            // Simulate guarded overflow trap above 100
            if (a + b > 100n) return { ok: false, reason: "trap_overflow", detail: "mock U64 overflow" }
            return { ok: true, value: encodeNatHandle(sess, a + b)!, metrics: { jitNs: 15 } }
          },
        })
        .bind(buggyMachine.id, {
          runnerKey: "buggy-add",
          exec(_prog, args, sess) {
            const a = decodeNatHandle(sess, args[0]!)!
            const b = decodeNatHandle(sess, args[1]!)!
            return { ok: true, value: encodeNatHandle(sess, a + b + 1n)! } // off by 1!
          },
        })

      // Policy requires >= 3 differential tests on Open simulations -> currently denied (0 tests) -> falls back!
      const strictSimPolicy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([fastMachine.id, seeded.machines.dispWasmExec.id]),
        allowOpenSimulations: { minTests: 3 },
        objective: "x86-latency",
      }

      const n3 = encodeNatHandle(s, 3n)!
      const n4 = encodeNatHandle(s, 4n)!
      const rDenied = spotwiseApply(store, registry, strictSimPolicy, s, addHandle, [n3, n4])
      expect(rDenied.usedFastPath).toBe(false)
      expect(rDenied.fellBack).toBe(true)
      expect(decodeNatHandle(s, rDenied.value)).toBe(7n)
      expect(fastCalls).toBe(0)

      // Now record 5 differential passes on fastSimEdge -> policy allows spotwise fast path!
      store.recordTestOutcome(fastSimEdge.id, { agreed: true, testsDelta: 5 })
      const rFast = spotwiseApply(store, registry, strictSimPolicy, s, addHandle, [n3, n4])
      expect(rFast.usedFastPath).toBe(true)
      expect(rFast.runnerKey).toBe("mock-fast-add")
      expect(decodeNatHandle(s, rFast.value)).toBe(7n)
      expect(fastCalls).toBe(1)

      // Trigger guarded overflow (> 100): must transparently fall back to reference Session!
      const n80 = encodeNatHandle(s, 80n)!
      const n50 = encodeNatHandle(s, 50n)!
      const rOverflow = spotwiseApply(store, registry, strictSimPolicy, s, addHandle, [n80, n50])
      expect(rOverflow.usedFastPath).toBe(false)
      expect(rOverflow.fellBack).toBe(true)
      expect(rOverflow.fallbackReason).toContain("trap_overflow")
      expect(decodeNatHandle(s, rOverflow.value)).toBe(130n)

      // Differential test catches buggyMachine and permanently flips buggySimEdge to Refuted!
      const diffRes = differentialTestMachines(
        store,
        registry,
        buggySimEdge.id,
        s,
        viewNode,
        addNode,
        [[n3, n4]],
      )
      expect(diffRes.agreed).toBe(false)
      expect(diffRes.counterexampleId).toBeDefined()
      expect(store.getEdge(buggySimEdge.id)?.status.tag).toBe("refuted")
      expect(satisfiesPolicy(store, buggySimEdge.id, strictSimPolicy).ok).toBe(false)
    } finally {
      s.dispose?.()
    }
  })

  it.skipIf(!wasmEvalAvailable())("spotwise executes a real Wasm-0 WFunc on Cranelift JIT via disp:Wasm.exec <-> ext:wasm-cranelift", () => {
    const dir = makeTempDir("disp-graph-wasm-")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const store = new GraphStore(dir)
      const seeded = seedRepoGraph(store)
      const defs = loadDefs(s, `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\n_add := Nat.add\n`, "wasmspot")
      const addHandle = defs.get("_add")!
      const addNode = store.putTerm(s, addHandle, { label: "Nat.add" })

      const wasmView: ViewCodeNode = store.putNode({
        kind: "view_code",
        id: computeNodeId("view", wasmAddChecked),
        target: "wasm-0",
        tier: 2,
        arity: 2,
        code: wasmAddChecked,
        label: "Wasm.add_checked",
      })
      const codec: CodecNode = store.putNode({
        kind: "codec",
        id: computeNodeId("codec", { fromType: "Nat", toType: "U64", equivName: "Nat_U64" }),
        fromType: "Nat",
        toType: "U64",
        equivName: "Nat_U64",
        guardedOverflow: true,
      })

      // Refines edge on disp:Wasm.exec, proved by H_FULL
      store.putEdge({
        kind: "refines",
        src: wasmView.id,
        dst: addNode.id,
        srcMachineId: seeded.machines.dispWasmExec.id,
        dstMachineId: seeded.machines.dispMachine.id,
        codecId: codec.id,
        status: {
          tag: "proved_by",
          metaCheckerId: seeded.checkers.H_FULL.id,
          verifiedByKernelHash: store.kernelHash,
          certName: "lib/wasm/proofs.disp:add_checked",
          verifiedAt: new Date().toISOString(),
        },
        metrics: { jitNs: 18, wasmOps: 8 },
      })

      const registry = new HostRegistry()
        .bind(seeded.machines.extWasmCranelift.id, createWasmJitRunner(ws))

      const allowJitPolicy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([seeded.machines.extWasmCranelift.id, seeded.machines.dispWasmExec.id]),
        objective: "x86-latency",
      }

      const n17 = encodeNatHandle(s, 17n)!
      const n25 = encodeNatHandle(s, 25n)!
      const res = spotwiseApply(store, registry, allowJitPolicy, s, addHandle, [n17, n25])
      expect(res.usedFastPath).toBe(true)
      expect(res.runnerKey).toBe("wasm-cranelift")
      expect(res.simulatesEdgeId).toBe(seeded.edges.wasmSimEdge.id)
      expect(decodeNatHandle(s, res.value)).toBe(42n)

      // Removing ext:wasm-cranelift from allowedExecutionAnchors immediately disables JIT dispatch!
      const noJitPolicy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([seeded.machines.extRustEager.id]),
        objective: "x86-latency",
      }
      const resFallback = spotwiseApply(store, registry, noJitPolicy, s, addHandle, [n17, n25])
      expect(resFallback.usedFastPath).toBe(false)
      expect(resFallback.fellBack).toBe(true)
      expect(decodeNatHandle(s, resFallback.value)).toBe(42n)
    } finally {
      ws.dispose()
    }
  })
})

describe("Phase 3: Unison module/elaborator snapshot persistence", () => {
  it("caches module records across fresh Sessions and preserves TermNode hashes across comment/whitespace edits", () => {
    const dir = makeTempDir("disp-unison-")
    const modDir = makeTempDir("disp-unison-mod-")
    const modPath = join(modDir, "math_mod.disp")
    const relPrelude = resolve("lib/prelude.disp")
    const relNat = resolve("lib/nat.disp")

    const srcV1 = `
raw {
  open use raw "${relPrelude}"
  open use raw "${relNat}"
  dbl := {n} => Nat.add(n, n)
  inc := {n} => succ(n)
}
`
    writeFileSync(modPath, srcV1)

    const store = new GraphStore(dir)
    const refStore = new RefinementStore(store)

    // Session 1: cold elaboration writes SourceNode + ElabSnapshotNode + TermNodes into GraphStore
    const s1 = newSession()
    let hits1 = 0
    let dblHashV1 = ""
    try {
      const decls1 = parseProgram(`open use raw "${modPath}"\n_d := dbl\n`, join(modDir, "main.disp"), {
        session: s1,
        graphStore: store,
        onGraphCacheHit: () => { hits1++ },
      })
      const d1 = decls1.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_d")!
      dblHashV1 = hashTreeHandle(s1, d1.tree)
      expect(hits1).toBe(0)
      expect(store.allNodes("elab").length).toBeGreaterThanOrEqual(1)

      // Attach a downstream refinement view to `dbl`'s Merkle hash
      refStore.put({
        specName: "math_mod#dbl",
        specHash: dblHashV1,
        tier: 2,
        target: "wasm-0",
        arity: 1,
        code: "wasm_dbl_v1",
        proof: { kind: "kernel-certified", verifiedByKernelHash: store.kernelHash },
        metrics: { jitNs: 12 },
      })
    } finally {
      s1.dispose?.()
    }

    // Session 2 (brand-new Session, unchanged file): MUST hydrate directly from GraphStore!
    const s2 = newSession()
    const hitPaths: string[] = []
    try {
      const decls2 = parseProgram(`open use raw "${modPath}"\n_d := dbl\n`, join(modDir, "main.disp"), {
        session: s2,
        graphStore: store,
        onGraphCacheHit: abs => { hitPaths.push(abs) },
      })
      const d2 = decls2.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_d")!
      expect(hitPaths).toContain(modPath)
      expect(hashTreeHandle(s2, d2.tree)).toBe(dblHashV1)
      // Verify hydrated function actually computes dbl(5) == 10
      const res = s2.apply(d2.tree, encodeNatHandle(s2, 5n)!)
      expect(decodeNatHandle(s2, res)).toBe(10n)
    } finally {
      s2.dispose?.()
    }

    // Session 3 (Unison property): edit comments + rename local parameter `n` -> `k` in `dbl`.
    // SourceNode & ElabSnapshotNode change, but `dbl`'s TermNode Merkle hash MUST stay identical
    // so downstream RefinementStore views stay 100% valid!
    const srcV2 = `
// Refactored comments and alpha-renamed local binder!
raw {
  open use raw "${relPrelude}"
  open use raw "${relNat}"
  dbl := {k} => Nat.add(k, k)
  inc := {x} => succ(x)
}
`
    writeFileSync(modPath, srcV2)

    const s3 = newSession()
    try {
      const decls3 = parseProgram(`open use raw "${modPath}"\n_d := dbl\n`, join(modDir, "main.disp"), {
        session: s3,
        graphStore: store,
      })
      const d3 = decls3.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_d")!
      const dblHashV2 = hashTreeHandle(s3, d3.tree)
      expect(dblHashV2).toBe(dblHashV1)
      // Downstream refinement view is STILL attached with zero re-optimization!
      expect(refStore.bestFor(dblHashV2, "x86-latency")?.view.code).toBe("wasm_dbl_v1")
    } finally {
      s3.dispose?.()
    }
  })
})

describe("Phase 4: Graph Flywheel Red-team (CEGIS) + Blue-team (acyclic certification) loop", () => {
  it("refutes an unsound checker with a concrete counterexample, rejects circular proofs, and certifies a sound checker", () => {
    const dir = makeTempDir("disp-flywheel-graph-")
    const s = newSession()
    try {
      const store = new GraphStore(dir)
      const seeded = seedRepoGraph(store)
      const registry = new HostRegistry()
        .bind(seeded.machines.dispMachine.id, createSessionRunner("disp-ref", s))

      // Build 3 tiny runnable checkers in Disp:
      //   - C_ref:  accepts only leaves (`is_leaf`)
      //   - C_bad:  accepts everything (`{_x} => true`) — unsound relative to C_ref!
      //   - C_good: accepts only leaves with a guard (`{x} => if (is_leaf(x)) { true } else { false }`)
      const defs = loadDefs(s, `
open use raw "lib/prelude.disp"
_c_ref  := is_leaf
_c_bad  := {_x} => true
_c_good := {x} => if (is_leaf(x)) { true } else { false }
_probe_ok  := t
_probe_bad := t(t)
`, "fw")

      const tRef = store.putTerm(s, defs.get("_c_ref")!, { label: "C_ref" })
      const tBad = store.putTerm(s, defs.get("_c_bad")!, { label: "C_bad" })
      const tGood = store.putTerm(s, defs.get("_c_good")!, { label: "C_good" })

      const cRef = store.ensureTermChecker("C_ref", tRef.id)
      const cBad = store.ensureTermChecker("C_bad", tBad.id)
      const cGood = store.ensureTermChecker("C_good", tGood.id)

      // Anchor C_ref to H_FULL so it has a valid logical anchor cut
      store.putEdge({
        kind: "reduces",
        src: cRef.id,
        dst: seeded.checkers.H_FULL.id,
        status: {
          tag: "proved_by",
          metaCheckerId: seeded.checkers.H_FULL.id,
          verifiedByKernelHash: store.kernelHash,
          certName: "c_ref_sound",
          verifiedAt: new Date().toISOString(),
        },
      })

      // Two Open edges to explore: C_bad => C_ref (FALSE!) and C_good => C_ref (TRUE!)
      const eBad = store.putEdge({
        kind: "reduces",
        src: cBad.id,
        dst: cRef.id,
        status: { tag: "open", testsPassed: 0 },
      })
      const eGood = store.putEdge({
        kind: "reduces",
        src: cGood.id,
        dst: cRef.id,
        status: { tag: "open", testsPassed: 0 },
      })

      // Query Open frontier before the round
      const frontier = queryOpenFrontier(store)
      expect(frontier.map(f => f.edge.id)).toContain(eBad.id)
      expect(frontier.map(f => f.edge.id)).toContain(eGood.id)

      // First verify Blue-team refuses a circular self-proof (`cGood` certifying `cGood => cRef`)
      const circAttempt = blueTeamCertifyEdge(store, registry, eGood.id, s, {
        metaCheckerId: cGood.id,
      })
      expect(circAttempt.ok).toBe(false)
      expect(circAttempt.reason).toContain("circular trust")
      expect(store.getEdge(eGood.id)?.status.tag).toBe("open")

      // Run one full Red-team / Blue-team flywheel round!
      const report = runGraphFlywheelRound(store, registry, s, {
        checkerProbes: [defs.get("_probe_ok")!, defs.get("_probe_bad")!],
        runOnMachineId: seeded.machines.dispMachine.id,
        prover: edge => {
          if (edge.id === eGood.id) {
            return {
              metaCheckerId: seeded.checkers.H_FULL.id,
              verifiedByKernelHash: store.kernelHash,
              certName: "pf_c_good_to_c_ref",
            }
          }
          return null
        },
        verifyReplay: false, // H_FULL lock node is hash-pinned without full term blob in this unit test
      })

      // Red-team must have caught C_bad => C_ref with counterexample `t(t)`!
      expect(report.refuted).toContain(eBad.id)
      expect(report.counterexamples.length).toBe(1)
      expect(store.getEdge(eBad.id)?.status.tag).toBe("refuted")

      // Zero-trust replay confirms C_bad's counterexample independently!
      const replay = replayEdge(store, registry, eBad.id, s)
      expect(replay.ok).toBe(true)

      // Blue-team must have certified C_good => C_ref and shrunk the Open frontier!
      expect(report.proved).toContain(eGood.id)
      expect(store.getEdge(eGood.id)?.status.tag).toBe("proved_by")
      expect(report.after.openEdges.length).toBeLessThan(report.before.openEdges.length)
      expect(report.after.acyclic).toBe(true)

      // C_good's minimal anchor cut now reaches Lean 4 & Rocq 9 cleanly
      const goodCut = auditEdge(store, eGood.id)
      expect(goodCut.sound).toBe(true)
      expect(goodCut.logicalAnchors).toContain(seeded.checkers.lean4.id)
      expect(goodCut.logicalAnchors).toContain(seeded.checkers.rocq9.id)
    } finally {
      s.dispose?.()
    }
  })
})
