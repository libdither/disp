/// End-to-end Stress Tests for the Unified Content-Addressed Graph (`src/graph/`):
///   1. Multi-evaluator differential matrix across 4 real backends (`eager`, `naive`, `rust-eager`, `spacetime`)
///      + sabotaged evaluator detection & policy poisoning
///   2. Real checker lattice with diamonds (`C_leaf` vs `C_stem`), valid mutual equivalences (`A ⇔ B`),
///      circular-trust rejection, live `core/kernel.disp` hydration against `core/kernel.lock.json`,
///      `bestCheckerFor`, and cross-session persistent CEGIS counterexamples
///   3. Bidirectional Store ↔ `.disp` round-trip (`file -> store -> materializeToDisp -> re-parse` with
///      bit-identical Merkle SHA-256 hashes + `--verify-replay` bypass)
///   4. End-to-end `optimizeTermInGraph` loop (buggy vs slow vs fast Disp candidates), `RefinementStore.put`
///      -> `spotwiseApply` under `Lean 4`/`Rocq 9` anchors, and `WTFunc` Trap fallback on Cranelift JIT

import { describe, it, expect, afterEach } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import { eagerBackend } from "../src/eval/eager.js"
import { naiveBackend } from "../src/eval/naive.js"
import { spacetimeBackend } from "../src/eval/spacetime.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { W, type WFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { T as ET } from "../evaluators/wasm-eval/flywheel/disp-egraph.js"
import { runEgraphIntoGraph } from "../evaluators/wasm-eval/flywheel/graph-bridge.js"
import {
  auditEdge,
  auditGraph,
  auditNode,
  bestCheckerFor,
  computeNodeId,
  createSessionRunner,
  createWasmJitRunner,
  decodeNatHandle,
  differentialTestMachines,
  encodeNatHandle,
  GraphStore,
  hashTreeHandle,
  HostRegistry,
  hydrateKernelIntoGraph,
  loadCounterexamplePool,
  materializeToDisp,
  optimizeTermInGraph,
  recoverSourceFromGraph,
  replayEdge,
  runGraphFlywheelRound,
  satisfiesPolicy,
  seedRepoGraph,
  spotwiseApply,
  type TrustPolicy,
  type ViewCodeNode,
} from "../src/graph/index.js"
import { RefinementStore } from "../src/opt/store.js"

const tmpDirs: string[] = []
function makeTempDir(prefix = "disp-gstress-"): string {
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

function loadDefs(session: Session<Tree>, src: string, tag: string): Map<string, Tree> {
  const decls = parseProgram(src, resolve(`_gstress_${tag}.disp`), { session })
  return new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]),
  )
}

describe("Stress Test 1: Multi-evaluator differential matrix (4 real backends + sabotaged runner)", () => {
  it("cross-checks eager, naive, rust-eager, and spacetime in one HostRegistry and catches a sabotaged runner", () => {
    const dir = makeTempDir()
    const sDefault = newSession()
    const sEager = eagerBackend.createSession() as unknown as Session<Tree>
    const sNaive = naiveBackend.createSession() as unknown as Session<Tree>
    const sSpacetime = spacetimeBackend.createSession() as unknown as Session<Tree>

    try {
      const store = new GraphStore(dir)
      const defs = loadDefs(
        sDefault,
        `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\n_add := Nat.add\n`,
        "multieval",
      )
      const addNode = store.putTerm(sDefault, defs.get("_add")!, { label: "Nat.add" })

      const mDefault = store.ensureExternalMachine("ext:default", defaultBackendName)
      const mEager = store.ensureExternalMachine("ext:eager", "eager")
      const mNaive = store.ensureExternalMachine("ext:naive", "naive")
      const mSpacetime = store.ensureExternalMachine("ext:spacetime", "spacetime")
      const mSabotaged = store.ensureExternalMachine("ext:sabotaged", "sabotaged")

      const registry = new HostRegistry()
        .bind(mDefault.id, createSessionRunner(defaultBackendName, sDefault))
        .bind(mEager.id, createSessionRunner("eager", sEager))
        .bind(mNaive.id, createSessionRunner("naive", sNaive))
        .bind(mSpacetime.id, createSessionRunner("spacetime", sSpacetime))
        .bind(mSabotaged.id, {
          runnerKey: "sabotaged",
          exec(_prog, args, sess) {
            const a = decodeNatHandle(sess, args[0]!)!
            const b = decodeNatHandle(sess, args[1]!)!
            // Agrees on small inputs, lies on a === 5 && b === 5!
            const sum = a === 5n && b === 5n ? 11n : a + b
            return { ok: true, value: encodeNatHandle(sess, sum)! }
          },
        })

      const eDefEager = store.putEdge({ kind: "simulates", src: mDefault.id, dst: mEager.id, status: { tag: "open", testsPassed: 0 } })
      const eNaiveEager = store.putEdge({ kind: "simulates", src: mNaive.id, dst: mEager.id, status: { tag: "open", testsPassed: 0 } })
      const eSpaceEager = store.putEdge({ kind: "simulates", src: mSpacetime.id, dst: mEager.id, status: { tag: "open", testsPassed: 0 } })
      const eSabotaged = store.putEdge({ kind: "simulates", src: mSabotaged.id, dst: mEager.id, status: { tag: "open", testsPassed: 0 } })

      const tuples = [
        [encodeNatHandle(sDefault, 0n)!, encodeNatHandle(sDefault, 4n)!],
        [encodeNatHandle(sDefault, 3n)!, encodeNatHandle(sDefault, 4n)!],
        [encodeNatHandle(sDefault, 5n)!, encodeNatHandle(sDefault, 5n)!],
      ]

      // All 4 real evaluators must agree 100% across every tuple
      for (const edge of [eDefEager, eNaiveEager, eSpaceEager]) {
        const res = differentialTestMachines(store, registry, edge.id, sDefault, addNode, addNode, tuples)
        expect(res.agreed).toBe(true)
        expect(res.tested).toBe(3)
        const updated = store.getEdge(edge.id)!
        expect(updated.status.tag).toBe("open")
        if (updated.status.tag === "open") expect(updated.status.testsPassed).toBe(3)
      }

      // Sabotaged runner must be caught on tuple #2 ([5, 5]) and permanently refuted!
      const badRes = differentialTestMachines(store, registry, eSabotaged.id, sDefault, addNode, addNode, tuples)
      expect(badRes.agreed).toBe(false)
      expect(badRes.counterexampleId).toBeDefined()
      expect(store.getEdge(eSabotaged.id)?.status.tag).toBe("refuted")

      // Policy allows the 3 verified real pairs (`minTests: 3`) and permanently blocks the sabotaged runner
      const policy: TrustPolicy = {
        allowedLogicalAnchors: new Set(),
        allowedExecutionAnchors: new Set([mDefault.id, mEager.id, mNaive.id, mSpacetime.id, mSabotaged.id]),
        allowOpenSimulations: { minTests: 3 },
      }
      expect(satisfiesPolicy(store, eDefEager.id, policy).ok).toBe(true)
      expect(satisfiesPolicy(store, eNaiveEager.id, policy).ok).toBe(true)
      expect(satisfiesPolicy(store, eSpaceEager.id, policy).ok).toBe(true)
      expect(satisfiesPolicy(store, eSabotaged.id, policy).ok).toBe(false)
    } finally {
      sDefault.dispose?.()
      sEager.dispose?.()
      sNaive.dispose?.()
      sSpacetime.dispose?.()
    }
  })
})

describe("Stress Test 2: Checker lattice (diamonds, mutual equivalences, bad checkers, live kernel hydration, CEGIS)", () => {
  it("hydrates core/kernel.disp matching lock hashes, supports diamonds & A<=>B equivalences, blocks cycles, and persists CEGIS across sessions", () => {
    const dir = makeTempDir("disp-gstress-lattice-")
    const s1 = newSession()
    try {
      const store = new GraphStore(dir)
      const seeded = seedRepoGraph(store)
      const registry = new HostRegistry().bind(seeded.machines.dispMachine.id, createSessionRunner("disp-ref", s1))

      // 1. Live kernel hydration: compile real core/kernel.disp and check Merkle hashes match core/kernel.lock.json!
      const hyd = hydrateKernelIntoGraph(store, s1)
      expect(hyd.verifiedLockMatches.check_module_eff).toBe(true)
      expect(hyd.verifiedLockMatches.H_FULL).toBe(true)
      expect(hyd.verifiedLockMatches.H_PURE).toBe(true)

      // 2. Build a diverse checker lattice:
      //   - Orthogonal diamond: C_leaf vs C_stem (neither reduces to the other, both reduce to H_FULL)
      //   - Valid mutual equivalence: C_equiv_A <=> C_equiv_B (both proved by H_FULL, anchored to H_FULL)
      //   - Broken checkers: C_any (accepts everything), C_bad_ind (accepts non-leaf loop witness)
      //   - Ungrounded circular pair: C_circ_1 <=> C_circ_2 (proving each other with no anchor)
      const defs = loadDefs(s1, `
open use raw "lib/prelude.disp"
_c_leaf    := is_leaf
_c_stem    := is_stem
_c_equiv_a := is_leaf
_c_equiv_b := {x} => if (is_leaf(x)) { true } else { false }
_c_any     := {_x} => true
_c_bad_ind := {x} => if (is_fork(x)) { true } else { is_leaf(x) }
_c_circ_1  := {x} => is_leaf(x)
_c_circ_2  := {x} => if (is_leaf(x)) { true } else { false }
_g_leaf    := t
_g_stem    := t(t)
_g_fork    := t(t, t)
`, "lattice")

      const mkChecker = (name: string, key: string) => {
        const tn = store.putTerm(s1, defs.get(key)!, { label: name })
        return store.ensureTermChecker(name, tn.id)
      }
      const cLeaf = mkChecker("C_leaf", "_c_leaf")
      const cStem = mkChecker("C_stem", "_c_stem")
      const cEqA = mkChecker("C_equiv_a", "_c_equiv_a")
      const cEqB = mkChecker("C_equiv_b", "_c_equiv_b")
      const cAny = mkChecker("C_any", "_c_any")
      const cBadInd = mkChecker("C_bad_ind", "_c_bad_ind")
      const cCirc1 = store.ensureTermChecker("C_circ_1", computeNodeId("circ", "1"))
      const cCirc2 = store.ensureTermChecker("C_circ_2", computeNodeId("circ", "2"))

      const now = new Date().toISOString()
      // Anchor C_leaf, C_stem, C_equiv_a to H_FULL
      for (const [c, steps] of [[cLeaf, 12], [cStem, 14], [cEqA, 20]] as const) {
        store.putEdge({
          kind: "reduces",
          src: c.id,
          dst: seeded.checkers.H_FULL.id,
          status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedAt: now },
          metrics: { dispSteps: steps },
        })
      }

      // Valid horizontal mutual equivalence: C_equiv_a <=> C_equiv_b (both proved by H_FULL!)
      const eAB = store.putEdge({
        kind: "reduces",
        src: cEqA.id,
        dst: cEqB.id,
        status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedAt: now },
        metrics: { dispSteps: 8 },
      })
      const eBA = store.putEdge({
        kind: "reduces",
        src: cEqB.id,
        dst: cEqA.id,
        status: { tag: "proved_by", metaCheckerId: seeded.checkers.H_FULL.id, verifiedAt: now },
        metrics: { dispSteps: 5 },
      })

      // Bug #1 regression check: valid mutual equivalence MUST stay acyclic & sound!
      expect(auditEdge(store, eAB.id).sound).toBe(true)
      expect(auditEdge(store, eBA.id).sound).toBe(true)
      expect(auditEdge(store, eBA.id).cycles).toEqual([])
      expect(auditNode(store, cEqB.id).logicalAnchors).toContain(seeded.checkers.lean4.id)

      // Orthogonal diamond Open edges + broken checkers Open edges
      const eLeafToStem = store.putEdge({ kind: "reduces", src: cLeaf.id, dst: cStem.id, status: { tag: "open", testsPassed: 0 } })
      const eStemToLeaf = store.putEdge({ kind: "reduces", src: cStem.id, dst: cLeaf.id, status: { tag: "open", testsPassed: 0 } })
      const eAnyToLeaf = store.putEdge({ kind: "reduces", src: cAny.id, dst: cLeaf.id, status: { tag: "open", testsPassed: 0 } })
      const eBadIndToLeaf = store.putEdge({ kind: "reduces", src: cBadInd.id, dst: cLeaf.id, status: { tag: "open", testsPassed: 0 } })

      // Round 1 Red-team: must separate C_leaf <> C_stem (diamond!) AND refute C_any & C_bad_ind
      const r1 = runGraphFlywheelRound(store, registry, s1, {
        checkerProbes: [defs.get("_g_leaf")!, defs.get("_g_stem")!, defs.get("_g_fork")!],
        runOnMachineId: seeded.machines.dispMachine.id,
      })
      expect(r1.refuted).toContain(eLeafToStem.id)
      expect(r1.refuted).toContain(eStemToLeaf.id)
      expect(r1.refuted).toContain(eAnyToLeaf.id)
      expect(r1.refuted).toContain(eBadIndToLeaf.id)

      // Even after separation witnesses `C_leaf ⊄ C_stem` and `C_stem ⊄ C_leaf`, BOTH C_leaf and C_stem
      // remain sound relative to H_FULL (OR-choice ignores refuted separation branches)!
      expect(auditNode(store, cLeaf.id).sound).toBe(true)
      expect(auditNode(store, cStem.id).sound).toBe(true)
      // Meanwhile C_any and C_bad_ind have ONLY refuted outgoing edges -> unsound!
      expect(auditNode(store, cAny.id).sound).toBe(false)
      expect(auditNode(store, cBadInd.id).sound).toBe(false)

      // Zero-trust replay confirms every refutation
      expect(replayEdge(store, registry, eLeafToStem.id, s1).ok).toBe(true)
      expect(replayEdge(store, registry, eBadIndToLeaf.id, s1).ok).toBe(true)

      // bestCheckerFor must select C_equiv_b (dispSteps = 5) over C_leaf (12), C_stem (14), C_equiv_a (20)!
      const policy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set(),
        objective: "disp-steps",
      }
      const best = bestCheckerFor(store, registry, policy, seeded.checkers.H_FULL.id)
      expect(best?.checker.id).toBe(cEqB.id)
      expect(best?.score).toBe(5)

      // Ungrounded circular pair (`C_circ_1 <=> C_circ_2` with no anchor) MUST be caught as a cycle!
      store.putEdge({ kind: "reduces", src: cCirc1.id, dst: cCirc2.id, status: { tag: "proved_by", metaCheckerId: cCirc2.id, verifiedAt: now } })
      const eCirc21 = store.putEdge({ kind: "reduces", src: cCirc2.id, dst: cCirc1.id, status: { tag: "proved_by", metaCheckerId: cCirc1.id, verifiedAt: now } })
      expect(auditEdge(store, eCirc21.id).sound).toBe(false)
      expect(auditEdge(store, eCirc21.id).cycles.length).toBeGreaterThan(0)
      expect(auditGraph(store).acyclic).toBe(false)
    } finally {
      s1.dispose?.()
    }

    // 3. Cross-session persistent CEGIS pool: reopen store in a brand-new Session with ZERO new probes!
    const s2 = newSession()
    try {
      const reopened = new GraphStore(dir)
      const pool = loadCounterexamplePool(reopened, s2, { kinds: ["reduces"] })
      expect(pool.handles.length).toBeGreaterThanOrEqual(2)

      const defs2 = loadDefs(s2, `open use raw "lib/prelude.disp"\n_c_leaf := is_leaf\n_c_any2 := {_x} => true\n`, "cegis2")
      const cLeaf2 = reopened.ensureTermChecker("C_leaf", reopened.putTerm(s2, defs2.get("_c_leaf")!).id)
      const cAny2 = reopened.ensureTermChecker("C_any_v2", reopened.putTerm(s2, defs2.get("_c_any2")!).id)
      const eAny2 = reopened.putEdge({ kind: "reduces", src: cAny2.id, dst: cLeaf2.id, status: { tag: "open", testsPassed: 0 } })

      // Pass NO checkerProbes: persistent CEGIS pool from Session 1 must kill C_any_v2 immediately!
      const r2 = runGraphFlywheelRound(reopened, new HostRegistry(), s2, {})
      expect(r2.refuted).toContain(eAny2.id)
      expect(reopened.getEdge(eAny2.id)?.status.tag).toBe("refuted")
    } finally {
      s2.dispose?.()
    }
  })
})

describe("Stress Test 3: Bidirectional Store <-> .disp file round-trip & verifyReplay guard", () => {
  it("recovers original source, materializes DAG-shared .disp with bit-identical Merkle hashes, and respects verifyReplay", () => {
    const dir = makeTempDir("disp-gstress-rt-")
    const workDir = makeTempDir("disp-gstress-files-")
    const modPath = join(workDir, "orig.disp")
    const matPath = join(workDir, "materialized.disp")
    const relPrelude = resolve("lib/prelude.disp")
    const relNat = resolve("lib/nat.disp")

    const origSrc = `raw {
\topen use raw "${relPrelude}"
\topen use raw "${relNat}"
\tdbl := {n} => Nat.add(n, n)
\tinc := {n} => succ(n)
}
`
    writeFileSync(modPath, origSrc)

    const store = new GraphStore(dir)
    const refStore = new RefinementStore(store)
    const s1 = newSession()
    let dblId = ""
    let incId = ""
    let materializedSrc = ""

    try {
      const decls = parseProgram(`open use raw "${modPath}"\n_d := dbl\n_i := inc\n`, join(workDir, "main.disp"), {
        session: s1,
        graphStore: store,
      })
      const by = new Map(decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]))
      dblId = hashTreeHandle(s1, by.get("_d")!)
      incId = hashTreeHandle(s1, by.get("_i")!)

      // 1. Exact original source recovery from GraphStore
      expect(recoverSourceFromGraph(store, modPath)).toBe(origSrc)

      // Attach a certified Tier-1 Disp refinement view onto `dbl`
      const fastDefs = loadDefs(
        s1,
        `open use raw "lib/prelude.disp"\n_fast_dbl := fix({go, x} => triage(zero, {_} => zero, {_l, k} => succ(succ(go(k))), x))\n`,
        "matopt",
      )
      refStore.put({
        specName: "dbl",
        specHash: dblId,
        tier: 1,
        target: "disp",
        arity: 1,
        code: s1.dumpTernary(fastDefs.get("_fast_dbl")!),
        proof: { kind: "kernel-certified", verifiedByKernelHash: store.kernelHash },
        metrics: { dispSteps: 10 },
      })

      // 2. Materialize straight from GraphStore TermNodes + certified Tier-1 refinement into a standalone `.disp` file!
      materializedSrc = materializeToDisp(store, s1, {
        bindings: [
          { name: "dbl", termId: dblId, comment: "exported from GraphStore" },
          { name: "inc", termId: incId },
        ],
        includeDispRefinements: true,
      })
      writeFileSync(matPath, materializedSrc)
      expect(materializedSrc).toContain("dbl :=")
      expect(materializedSrc).toContain("dbl_opt :=")
    } finally {
      s1.dispose?.()
    }

    // 3. Re-parse the materialized `.disp` file in a brand-new Session:
    //    Merkle hashes MUST be bit-identical to the original GraphStore TermNodes, and both dbl & dbl_opt compute 2n!
    const s2 = newSession()
    try {
      const decls2 = parseProgram(
        `open use raw "${matPath}"\n_d := dbl\n_dopt := dbl_opt\n_i := inc\n`,
        join(workDir, "check_mat.disp"),
        { session: s2 },
      )
      const by2 = new Map(decls2.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]))
      expect(hashTreeHandle(s2, by2.get("_d")!)).toBe(dblId)
      expect(hashTreeHandle(s2, by2.get("_i")!)).toBe(incId)
      expect(decodeNatHandle(s2, s2.apply(by2.get("_d")!, encodeNatHandle(s2, 6n)!))).toBe(12n)
      expect(decodeNatHandle(s2, s2.apply(by2.get("_dopt")!, encodeNatHandle(s2, 6n)!))).toBe(12n)
      expect(decodeNatHandle(s2, s2.apply(by2.get("_i")!, encodeNatHandle(s2, 6n)!))).toBe(7n)
    } finally {
      s2.dispose?.()
    }
  })

  it("caches checked lib/nat.disp (pulling in lib/surface.disp) via .dag.gz blobs and honors verifyReplay", () => {
    const dir = makeTempDir("disp-gstress-dag-")
    const store = new GraphStore(dir)
    const modSrc = `open use "lib/nat.disp"\n_a := Nat.add\n`

    const s1 = newSession()
    let h1 = ""
    try {
      const d1 = parseProgram(modSrc, resolve("_gstress_chk1.disp"), { session: s1, graphStore: store })
      h1 = hashTreeHandle(s1, d1.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_a")!.tree)
      expect(store.allNodes("term").some(n => n.kind === "term" && n.blobFormat === "dag")).toBe(true)
    } finally {
      s1.dispose?.()
    }

    // Fresh Session: MUST hit GraphStore cache and return identical Merkle hash!
    const s2 = newSession()
    let hits2 = 0
    try {
      const d2 = parseProgram(modSrc, resolve("_gstress_chk2.disp"), {
        session: s2,
        graphStore: store,
        onGraphCacheHit: () => { hits2++ },
      })
      const h2 = hashTreeHandle(s2, d2.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_a")!.tree)
      expect(hits2).toBeGreaterThanOrEqual(1)
      expect(h2).toBe(h1)
    } finally {
      s2.dispose?.()
    }

    // verifyReplay: true MUST bypass GraphStore hydration for checked modules!
    const s3 = newSession()
    let hits3 = 0
    try {
      parseProgram(modSrc, resolve("_gstress_chk3.disp"), {
        session: s3,
        graphStore: store,
        verifyReplay: true,
        onGraphCacheHit: () => { hits3++ },
      })
      expect(hits3).toBe(0)
    } finally {
      s3.dispose?.()
    }
  })
})

const wtTrapFunc: WFunc = W.tfunc(1, 0, 0, [W.trap])

describe("Stress Test 4: End-to-end optimizeTermInGraph loop + RefinementStore -> spotwiseApply bridge", () => {
  it("runs Red-team + Benchmark + Blue-team over Disp candidates, refutes buggy ones, and bridges RefinementStore.put to spotwiseApply", () => {
    const dir = makeTempDir("disp-gstress-opt-")
    const s = newSession()
    try {
      const store = new GraphStore(dir)
      const seeded = seedRepoGraph(store)
      const refStore = new RefinementStore(store)

      const defs = loadDefs(s, `
open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
_spec_dbl  := {n} => Nat.add(n, n)
_buggy_dbl := {n} => succ(Nat.add(n, n))
_slow_dbl  := {n} => Nat.add(Nat.add(zero, n), Nat.add(zero, n))
_fast_dbl  := fix({go, x} => triage(zero, {_} => zero, {_l, k} => succ(succ(go(k))), x))
`, "optloop")

      const specNode = store.putTerm(s, defs.get("_spec_dbl")!, { label: "dbl" })
      const buggyNode = store.putTerm(s, defs.get("_buggy_dbl")!, { label: "buggy_dbl" })
      const slowNode = store.putTerm(s, defs.get("_slow_dbl")!, { label: "slow_dbl" })
      const fastNode = store.putTerm(s, defs.get("_fast_dbl")!, { label: "fast_dbl" })

      const registry = new HostRegistry().bind(seeded.machines.dispMachine.id, createSessionRunner("disp-ref", s))
      const testTuples = [0n, 1n, 3n, 6n].map(n => [encodeNatHandle(s, n)!])

      const rep = optimizeTermInGraph(store, registry, s, {
        specName: "dbl",
        specNodeId: specNode.id,
        specMachineId: seeded.machines.dispMachine.id,
        testTuples,
        candidates: [
          { label: "buggy_dbl", node: buggyNode, machineId: seeded.machines.dispMachine.id },
          { label: "slow_dbl", node: slowNode, machineId: seeded.machines.dispMachine.id, metrics: { dispSteps: 120 } },
          { label: "fast_dbl", node: fastNode, machineId: seeded.machines.dispMachine.id, metrics: { dispSteps: 25 } },
        ],
        certify: cand => ({
          metaCheckerId: seeded.checkers.H_FULL.id,
          verifiedByKernelHash: store.kernelHash,
          certName: `pf_${cand.label}`,
        }),
      })

      expect(rep.refutedEdges.length).toBe(1)
      expect(rep.survivingEdges.length).toBe(2)
      expect(rep.certifiedEdges.length).toBe(2)
      expect(rep.bestScore).toBe(25)
      const bestEdge = store.getEdge(rep.bestEdgeId!)!
      expect(bestEdge.src).toBe(fastNode.id)
      expect(auditEdge(store, bestEdge.id).logicalAnchors).toContain(seeded.checkers.lean4.id)

      // Bug #2 regression check: a view written through `RefinementStore.put` (`kernel-certified`)
      // MUST chain cleanly to Lean 4 & Rocq 9 anchors and dispatch via `spotwiseApply`!
      const mockRunner = {
        runnerKey: "wasm-cranelift",
        exec(_prog: unknown, args: readonly Tree[], sess: Session<Tree>) {
          const n = decodeNatHandle(sess, args[0]!)!
          return { ok: true as const, value: encodeNatHandle(sess, n * 2n)!, metrics: { jitNs: 5 } }
        },
      }
      registry.bind(seeded.machines.extWasmCranelift.id, mockRunner)

      refStore.put({
        specName: "dbl",
        specHash: specNode.id,
        tier: 2,
        target: "wasm-0",
        arity: 1,
        code: "wasm_dbl_via_refstore",
        proof: { kind: "kernel-certified", verifiedByKernelHash: store.kernelHash },
        metrics: { jitNs: 5 },
      })

      const policy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([
          seeded.machines.extWasmCranelift.id,
          seeded.machines.dispWasmExec.id,
          store.ensureExternalMachine("target:wasm-0", "wasm-0").id,
        ]),
        objective: "x86-latency",
      }
      const spot = spotwiseApply(store, registry, policy, s, defs.get("_spec_dbl")!, [encodeNatHandle(s, 7n)!])
      expect(spot.usedFastPath).toBe(true)
      expect(spot.runnerKey).toBe("wasm-cranelift")
      expect(decodeNatHandle(s, spot.value)).toBe(14n)

      // Flywheel e-graph bridge: rewrite `Nat.add(zero, n)` -> `n` via DispEGraph and certify straight into GraphStore!
      const idDefs = loadDefs(s, `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\n_add0 := {n} => Nat.add(zero, n)\n_id := {n} => n\n`, "egbridge")
      const add0Node = store.putTerm(s, idDefs.get("_add0")!, { label: "add_zero_left" })
      const egRes = runEgraphIntoGraph(store, registry, s, {
        specName: "add_zero_left",
        specTerm: ET.add(ET.zero(), ET.v("n")),
        specNodeId: add0Node.id,
        specMachineId: seeded.machines.dispMachine.id,
        metaCheckerId: seeded.checkers.H_FULL.id,
        compileTerm: () => idDefs.get("_id")!,
        testTuples: [0n, 2n, 5n].map(n => [encodeNatHandle(s, n)!]),
      })
      expect(egRes.egraph.improved).toBe(true)
      expect(egRes.graphReport?.certifiedEdges.length).toBe(1)
    } finally {
      s.dispose?.()
    }
  })

  it.skipIf(!wasmEvalAvailable())("falls back cleanly when a tree-domain WTFunc traps on Cranelift JIT (Bug #3 check)", () => {
    const dir = makeTempDir("disp-gstress-wttrap-")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const store = new GraphStore(dir)
      const seeded = seedRepoGraph(store)
      const defs = loadDefs(s, `open use raw "lib/prelude.disp"\n_inc := succ\n`, "wttrap")
      const incHandle = defs.get("_inc")!
      const incNode = store.putTerm(s, incHandle, { label: "inc" })

      const trapView: ViewCodeNode = store.putNode({
        kind: "view_code",
        id: computeNodeId("view", wtTrapFunc),
        target: "wasm-0",
        tier: 2,
        arity: 1,
        code: wtTrapFunc,
        label: "wt_trap",
      })
      store.putEdge({
        kind: "refines",
        src: trapView.id,
        dst: incNode.id,
        srcMachineId: seeded.machines.dispWasmExec.id,
        dstMachineId: seeded.machines.dispMachine.id,
        status: {
          tag: "proved_by",
          metaCheckerId: seeded.checkers.H_FULL.id,
          verifiedByKernelHash: store.kernelHash,
          verifiedAt: new Date().toISOString(),
        },
        metrics: { jitNs: 1 },
      })

      const registry = new HostRegistry().bind(seeded.machines.extWasmCranelift.id, createWasmJitRunner(ws))
      const policy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([seeded.machines.extWasmCranelift.id, seeded.machines.dispWasmExec.id]),
        objective: "x86-latency",
      }

      const res = spotwiseApply(store, registry, policy, s, incHandle, [encodeNatHandle(s, 4n)!])
      expect(res.usedFastPath).toBe(false)
      expect(res.fellBack).toBe(true)
      expect(res.fallbackReason).toContain("trap_overflow")
      expect(decodeNatHandle(s, res.value)).toBe(5n)
    } finally {
      ws.dispose()
    }
  })
})
