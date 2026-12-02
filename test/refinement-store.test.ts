// Tests for the content-addressed RefinementStore (`src/opt/store.ts`):
//   1. Session-independent Merkle SHA-256 spec hashing & granular single-function invalidation
//   2. Multi-objective Pareto frontier (`x86-latency`, `wasm-compact`, `disp-steps`, `spacetime-*`) + pruning
//   3. Real Spacetime Wiring physical measurements (`spacetimeHeatFJ`, `spacetimeWireHops`) co-located per specHash
//   4. Zero-trust check-cache wipe (`clearCheckCache`, `requireKernelHash`, `markVerified`) & strict-kernel gating

import { describe, it, expect, afterEach } from "vitest"
import { spawnSync } from "node:child_process"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  RefinementStore,
  computeKernelHash,
  hashTreeHandle,
  recordSpacetimeView,
} from "../src/opt/store.js"
import { guardTreeDomain, recordWinnerToStore } from "../evaluators/wasm-eval/flywheel/apply.js"
import { STRATEGIES } from "../evaluators/wasm-eval/flywheel/archive.js"
import { W, treeBuilder, type WFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { loadLibrary } from "../evaluators/wasm-eval/flywheel/library.js"
import { LIBRARY_PATH, runCorpusStrategy } from "../evaluators/wasm-eval/flywheel/optimize-lib.js"

const tmpDirs: string[] = []
function makeTempStoreDir(): string {
  const d = mkdtempSync(join(tmpdir(), "disp-refstore-"))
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
  const decls = parseProgram(src, resolve(`_refstore_${tag}.disp`), { session })
  return new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree]),
  )
}

function makeNat(session: Session<Tree>, n: number): Tree {
  let cur = session.leaf()
  for (let i = 0; i < n; i++) cur = session.fork(session.leaf(), cur)
  return cur
}

describe("Content-addressed RefinementStore (src/opt/store.ts)", () => {
  it("computes session-independent Merkle SHA-256 spec hashes and invalidates only edited specs", () => {
    const s1 = newSession()
    const s2 = newSession()
    try {
      const src = `
open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
open use raw "lib/list.disp"
_nat_add := Nat.add
_list_rev := reverse
`
      const a = loadDefs(s1, src, "a")
      const b = loadDefs(s2, src, "b")
      const hAdd1 = hashTreeHandle(s1, a.get("_nat_add")!)
      const hAdd2 = hashTreeHandle(s2, b.get("_nat_add")!)
      const hRev1 = hashTreeHandle(s1, a.get("_list_rev")!)
      const hRev2 = hashTreeHandle(s2, b.get("_list_rev")!)
      expect(hAdd1).toBe(hAdd2)
      expect(hRev1).toBe(hRev2)
      expect(hAdd1).not.toBe(hRev1)

      const alt = loadDefs(s2, `open use raw "lib/prelude.disp"\n_alt := {_a, b} => b\n`, "alt")
      expect(hashTreeHandle(s2, alt.get("_alt")!)).not.toBe(hAdd2)
    } finally {
      s1.dispose?.()
      s2.dispose?.()
    }
  })

  it("maintains a multi-objective Pareto frontier across targets and prunes strictly dominated views", () => {
    const dir = makeTempStoreDir()
    const s = newSession()
    try {
      const defs = loadDefs(s, `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\n_nat_add := Nat.add\n`, "pareto")
      const specHash = hashTreeHandle(s, defs.get("_nat_add")!)
      const store = new RefinementStore(dir)

      const vCompact = store.put({
        specName: "Nat.add",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 2,
        code: { kind: "compact-loop", ops: 13n },
        proof: { kind: "kernel-certified", certName: "mk_cert_wt_nat_add_full", verifiedByKernelHash: store.kernelHash },
        metrics: { jitNs: 180, wasmBytes: 94, wasmOps: 137 },
      })

      const vFast = store.put({
        specName: "Nat.add",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 2,
        code: { kind: "unrolled-loop", ops: 24n },
        proof: { kind: "kernel-certified", certName: "mk_cert_wt_nat_add_unrolled", verifiedByKernelHash: store.kernelHash },
        metrics: { jitNs: 110, wasmBytes: 142, wasmOps: 105 },
      })

      const vDominated = store.put({
        specName: "Nat.add",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 2,
        code: { kind: "bloated-loop", ops: 30n },
        proof: { kind: "kernel-certified", verifiedByKernelHash: store.kernelHash },
        metrics: { jitNs: 250, wasmBytes: 180, wasmOps: 190 },
      })

      const vDisp = store.put({
        specName: "Nat.add",
        specHash,
        tier: 1,
        target: "disp",
        arity: 2,
        code: `{a, b} => fix({go, x} => triage(b, {_} => b, {_l, k} => succ(go(k)), x))(a)`,
        proof: { kind: "kernel-certified", dispProof: "pf_nat_add", verifiedByKernelHash: store.kernelHash },
        metrics: { dispSteps: 106 },
      })

      // BigInt round-trip check from disk
      const reopened = new RefinementStore(dir)
      expect((reopened.getObject<{ ops: bigint }>(vCompact.viewHash))?.code.ops).toBe(13n)

      expect(reopened.bestFor(specHash, "x86-latency")!.view.viewHash).toBe(vFast.viewHash)
      expect(reopened.bestFor(specHash, "wasm-compact")!.view.viewHash).toBe(vCompact.viewHash)
      expect(reopened.bestFor(specHash, "disp-steps")!.view.viewHash).toBe(vDisp.viewHash)

      expect(reopened.pruneDominated(specHash)).toBe(1)
      const kept = reopened.viewsFor(specHash).map(v => v.viewHash)
      expect(kept).toContain(vCompact.viewHash)
      expect(kept).toContain(vFast.viewHash)
      expect(kept).toContain(vDisp.viewHash)
      expect(kept).not.toContain(vDominated.viewHash)
    } finally {
      s.dispose?.()
    }
  })

  it("co-locates real Spacetime Wiring physical measurements with other target views under one specHash", () => {
    const dir = makeTempStoreDir()
    const s = newSession()
    try {
      const defs = loadDefs(s, `
open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
_add_spec := Nat.add
_add_fast := {a, b} => fix({go, x} => triage(b, {_} => b, {_l, k} => succ(go(k)), x))(a)
`, "sp")
      const addSpec = defs.get("_add_spec")!
      const addFast = defs.get("_add_fast")!
      const specHash = hashTreeHandle(s, addSpec)
      const store = new RefinementStore(dir)
      const argTuples = [[makeNat(s, 3), makeNat(s, 2)], [makeNat(s, 5), makeNat(s, 4)]]

      const spSpec = recordSpacetimeView(store, s, {
        specName: "Nat.add",
        specHandle: addSpec,
        implHandle: addSpec,
        arity: 2,
        argTuples,
        proof: { kind: "kernel-certified", dispProof: "Path.refl" },
      })
      const spFast = recordSpacetimeView(store, s, {
        specName: "Nat.add",
        specHandle: addSpec,
        implHandle: addFast,
        arity: 2,
        argTuples,
        proof: { kind: "kernel-certified", dispProof: "pf_nat_add" },
      })

      expect(spFast.results).toEqual(spSpec.results)
      expect(spFast.results[0]).toBe(s.dumpTernary(makeNat(s, 5)))
      expect(spFast.results[1]).toBe(s.dumpTernary(makeNat(s, 9)))
      expect(spFast.view.metrics.spacetimeHeatFJ!).toBeLessThan(spSpec.view.metrics.spacetimeHeatFJ!)
      expect(spFast.view.metrics.spacetimeWireHops!).toBeLessThan(spSpec.view.metrics.spacetimeWireHops!)

      const vWasm = store.put({
        specName: "Nat.add",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 2,
        code: "wt_nat_add",
        proof: { kind: "kernel-certified", verifiedByKernelHash: store.kernelHash },
        metrics: { jitNs: 135, wasmBytes: 94 },
      })

      expect(store.bestFor(specHash, "x86-latency")!.view.viewHash).toBe(vWasm.viewHash)
      expect(store.bestFor(specHash, "spacetime-heat")!.view.viewHash).toBe(spFast.view.viewHash)
      expect(store.bestFor(specHash, "spacetime-wires")!.view.viewHash).toBe(spFast.view.viewHash)

      expect(store.pruneDominated(specHash)).toBe(1)
      const kept = store.viewsFor(specHash).map(v => v.viewHash)
      expect(kept).toContain(spFast.view.viewHash)
      expect(kept).toContain(vWasm.viewHash)
      expect(kept).not.toContain(spSpec.view.viewHash)
    } finally {
      s.dispose?.()
    }
  })

  it("enforces strict-kernel gating and supports zero-trust check-cache wipe + kernel-hash revalidation", () => {
    const dir = makeTempStoreDir()
    const kHash = computeKernelHash()
    const s = newSession()
    try {
      const defs = loadDefs(s, `
open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
open use raw "lib/list.disp"
_nat_add := Nat.add
_list_rev := reverse
`, "strict")
      const natAdd = defs.get("_nat_add")!
      const listRev = defs.get("_list_rev")!
      const store = new RefinementStore(dir, kHash)

      const vAdd = store.put({
        specName: "Nat.add",
        specHash: hashTreeHandle(s, natAdd),
        tier: 2,
        target: "wasm-0",
        arity: 2,
        code: "wt_nat_add",
        proof: { kind: "kernel-certified", verifiedByKernelHash: kHash },
        metrics: { jitNs: 140 },
      })
      store.put({
        specName: "List.rev",
        specHash: hashTreeHandle(s, listRev),
        tier: 2,
        target: "wasm-0",
        arity: 1,
        code: "wt_list_rev",
        proof: { kind: "bounded-exhaustive", verifiedByKernelHash: kHash },
        metrics: { jitNs: 120 },
      })

      const installed: string[] = []
      const rep = store.installForBindings(
        s,
        [{ name: "Nat.add", handle: natAdd }, { name: "List.rev", handle: listRev }],
        "x86-latency",
        (_h, v) => { installed.push(v.specName); return true },
        { target: "wasm-0", tier: 2, strictKernel: true, requireKernelHash: kHash },
      )
      expect(rep.hits.map(h => h.name)).toEqual(["Nat.add"])
      expect(rep.skippedStrict).toEqual(["List.rev"])
      expect(installed).toEqual(["Nat.add"])

      expect(store.clearCheckCache()).toBe(2)
      const stale = store.installForBindings(
        s,
        [{ name: "Nat.add", handle: natAdd }],
        "x86-latency",
        () => true,
        { target: "wasm-0", tier: 2, strictKernel: true, requireKernelHash: kHash },
      )
      expect(stale.hits).toEqual([])
      expect(stale.staleKernel).toEqual(["Nat.add"])

      store.markVerified(vAdd.viewHash, kHash)
      const fresh = store.installForBindings(
        s,
        [{ name: "Nat.add", handle: natAdd }],
        "x86-latency",
        () => true,
        { target: "wasm-0", tier: 2, strictKernel: true, requireKernelHash: kHash },
      )
      expect(fresh.hits.map(h => h.name)).toEqual(["Nat.add"])
    } finally {
      s.dispose?.()
    }
  })
})

const wtNatAddCompact: WFunc = W.tfunc(2, 0, 0, [
  W.loop([
    W.lget(0), W.ttag,
    W.if([
      W.lget(0), W.tchild1, W.lset(0),
      W.tleaf, W.lget(1), W.tmkfork, W.lset(1),
      W.br(1),
    ], []),
  ]),
  W.lget(1),
])

describe.skipIf(!wasmEvalAvailable())("RefinementStore Wasm-0/1 integration", () => {
  it("co-locates Spacetime Wiring (physical heat & wire hops) and Wasm-0 views under the same specHash", () => {
    const dir = makeTempStoreDir()
    const s = wasmEvalBackend.createSession()
    try {
      const src = `
open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
_add_spec := Nat.add
_add_fast := {a, b} => fix({go, x} => triage(b, {_} => b, {_l, k} => succ(go(k)), x))(a)
`
      const decls = parseProgram(src, resolve("_refstore_sp.disp"), {
        session: s as unknown as Session<Tree>,
      })
      const by = new Map(
        decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
      )
      const addSpec = by.get("_add_spec")!
      const addFast = by.get("_add_fast")!
      const specHash = hashTreeHandle(s, addSpec)
      const store = new RefinementStore(dir)
      const b = treeBuilder(s)
      const argTuples = [[b.nat(3), b.nat(2)], [b.nat(5), b.nat(4)]]

      const spSpec = recordSpacetimeView(store, s, {
        specName: "Nat.add",
        specHandle: addSpec,
        implHandle: addSpec,
        arity: 2,
        argTuples,
        proof: { kind: "kernel-certified", dispProof: "Path.refl" },
      })
      const spFast = recordSpacetimeView(store, s, {
        specName: "Nat.add",
        specHandle: addSpec,
        implHandle: addFast,
        arity: 2,
        argTuples,
        proof: { kind: "kernel-certified", dispProof: "pf_nat_add" },
      })

      expect(spFast.results).toEqual(spSpec.results)
      expect(spFast.results[0]).toBe(s.dumpTernary(b.nat(5)))
      expect(spFast.results[1]).toBe(s.dumpTernary(b.nat(9)))
      expect(spFast.view.metrics.spacetimeHeatFJ!).toBeLessThan(spSpec.view.metrics.spacetimeHeatFJ!)
      expect(spFast.view.metrics.spacetimeWireHops!).toBeLessThan(spSpec.view.metrics.spacetimeWireHops!)

      const vWasm = recordWinnerToStore(store, s, {
        specName: "Nat.add",
        specHandle: addSpec,
        code: guardTreeDomain(wtNatAddCompact, "nat"),
        arity: 2,
        proof: { kind: "kernel-certified", certName: "mk_cert_wt_nat_add_full" },
        metrics: { jitNs: 135, wasmOps: 137 },
        cacheWasmBytes: true,
      })

      expect(store.bestFor(specHash, "x86-latency")!.view.viewHash).toBe(vWasm.viewHash)
      expect(store.bestFor(specHash, "wasm-compact")!.view.viewHash).toBe(vWasm.viewHash)
      expect(store.bestFor(specHash, "spacetime-heat")!.view.viewHash).toBe(spFast.view.viewHash)
      expect(store.bestFor(specHash, "spacetime-wires")!.view.viewHash).toBe(spFast.view.viewHash)

      expect(store.pruneDominated(specHash)).toBe(1)
      const kept = store.viewsFor(specHash).map(v => v.viewHash)
      expect(kept).toContain(spFast.view.viewHash)
      expect(kept).toContain(vWasm.viewHash)
      expect(kept).not.toContain(spSpec.view.viewHash)
    } finally {
      s.dispose()
    }
  })

  it("closes the flywheel loop: optimize-lib persists to RefinementStore and src/run.ts --opt-objective loads it", async () => {
    const dir = makeTempStoreDir()
    const store = new RefinementStore(dir)
    const lib = loadLibrary(LIBRARY_PATH)

    const report = await runCorpusStrategy(STRATEGIES.egraphOnly, {
      targetNames: ["Nat.add"],
      library: lib,
      store,
    })
    expect(report.targets).toHaveLength(1)
    expect(report.targets[0].storedViewHash).not.toBeNull()
    expect(report.targets[0].wasmBytes).toBeGreaterThan(0)
    expect(store.stats().specs).toBe(1)

    const probeFile = join(dir, "probe_nat_add.disp")
    writeFileSync(probeFile, [
      `open use raw "${resolve("lib/prelude.disp")}"`,
      `open use raw "${resolve("lib/nat.disp")}"`,
      `test Nat.add(20, 22) = 42`,
      ``,
    ].join("\n"))

    const res = spawnSync(
      process.execPath,
      [
        resolve("node_modules/tsx/dist/cli.mjs"),
        resolve("src/run.ts"),
        "--evaluator=wasm-eval",
        "--opt-objective=x86-latency",
        `--opt-store=${dir}`,
        probeFile,
      ],
      { encoding: "utf-8", env: { ...process.env, DISP_MEMO_CACHE: "0" } },
    )
    expect(res.status).toBe(0)
    expect(res.stdout).toContain("passed: 1, failed: 0 [wasm-eval]")
    expect(res.stderr).toContain("[opt] objective=x86-latency: installed 1 view(s)")
    expect(res.stderr).toContain(report.targets[0].storedViewHash!.slice(0, 8))
  }, 60_000)
})
