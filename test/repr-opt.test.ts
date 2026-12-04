// End-to-end tests for Track B cubical / observational representation-changing optimizations:
//   1. `List <-> DiffList` & `List <-> SnocList` (O(n^2) -> O(n) real Spacetime speedup + RefinementStore)
//   2. `Nat <-> BinNat` (canonical binary naturals + RefinementStore `RepresentationInfo` queries)
//   3. Guarded `Nat <-> U64` Wasm-0/1 (`wrapU64AsNatWTFunc`, overflow traps, off-domain fallback)
//   4. Flywheel `RepSwapWorker` (`STRATEGIES.reprAware`) + `.opt.disp` guard overlay (`emitReprOptDisp`)

import { afterEach, describe, expect, it } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import {
  RefinementStore,
  hashTreeHandle,
  measureOnSpacetime,
  recordDispView,
  recordSpacetimeView,
} from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import { STRATEGIES } from "../evaluators/wasm-eval/flywheel/archive.js"
import { buildWFunc, type WFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { runCorpusStrategy } from "../evaluators/wasm-eval/flywheel/optimize-lib.js"
import {
  REPRESENTATIONS,
  emitReprOptDisp,
  findRepresentation,
  recordReprWasmView,
  representationInfoFor,
  u64BackedNatCandidates,
} from "../evaluators/wasm-eval/flywheel/representations.js"

const tmpDirs: string[] = []
function makeTempDir(prefix: string): string {
  const d = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(d)
  return d
}

afterEach(() => {
  while (tmpDirs.length > 0) {
    rmSync(tmpDirs.pop()!, { recursive: true, force: true })
  }
})

function makeNat<H>(session: Pick<Session<H>, "leaf" | "fork">, n: number): H {
  let cur = session.leaf()
  for (let i = 0; i < n; i++) cur = session.fork(session.leaf(), cur)
  return cur
}

function makeList<H>(session: Pick<Session<H>, "leaf" | "fork">, items: readonly H[]): H {
  let cur = session.leaf()
  for (let i = items.length - 1; i >= 0; i--) cur = session.fork(items[i], cur)
  return cur
}

function loadDefs<H>(session: Session<H>, src: string, tag: string): Map<string, H> {
  const decls = parseProgram(src, resolve(`_repropt_${tag}.disp`), { session: session as unknown as Session<Tree> })
  return new Map(
    decls
      .filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def")
      .map(d => [d.name, d.tree as unknown as H]),
  )
}

describe("Track B: Representation-changing optimization & RefinementStore", () => {
  it("registers all 3 representation conversions and persists RepresentationInfo across tiers under one specHash", () => {
    expect(REPRESENTATIONS.map(r => r.id)).toEqual(["list-difflist", "nat-binnat", "nat-u64-guarded"])

    const dir = makeTempDir("disp-repropt-store-")
    const s = getBackend(defaultBackendName).createSession() as unknown as Session<Tree>
    try {
      const defs = loadDefs(
        s,
        `
open use raw "lib/prelude.disp"
open use raw "lib/list.disp"
let rec app_raw := {xs, ys} => if (xs.is_nil) { ys } else { cons(xs.head, app_raw(xs.tail, ys)) }
let rec flat_left_go := {ls, acc} => if (ls.is_nil) { acc } else { flat_left_go(ls.tail, app_raw(acc, ls.head)) }
flatten_spec := {xss} => flat_left_go(xss, [])
let rec flat_dl_go := {xss} => if (xss.is_nil) { {ys} => ys } else { let rest := flat_dl_go(xss.tail); {ys} => app_raw(xss.head, rest(ys)) }
flatten_dl := {xss} => flat_dl_go(xss)([])
`,
        "difflist_sp",
      )
      const specH = defs.get("flatten_spec")!
      const fastH = defs.get("flatten_dl")!
      const specHash = hashTreeHandle(s, specH)

      // 14 singleton lists: left-nested O(n^2) vs DiffList O(n)
      const xss = makeList(
        s,
        Array.from({ length: 14 }, (_, i) => makeList(s, [makeNat(s, i + 1)])),
      )

      const spSpec = measureOnSpacetime(s, specH, [[xss]])
      const spFast = measureOnSpacetime(s, fastH, [[xss]])
      expect(spFast.results).toEqual(spSpec.results)
      // DiffList must strictly beat left-nested append on Spacetime steps & physical heat
      expect(spFast.metrics.spacetimeSteps!).toBeLessThan(spSpec.metrics.spacetimeSteps!)
      expect(spFast.metrics.spacetimeHeatFJ!).toBeLessThan(spSpec.metrics.spacetimeHeatFJ!)

      const store = new RefinementStore(dir)
      const dlRepr = representationInfoFor(findRepresentation("list-difflist")!, { fused: true })
      const dispView = recordDispView(store, s, {
        specName: "flatten_left_spec",
        specHandle: specH,
        implHandle: fastH,
        arity: 1,
        proof: { kind: "kernel-certified", certName: "view_flatten_difflist" },
        metrics: { dispSteps: spFast.metrics.spacetimeSteps },
        representation: dlRepr,
        codeLabel: "flatten_difflist",
      })
      const spView = recordSpacetimeView(store, s, {
        specName: "flatten_left_spec",
        specHandle: specH,
        implHandle: fastH,
        arity: 1,
        argTuples: [[xss]],
        proof: { kind: "kernel-certified", certName: "view_flatten_difflist" },
        representation: dlRepr,
        codeLabel: "flatten_difflist_sp",
      })

      expect(dispView.specHash).toBe(specHash)
      expect(spView.view.specHash).toBe(specHash)
      expect(store.viewsFor(specHash, { equivName: "list_dl_equiv" }).length).toBe(2)
      expect(store.bestFor(specHash, "disp-steps", { strictKernel: true })?.view.representation?.fused).toBe(true)
      expect(store.bestFor(specHash, "spacetime-heat", { strictKernel: true })?.view.target).toBe("spacetime")
    } finally {
      s.dispose?.()
    }
  }, 60000)

  it.skipIf(!wasmEvalAvailable())(
    "verifies guarded Nat <-> U64 Wasm-0/1 candidates against lib/nat.disp specs, traps on overflow & off-domain",
    () => {
      const s = wasmEvalBackend.createSession() as WasmEvalSession
      try {
        const defs = loadDefs(
          s,
          `
open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
_add := Nat.add
_mul := Nat.mul
_dbl := Nat.dbl
_sat_sub := Nat.saturating_sub
_dist := Nat.dist
_le := Nat.le
_lt := Nat.lt
_min := Nat.min
_max := Nat.max
_halve := Nat.halve
_log2 := Nat.log2
`,
          "nat_u64",
        )

        const findCand = (arity: 1 | 2, label: string): WFunc => {
          const hit = u64BackedNatCandidates({ arity }).find(c => c.label === label)
          if (!hit) throw new Error(`missing candidate ${label}`)
          return hit.fn
        }

        const check1 = (specName: string, label: string, inputs: number[]) => {
          const specH = defs.get(specName)!
          const progH = buildWFunc(s, findCand(1, label))
          for (const a of inputs) {
            const ah = makeNat(s, a)
            const expected = s.apply(specH, ah)
            const m = s.wasmMeasureTree(progH, [ah], [], 100_000)!
            expect(m.status, `${label}(${a})`).toBe("Done")
            expect(m.agree, `${label}(${a}) JIT agrees`).toBe(true)
            expect(s.equal!(m.valueHandle, expected), `${label}(${a}) matches spec`).toBe(true)
          }
          // Off-domain stem must trap cleanly (so wasm-eval falls back to Tier-0)
          const stem = s.stem(s.leaf())
          expect(s.wasmMeasureTree(progH, [stem], [], 10_000)?.status).toBe("Trap")
        }

        const check2 = (specName: string, label: string, pairs: [number, number][]) => {
          const specH = defs.get(specName)!
          const progH = buildWFunc(s, findCand(2, label))
          for (const [a, b] of pairs) {
            const ah = makeNat(s, a)
            const bh = makeNat(s, b)
            const expected = s.apply(s.apply(specH, ah), bh)
            const m = s.wasmMeasureTree(progH, [ah, bh], [], 100_000)!
            expect(m.status, `${label}(${a},${b})`).toBe("Done")
            expect(m.agree, `${label}(${a},${b}) JIT agrees`).toBe(true)
            expect(s.equal!(m.valueHandle, expected), `${label}(${a},${b}) matches spec`).toBe(true)
          }
          // Non-Nat fork (left child != leaf) must trap cleanly
          const badFork = s.fork(s.stem(s.leaf()), s.leaf())
          expect(s.wasmMeasureTree(progH, [badFork, makeNat(s, 1)], [], 10_000)?.status).toBe("Trap")
        }

        check1("_dbl", "u64:dbl", [0, 1, 7, 25])
        check1("_halve", "u64:halve", [0, 1, 2, 7, 25])
        check1("_log2", "u64:log2", [0, 1, 2, 3, 4, 7, 8, 15, 16, 31])

        const pairs: [number, number][] = [[0, 0], [0, 5], [5, 0], [3, 7], [7, 3], [9, 9]]
        check2("_add", "u64:add", pairs)
        check2("_mul", "u64:mul", pairs)
        check2("_sat_sub", "u64:sat_sub", pairs)
        check2("_dist", "u64:dist", pairs)
        check2("_le", "u64:le", pairs)
        check2("_lt", "u64:lt", pairs)
        check2("_min", "u64:min", pairs)
        check2("_max", "u64:max", pairs)

        // Overflow trap test: 2^64 overflows u64, so `u64:pow(2, 64)` MUST trap (never wrap to 0!)
        const powProg = buildWFunc(s, findCand(2, "u64:pow"))
        const okPow = s.wasmMeasureTree(powProg, [makeNat(s, 3), makeNat(s, 4)], [], 100_000)!
        expect(okPow.status).toBe("Done")
        expect(s.equal!(okPow.valueHandle, makeNat(s, 81))).toBe(true)
        const ovPow = s.wasmMeasureTree(powProg, [makeNat(s, 2), makeNat(s, 64)], [], 100_000)!
        expect(ovPow.status).toBe("Trap")
      } finally {
        s.dispose()
      }
    },
    60000,
  )

  it.skipIf(!wasmEvalAvailable())(
    "runs RepSwapWorker end-to-end on lib/nat.disp targets, stores RepresentationInfo, and auto-installs via createOptInstaller",
    async () => {
      const storeDir = makeTempDir("disp-repropt-fw-")
      const store = new RefinementStore(storeDir)
      const report = await runCorpusStrategy(STRATEGIES.reprAware, {
        targetNames: ["Nat.mul", "Nat.le", "Nat.dist", "Nat.min"],
        certifyReprViews: true,
        store,
      })

      expect(report.targets.length).toBe(4)
      for (const t of report.targets) {
        expect(t.solvedBy, `${t.name} solved`).toBe("rep-swap")
        expect(t.speedup, `${t.name} speedup`).toBeGreaterThan(1)
        expect(t.storedViewHash).toBeTruthy()
        const view = store.getObject(t.storedViewHash!)
        expect(view?.representation?.equivName).toBe("nat_u64_guarded")
        expect(view?.representation?.guardedOverflow).toBe(true)
        // Track C: live Disp kernel certification promotes guarded Nat <-> U64 views to `kernel-certified`
        expect(view?.proof.kind, `${t.name} kernel-certified`).toBe("kernel-certified")
        expect(view?.proof.verifiedByKernelHash).toBe(store.kernelHash)
      }

      // Fresh `strictKernel: true` session auto-installs ALL 4 kernel-certified representation-swapped Wasm views!
      const s2 = wasmEvalBackend.createSession({ strictKernel: true }) as WasmEvalSession
      try {
        const installer = createOptInstaller(s2 as unknown as Session<Tree>, {
          objective: "x86-latency",
          storeDir,
        })
        expect(installer).not.toBeNull()
        const decls = parseProgram(
          `open use raw "lib/prelude.disp"\nopen use raw "lib/nat.disp"\nr_mul := Nat.mul(6, 7)\nr_le := Nat.le(5, 12)\nr_dist := Nat.dist(11, 4)\nr_min := Nat.min(9, 4)\n`,
          resolve("_repropt_install.disp"),
          { session: s2 as unknown as Session<Tree>, onItem: installer!.onParseItem },
        )
        expect(installer!.skippedStrict).toEqual([])
        expect(installer!.installed.length).toBeGreaterThanOrEqual(4)
        const byName = new Map(
          decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
        )
        expect(s2.equal!(byName.get("r_mul")!, makeNat(s2, 42))).toBe(true)
        expect(s2.equal!(byName.get("r_le")!, s2.leaf())).toBe(true)
        expect(s2.equal!(byName.get("r_dist")!, makeNat(s2, 7))).toBe(true)
        expect(s2.equal!(byName.get("r_min")!, makeNat(s2, 4))).toBe(true)
      } finally {
        s2.dispose()
      }
    },
    120000,
  )

  it.skipIf(!wasmEvalAvailable())(
    "emits and kernel-checks the .opt.disp representation overlay (DiffList + BinNat via iso_guard/path_guard)",
    () => {
      const outDir = makeTempDir("disp-repropt-overlay-")
      const overlayPath = join(outDir, "repr.opt.disp")
      emitReprOptDisp(overlayPath)

      const s = wasmEvalBackend.createSession() as WasmEvalSession
      try {
        // Install advance_ev from local RefinementStore if present for fast checking
        const installer = createOptInstaller(s as unknown as Session<Tree>, {
          objective: "x86-latency",
          requireExisting: true,
        })
        const decls = parseProgram(
          `open use "${resolve("lib/kernel/prelude.disp")}"\nopen use "${overlayPath}"\ntest_flat := flatten_fast([[1, 2], [], [3]])\ntest_succ := succ_fast(11)\ntest_add := add_fast(13, 19)\ntest_snoc := snoc_app_fast([1, 2], [3, 4])\n`,
          join(outDir, "host.disp"),
          { session: s as unknown as Session<Tree>, onItem: installer?.onParseItem },
        )
        const byName = new Map(
          decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
        )
        expect(s.equal!(byName.get("test_flat")!, makeList(s, [makeNat(s, 1), makeNat(s, 2), makeNat(s, 3)]))).toBe(true)
        expect(s.equal!(byName.get("test_succ")!, makeNat(s, 12))).toBe(true)
        expect(s.equal!(byName.get("test_add")!, makeNat(s, 32))).toBe(true)
        expect(s.equal!(byName.get("test_snoc")!, makeList(s, [makeNat(s, 1), makeNat(s, 2), makeNat(s, 3), makeNat(s, 4)]))).toBe(true)
      } finally {
        s.dispose()
      }
    },
    120000,
  )
})
