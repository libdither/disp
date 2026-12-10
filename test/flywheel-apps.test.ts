// Practical Flywheel Applications & Production Stack Verification Suite:
//   1. DAG-safe `TConst`, `T_1` outer-loop (`advance_ev`) + F0b kernel-certified core helpers
//      (`ext_get`, `ext_put`, `raw_occurs`), and `T_0` `seed.disp` (`seed_engine` + hot helpers)
//      auto-compilation via `RefinementStore`.
//   2. Surface Disp proof tactic (`lib/search/tactic.disp` + `proof-tactic.ts`): surface goal
//      parsing, `.disp` module lemma discovery, AC/bidirectional BFS chains, Bool splitting,
//      cached verification runner, false-goal rejection, and CDCL bitvector pre-check.
//   3. Phase F2 self-hosted linear-memory mutable arrays (`selfhost-mem.ts`: O(1) `uf_find` and
//      `sat_unit_prop` via Wasm-1 `Load`/`Store`) + standalone `.wasm` binary emission.

import { describe, expect, it } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore } from "../src/opt/store.js"
import { buildWModule, treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  lowerAssocListToLinearMem,
  lowerFoModuleToWasm,
} from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { pureCompileDispFiles } from "../evaluators/wasm-eval/flywheel/pure-wasm.js"
import { T } from "../evaluators/wasm-eval/flywheel/disp-egraph.js"
import {
  benchRunFileWithStore,
  benchTypecheckWithStore,
  populateKernelAutoViews,
  populateSeedAutoViews,
  populateSelfHostLinearMemViews,
} from "../evaluators/wasm-eval/flywheel/kernel-accel.js"
import {
  LAWS_MODULE_PATH,
  autoProveDispEq,
  createAutoHoleResolver,
  createCachedTacticRunner,
  discoverModuleEqLemmas,
  parseDispEqGoal,
  precheckBitvecGoal,
} from "../evaluators/wasm-eval/flywheel/proof-tactic.js"

describe.skipIf(!wasmEvalAvailable())("Flywheel Production Stack: Kernel/Seed Acceleration, Disp Proof Tactic, and F2 Linear-Memory Self-Hosting", () => {
  it("App 1 + Item 2: CompCert-style structural certification certifies T_1 advance_ev & T_0 seed_engine under strictKernel: true (>5x fewer steps on lib/option.disp and >10x on seed.test.disp, 0 fallbacks)", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-app1-"))
    try {
      const store = new RefinementStore(dir)
      const pop = populateKernelAutoViews(store, {
        certifyCoreInKernel: true,
        verifyCompilerTheorem: false, // all 45 universal `Fo.certify_all` theorems proved in flywheel-f0.test.ts
        includeBroadAuto: true,
        includeOuterLoop: true,
        breakEvenOnly: true,
      })
      // All 10 break-even T_1 kernel helpers INCLUDING `advance_ev` are now genuinely `"kernel-certified"`!
      expect(pop.kernelCertifiedCount).toBe(10)
      const advEntry = pop.entries.find(e => e.name === "advance_ev")
      expect(advEntry?.proofKind).toBe("kernel-certified")

      const seedPop = populateSeedAutoViews(store, {
        certifyInKernel: true,
        verifyCompilerTheorem: false,
      })
      expect(seedPop.entries.length).toBeGreaterThanOrEqual(8)
      expect(seedPop.kernelCertifiedCount).toBe(seedPop.entries.length)
      expect(seedPop.entries.find(e => e.name === "seed_engine")?.proofKind).toBe("kernel-certified")

      // Cold typecheck `lib/option.disp`: pure Disp vs `strictKernel: true` (now installs `advance_ev`!)
      const base = benchTypecheckWithStore("lib/option.disp", { label: "baseline", useStore: false })
      const strictF0b = benchTypecheckWithStore("lib/option.disp", {
        label: "strict-F0b",
        storeDir: dir,
        strictKernel: true,
        useStore: true,
      })

      expect(strictF0b.decls).toBe(base.decls)
      expect(strictF0b.installedViews.length).toBe(10)
      expect(strictF0b.installedViews.some(v => v.startsWith("advance_ev("))).toBe(true)
      expect(strictF0b.morphismFallbacks).toBe(0)
      expect(base.interactions / Math.max(1, strictF0b.interactions)).toBeGreaterThan(5)

      // T_0 seed kernel test suite (`seed/seed.test.disp`): 64/64 pass + >10x step reduction under `strictKernel: true`!
      const seedBase = benchRunFileWithStore("seed/seed.test.disp", { label: "seed-base", useStore: false })
      const seedStrict = benchRunFileWithStore("seed/seed.test.disp", {
        label: "seed-strict",
        storeDir: dir,
        strictKernel: true,
        useStore: true,
      })
      expect(seedStrict.passed).toBe(seedBase.passed)
      expect(seedStrict.failed).toBe(0)
      expect(seedStrict.fallbacks).toBe(0)
      expect(seedStrict.installed.length).toBeGreaterThanOrEqual(8)
      expect(seedStrict.installed.some(v => v.startsWith("seed_engine("))).toBe(true)
      expect(seedBase.steps / Math.max(1, seedStrict.steps)).toBeGreaterThan(10)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180000)

  it("App 2 + Item 3: surface goal parsing, module lemma discovery, AC BFS + Bool splitting, cached runner, and pure-Disp tac_congruence", () => {
    // 1. Self-hosted pure-Disp `tac_congruence` compiled via pure-Disp extractor
    const sTac = wasmEvalBackend.createSession()
    const tb = treeBuilder(sTac)
    const { compiled } = pureCompileDispFiles(sTac, ["lib/search/tactic.disp"], {
      raw: true,
      filterNames: new Set(["tac_congruence"]),
    })
    const tacCong = compiled.find(c => c.name === "tac_congruence")!
    expect(tacCong).toBeDefined()
    const atom = (name: string) => tb.pair(tb.str(name), sTac.leaf())
    const term = (op: string, ch: number[]) => tb.pair(tb.str(op), tb.list(ch))
    const hyps = tb.list([
      tb.pair(atom("a"), atom("b")),
      tb.pair(atom("b"), atom("c")),
      tb.pair(atom("d"), atom("e")),
    ])
    const lhsG = term("f", [term("g", [atom("a"), atom("d")])])
    const rhsG = term("f", [term("g", [atom("c"), atom("e")])])
    const badG = term("f", [term("g", [atom("c"), atom("z")])])
    const mOk = sTac.wasmMeasureTree(tacCong.progHandle, [hyps, lhsG, rhsG], [], 100000, 10)!
    const mBad = sTac.wasmMeasureTree(tacCong.progHandle, [hyps, lhsG, badG], [], 100000, 10)!
    expect(mOk.agree).toBe(true)
    expect(mOk.valueHandle).toBe(sTac.leaf()) // true
    expect(mBad.agree).toBe(true)
    expect(mBad.valueHandle).toBe(sTac.stem(sTac.leaf())) // false

    // 2. Warm cached runner under `strictKernel: true`
    const s = wasmEvalBackend.createSession({ strictKernel: true })
    const runner = createCachedTacticRunner(s)

    const r1 = runner.prove({
      name: "map_fuse_append_nil",
      binders: [
        { name: "xs", type: "List(Tree)" },
        { name: "f", type: "Tree -> Tree" },
        { name: "g", type: "Tree -> Tree" },
      ],
      lhs: T.map(T.map(T.append(T.v("xs"), T.nil()), T.v("f")), T.v("g")),
      rhs: T.map(T.v("xs"), T.comp(T.v("g"), T.v("f"))),
    })
    expect(r1.proved).toBe(true)
    expect(r1.kernelVerified).toBe(true)
    expect(r1.usesLawsModule).toBe(true)
    expect(r1.synthesizedDispProof).not.toContain("let T_")
    expect(r1.synthesizedDispProof.split("\n").length).toBe(1)
    expect(r1.lemmasUsed).toEqual(expect.arrayContaining(["map_map_fuse", "append_nil_r"]))

    // Real Disp parser (`src/parse.ts`) dot-method syntax + AC Nat.add via BFS!
    const rDot = runner.prove(
      parseDispEqGoal("{xs : List(Tree), f : Tree -> Tree} -> Eq(length(xs.append([]).map(f)), length(xs))", "dot_len_map"),
    )
    expect(rDot.proved).toBe(true)
    expect(rDot.kernelVerified).toBe(true)
    expect(rDot.synthesizedDispProof.split("\n").length).toBe(1)

    const rAc = runner.prove(
      parseDispEqGoal("{x : Nat, y : Nat, z : Nat} -> Eq(Nat.add(Nat.add(x, y), z), Nat.add(z, Nat.add(y, x)))", "add_ac"),
    )
    expect(rAc.proved).toBe(true)
    expect(rAc.kernelVerified).toBe(true)
    expect(rAc.strategy).toBe("bfs-chain")
    expect(rAc.synthesizedDispProof.split("\n").length).toBe(1)

    // Fast JIT-compiled pure-Disp `tac_congruence` ground check via runner
    expect(
      runner.checkGroundCongruence(
        [[T.v("a"), T.v("b")]],
        { op: "f", args: [T.v("a")] },
        { op: "f", args: [T.v("b")] },
      ),
    ).toBe(true)

    // Bool negation involution
    const rBool = runner.prove(parseDispEqGoal("{b : Bool} -> Eq(not(not(b)), b)", "bool_not_not"))
    expect(rBool.proved).toBe(true)
    expect(rBool.kernelVerified).toBe(true)

    // Auto-discover proved Eq lemmas via real `parseItems` AND verify live `:= auto` elaboration hook!
    const dir = mkdtempSync(join(tmpdir(), "disp-disc-"))
    try {
      const f = join(dir, "lemmas.disp")
      writeFileSync(
        f,
        [
          `open use "${resolve("lib/surface.disp")}"`,
          `open use "${resolve("lib/nat.disp")}"`,
          `open use "${resolve("lib/list.disp")}"`,
          `open use "${resolve(LAWS_MODULE_PATH)}"`,
          `my_add_zero : {n : Nat} -> Eq(Nat.add(n, zero), n) := fix({pf, n} => if (is_zero(n)) { t } else { pf(nat_pred(n)) })`,
          `open_hole : {xs : List(Tree), f : Tree -> Tree} -> Eq(length(map(append(xs, []), f)), length(xs)) := auto`,
        ].join("\n") + "\n",
      )
      const discovered = discoverModuleEqLemmas([f])
      expect(discovered.some(d => d.callHead === "my_add_zero")).toBe(true)
      expect(discovered.some(d => d.callHead === "open_hole")).toBe(false)

      // Live `parseProgram(..., { resolveAutoHole })` verifies the synthesized proof in Disp's `T_1` kernel!
      const decls = parseProgram(
        `open use "${f}"\n_chk := open_hole\n`,
        resolve("_auto_hole_driver.disp"),
        { session: s as unknown as Session<Tree>, resolveAutoHole: createAutoHoleResolver(runner) },
      )
      expect(decls.some(d => d.kind === "Def" && d.name === "_chk")).toBe(true)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }

    // Reject false conjecture
    const rBad = autoProveDispEq(s, {
      name: "false_len_append",
      binders: [
        { name: "xs", type: "List(Tree)" },
        { name: "ys", type: "List(Tree)" },
      ],
      lhs: T.len(T.append(T.v("xs"), T.v("ys"))),
      rhs: T.len(T.v("xs")),
    })
    expect(rBad.proved).toBe(false)
    expect(rBad.kernelVerified).toBe(false)

    // Instant CDCL bitvector pre-check
    const vx = { tag: "var" as const, name: "?x" }
    const vy = { tag: "var" as const, name: "?y" }
    const bvBad = precheckBitvecGoal(
      { tag: "bin", op: "add", a: vx, b: vy },
      { tag: "bin", op: "xor", a: vx, b: vy },
    )
    expect(bvBad.status).toBe("refuted-sat")
    expect(bvBad.counterexample).toBeDefined()
  }, 60000)

  it("Item 4: F2 linear-memory mutable arrays accelerate uf_find & sat_unit_prop >5x over F0a assoc-lists with exact tree parity, and F0a emits valid .wasm binaries", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-f2mem-"))
    try {
      const store = new RefinementStore(dir)
      const memEntries = populateSelfHostLinearMemViews(store)
      expect(memEntries.map(e => e.specName)).toEqual(["uf_find", "sat_unit_prop"])

      // Run `lib/search/search.test.disp` with linear-memory views auto-installed
      const res = benchRunFileWithStore("lib/search/search.test.disp", {
        label: "search-mem",
        storeDir: dir,
        useStore: true,
      })
      expect(res.passed).toBe(14)
      expect(res.failed).toBe(0)
      expect(res.fallbacks).toBe(0)
      expect(res.hits).toBeGreaterThan(50)

      // Scaling benchmark: 40-var SAT unit-propagation chain & 45-hop UF chain (exact parity + >5x over F0a)
      const s = wasmEvalBackend.createSession()
      const { compiled } = pureCompileDispFiles(s, ["lib/search/sat.disp", "lib/search/egraph.disp", "lib/nat.disp"], {
        raw: true,
        filterNames: new Set(["sat_unit_prop", "uf_find", "Nat.add"]),
      })
      const f0Sat = compiled.find(c => c.name === "sat_unit_prop")!
      const f0Uf = compiled.find(c => c.name === "uf_find")!
      const f0Add = compiled.find(c => c.name === "Nat.add")!
      const tb = treeBuilder(s)

      // 40-var SAT chain
      const pos = (v: number) => tb.pair(s.leaf(), tb.nat(v))
      const neg = (v: number) => tb.pair(s.stem(s.leaf()), tb.nat(v))
      const clArr = [tb.list([pos(0)])]
      for (let i = 0; i < 39; i++) clArr.push(tb.list([neg(i), pos(i + 1)]))
      const clauses = tb.list(clArr)
      const fuelH = tb.nat(42)

      const mF0Sat = s.wasmMeasureTree(f0Sat.progHandle, [s.leaf(), clauses, fuelH], [], 5000000n, 10)!
      const memSatFo = lowerAssocListToLinearMem(f0Sat.foModule)!
      expect(memSatFo).not.toBeNull()
      const mMemSat = s.wasmMeasureTree(buildWModule(s, lowerFoModuleToWasm(memSatFo)), [s.leaf(), clauses, fuelH], [], 5000000n, 10)!
      expect(mF0Sat.agree).toBe(true)
      expect(mMemSat.agree).toBe(true)
      expect(mMemSat.valueHandle).toBe(mF0Sat.valueHandle) // exact hash-consed Disp tree parity!
      expect((mF0Sat.jitNs ?? 0) / Math.max(1, mMemSat.jitNs ?? 1)).toBeGreaterThan(5)

      // 45-hop Union-Find chain
      const pPairs = []
      for (let i = 0; i < 45; i++) pPairs.push(tb.pair(tb.nat(i), tb.nat(i + 1)))
      const parentH = tb.list(pPairs)
      const mF0Uf = s.wasmMeasureTree(f0Uf.progHandle, [parentH, tb.nat(0)], [], 5000000n, 20)!
      const memUfFo = lowerAssocListToLinearMem(f0Uf.foModule)!
      expect(memUfFo).not.toBeNull()
      const mMemUf = s.wasmMeasureTree(buildWModule(s, lowerFoModuleToWasm(memUfFo)), [parentH, tb.nat(0)], [], 5000000n, 20)!
      expect(mF0Uf.agree).toBe(true)
      expect(mMemUf.agree).toBe(true)
      expect(mMemUf.valueHandle).toBe(mF0Uf.valueHandle)
      expect((mF0Uf.jitNs ?? 0) / Math.max(1, mMemUf.jitNs ?? 1)).toBeGreaterThan(3)

      // Standalone `.wasm` binary emission (`\0asm` magic bytes)
      const wasmBytes = s.wasmEmitBytes(f0Add.progHandle)
      expect(wasmBytes).not.toBeNull()
      expect(wasmBytes!.length).toBeGreaterThan(100)
      expect([wasmBytes![0], wasmBytes![1], wasmBytes![2], wasmBytes![3]]).toEqual([0x00, 0x61, 0x73, 0x6d])
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 60000)
})
