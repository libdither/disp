// Bridge 4 end-to-end tests:
//   Layer 1: Tropical Score = Option(Nat), unified >= B Tower pruning, MetaLoss soundness wall
//   Layer 2: Shared Archive, two-tier rules.json, Enumo soundness fuzzing (rejects bad rules)
//   Layer 3: Rust `egg 0.11` N-API optimizer (word + tree + explain + certifiedOnly filter),
//            ClaudeWorker CEGIS repair loop, fable -> opus escalation, egg polish on LLM drafts
//   Layer 4: General whole-lib/ auto-discovery + profiler ranking + 3-way ablation + MetaLoss
// All tests run 100% offline via ReplayLlmBackend (zero live tokens in vitest CI).

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { W, buildWFunc, buildWModule, instrCount, readWFunc, treeBuilder, type WFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { VAL_L1_PRIMITIVES, certifyValPrimitives, composeAndInline } from "../evaluators/wasm-eval/flywheel/inline.js"
import {
  Archive,
  STRATEGIES,
  emptyKnowledge,
  loadKnowledge,
  saveKnowledge,
} from "../evaluators/wasm-eval/flywheel/archive.js"
import { discoverAndProfileCorpus } from "../evaluators/wasm-eval/flywheel/corpus.js"
import {
  buildDispTowerProblem,
  encodeDispScore,
  readDispScore,
} from "../evaluators/wasm-eval/flywheel/disp-loss.js"
import { certifyRulesWithKernel, distillRules, verifyDispProof } from "../evaluators/wasm-eval/flywheel/distill.js"
import { ReplayLlmBackend } from "../evaluators/wasm-eval/flywheel/llm-proposer.js"
import { runMetaSearchLoop } from "../evaluators/wasm-eval/flywheel/meta-opt.js"
import { runCorpusStrategy } from "../evaluators/wasm-eval/flywheel/optimize-lib.js"
import { v8TreeModule } from "../evaluators/wasm-eval/flywheel/verifier.js"
import {
  INF,
  computeMetaLoss,
  errScore,
  evalTower,
  okScore,
  scoreAdd,
  scoreGe,
  scoreLe,
  scoreMin,
  type TowerLevel,
} from "../evaluators/wasm-eval/flywheel/score.js"
import {
  ClaudeWorker,
  EggWorker,
  EnumLibraryWorker,
  runCascade,
  type ProblemView,
} from "../evaluators/wasm-eval/flywheel/workers.js"

describe("Layer 1: tropical Score = Option(Nat), Tower pruning, and MetaLoss", () => {
  it("satisfies tropical min-plus semiring laws and unified >= B pruning", () => {
    expect(scoreAdd(3, 4)).toBe(7)
    expect(scoreAdd(3, INF)).toBe(INF)
    expect(scoreAdd(INF, 0)).toBe(INF)
    expect(scoreMin(3, 4)).toBe(3)
    expect(scoreMin(INF, 5)).toBe(5)
    expect(scoreMin(INF, INF)).toBe(INF)
    expect(scoreLe(2, 5)).toBe(true)
    expect(scoreLe(5, INF)).toBe(true)
    expect(scoreLe(INF, 5)).toBe(false)
    // Unified pruning: both invalid (null) AND slower (>= B) trigger prune!
    expect(scoreGe(INF, 10)).toBe(true)
    expect(scoreGe(12, 10)).toBe(true)
    expect(scoreGe(10, 10)).toBe(true)
    expect(scoreGe(9, 10)).toBe(false)
  })

  it("Tower prunes both invalid (null) and valid-but-slow (>= B) before calling expensive top level", async () => {
    let topCalls = 0
    const L0: TowerLevel<{ valid: boolean; cost: number }> = {
      name: "L0",
      exactLowerBound: true,
      async evaluate(c) {
        return c.valid ? okScore(c.cost, "L0") : errScore("L0", "counterexample", "bad")
      },
    }
    const Ltop: TowerLevel<{ valid: boolean; cost: number }> = {
      name: "Ltop",
      exactLowerBound: true,
      async evaluate(c) {
        topCalls++
        return okScore(c.cost + 1, "Ltop")
      },
    }
    const rBad = await evalTower([L0, Ltop], { valid: false, cost: 1 }, 10)
    expect(rBad.score).toBe(INF)
    expect(rBad.prunedByCost).toBe(false)
    const rSlow = await evalTower([L0, Ltop], { valid: true, cost: 12 }, 10)
    expect(rSlow.prunedByCost).toBe(true)
    expect(topCalls).toBe(0)
    const rFast = await evalTower([L0, Ltop], { valid: true, cost: 4 }, 10)
    expect(rFast.score).toBe(5)
    expect(topCalls).toBe(1)
  })

  it("MetaLoss absorbs to +∞ (null) if ANY problem returns an unsound candidate", () => {
    const clean = computeMetaLoss([
      { target: "a", weight: 100, spendMs: 10, baselineScore: 5, finalScore: 1, solvedBy: "egg" },
      { target: "b", weight: 50, spendMs: 20, baselineScore: 4, finalScore: 4, solvedBy: "baseline" },
    ])
    expect(clean.unsound).toBe(0)
    expect(clean.totalMetaLoss).toBe(10 + 100 + 20 + 200)
    expect(clean.netSavings).toBe(700 - 330)

    const cheating = computeMetaLoss([
      { target: "a", weight: 100, spendMs: 1, baselineScore: 5, finalScore: INF, solvedBy: "bad" },
    ])
    expect(cheating.unsound).toBe(1)
    expect(cheating.totalMetaLoss).toBe(INF)
  })
})

describe.skipIf(!wasmEvalAvailable())("Bridge 4: Rust egg 0.11, Enumo rule validation, CEGIS, and whole-lib/ corpus", () => {
  let s: WasmEvalSession
  beforeAll(() => { s = wasmEvalBackend.createSession() })
  afterAll(() => { s?.dispose() })

  it("N-API wasmEgraphOptimize simplifies word & tree expressions with explain traces and enforces certifiedOnly", () => {
    const b = treeBuilder(s)
    // ((a + 0) * 2) + (b - b) -> a << 1
    const messyWord = W.func(2, 0, 0, [
      W.lget(0), W.const(0), W.bin("Add"), W.const(2), W.bin("Mul"),
      W.lget(1), W.lget(1), W.bin("Sub"), W.bin("Add"),
    ])
    const r = s.wasmEgraphOptimize(b.func(messyWord))
    expect(r).not.toBeNull()
    expect(r!.changed).toBe(true)
    expect(r!.opsBefore).toBe(9)
    expect(r!.opsAfter).toBeLessThanOrEqual(3)
    expect(r!.explanations.length).toBeGreaterThan(0)
    const optFn = readWFunc(s, r!.progHandle)
    expect(optFn).not.toBeNull()
    expect(instrCount(optFn!)).toBe(r!.opsAfter)

    // Tree ops + peephole: TChild0(TMkFork(lget 0, TLeaf)); LSet 1; LGet 1; TLeaf; Drop; Ret
    const messyTree = W.tfunc(1, 1, 0, [
      W.lget(0), W.tleaf, W.tmkfork, W.tchild0,
      W.lset(1), W.lget(1),
      W.tleaf, W.drop, W.ret,
    ])
    const rt = s.wasmEgraphOptimize(b.func(messyTree))!
    expect(rt.changed).toBe(true)
    expect(rt.opsAfter).toBeLessThan(rt.opsBefore)
    expect(rt.rulesUsed).toContain("tchild0_fork")
    expect(rt.rulesUsed).toContain("peephole:lset_lget_to_ltee")

    // Two-tier gating: speculative rule skipped when certifiedOnly: true, applied when false
    const xorTwice = W.func(1, 0, 0, [W.lget(0), W.const(7), W.bin("Xor"), W.const(7), W.bin("Xor")])
    const specRule = { name: "xor_cancel", lhs: "(xor (xor ?x ?k) ?k)", rhs: "?x", certified: false }
    const rCert = s.wasmEgraphOptimize(b.func(xorTwice), { certifiedOnly: true, extraRules: [specRule] })!
    expect(rCert.opsAfter).toBe(5)
    expect(rCert.skippedRules.some(x => x.includes("xor_cancel"))).toBe(true)
    const rSpec = s.wasmEgraphOptimize(b.func(xorTwice), { certifiedOnly: false, extraRules: [specRule] })!
    expect(rSpec.opsAfter).toBe(1)
    expect(rSpec.rulesUsed).toContain("xor_cancel")
  })

  it("Enumo soundness gate accepts valid LLM rules as speculative and rejects unsound rules with counterexamples", () => {
    const state = emptyKnowledge()
    const { accepted, rejected } = distillRules(s, state, [
      { name: "xor_cancel", lhs: "(xor (xor ?x ?k) ?k)", rhs: "?x", domain: "u64" },
      { name: "bad_sub_comm", lhs: "(sub ?x ?y)", rhs: "(sub ?y ?x)", domain: "u64" },
      { name: "bad_divzero_drop", lhs: "(mul (div_u ?x ?y) 0)", rhs: "0", domain: "u64" },
      { name: "tree_fork_r", lhs: "(tchild1 (tmkfork ?a ?b))", rhs: "?b", domain: "tree" },
      { name: "bad_tree_swap", lhs: "(tchild0 (tmkfork ?a ?b))", rhs: "?b", domain: "tree" },
    ], 200)
    expect(accepted.map(r => r.name)).toEqual(["xor_cancel", "tree_fork_r"])
    // Fuzzed-only rules MUST stay speculative (`certified: false`)
    expect(accepted.every(r => r.certified === false)).toBe(true)
    expect(rejected.map(r => r.rule.name)).toEqual(["bad_sub_comm", "bad_divzero_drop", "bad_tree_swap"])
    expect(rejected.every(r => !!r.counterexample)).toBe(true)

    // Round-trip rules.json cleanly
    const dir = mkdtempSync(join(tmpdir(), "disp-rules-"))
    try {
      const p = join(dir, "rules.json")
      saveKnowledge(p, state)
      expect(loadKnowledge(p)).toEqual(state)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  })

  it("ClaudeWorker runs CEGIS failure->repair, polishes messy LLM drafts with egg, and escalates fable -> opus", async () => {
    const b = treeBuilder(s)
    // Target: 2*x (U64) with baseline cost 100
    const expectVal = (x: bigint) => (x * 2n) & ((1n << 64n) - 1n)
    const probes = [0n, 1n, 7n, 42n, (1n << 63n) + 3n]
    const L0: TowerLevel<WFunc> = {
      name: "L0",
      exactLowerBound: false,
      async evaluate(fn) {
        const h = b.func(fn)
        let ops = 0
        for (const x of probes) {
          const m = s.wasmMeasure(h, [x], [], 200, 1)
          if (!m || m.status !== "Done" || BigInt(m.value) !== expectVal(x)) {
            return errScore("L0", "counterexample", `wrong at ${x}`, {
              args: `(${x})`, expected: String(expectVal(x)), got: m?.value ?? "err", status: m?.status ?? "Err",
            })
          }
          ops += m.ops
        }
        return okScore(ops / probes.length, "L0", { ops: ops / probes.length })
      },
    }
    const problem: ProblemView = {
      name: "dbl_test", arity: 1, isTree: false, dispSource: "{x} => U64.add(x, x)",
      baselineScore: 100, weight: 10, tower: [L0],
    }

    // Scenario A: fable fails round 1 (returns x+1), gets counterexample in round 2, emits messy ((x+0)*2)+(x-x),
    // and egg polish shrinks it from 9 ops -> 3 ops!
    const state = emptyKnowledge()
    const archiveA = new Archive("dbl_test", 100)
    const replayA = new ReplayLlmBackend(req => {
      if (req.round === 1) {
        return {
          model: req.model, reasoning: "guess x+1", summary: "bad",
          program: W.func(1, 0, 0, [W.lget(0), W.const(1), W.bin("Add")]),
          candidateRules: [{ name: "bad_rule", lhs: "(add ?x 1)", rhs: "?x", domain: "u64" }],
        }
      }
      expect(req.failures.length).toBeGreaterThan(0)
      expect(req.failures[0]).toContain("counterexample")
      return {
        model: req.model, reasoning: "fixed with messy algebra", summary: "double via shift",
        program: W.func(1, 0, 0, [
          W.lget(0), W.const(0), W.bin("Add"), W.const(2), W.bin("Mul"),
          W.lget(0), W.lget(0), W.bin("Sub"), W.bin("Add"),
        ]),
        candidateRules: [{ name: "shl_add_zero", lhs: "(add (shl ?x 1) 0)", rhs: "(shl ?x 1)", domain: "u64" }],
      }
    })
    const outA = await runCascade(
      { session: s, problem, archive: archiveA, state, strategy: STRATEGIES.combined, fuzzRuleInputs: 100 },
      [new ClaudeWorker(replayA, "fable", 2)],
    )
    expect(outA[0].improved).toBe(true)
    expect(outA[0].rejectedRules).toBe(1) // bad_rule caught!
    expect(archiveA.incumbent).not.toBeNull()
    expect(instrCount(archiveA.incumbent!.fn)).toBeLessThanOrEqual(3) // egg polished 9 ops -> <= 3 ops!
    expect(state.docs["dbl_test"]?.summary).toBe("double via shift")

    // Scenario B: fable fails both rounds -> cascade escalates to opus which solves it!
    const archiveB = new Archive("dbl_test", 100)
    const replayB = new ReplayLlmBackend(req => {
      if (req.model === "fable") {
        return { model: "fable", reasoning: "stuck", summary: "bad", program: W.func(1, 0, 0, [W.const(0)]), candidateRules: [] }
      }
      return { model: "opus", reasoning: "opus solves it", summary: "x << 1", program: W.func(1, 0, 0, [W.lget(0), W.const(1), W.bin("Shl")]), candidateRules: [] }
    })
    await runCascade(
      { session: s, problem, archive: archiveB, state, strategy: STRATEGIES.combined, fuzzRuleInputs: 50 },
      [new EggWorker(), new ClaudeWorker(replayB, "fable", 2), new ClaudeWorker(replayB, "opus", 2)],
    )
    expect(archiveB.incumbent?.worker).toBe("claude:opus")
    expect(replayB.calls.map(c => c.model)).toEqual(["fable", "fable", "opus"])
  })

  it("discoverAndProfileCorpus finds real lib/ defs, ranks by selfSteps, defers higher-order, and runs 3-way ablation", async () => {
    const corpSession = wasmEvalBackend.createSession()
    try {
      const c = discoverAndProfileCorpus(corpSession)
      expect(c.defs.length).toBeGreaterThanOrEqual(35)
      expect(c.eligible.some(d => d.name === "Nat.add")).toBe(true)
      expect(c.eligible.some(d => d.name === "Nat.mul")).toBe(true)
      expect(c.eligible.some(d => d.name === "List.append")).toBe(true)
      expect(c.eligibleHigherOrder.some(d => d.name === "List.map")).toBe(true)
      expect(c.eligibleHigherOrder.some(d => d.name === "List.filter")).toBe(true)
      expect(c.eligibleHigherOrder.some(d => d.name === "List.fold")).toBe(true)
      expect(c.deferredHigherOrder.some(d => d.name === "List.ap")).toBe(true)
      expect(c.totalProfileSteps).toBeGreaterThan(0)
      // At least one hot function has measured selfSteps > 0 from profileReport
      expect(c.eligible.some(d => d.selfSteps > 0)).toBe(true)
    } finally {
      corpSession.dispose()
    }

    // 3-way ablation on Nat.le (harder for small enumerator, solved cleanly by Replay Claude + egg polish!)
    const replayNatLe = new ReplayLlmBackend(req => {
      if (req.target !== "Nat.le") return null
      // Deliberately includes redundant `TLeaf; Drop` + `LSet 0; LGet 0` so egg polish measurably shrinks it!
      return {
        model: req.model,
        reasoning: "peel both Nats; if a hits leaf return true (TLeaf), else if b hits leaf return false (TMkStem TLeaf)",
        summary: "peel-both Nat.le",
        program: W.tfunc(2, 0, 0, [
          W.loop([
            W.lget(0), W.ttag, W.const(0), W.bin("Eq"),
            W.if([W.tleaf, W.ret], []),
            W.lget(1), W.ttag, W.const(0), W.bin("Eq"),
            W.if([W.tleaf, W.tmkstem, W.ret], []),
            W.lget(0), W.tchild1, W.lset(0),
            W.lget(1), W.tchild1, W.lset(1),
            W.tleaf, W.drop,
            W.br(0),
          ]),
          W.tleaf,
        ]),
        candidateRules: [],
      }
    })
    const rEgg = await runCorpusStrategy(STRATEGIES.egraphOnly, { targetNames: ["Nat.le"], llm: replayNatLe })
    const rClaude = await runCorpusStrategy(STRATEGIES.claudeOnly, { targetNames: ["Nat.le"], llm: replayNatLe })
    const rComb = await runCorpusStrategy(STRATEGIES.combined, { targetNames: ["Nat.le"], llm: replayNatLe })

    expect(rEgg.targets[0].solvedBy).toBe("baseline")
    expect(rClaude.targets[0].solvedBy).toBe("claude:fable")
    expect(rComb.targets[0].solvedBy).toBe("claude:fable")
    // egg polish trimmed the redundant TLeaf; Drop in combined vs claudeOnly!
    expect(rComb.targets[0].opsAfterPolish!).toBeLessThan(rClaude.targets[0].opsAfterPolish!)
    expect(rComb.targets[0].speedup!).toBeGreaterThan(2)
    expect(rComb.targets[0].morphismRegistered).toBe(true)
    expect(rComb.metaLoss.unsound).toBe(0)
    expect(rComb.metaLoss.totalMetaLoss).not.toBeNull()
  }, 60_000)

  it("Part 2: external searchers (EggWorker + EnumLibraryWorker) optimize disp-native Scorer handles directly", async () => {
    const s = wasmEvalBackend.createSession()
    try {
      const src = `
open use "lib/kernel/prelude.disp"
open use "lib/search/scorer.disp"
open use "lib/search/evaluator_wasm.disp"
open use raw "lib/wasm/u64.disp"
open use "lib/wasm/morphism.disp"

// Disp-native tower for word sum_to_n (L0 = 2 inputs <= L1 = 4 inputs)
let sum_c0 := [Case.expect([U64.of_nat(0)], U64.of_nat(0)), Case.expect([U64.of_nat(4)], U64.of_nat(10))]
let sum_c1 := [
	Case.expect([U64.of_nat(0)], U64.of_nat(0)),
	Case.expect([U64.of_nat(4)], U64.of_nat(10)),
	Case.expect([U64.of_nat(7)], U64.of_nat(28)),
	Case.expect([U64.of_nat(10)], U64.of_nat(55))
]
sum_tower := [Scorer.on(Evaluator.wasm(500), sum_c0), Scorer.on(Evaluator.wasm(500), sum_c1)]
sum_loop_prog := Wasm.sum_to_n
sum_closed_prog := Wasm.sum_to_n_closed

// Disp-native tower for tree Nat.add (L0 = 2 inputs <= L1 = 4 inputs)
let add_c0 := [Case.expect([0, 2], 2), Case.expect([2, 1], 3)]
let add_c1 := [Case.expect([0, 2], 2), Case.expect([2, 1], 3), Case.expect([3, 4], 7), Case.expect([5, 0], 5)]
add_tower := [Scorer.on(Evaluator.wasm(500), add_c0), Scorer.on(Evaluator.wasm(500), add_c1)]

disp_eval_tower := Scorer.staged
disp_score_total := Score.total
`
      const decls = parseProgram(src, resolve("disp_loss_probe.disp"), {
        session: s as unknown as Session<Tree>,
      })
      const by = new Map(
        decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
      )

      // 1. EggWorker optimizes disp-native sum_tower starting from loop -> messy closed form -> shr_u!
      const sumProb = buildDispTowerProblem(s, {
        name: "disp_sum_to_n",
        arity: 1,
        isTree: false,
        dispSource: "sum_to_n(n) = n * (n + 1) / 2",
        towerHandle: by.get("sum_tower")!,
        levelNames: ["disp-L0-2", "disp-L1-4"],
      })
      const sumArchive = new Archive("disp_sum_to_n")
      // Seed incumbent with the loop (valid, expensive) and a messy closed form with (x + 0) * (x + 1) / 2
      const loopHandle = by.get("sum_loop_prog")!
      const loopFn = readWFunc(s, loopHandle)!
      const messyClosed: WFunc = W.func(1, 0, 0, [
        W.lget(0), W.const(0), W.bin("Add"),
        W.lget(0), W.const(1), W.bin("Add"),
        W.bin("Mul"),
        W.const(2), W.bin("DivU"),
      ])
      const loopEval = await evalTower(sumProb.tower, loopFn, INF)
      expect(loopEval.score).not.toBeNull()
      sumArchive.record("seed", 0, loopFn, loopHandle, loopEval, 0)
      const messyHandle = buildWFunc(s, messyClosed)
      const messyEval = await evalTower(sumProb.tower, messyClosed, sumArchive.incumbent?.score ?? INF)
      expect(messyEval.score).not.toBeNull()
      expect(messyEval.score!).toBeLessThan(loopEval.score!)
      sumArchive.record("seed", 1, messyClosed, messyHandle, messyEval, 0)

      const eggOut = await new EggWorker().run({
        session: s,
        problem: sumProb,
        archive: sumArchive,
        state: emptyKnowledge(),
        strategy: STRATEGIES.egraphOnly,
      })
      expect(eggOut.improved).toBe(true)
      expect(sumArchive.incumbent!.score).toBeLessThan(messyEval.score!)
      // Confirm disp's own `Scorer.staged` agrees to the integer with TS's score!
      const dispEvalTower = by.get("disp_eval_tower")!
      const dispScoreH = s.apply(
        s.apply(s.apply(dispEvalTower, by.get("sum_tower")!), encodeDispScore(s, null)),
        sumArchive.incumbent!.progHandle,
      )
      expect(readDispScore(s, dispScoreH)).toBe(sumArchive.incumbent!.score)

      // 2. EnumLibraryWorker synthesizes WTFunc for disp-native `add_tower` with 0 LLM tokens!
      const addProb = buildDispTowerProblem(s, {
        name: "disp_Nat.add",
        arity: 2,
        isTree: true,
        dispSource: "Nat.add(a, b)",
        towerHandle: by.get("add_tower")!,
        levelNames: ["disp-L0-2", "disp-L1-4"],
      })
      const addArchive = new Archive("disp_Nat.add")
      const enumOut = await new EnumLibraryWorker(1000).run({
        session: s,
        problem: addProb,
        archive: addArchive,
        state: emptyKnowledge(),
        strategy: STRATEGIES.egraphOnly,
      })
      expect(enumOut.improved).toBe(true)
      expect(addArchive.incumbent).not.toBeNull()

      // 3. Total the reported outcomes with disp's own `Score.total` on both winners!
      const b = treeBuilder(s)
      const dispScoreTotal = by.get("disp_score_total")!
      // The search spend (10) is one more weight-1 part of the total
      const spendPart = b.pair(b.nat(1), encodeDispScore(s, 10))
      const outcomes = b.list([
        spendPart,
        b.pair(b.nat(2), encodeDispScore(s, sumArchive.incumbent!.score)),
        b.pair(b.nat(1), encodeDispScore(s, addArchive.incumbent!.score)),
      ])
      const metaH = s.apply(dispScoreTotal, outcomes)
      expect(readDispScore(s, metaH)).toBe(10 + 2 * sumArchive.incumbent!.score + addArchive.incumbent!.score)

      // And an unsound outcome (None / +∞) makes disp `Score.total` return None (+∞)!
      const badOutcomes = b.list([
        spendPart,
        b.pair(b.nat(2), encodeDispScore(s, sumArchive.incumbent!.score)),
        b.pair(b.nat(0), encodeDispScore(s, null)),
      ])
      expect(readDispScore(s, s.apply(dispScoreTotal, badOutcomes))).toBeNull()
    } finally {
      s.dispose()
    }
  }, 60_000)

  it("Step 2: kernel certifies valid distilled tree rules and rejects unsound ones; verifyDispProof checks proof terms", () => {
    const s = wasmEvalBackend.createSession()
    try {
      const rules = [
        {
          name: "cert_tchild0_fork",
          lhs: "(tchild0 (tmkfork ?a ?b))",
          rhs: "?a",
          certified: false,
          doc: "left projection",
          domain: "tree" as const,
          verifiedInputs: 100,
          source: "distilled" as const,
        },
        {
          name: "cert_teq_refl",
          lhs: "(teq ?x ?x)",
          rhs: "1",
          certified: false,
          doc: "reflexivity",
          domain: "tree" as const,
          verifiedInputs: 100,
          source: "distilled" as const,
        },
        {
          name: "bad_wrong_child",
          lhs: "(tchild0 (tmkfork ?a ?b))",
          rhs: "?b",
          certified: false,
          doc: "unsound",
          domain: "tree" as const,
          verifiedInputs: 0,
          source: "distilled" as const,
        },
      ]
      const res = certifyRulesWithKernel(s, rules)
      expect(res.find(r => r.name === "cert_tchild0_fork")?.certified).toBe(true)
      expect(res.find(r => r.name === "cert_teq_refl")?.certified).toBe(true)
      expect(res.find(r => r.name === "bad_wrong_child")?.certified).toBe(false)
      expect(rules[0].certified).toBe(true)
      expect(rules[1].certified).toBe(true)
      expect(rules[2].certified).toBe(false)

      const goodProof = verifyDispProof(s, {
        specExpr: "{a : Nat} -> Eq(Nat.add(0, a), a)",
        proofTerm: "{_a} => t",
        kind: "kernel-certified",
      })
      expect(goodProof.accepted).toBe(true)

      const badProof = verifyDispProof(s, {
        specExpr: "{a : Nat} -> Eq(Nat.add(1, a), a)",
        proofTerm: "{_a} => t",
        kind: "kernel-certified",
      })
      expect(badProof.accepted).toBe(false)
    } finally {
      s.dispose()
    }
  }, 60_000)

  it("Step 3: TApply runs higher-order List.map across graded, Cranelift JIT, V8, and live morphism registration", async () => {
    const s = wasmEvalBackend.createSession()
    try {
      const decls = parseProgram(
        `open use "${resolve("lib/kernel/prelude.disp")}"\nopen use "${resolve("lib/list.disp")}"\n_map := List.map\n_succ := succ\n`,
        resolve("lib/_tapply_test.disp"),
        { session: s as never },
      ) as unknown as { kind: string; name: string; tree: number }[]
      const mapHandle = decls.find(d => d.kind === "Def" && d.name === "_map")!.tree
      const succHandle = decls.find(d => d.kind === "Def" && d.name === "_succ")!.tree

      const wtMap = W.tfunc(2, 2, 0, [
        W.loop([
          W.lget(0), W.ttag,
          W.if([
            W.lget(1), W.lget(0), W.tchild0, W.tapply, W.lget(2), W.tmkfork, W.lset(2),
            W.lget(0), W.tchild1, W.lset(0),
            W.br(1),
          ], []),
        ]),
        W.loop([
          W.lget(2), W.ttag,
          W.if([
            W.lget(2), W.tchild0, W.lget(3), W.tmkfork, W.lset(3),
            W.lget(2), W.tchild1, W.lset(2),
            W.br(1),
          ], []),
        ]),
        W.lget(3),
      ])
      const prog = buildWFunc(s, wtMap)
      const b = treeBuilder(s)
      const xs = b.list([b.nat(0), b.nat(2), b.nat(5)])
      const want = b.list([b.nat(1), b.nat(3), b.nat(6)])

      // 1. Graded + Cranelift JIT agree with disp spec
      const m = s.wasmMeasureTree(prog, [xs, succHandle], [], 100_000, 10)
      expect(m).not.toBeNull()
      expect(m!.status).toBe("Done")
      expect(m!.agree).toBe(true)
      expect(s.equal!(m!.valueHandle, want)).toBe(true)

      // 2. V8 WebAssembly.instantiate with env.t_apply agrees
      const bytes = s.wasmEmitBytes(prog)
      expect(bytes).not.toBeNull()
      const v8 = await v8TreeModule(s, bytes!)
      const vr = v8.run([xs, succHandle])
      expect(vr.status).toBe("Done")
      expect(s.equal!(vr.handle, want)).toBe(true)

      // 3. Live morphism registration intercepts List.map(xs, succ) natively
      expect(s.registerWasmMorphism(mapHandle, prog, 2)).toBe(true)
      const hitsBefore = s.wasmCounters().morphismHits
      const res = s.apply(s.apply(mapHandle, xs), succHandle)
      expect(s.equal!(res, want)).toBe(true)
      expect(s.wasmCounters().morphismHits).toBeGreaterThan(hitsBefore)
    } finally {
      s.dispose()
    }
  }, 60_000)

  it("Step 4: disp meta_score self-play loop tunes searchers and rejects unsound control (+∞)", async () => {
    const meta = await runMetaSearchLoop({
      targetNames: ["Nat.add", "List.len"],
      rounds: 1,
      maxNeighbors: 2,
      seeds: [STRATEGIES.egraphOnly],
    })
    expect(meta.poisonedControlScore).toBeNull()
    expect(meta.best.dispMetaScore).not.toBeNull()
    expect(meta.best.improved).toBe(2)
    expect(meta.history.length).toBeGreaterThanOrEqual(3)
  }, 120_000)

  it("Milestone A1: kernel certifies L1 Val.* primitives universally and link-time inliner + egg simplifies across call boundaries", () => {
    const s = wasmEvalBackend.createSession()
    try {
      const subset = VAL_L1_PRIMITIVES.filter(p =>
        ["Val.conc", "Val.is_conc", "Val.conc_val", "Val.right"].includes(p.name),
      )
      const report = certifyValPrimitives(s, subset)
      expect(report.length).toBe(4)
      expect(report.filter(r => r.certified).length).toBe(4)
      for (const r of report) {
        expect(r.certified, `${r.name}: ${r.reason ?? ""}`).toBe(true)
      }

      // Compose Val.conc -> Val.conc_val via link-time inliner and verify egg collapses it!
      const valConc = VAL_L1_PRIMITIVES.find(p => p.name === "Val.conc")!.prog
      const valConcVal = VAL_L1_PRIMITIVES.find(p => p.name === "Val.conc_val")!.prog
      const composed = composeAndInline(
        1,
        0,
        inline => [W.lget(0), ...inline(valConc), ...inline(valConcVal)],
        { session: s },
      )
      expect(composed.opsAfterEgg).toBeLessThan(composed.opsBeforeEgg)
      const h = buildWFunc(s, composed.func)
      const b = treeBuilder(s)
      for (const x of [b.leaf, s.stem(b.leaf), b.pair(b.nat(2), b.nat(3))]) {
        const m = s.wasmMeasureTree(h, [x], [], 1000, 5)!
        expect(m.status).toBe("Done")
        expect(m.agree).toBe(true)
        expect(s.equal!(m.valueHandle, x)).toBe(true)
      }
    } finally {
      s.dispose()
    }
  }, 60_000)

  it("Milestone A2: WModule recursion depth traps cleanly 3-way and --strict-kernel refuses uncertified morphisms", async () => {
    const s = wasmEvalBackend.createSession()
    try {
      // Recursive depth overflow traps cleanly across graded, Cranelift, and V8 (no stack overflow!)
      const infMod = W.module([W.func(1, 0, 0, [W.lget(0), W.call(0)])], 0)
      const hInf = buildWModule(s, infMod)
      const mInf = s.wasmMeasure(hInf, [1], [], 100_000, 1)!
      expect(mInf.status).toBe("Trap")
      expect(mInf.agree).toBe(true)
      const bytesInf = s.wasmEmitBytes(hInf)!
      const { instance } = await WebAssembly.instantiate(bytesInf)
      const ex = instance.exports as { run: (x: bigint) => bigint; status: () => number }
      ex.run(1n)
      expect(ex.status()).toBe(4) // WStatus::Trap
    } finally {
      s.dispose()
    }

    // Strict-kernel gate: accepts "kernel-certified" morphisms and refuses "bounded-exhaustive" ones.
    const strict = wasmEvalBackend.createSession({ strictKernel: true })
    try {
      expect(strict.strictKernel).toBe(true)
      const decls = parseProgram(
        `open use raw "${resolve("lib/kernel/engine/val.disp")}"\n_conc := Val.conc\n_is_conc := Val.is_conc\n`,
        resolve("lib/_strict_gate_test.disp"),
        { session: strict as never },
      ) as unknown as { kind: string; name: string; tree: number }[]
      const concH = decls.find(d => d.kind === "Def" && d.name === "_conc")!.tree
      const isConcH = decls.find(d => d.kind === "Def" && d.name === "_is_conc")!.tree
      const concProg = buildWFunc(strict, VAL_L1_PRIMITIVES.find(p => p.name === "Val.conc")!.prog)
      const isConcProg = buildWFunc(strict, VAL_L1_PRIMITIVES.find(p => p.name === "Val.is_conc")!.prog)
      expect(strict.registerWasmMorphism(concH, concProg, 1, "kernel-certified")).toBe(true)
      expect(strict.registerWasmMorphism(isConcH, isConcProg, 1, "bounded-exhaustive")).toBe(false)
      expect(strict.wasmCounters().morphisms).toBe(1)
    } finally {
      strict.dispose()
    }
  }, 60_000)
})
