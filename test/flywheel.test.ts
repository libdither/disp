// The flywheel (evaluators/wasm-eval/flywheel/) end to end on one wasm-eval session: cold
// synthesis finds every word and tree target; the disp kernel certifies branching and tree-loop
// winners on the candidate itself and rejects mutants; the library round-trips through its JSON
// file and raises the hit rate on held-out targets; wtHasTagEvalHandle agrees with
// has_tag_spec("EvalHandle", v) on graded, Cranelift and V8; winners are applied as morphisms
// (gated by certificate, reflection unchanged, off-domain runs fall back) and as a .opt.disp
// overlay whose guards accept it and reject a tampered copy. Gated on the built addon
// (evaluators/wasm-eval/build-native.sh).

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { wasmEvalAvailable } from "../src/eval/wasm-eval.js"
import { J, W, formatWFunc, instrCount, wfuncTernary, type JsTree, type WFunc, type WInstr } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  applyMorphisms, applyOptManifest, emitLibOptDisp, emitU64CertDisp, guardTreeDomain, verifyReflectionInvariance, wtHasTagEvalHandle,
} from "../evaluators/wasm-eval/flywheel/apply.js"
import { TREE_WINNERS, kernelLikeTree } from "../evaluators/wasm-eval/flywheel/bench-lib.js"
import { compress, loadLibrary, saveLibrary, serializeLibrary } from "../evaluators/wasm-eval/flywheel/library.js"
import { coldProposer, isForkAt, libraryProposer, peelLoop, stepSucc, stepTail } from "../evaluators/wasm-eval/flywheel/proposer.js"
import {
  Flywheel, HELD_OUT, LIBRARY_TRAIN, LOCALITY_CASES, TARGETS, TRAIN, TREE_HELD_OUT, TREE_TRAIN, targetInputs, treeTargetInputs, v8Module, v8TreeModule, type SearchResult,
} from "../evaluators/wasm-eval/flywheel/verifier.js"

const REPO = resolve(import.meta.dirname, "..")
type Decl = { kind: string; name: string; tree: number }

describe.skipIf(!wasmEvalAvailable())("flywheel: synthesize, verify, compress, apply", () => {
  let fw: Flywheel
  let dir: string
  const round0: Record<string, SearchResult> = {}
  const winner = (name: string): WFunc => round0[name].winner!.fn
  const load = (src: string, path: string) => new Map((parseProgram(src, path, { session: fw.s as never }) as unknown as Decl[]).filter(d => d.kind === "Def").map(d => [d.name, d.tree]))

  beforeAll(async () => {
    fw = new Flywheel()
    dir = mkdtempSync(join(tmpdir(), "flywheel-test-"))
    // the kernel half of stage 3 is tested on its own, below, so the searches stay fast
    for (const name of [...TRAIN, ...HELD_OUT, "add_checked"]) {
      const t = TARGETS[name]
      round0[name] = await fw.search(t, coldProposer({ arity: t.arity }), { round: "R0", kernel: false })
    }
    for (const name of [...TREE_TRAIN, ...TREE_HELD_OUT]) {
      const t = TARGETS[name]
      round0[name] = await fw.search(t, coldProposer({ arity: t.arity, tree: true }), { round: "R0", kernel: false })
    }
  }, 120_000)
  afterAll(() => {
    fw?.dispose()
    if (dir) rmSync(dir, { recursive: true, force: true })
  })

  it("builds the same trees as lib/wasm/isa.disp and morphism.disp", () => {
    const k = (n: number) => W.const(n)
    const refs: Record<string, WFunc> = {
      ref_add_u64: W.func(2, 0, 0, [W.lget(0), W.lget(1), W.bin("Add")]),
      ref_sat_sub_u64: W.func(2, 0, 0, [W.lget(0), W.lget(1), W.bin("LtU"), W.if([k(0)], [W.lget(0), W.lget(1), W.bin("Sub")])]),
      ref_sum_to_n_closed: W.func(1, 0, 0, [W.lget(0), W.lget(0), k(1), W.bin("Add"), W.bin("Mul"), k(2), W.bin("DivU")]),
      ref_add_checked: W.func(2, 1, 0, [W.lget(0), W.lget(1), W.bin("Add"), W.ltee(2), W.lget(0), W.bin("LtU"), W.if([W.trap], []), W.lget(2)]),
      ref_max_word: W.func(0, 0, 0, [W.const(-1)]),
      ...Object.fromEntries(Object.entries(TREE_WINNERS).map(([n, fn]) => [`ref_${n}`, fn])),
    }
    for (const [name, fn] of Object.entries(refs)) {
      const disp = fw.s.dumpTernary(fw.def(name))
      expect(fw.s.dumpTernary(fw.b.func(fn)), name).toBe(disp)
      expect(wfuncTernary(fn), name).toBe(disp)
    }
  })

  it("cold synthesis finds every word target, and V8 runs each winner as the disp spec says", async () => {
    for (const name of [...TRAIN, ...HELD_OUT, "add_checked"]) {
      const r = round0[name]
      expect(r.winner, `${name}: no winner in ${r.proposed} proposals`).not.toBeNull()
      expect(r.verification).toMatchObject({ ok: true, certKind: "bounded-exhaustive" })
      expect(r.verification!.gridInputs).toBeGreaterThanOrEqual(256)
      const t = TARGETS[name]
      const mod = await v8Module(fw.s.wasmEmitBytes(fw.b.func(r.winner!.fn))!)
      for (const a of targetInputs(t).probes) {
        const e = fw.expect(t, a)
        expect(mod.run(a), `${name} ${formatWFunc(r.winner!.fn)} on (${a.join(", ")})`).toEqual({ status: e.status, value: e.status === "Done" ? e.value : 0n })
      }
    }
    expect(formatWFunc(winner("add_u64"))).toBe("[lget 0, lget 1, add]")
    expect(winner("min_u64").body.some(i => i.op === "If")).toBe(true)
    expect(winner("add_checked").body.some(i => i.op === "If" && i.then[0]?.op === "Trap")).toBe(true)
  })

  it("cold synthesis finds every tree target: the lib/ loops, run on graded, Cranelift and V8", async () => {
    for (const name of [...TREE_TRAIN, ...TREE_HELD_OUT]) {
      const r = round0[name], t = TARGETS[name]
      expect(r.winner, `${name}: no winner in ${r.proposed} proposals`).not.toBeNull()
      expect(r.verification).toMatchObject({ ok: true })
      expect(formatWFunc(r.winner!.fn), name).toBe(formatWFunc(TREE_WINNERS[name]))
      const mod = await v8TreeModule(fw.s, fw.s.wasmEmitBytes(fw.b.func(r.winner!.fn))!)
      for (const a of treeTargetInputs(t).probes) {
        const args = a.map(x => fw.b.fromJs(x))
        const out = mod.run(args)
        expect(out.status, name).toBe("Done")
        expect(fw.s.equal!(out.handle, fw.expectTree(t, a)), `${name} on (${a.map(J.ternary).join(", ")})`).toBe(true)
      }
    }
  })

  it("the kernel certifies a branching winner on the candidate itself and rejects it with the branches swapped", () => {
    const min = winner("min_u64")
    expect(fw.certifyKernel(TARGETS.min_u64, min)).toMatchObject({ applicable: true, ok: true })
    const swap = (b: WInstr[]): WInstr[] => b.map(i => (i.op === "If" ? { ...i, then: i.else, else: i.then } : i))
    expect(fw.certifyKernel(TARGETS.min_u64, { ...min, body: swap(min.body) })).toMatchObject({ applicable: true, ok: false })
    // the closed form for sum_to_n uses Mul and DivU: no theorem covers it, so it stays bounded
    expect(fw.certifyKernel(TARGETS.sum_to_n, winner("sum_to_n"))).toMatchObject({ applicable: false })
  }, 30_000)

  it("the kernel checks a tree loop's step, exit and induction on its own body, and rejects a wrong body", () => {
    const k = fw.certifyTreeKernel(TARGETS.wt_nat_add, winner("wt_nat_add"))
    expect(k.ok).toBe(true)
    expect(k.lemmas!.map(l => [l.name, l.ok])).toEqual([["loop step", true], ["loop exit", true], ["add_acc induction", true]])
    const wrong = peelLoop(2, isForkAt(0), [stepTail(0), stepSucc(0)], 1)
    const w = fw.certifyTreeKernel(TARGETS.wt_nat_add, wrong)
    expect(w).toMatchObject({ applicable: true, ok: false })
    expect(w.lemmas![0]).toMatchObject({ name: "loop step", ok: false })
  }, 30_000)

  it("emitU64CertDisp: the kernel accepts the emitted file's checks", () => {
    const path = join(dir, "u64_certs.disp")
    emitU64CertDisp([{ target: TARGETS.dbl_u64, fn: winner("dbl_u64") }], path)
    const defs = load(`open use "./u64_certs.disp"\nok := cert_ok_dbl_u64\n`, join(dir, "_u64_host.disp"))
    expect(fw.s.equal!(defs.get("ok")!, fw.s.leaf())).toBe(true)
  }, 30_000)

  it("on sum_to_n the graded scorer prefers the 7-op closed form to the loop", async () => {
    const closed = winner("sum_to_n")
    expect(instrCount(closed)).toBe(7)
    const loop = await fw.search(TARGETS.sum_to_n, coldProposer({ arity: 1, families: ["loop"] }), { kernel: false })
    expect(loop.verification?.ok).toBe(true)
    const [opsClosed, opsLoop] = [fw.gradedOps(TARGETS.sum_to_n, closed), fw.gradedOps(TARGETS.sum_to_n, loop.winner!.fn)]
    expect(opsClosed).toBe(7)
    expect(opsLoop).toBeGreaterThan(100 * opsClosed)
  })

  // on tree targets Round 1 is no better than cold search (the cold grammar is already the blocks
  // the library learns), so only the word targets are held to a gain
  it("the library round-trips through its file; it raises the hit rate on held-out word targets and finds the tree ones", async () => {
    const lib = compress([...LIBRARY_TRAIN, ...TREE_TRAIN].map(winner))
    expect(lib.report.templateNodes).toBeLessThan(lib.report.rawNodes)
    const path = join(dir, "library.json")
    saveLibrary(path, lib)
    const loaded = loadLibrary(path)!
    expect(serializeLibrary(loaded)).toBe(serializeLibrary(lib))
    expect(readFileSync(path, "utf8")).toContain('"$bigint"')
    for (const [names, tree] of [[HELD_OUT, false], [TREE_HELD_OUT, true]] as const) {
      let [v0, n0, v1, n1] = [0, 0, 0, 0]
      for (const name of names) {
        const t = TARGETS[name]
        const r1 = await fw.search(t, libraryProposer(loaded, { arity: t.arity, tree }), { round: "R1", kernel: false })
        expect(r1.verification?.ok, name).toBe(true)
        expect(r1.winner!.family, `${name}: found by the cold fallback, not the library`).toBe("library")
        if (!tree) expect(r1.p, `${name}: p1 ${r1.p} vs p0 ${round0[name].p}`).toBeGreaterThan(round0[name].p)
        ;[v0, n0, v1, n1] = [v0 + round0[name].verified, n0 + round0[name].proposed, v1 + r1.verified, n1 + r1.proposed]
      }
      if (!tree) expect(v1 / n1).toBeGreaterThan(v0 / n0)
    }
  })

  it("wtHasTagEvalHandle agrees with has_tag_spec(\"EvalHandle\", v) on graded, Cranelift and V8, and the morphism falls back past its stack", async () => {
    const defs = load(`open use "morphism.disp"\nhtag := has_tag_spec("EvalHandle")\n`, resolve(REPO, "lib/wasm/_flywheel_tag_test.disp"))
    const htag = defs.get("htag")!
    const tok = (kind: string, v: JsTree) => J.fork(J.str("EvalHandle"), J.fork(J.str(kind), v))
    const nest = (n: number, f: (x: JsTree) => JsTree, x: JsTree) => { for (let i = 0; i < n; i++) x = f(x); return x }
    const badNat = (n: number) => J.fork(J.leaf, nest(n - 1, x => J.fork(J.leaf, x), J.stem(J.leaf))) // ends in a stem
    const sig = [..."EvalHandle"].map(c => J.nat(c.codePointAt(0)!))
    const sigWith = (k: number, x: JsTree) => J.list(sig.map((c, i) => (i === k ? x : c)))
    const trees: JsTree[] = [
      J.leaf, J.stem(J.leaf), J.fork(J.leaf, J.leaf), J.nat(9), J.str("EvalHandle"), J.list([J.str("EvalHandle")]),
      tok("U", J.nat(0)), tok("C", J.fork(J.nat(3), J.nat(4))), tok("U", J.nat(7)),
      J.fork(J.str("EvalHandl"), J.leaf), J.fork(J.str("EvalHandlf"), J.leaf), J.fork(J.str("EvalHandleX"), J.leaf),
      J.fork(J.str("evalHandle"), J.leaf), J.fork(J.str("FvalHandle"), J.leaf), J.fork(J.str("EvalHandle "), J.leaf), J.fork(J.str(""), J.leaf),
      J.fork(J.stem(J.str("EvalHandle")), J.leaf), J.fork(J.fork(J.str("EvalHandle"), J.stem(J.leaf)), J.leaf),
      J.fork(sigWith(9, badNat(101)), J.leaf), J.fork(sigWith(0, J.nat(68)), J.leaf), J.fork(sigWith(0, J.nat(70)), J.leaf),
      J.fork(sigWith(4, J.stem(J.leaf)), J.leaf), J.fork(sigWith(4, J.fork(J.nat(1), J.leaf)), J.leaf),
      J.fork(J.fork(J.nat(69), J.str("valHandle")), J.leaf), J.fork(J.fork(J.nat(69), J.stem(J.str("valHandle"))), J.leaf),
      nest(40, J.stem, tok("U", J.nat(1))), nest(40, J.stem, J.str("EvalHandle")), J.stem(J.fork(J.str("EvalHandle"), J.leaf)),
      J.fork(J.leaf, tok("U", J.nat(2))), J.fork(tok("U", J.nat(2)), J.leaf), J.fork(J.stem(tok("U", J.leaf)), J.nat(3)),
      J.fork(J.str("EvalHandle"), J.leaf), J.fork(J.str("EvalHandle"), J.str("EvalHandle")), J.fork(J.nat(5), J.str("EvalHandle")),
      nest(200, x => J.fork(J.leaf, x), tok("U", J.nat(0))), nest(200, x => J.fork(J.leaf, x), J.leaf),
      nest(300, x => J.fork(x, J.nat(1)), J.leaf), nest(300, x => J.fork(x, J.leaf), tok("U", J.nat(5))), nest(300, x => J.fork(J.nat(2), x), J.leaf),
      nest(500, x => J.fork(x, J.leaf), J.leaf), nest(500, x => J.fork(x, J.str("EvalHandle")), J.leaf),
      J.list(Array.from({ length: 60 }, (_, i) => J.fork(J.str(i % 2 ? "EvalHandl" : "x"), J.nat(i)))),
      J.list([...Array.from({ length: 60 }, (_, i) => J.nat(i)), tok("C", J.leaf)]),
      J.fork(J.fork(J.str("EvalHandle"), J.leaf), tok("U", J.leaf)),
      ...[1, 2, 3, 4, 5, 6].flatMap(seed => [kernelLikeTree(120, false, seed), kernelLikeTree(120, true, seed)]),
    ]
    // past the 512-word stack: OOB natively; the morphism hands these to has_tag_spec itself
    const deep = [nest(600, x => J.fork(x, J.nat(1)), J.leaf), nest(600, x => J.fork(x, J.leaf), tok("U", J.nat(1))), nest(700, x => J.fork(x, tok("U", J.leaf)), J.leaf)]
    expect(trees.length + deep.length).toBeGreaterThanOrEqual(50)

    const fn = wtHasTagEvalHandle()
    const prog = fw.b.func(fn)
    const mod = await v8TreeModule(fw.s, fw.s.wasmEmitBytes(prog)!)
    const spec = new Map<JsTree, number>()
    let yes = 0
    for (const x of [...trees, ...deep]) {
      const h = fw.b.fromJs(x)
      const want = fw.s.apply(htag, h)
      spec.set(x, want)
      if (fw.s.equal!(want, fw.s.leaf())) yes++
      const m = fw.s.wasmMeasureTree(prog, [h], [], 50_000_000, 1)!
      const v = mod.run([h])
      if (deep.includes(x)) {
        expect([m.status, m.jitStatus, v.status], J.ternary(x).slice(0, 40)).toEqual(["OOB", "OOB", "OOB"])
        continue
      }
      expect(m.status, J.ternary(x).slice(0, 60)).toBe("Done")
      expect(fw.s.equal!(m.valueHandle, want), J.ternary(x).slice(0, 60)).toBe(true)
      expect(m.agree, `Cranelift on ${J.ternary(x).slice(0, 60)}`).toBe(true)
      expect(v.status).toBe("Done")
      expect(fw.s.equal!(v.handle, want), `V8 on ${J.ternary(x).slice(0, 60)}`).toBe(true)
    }
    expect(yes).toBeGreaterThan(10)
    expect(trees.length + deep.length - yes).toBeGreaterThan(10)

    // as a morphism on has_tag_spec("EvalHandle"), on fresh trees (stem(x): it descends through a stem)
    const r = applyMorphisms(fw.s, [{ name: "has_tag", spec: htag, prog: fn, arity: 1 }])
    try {
      expect(r.registered).toEqual(["has_tag"])
      const c0 = fw.s.wasmCounters()
      for (const x of [...trees, ...deep]) expect(fw.s.equal!(fw.s.apply(htag, fw.b.fromJs(J.stem(x))), spec.get(x)!), J.ternary(x).slice(0, 60)).toBe(true)
      const c1 = fw.s.wasmCounters()
      expect(c1.morphismHits - c0.morphismHits).toBeGreaterThanOrEqual(trees.length)
      expect(c1.morphismFallbacks - c0.morphismFallbacks).toBeGreaterThanOrEqual(deep.length)
    } finally {
      fw.s.clearWasmMorphisms()
    }
  }, 30_000)

  it("applyMorphisms: gated by certificate kind, reflection unchanged, off-domain arguments fall back", () => {
    const add = fw.def("spec_wt_nat_add"), len = fw.def("spec_wt_list_len")
    const guarded = guardTreeDomain(winner("wt_nat_add"), "nat")
    // on the domain the guard changes nothing; a stem or a non-Nat fork traps
    const run = (fn: WFunc, args: JsTree[]) => fw.s.wasmMeasureTree(fw.b.func(fn), args.map(x => fw.b.fromJs(x)), [], 20_000, 1)!
    expect(fw.s.equal!(run(guarded, [J.nat(5), J.nat(3)]).valueHandle, fw.b.nat(8))).toBe(true)
    expect(run(winner("wt_nat_add"), [J.fork(J.nat(1), J.leaf), J.nat(3)]).status).toBe("Done")
    expect(run(guarded, [J.fork(J.nat(1), J.leaf), J.nat(3)]).status).toBe("Trap")
    expect(run(guarded, [J.fork(J.leaf, J.stem(J.leaf)), J.nat(3)]).status).toBe("Trap")

    let r: ReturnType<typeof applyMorphisms> | undefined
    const inv = verifyReflectionInvariance(fw.s, add, () => {
      r = applyMorphisms(fw.s, [
        { name: "Nat.add", spec: add, prog: guarded, arity: 2, certKind: "kernel-step-and-inductive" },
        { name: "List.len", spec: len, prog: guardTreeDomain(winner("wt_list_len"), "list"), arity: 1, certKind: "bounded-exhaustive" },
      ], { minCertKind: "kernel-step-and-inductive" })
    })
    try {
      expect(inv.same).toBe(true)
      expect(r!.registered).toEqual(["Nat.add"])
      expect(r!.skipped.map(s => s.name)).toEqual(["List.len"])
      const c0 = fw.s.wasmCounters()
      expect(fw.s.equal!(fw.s.apply(fw.s.apply(add, fw.b.nat(1234)), fw.b.nat(4321)), fw.b.nat(5555))).toBe(true)
      const c1 = fw.s.wasmCounters()
      expect([c1.morphismHits - c0.morphismHits, c1.morphismFallbacks - c0.morphismFallbacks]).toEqual([1, 0])
      fw.s.apply(fw.s.apply(add, fw.b.fromJs(J.fork(J.nat(2), J.nat(1)))), fw.b.nat(4))
      const c2 = fw.s.wasmCounters()
      expect(c2.morphismFallbacks - c1.morphismFallbacks).toBeGreaterThanOrEqual(1)
    } finally {
      fw.s.clearWasmMorphisms()
    }
  })

  it("emitLibOptDisp: the guards accept the overlay, its manifest registers, and a tampered copy is rejected", () => {
    const entries = [
      { lib: "Nat.add" as const, target: TARGETS.wt_nat_add, fn: winner("wt_nat_add") },
      { lib: "List.len" as const, target: TARGETS.wt_list_len, fn: winner("wt_list_len") },
    ]
    const path = join(dir, "lib.flywheel.opt.disp")
    const text = emitLibOptDisp(entries, path)
    expect(text).toContain("Nat.add := { new := nat_add_loop; proof := pf_nat_add_loop }")
    expect(text).toContain("as(T_add_succ_r, pf_add_succ_r)")
    expect(text).not.toContain("certs :=")
    const defs = load(`open use "./lib.flywheel.opt.disp"\nmanifest := wasm_morphism_manifest\nadd2 := Nat.add\n`, join(dir, "_opt_host.disp"))
    try {
      const r = applyOptManifest(fw.s, defs.get("manifest")!)
      expect(r.registered).toEqual(["Nat.add", "Nat.add (spec)", "List.len", "List.len (spec)"])
      expect(fw.s.equal!(fw.s.apply(fw.s.apply(defs.get("add2")!, fw.b.nat(321)), fw.b.nat(123)), fw.b.nat(444))).toBe(true)
    } finally {
      fw.s.clearWasmMorphisms()
    }
    const tampered = join(dir, "tampered.opt.disp")
    expect(text).toContain("nat_add_loop(tl, succ(acc))")
    writeFileSync(tampered, text.replace("nat_add_loop(tl, succ(acc))", "nat_add_loop(tl, succ(succ(acc)))"))
    expect(() => load(`open use "./tampered.opt.disp"\n`, join(dir, "_tampered_host.disp"))).toThrow()
  }, 30_000)

  it("sixteen loads: 2 graded misses adjacent, 16 a cache line apart", async () => {
    const [seq, strided] = await fw.locality(LOCALITY_CASES.slice(0, 2).map(c => ({ ...c, reps: 50 })))
    expect([seq.misses, strided.misses]).toEqual([2, 16])
    expect(seq.ops).toBe(strided.ops)
  })
})

