// Stage 2 End-to-End Suite:
//   1. Certified x86-64 Translation Validator (`lib/x86/verify.disp`) wired into `X86CertHarness` &
//      `verifyX86StructuralDisp` (`x86_tv_opt_v1` / `x86_tv_memo_v1` / `verifyX86CandidatePseudosDisp`),
//      validating real stdlib + `egraph` binaries and rejecting tampered bytes & tampered pseudo-IR.
//   2. `lib/x86/fo_x86.disp` Stage 2 codegen speedups: frequency-guided `>5`-slot register allocation,
//      trivial-operand spill elimination, `R12` ctx hoisting, and native `CallMemo` DP acceleration
//      (both `useMemo: false` hoist-safety and >10× `useMemo: true` silicon speedup on overlapping DP).
//   3. Disp-native meta-optimizer (`lib/flywheel/meta_driver.disp`) automatically certifying every x86
//      candidate via `x86_verify_opt_emit` / `x86_verify_opt_emit_memo`, selecting `+x86_memo` on silicon
//      under `requireCert: true`, and hot-swapping live via `IO.install_x86`.
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import {
  decodeBool,
  decodeList,
  decodeNat,
  decodePair,
  decodeStr,
  encodeList,
  encodeNat,
  loadNativeFrontend,
  runNativeFile,
} from "../src/frontend/native_driver.js"
import {
  compileDispFileNativeX86,
  createX86Compiler,
  loadX86CertHarness,
  verifyX86CandidatePseudosDisp,
  type X86NativeCompiler,
} from "../src/x86/backend.js"
import { DEFAULT_STDIO_CAPS } from "../src/io/index.js"
import { runDispMetaOptimizer } from "../scripts/meta-opt-x86.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

describe.skipIf(!wasmEvalAvailable())("Stage 2: Certified x86 Translation Validator & Codegen Speedups", () => {
  let compiler: X86NativeCompiler
  let x86Ok = false

  beforeAll(() => {
    const probe = wasmEvalBackend.createSession()
    try {
      x86Ok = Boolean(probe.x86Supported?.())
    } finally {
      probe.dispose()
    }
    if (x86Ok) {
      compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    }
  }, 180_000)

  afterAll(() => {
    compiler?.dispose()
  })

  it("1. certified x86 TV validates stdlib & egraph binaries and rejects forged bytes & pseudo-IR", () => {
    if (!x86Ok) return
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      expect(harness.acceleratedTools).toContain("x86_verify_pseudo_opt@x86")
      expect(harness.acceleratedTools).toContain("x86_verify_opt_emit@x86")
      expect(harness.acceleratedTools).toContain("x86_verify_opt_emit_memo@x86")
      expect(harness.acceleratedTools).toContain("x86_verify_lower_mod@x86")
      expect(harness.acceleratedTools).toContain("x86_verify_lower_mod_memo@x86")
      expect(harness.acceleratedTools).toContain("x86_opt_fo_mod_pseudos_memo@x86")
      expect(harness.acceleratedTools).toContain("fw_lower_linmem_mod@x86")

      // Compile & TV-certify stdlib + egraph helpers
      const utilRes = compileDispFileNativeX86(ws, join(ROOT, "lib/raw_util.disp"), ["raw_rev", "raw_nat_to_str"], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        certify: true,
      })
      const natRes = compileDispFileNativeX86(ws, join(ROOT, "lib/nat.disp"), ["Nat.mul"], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        certify: true,
      })
      const egRes = compileDispFileNativeX86(ws, join(ROOT, "lib/search/egraph.disp"), ["uf_find", "eg_merge"], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        certify: true,
      })
      expect(utilRes.skipped).toEqual([])
      expect(natRes.skipped).toEqual([])
      expect(egRes.skipped).toEqual([])

      const all = [...utilRes.compiled, ...natRes.compiled, ...egRes.compiled]
      for (const def of all) {
        expect(def.certResult?.ok).toBe(true)
        expect(def.certResult?.tvVerified).toBe(true)
        expect(def.certKind).toBe("kernel-certified")
        expect(def.certResult?.certName).toBe("lib/x86/verify.disp:x86_tv_opt_v1")
      }

      // Direct arbitrary pseudo-IR validation via `verifyX86CandidatePseudosDisp` (`x86_verify_lower_mod`)
      const revDef = utilRes.compiled.find(c => c.name === "raw_rev")!
      const psPair = ws.apply(harness.optFoModPseudosFn, revDef.optFoModH)
      const [trampFnsH, tcListH] = decodePair(s, psPair as unknown as Tree)
      const [optTrampH, optFnsH] = decodePair(s, trampFnsH)
      const asmBytesH = ws.apply(ws.apply(harness.assemblePseudosFn, optTrampH as unknown as number), optFnsH as unknown as number)
      const asmBytes = ws.x86DecodeDispBytes!(asmBytesH)
      const tcHandles = decodeList(s, tcListH) as unknown as number[]

      const validCand = verifyX86CandidatePseudosDisp(ws, harness, {
        foModH: revDef.optFoModH,
        optTrampH: optTrampH as unknown as number,
        optFnsH: optFnsH as unknown as number,
        bytes: asmBytes,
        tconsts: tcHandles,
      })
      expect(validCand.ok).toBe(true)
      expect(validCand.certName).toBe("lib/x86/verify.disp:x86_tv_lower_mod_v1")

      // Tamper #1: corrupt machine bytes
      const forgedBytes = new Uint8Array(asmBytes)
      forgedBytes[0] ^= 0xff
      const badBytesRes = verifyX86CandidatePseudosDisp(ws, harness, {
        foModH: revDef.optFoModH,
        optTrampH: optTrampH as unknown as number,
        optFnsH: optFnsH as unknown as number,
        bytes: forgedBytes,
        tconsts: tcHandles,
      })
      expect(badBytesRes.ok).toBe(false)

      // Tamper #2: drop the first instruction of fn 0 in `optFns` and re-assemble validly -> TV MUST reject!
      const fnList = decodeList(s, optFnsH)
      const fn0Items = decodeList(s, fnList[0]!)
      const badFn0 = encodeList(s, fn0Items.slice(1))
      const badFnsH = encodeList(s, [badFn0, ...fnList.slice(1)])
      const badAsmH = ws.apply(ws.apply(harness.assemblePseudosFn, optTrampH as unknown as number), badFnsH as unknown as number)
      const badAsmBytes = ws.x86DecodeDispBytes!(badAsmH)
      const badPseudoRes = verifyX86CandidatePseudosDisp(ws, harness, {
        foModH: revDef.optFoModH,
        optTrampH: optTrampH as unknown as number,
        optFnsH: badFnsH as unknown as number,
        bytes: badAsmBytes,
        tconsts: tcHandles,
      })
      expect(badPseudoRes.ok).toBe(false)

      console.log(
        `[stage2] TV certified ${all.map(d => `${d.name}(${d.bytes.length}B, ${d.certResult?.ms.toFixed(1)}ms)`).join(", ")}`,
      )
    } finally {
      ws.dispose()
    }
  }, 180_000)

  it("2. Stage 2 codegen: >5-slot planner + native CallMemo DP (>10x silicon speedup & useMemo=false safety)", () => {
    if (!x86Ok) return
    const tmpDir = mkdtempSync("/tmp/disp-stage2-codegen-")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const benchFile = join(tmpDir, "stage2_bench.disp")
      writeFileSync(
        benchFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
          ``,
          `/// Exponential overlapping-subproblem DAG builder without memo; linear O(n) with native CallMemo.`,
          `raw rec dp_dag := {n} =>`,
          `  if (is_zero(n)) { 0 }`,
          `  else if (is_zero(nat_pred(n))) { 1 }`,
          `  else { pair(dp_dag(nat_pred(n)), dp_dag(nat_pred(nat_pred(n)))) }`,
          ``,
          `/// 6-argument hot loop whose 6th parameter (slot 5) is hottest -> promoted by Stage 2 slot planner.`,
          `raw rec hot_slot5 := {a, b, c, d, e, f} =>`,
          `  if (is_zero(f)) { raw_nat_add(a, raw_nat_add(b, raw_nat_add(c, raw_nat_add(d, e)))) }`,
          `  else if (is_zero(nat_pred(f))) { raw_nat_add(succ(a), raw_nat_add(b, raw_nat_add(c, raw_nat_add(d, e)))) }`,
          `  else { hot_slot5(succ(a), b, c, d, e, nat_pred(f)) }`,
          ``,
        ].join("\n"),
      )

      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)

      // 2a. Verify >5-slot hot loop compiles, passes TV, and matches Disp semantics exactly
      const hotRes = compileDispFileNativeX86(ws, benchFile, ["hot_slot5"], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        certify: true,
      })
      expect(hotRes.skipped).toEqual([])
      const hotDef = hotRes.compiled[0]!
      expect(hotDef.certResult?.ok).toBe(true)
      expect(hotDef.certKind).toBe("kernel-certified")
      const hotArgs = [1, 2, 3, 4, 5, 12].map(n => encodeNat(s, n) as unknown as number)
      const hotExec = ws.x86ExecTreeBytes!(hotDef.bytes, hotDef.tconsts, hotArgs)
      expect(hotExec.status).toBe(0)
      expect(decodeNat(s, hotExec.valueHandle as unknown as Tree)).toBe(27)

      // 2b. Verify CallMemo DP (`dp_dag`): TV-certified, safe when `useMemo: false`, and >10x faster when `useMemo: true`
      const dagOptRes = compileDispFileNativeX86(ws, benchFile, ["dp_dag"], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        memo: false,
        certify: true,
      })
      const dagMemoRes = compileDispFileNativeX86(ws, benchFile, ["dp_dag"], {
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        memo: true,
        certify: true,
      })
      const dagOpt = dagOptRes.compiled[0]!
      const dagMemo = dagMemoRes.compiled[0]!
      expect(dagOpt.certResult?.ok).toBe(true)
      expect(dagMemo.certResult?.ok).toBe(true)
      expect(dagMemo.certResult?.tvVerified).toBe(true)
      expect(dagMemo.certKind).toBe("kernel-certified")
      expect(dagMemo.certResult?.certName).toBe("lib/x86/verify.disp:x86_tv_memo_v1")
      expect(Buffer.from(dagMemo.bytes).equals(Buffer.from(dagOpt.bytes))).toBe(false)

      // Critical safety check: `dagMemo` with `useMemo: false` (`CTX_CALL_MEMO == 0`) MUST execute cleanly
      const n10 = encodeNat(s, 10) as unknown as number
      const rNoMemo = ws.x86ExecTreeBytes!(dagMemo.bytes, dagMemo.tconsts, [n10], 1, false)
      const rRef10 = ws.x86ExecTreeBytes!(dagOpt.bytes, dagOpt.tconsts, [n10], 1, false)
      expect(rNoMemo.status).toBe(0)
      expect(ws.equal!(rNoMemo.valueHandle, rRef10.valueHandle)).toBe(true)

      // Real silicon speedup race on `dp_dag(18)` (Fibonacci recursion depth 18 -> 8,361 calls vs 19 calls)
      const n18 = encodeNat(s, 18) as unknown as number
      const bOpt = ws.x86BenchTreeCycles!(dagOpt.bytes, dagOpt.tconsts, [n18], { warmup: 2, samples: 5, useMemo: false })
      const bMemo = ws.x86BenchTreeCycles!(dagMemo.bytes, dagMemo.tconsts, [n18], { warmup: 2, samples: 5, useMemo: true })
      expect(bOpt.status).toBe(0)
      expect(bMemo.status).toBe(0)
      expect(ws.equal!(bOpt.valueHandle, bMemo.valueHandle)).toBe(true)
      const speedup = bOpt.medianCycles / bMemo.medianCycles
      expect(speedup).toBeGreaterThan(10)

      console.log(
        `[stage2] dp_dag(18): x86_opt=${Math.round(bOpt.medianCycles)} cyc (${dagOpt.bytes.length}B) vs ` +
          `x86_memo=${Math.round(bMemo.medianCycles)} cyc (${dagMemo.bytes.length}B) -> ${speedup.toFixed(1)}x speedup`,
      )
    } finally {
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 120_000)

  it("3. Disp meta-optimizer automatically TV-certifies, selects +x86_memo on silicon, and hot-swaps under --strict-cert", async () => {
    if (!x86Ok) return
    const tmpDir = mkdtempSync("/tmp/disp-stage2-meta-")
    const stateDir = join(tmpDir, "state")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const targetFile = join(tmpDir, "dp_target.disp")
      writeFileSync(
        targetFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          ``,
          `raw rec dp_dag := {n} =>`,
          `  if (is_zero(n)) { 0 }`,
          `  else if (is_zero(nat_pred(n))) { 1 }`,
          `  else { pair(dp_dag(nat_pred(n)), dp_dag(nat_pred(nat_pred(n)))) }`,
          ``,
        ].join("\n"),
      )

      const res = await runDispMetaOptimizer({
        targets: [
          {
            filePath: targetFile,
            fnName: "dp_dag",
            raw: true,
            makeSamples: (sess: WasmEvalSession) => [
              [encodeNat(sess as unknown as Session<Tree>, 16) as unknown as number],
            ],
          },
        ],
        rounds: 1,
        stateDir,
        maxLlmRounds: 0,
        simTopK: 6,
        requireCert: true,
        installLive: true,
        capabilities: {
          ...DEFAULT_STDIO_CAPS,
          fs: { allowAllRead: true, writeRoots: [stateDir] },
        },
        session: ws,
        compiler,
        repoRoot: ROOT,
      })

      expect(res.rounds).toHaveLength(1)
      const r0 = res.rounds[0]!
      expect(r0.metaScore).not.toBeNull()
      expect(r0.installedCount).toBe(1)
      const tgt = r0.targets[0]!
      expect(tgt.certified).toBe(true)
      expect(tgt.installed).toBe(true)
      expect(tgt.winner).toContain("+x86_memo")
      expect(tgt.winCycles).toBeLessThan(tgt.baseCycles / 10n)

      // Calling the hot-swapped live handle in `ws` on `dp_dag(24)` returns instantly via native memoized x86!
      const dagHandle = res.targetHandles.get("dp_dag")!
      const tLive = performance.now()
      const out24 = ws.apply(dagHandle, encodeNat(s, 24) as unknown as number)
      const liveMs = performance.now() - tLive
      expect(ws.classify!(out24).tag).toBe("fork")
      expect(liveMs).toBeLessThan(200)

      console.log(
        `[stage2] meta_driver dp_dag: winner=${tgt.winner} base=${tgt.baseCycles}cyc -> win=${tgt.winCycles}cyc, ` +
          `live dp_dag(24) in ${liveMs.toFixed(2)}ms`,
      )
    } finally {
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 120_000)

  it("4. liveness register coloring (0 spills), unboxed U64Nat/U64Bool, and O(1) pure-Disp linmem lowering", () => {
    if (!x86Ok) return
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)

      // 4a. Liveness register coloring: 7 sequential slots (0..6, <= 2 simultaneously live) -> 0 stack spills!
      // 4b. Multi-op unboxed U64Nat / U64Bool module compiled by `fo_x86.disp` & independently decoded by TV
      const decls = parseProgram(
        [
          `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
          `open use raw "${join(ROOT, "lib/x86/fo_x86.disp")}"`,
          `let fo := {k, v} => pair(k, v)`,
          `_body_col := fo("Let", pair(1, pair(fo("Stem", fo("Var", 0)),`,
          `  fo("Let", pair(2, pair(fo("Stem", fo("Var", 1)),`,
          `    fo("Let", pair(3, pair(fo("Stem", fo("Var", 2)),`,
          `      fo("Let", pair(4, pair(fo("Stem", fo("Var", 3)),`,
          `        fo("Let", pair(5, pair(fo("Stem", fo("Var", 4)),`,
          `          fo("Let", pair(6, pair(fo("Stem", fo("Var", 5)), fo("Var", 6))))`,
          `        )))`,
          `      )))`,
          `    )))`,
          `  )))`,
          `)))`,
          `_smap_col := x86_plan_fn_slot_map(1, 7, false, _body_col)`,
          `_m_col := fo("FoMod", pair([fo("FoFn", pair(pair(1, 6), _body_col))], 0))`,
          `_m_u64 := fo("FoMod", pair([`,
          `  fo("FoFn", pair(pair(2, 0), fo("If", pair(`,
          `    fo("U64Bool", pair("U64Lt", pair(fo("U64Decode", fo("Var", 0)), fo("U64Decode", fo("Var", 1))))),`,
          `    pair(`,
          `      fo("U64Nat", fo("U64Add", pair(fo("U64Mul", pair(fo("U64Decode", fo("Var", 0)), fo("U64Const", U64.of_nat(3)))), fo("U64Decode", fo("Var", 1))))),`,
          `      fo("U64Nat", fo("U64Dist", pair(fo("U64Decode", fo("Var", 0)), fo("U64Decode", fo("Var", 1)))))`,
          `    )`,
          `  ))))`,
          `], 0))`,
        ].join("\n") + "\n",
        join(ROOT, "_stage2_color_u64.disp"),
        { session: s },
      )
      const defOf = (nm: string): number => {
        const d = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === nm)
        if (!d) throw new Error(`missing '${nm}'`)
        return d.tree as unknown as number
      }

      // Every virtual slot 0..6 is colored into physical regs 0..4 (zero stack spills!)
      const smap = decodeList(s, defOf("_smap_col") as unknown as Tree).map(x => decodeNat(s, x))
      expect(smap).toHaveLength(7)
      expect(Math.max(...smap)).toBeLessThan(5)

      const mColH = defOf("_m_col")
      const artCol = compiler.compileFoModHandle(ws, mColH, { optimize: true })
      const psCol = ws.apply(harness.optFoModPseudosFn, mColH)
      const [tfCol, tcCol] = decodePair(s, psCol as unknown as Tree)
      const [trCol, fnsCol] = decodePair(s, tfCol)
      const tvCol = verifyX86CandidatePseudosDisp(ws, harness, {
        foModH: mColH,
        optTrampH: trCol as unknown as number,
        optFnsH: fnsCol as unknown as number,
        bytes: artCol.bytes,
        tconsts: decodeList(s, tcCol) as unknown as number[],
      })
      expect(tvCol.ok).toBe(true)
      const rCol = ws.x86ExecTreeBytes!(artCol.bytes, artCol.tconsts, [ws.leaf()])
      expect(rCol.status).toBe(0)
      let expectedCol = ws.leaf()
      for (let i = 0; i < 6; i++) expectedCol = ws.stem(expectedCol)
      expect(ws.equal!(rCol.valueHandle, expectedCol)).toBe(true)

      // 4b. Unboxed `U64Nat`/`U64Bool` compiles, validates via independent byte decode, and computes exact silicon results
      const mU64H = defOf("_m_u64")
      const artU64 = compiler.compileFoModHandle(ws, mU64H, { optimize: true })
      const psU64 = ws.apply(harness.optFoModPseudosFn, mU64H)
      const [tfU64, tcU64] = decodePair(s, psU64 as unknown as Tree)
      const [trU64, fnsU64] = decodePair(s, tfU64)
      const candU64 = verifyX86CandidatePseudosDisp(ws, harness, {
        foModH: mU64H,
        optTrampH: trU64 as unknown as number,
        optFnsH: fnsU64 as unknown as number,
        bytes: artU64.bytes,
        tconsts: decodeList(s, tcU64) as unknown as number[],
      })
      expect(candU64.ok).toBe(true)
      const rLt = ws.x86ExecTreeBytes!(artU64.bytes, artU64.tconsts, [
        encodeNat(s, 4) as unknown as number,
        encodeNat(s, 10) as unknown as number,
      ])
      expect(rLt.status).toBe(0)
      expect(decodeNat(s, rLt.valueHandle as unknown as Tree)).toBe(22) // 4 < 10 => 4*3 + 10 = 22
      const rGe = ws.x86ExecTreeBytes!(artU64.bytes, artU64.tconsts, [
        encodeNat(s, 17) as unknown as number,
        encodeNat(s, 5) as unknown as number,
      ])
      expect(rGe.status).toBe(0)
      expect(decodeNat(s, rGe.valueHandle as unknown as Tree)).toBe(12) // 17 >= 5 => |17 - 5| = 12

      // 4c. Pure-Disp `fw_lower_linmem_mod` lowers `lib/search/egraph.disp:uf_find` to O(1) x86 `MemLoad`/`MemStore`
      const egMod = runNativeFile(fe, join(ROOT, "lib/search/egraph.disp"), { raw: true })
      const extUf = compiler.extractFromModArt(ws, egMod.art as unknown as number, "uf_find")
      expect(extUf.ok).toBe(true)
      if (!extUf.ok) return
      const lmOptH = ws.apply(harness.lowerLinmemModFn, extUf.optFoModH)
      const [lmTagH, lmModH] = decodePair(s, lmOptH as unknown as Tree)
      expect(decodeStr(s, lmTagH)).toBe("Some")

      const artBaseUf = compiler.compileFoModHandle(ws, extUf.optFoModH, { optimize: true })
      const artLmUf = compiler.compileFoModHandle(ws, lmModH as unknown as number, { optimize: true })
      expect(artLmUf.viewCode.memWords).toBe(256)

      // Validate the lowered linear-memory x86 artifact through `x86_verify_lower_mod`!
      const psLm = ws.apply(harness.optFoModPseudosFn, lmModH as unknown as number)
      const [tfLm, tcLm] = decodePair(s, psLm as unknown as Tree)
      const [trLm, fnsLm] = decodePair(s, tfLm)
      const tvLm = verifyX86CandidatePseudosDisp(ws, harness, {
        foModH: lmModH as unknown as number,
        optTrampH: trLm as unknown as number,
        optFnsH: fnsLm as unknown as number,
        bytes: artLmUf.bytes,
        tconsts: decodeList(s, tcLm) as unknown as number[],
      })
      expect(tvLm.ok).toBe(true)

      // Build a 25-node union-find chain `0->1->2->...->25` (root 25) and verify exact parity + speedup!
      const chainEntries: Tree[] = []
      for (let i = 0; i < 25; i++) {
        chainEntries.push(ws.fork(encodeNat(s, i) as unknown as number, encodeNat(s, i + 1) as unknown as number) as unknown as Tree)
      }
      const ufTableH = encodeList(s, chainEntries) as unknown as number
      const id0H = encodeNat(s, 0) as unknown as number
      const bBaseUf = ws.x86BenchTreeCycles!(artBaseUf.bytes, artBaseUf.tconsts, [ufTableH, id0H], {
        warmup: 2,
        samples: 5,
      })
      const bLmUf = ws.x86BenchTreeCycles!(artLmUf.bytes, artLmUf.tconsts, [ufTableH, id0H], {
        warmup: 2,
        samples: 5,
        memWords: 256,
      })
      expect(bBaseUf.status).toBe(0)
      expect(bLmUf.status).toBe(0)
      expect(decodeNat(s, bBaseUf.valueHandle as unknown as Tree)).toBe(25)
      expect(decodeNat(s, bLmUf.valueHandle as unknown as Tree)).toBe(25)
      expect(bLmUf.medianCycles).toBeLessThan(bBaseUf.medianCycles)

      console.log(
        `[stage2] uf_find(chain=25): assoc-list=${Math.round(bBaseUf.medianCycles)}cyc -> ` +
          `linmem O(1)=${Math.round(bLmUf.medianCycles)}cyc (${(bBaseUf.medianCycles / bLmUf.medianCycles).toFixed(2)}x speedup)`,
      )
    } finally {
      ws.dispose()
    }
  }, 120_000)
})
