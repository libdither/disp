// Wave 2 Native x86-64 Flywheel Verification Suite:
//   1. Kernel-checked `Equiv` + `Transport.coe` + guarded `Nat <-> U64` word-ABI repr-changing promotion:
//      - `Nat.mul`: unary tree-ABI vs `Equiv(Nat, BinNat)` (`view_mul_binnat`) vs `x86-64-word` (`lower.disp`).
//      - Quadratic `rev_spec_nat` vs linear difference-list and generated accumulator implementations.
//   2. Calibrated OOO `lib/x86/sim.disp` scoring & pre-filtering + Pass A–D `x86_opt_pseudo` gains
//      + disk-cached `@x86` tool views (`loadX86CertHarness` & `loadX86Elf64Emitter`).
//   3. Standalone zero-libc Linux ELF64 flywheel binary racing two compiled tree-ABI x86-64 candidates
//      on real silicon via `IO.bench_x86_tree`, selecting the faster winner, and writing+chmodding+running
//      the winning standalone ELF64 executable.
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { spawnSync } from "node:child_process"
import { tmpdir } from "node:os"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { encodeNat, encodeStr, loadNativeFrontend } from "../src/frontend/native_driver.js"
import { GraphStore, HostRegistry, seedRepoGraph } from "../src/graph/index.js"
import {
  compileDispFileNativeX86,
  createX86Compiler,
  loadX86CertHarness,
  loadX86Elf64Emitter,
  selfImproveX86Target,
  type X86NativeCompiler,
} from "../src/x86/backend.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const hasX86 = wasmEvalAvailable() && process.platform === "linux" && process.arch === "x64"

describe.skipIf(!hasX86)("Wave 2: Equiv/Transport/U64 flywheel, OOO sim pre-filtering, and standalone ELF64 tournament", () => {
  let compiler: X86NativeCompiler

  beforeAll(() => {
    compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
  }, 120_000)

  afterAll(() => {
    compiler?.dispose()
  })

  it("1. Equiv + Transport.coe + guarded U64 word-ABI representation promotion wins big on real silicon", () => {
    const graphDir = mkdtempSync(join(tmpdir(), "disp-w2-equiv-"))
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      const store = new GraphStore(graphDir)
      const registry = new HostRegistry()
      const seeded = seedRepoGraph(store, ROOT)
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)

      const nat = (n: number) => encodeNat(s, n) as unknown as number
      const natList = (xs: number[]): number => {
        let acc = ws.leaf()
        for (let i = xs.length - 1; i >= 0; i--) acc = ws.fork(nat(xs[i]!), acc)
        return acc
      }

      // 1a. `Nat.mul`: unary tree-ABI vs kernel-certified `Equiv(Nat, BinNat)` vs guarded `Nat <-> U64` word-ABI
      const mulReport = selfImproveX86Target({
        store,
        registry,
        seeded,
        session: ws,
        filePath: join(ROOT, "lib/nat.disp"),
        fnName: "Nat.mul",
        testTuples: [
          [nat(0), nat(7)],
          [nat(3), nat(5)],
          [nat(12), nat(13)],
        ],
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        certify: true,
        tryWordU64: true,
        extraReprViews: [
          {
            label: "binnat-mul+x86_opt",
            viewFilePath: join(ROOT, "lib/search/repr_binnat.disp"),
            implFnName: "mul_binnat_fast",
            equivExportName: "bin_equiv",
            raw: false,
            codec: {
              fromType: "Nat",
              toType: "BinNat",
              equivName: "lib/search/repr_binnat.disp:bin_equiv",
            },
            certName: "lib/search/repr_binnat.disp:view_mul_binnat",
          },
        ],
      })

      const unaryOpt = mulReport.candidates.find(c => c.label === "base+x86_opt")!
      const binnatCand = mulReport.candidates.find(c => c.label === "binnat-mul+x86_opt")!
      const wordCand = mulReport.candidates.find(c => c.label === "u64-word+x86_opt")!

      expect(unaryOpt).toBeDefined()
      expect(binnatCand).toBeDefined()
      expect(wordCand).toBeDefined()

      expect(binnatCand.certified).toBe(true)
      expect(binnatCand.equivName).toBe("lib/search/repr_binnat.disp:bin_equiv")
      expect(binnatCand.x86Cycles).toBeGreaterThan(0)

      expect(wordCand.kind).toBe("x86-64-word")
      expect(wordCand.certified).toBe(true)
      expect(wordCand.equivName).toBe("U64.guarded_nat_codec")
      expect(wordCand.bytes).toBeLessThan(64)
      expect(wordCand.x86Cycles!).toBeGreaterThan(0)
      expect(unaryOpt.x86Cycles!).toBeGreaterThan(0)
      expect(wordCand.x86Cycles!).toBeLessThan(unaryOpt.x86Cycles! / 5)
      expect(mulReport.bestLabel).toBe("u64-word+x86_opt")

      // 1b. Both linear rewrites must beat the quadratic baseline.
      const seq24 = Array.from({ length: 24 }, (_, i) => i + 1)
      const revReport = selfImproveX86Target({
        store,
        registry,
        seeded,
        session: ws,
        filePath: join(ROOT, "lib/search/repr_difflist.disp"),
        fnName: "rev_spec_nat",
        testTuples: [
          [natList([])],
          [natList([1, 2, 3])],
          [natList(seq24)],
        ],
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: false,
        certify: true,
        extraReprViews: [
          {
            label: "difflist-rev+x86_opt",
            viewFilePath: join(ROOT, "lib/search/repr_difflist.disp"),
            implFnName: "rev_difflist",
            equivExportName: "snoc_equiv",
            raw: false,
            codec: {
              fromType: "List(Nat)",
              toType: "DiffList(Nat)",
              equivName: "lib/search/repr_difflist.disp:view_rev_difflist",
              fused: true,
            },
            certName: "lib/search/repr_difflist.disp:view_rev_difflist",
          },
        ],
      })

      const revQuad = revReport.candidates.find(c => c.label === "base+x86_opt")!
      const revDiff = revReport.candidates.find(c => c.label === "difflist-rev+x86_opt")!
      const revAcc = revReport.candidates.find(c => c.label === "accumulate-reverse+x86_opt")!
      expect(revQuad).toBeDefined()
      expect(revDiff).toBeDefined()
      expect(revAcc).toBeDefined()
      expect(revQuad.certified).toBe(true)
      expect(revDiff.certified).toBe(true)
      expect(revAcc.certified).toBe(true)
      expect(revDiff.equivName).toBe("lib/search/repr_difflist.disp:view_rev_difflist")
      expect(revAcc.x86Cycles!).toBeLessThan(revQuad.x86Cycles!)

      // The difference list must still beat the original compiler passes, even if a new algorithm wins.
      const passes = ["base", "opt", "inline+opt", "egraph+opt"]
      const ranked = revReport.candidates.filter(c => c.certified)
      for (const c of ranked) {
        expect(c.x86Cycles, c.label).toBeGreaterThan(0)
        if (passes.some(pass => c.label.startsWith(`${pass}+x86_`))) {
          expect(revDiff.x86Cycles!, c.label).toBeLessThan(c.x86Cycles!)
        }
      }
      ranked.sort((a, b) => a.x86Cycles! - b.x86Cycles!)
      expect(revReport.bestLabel).toBe(ranked[0]!.label)
      expect(revReport.bestCycles).toBe(ranked[0]!.x86Cycles)

      console.log(
        `[x86-w2] Test 1 repr promotion: Nat.mul(12,13) unary=${unaryOpt.x86Cycles}cyc (${unaryOpt.bytes}B) `
        + `| BinNat=${binnatCand.x86Cycles}cyc (${binnatCand.bytes}B) `
        + `| U64-word=${wordCand.x86Cycles}cyc (${wordCand.bytes}B, ${(unaryOpt.x86Cycles! / wordCand.x86Cycles!).toFixed(1)}x); `
        + `rev(24) baseline=${revQuad.x86Cycles}cyc, DiffList=${revDiff.x86Cycles}cyc, `
        + `accumulator=${revAcc.x86Cycles}cyc, winner=${revReport.bestLabel}`,
      )
    } finally {
      ws.dispose()
      rmSync(graphDir, { recursive: true, force: true })
    }
  }, 180_000)

  it("2. calibrated OOO sim pre-filtering, Pass A-D x86_opt_pseudo gains, and cached @x86 tools/ELF64 emitter", () => {
    const graphDir = mkdtempSync("/tmp/disp-w2-sim-")
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      const store = new GraphStore(graphDir)
      const registry = new HostRegistry()
      const seeded = seedRepoGraph(store, ROOT)
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      const elfEmitter = loadX86Elf64Emitter(ws, ROOT)

      expect(harness.acceleratedTools.length).toBeGreaterThanOrEqual(3)
      expect(elfEmitter.accelerated.length).toBeGreaterThanOrEqual(4)

      const revReport = selfImproveX86Target({
        store,
        registry,
        seeded,
        session: ws,
        filePath: join(ROOT, "lib/raw_util.disp"),
        fnName: "raw_rev",
        testTuples: [
          [encodeStr(s, "") as unknown as number],
          [encodeStr(s, "disp-wave2-ooo-sim") as unknown as number],
        ],
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        certify: true,
        simulateOoo: true,
        simPreFilterTopK: 2,
      })

      const rawCand = revReport.candidates.find(c => c.label === "base+x86_raw")!
      const optCand = revReport.candidates.find(c => c.label === "base+x86_opt")!
      expect(rawCand).toBeDefined()
      expect(optCand).toBeDefined()
      expect(optCand.certified).toBe(true)
      // Pass A-D drops `raw_rev` from 746B -> <=680B (659B)
      expect(optCand.bytes).toBeLessThan(rawCand.bytes)
      expect(optCand.bytes).toBeLessThan(690)
      expect(rawCand.x86SimCycles!).toBeGreaterThan(0)
      expect(optCand.x86SimCycles!).toBeGreaterThan(0)
      expect(optCand.x86SimCycles!).toBeLessThanOrEqual(rawCand.x86SimCycles!)

      console.log(
        `[x86-w2] Test 2 OOO sim + Pass A-D: raw_rev ${rawCand.bytes}B (sim=${rawCand.x86SimCycles}cyc) `
        + `-> ${optCand.bytes}B (sim=${optCand.x86SimCycles}cyc, real=${optCand.x86Cycles}cyc), `
        + `tools=[${harness.acceleratedTools.join(", ")}], elf64=[${elfEmitter.accelerated.join(", ")}]`,
      )
    } finally {
      ws.dispose()
      rmSync(graphDir, { recursive: true, force: true })
    }
  }, 180_000)

  it("3. standalone zero-libc Linux ELF64 flywheel races O(n^2) vs O(n) via IO.bench_x86_tree and emits winning ELF64", () => {
    const dir = mkdtempSync("/tmp/disp-w2-elf-fw-")
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const elfEmitter = loadX86Elf64Emitter(ws, ROOT)
      const diffPath = join(ROOT, "lib/search/repr_difflist.disp")

      const built = compileDispFileNativeX86(ws, diffPath, ["rev_spec_nat", "rev_difflist"], {
        compiler,
        frontend: fe,
        raw: false,
        optimize: true,
        repoRoot: ROOT,
      })
      expect(built.skipped).toEqual([])
      const slowDef = built.compiled.find(c => c.name === "rev_spec_nat")!
      const fastDef = built.compiled.find(c => c.name === "rev_difflist")!

      const encodeBytes = (bytes: Uint8Array): number => {
        let acc = ws.leaf()
        for (let i = bytes.length - 1; i >= 0; i--) {
          acc = ws.fork(encodeNat(s, bytes[i]!) as unknown as number, acc)
        }
        return acc
      }
      const encodeList = (hs: readonly number[]): number => {
        let acc = ws.leaf()
        for (let i = hs.length - 1; i >= 0; i--) acc = ws.fork(hs[i]!, acc)
        return acc
      }

      const payloadStr = "abcdefghijklmnopqrstuvwx"
      const expectedRev = "xwvutsrqponmlkjihgfedcba"
      const payloadH = encodeStr(s, payloadStr) as unknown as number

      // Pre-build standalone zero-libc ELF64 child binaries for both candidates (`x86_emit_elf64_tree_str`)
      const buildChildElfBytes = (def: typeof slowDef): Uint8Array => {
        let h = ws.apply(elfEmitter.emitTreeStr, encodeBytes(def.bytes))
        h = ws.apply(h, encodeList(def.tconsts))
        h = ws.apply(h, encodeList([payloadH]))
        return ws.x86DecodeDispBytes!(h)
      }
      const slowChildPath = join(dir, "cand_slow.elf")
      const fastChildPath = join(dir, "cand_fast.elf")
      writeFileSync(slowChildPath, buildChildElfBytes(slowDef))
      writeFileSync(fastChildPath, buildChildElfBytes(fastDef))

      // Pure-Disp standalone flywheel binary: benchmarks both candidates on silicon via `IO.bench_x86_tree`,
      // picks the faster verified candidate, reads its standalone ELF64, writes it to `argv[2]`, and `chmod +x`s it!
      const fwSrcPath = join(dir, "flywheel_elf.disp")
      writeFileSync(
        fwSrcPath,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/list.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/io.disp")}"`,
          ``,
          `raw let cat := {a, b} => raw_append(a, b)`,
          `raw let run_fw := {c_slow, tc_slow, c_fast, tc_fast} =>`,
          `	IO.bind(IO.args, {argv} =>`,
          `	IO.bind(IO.bench_x86_tree(c_slow, tc_slow, ["${payloadStr}"]), {r_slow} =>`,
          `	IO.bind(IO.bench_x86_tree(c_fast, tc_fast, ["${payloadStr}"]), {r_fast} => {`,
          `		let slow_path := argv.head`,
          `		let fast_path := argv.tail.head`,
          `		let out_path := argv.tail.tail.head`,
          `		let slow_val := if (r_slow.fst == "Ok") { r_slow.snd.fst } else { "ERR" }`,
          `		let fast_val := if (r_fast.fst == "Ok") { r_fast.snd.fst } else { "ERR" }`,
          `		let fast_wins := if (r_slow.fst == "Ok" && r_fast.fst == "Ok") { U64.lt_u(r_fast.snd.snd, r_slow.snd.snd) } else { false }`,
          `		let win_name := if (fast_wins) { "difflist" } else { "quad" }`,
          `		let win_src := if (fast_wins) { fast_path } else { slow_path }`,
          `		IO.bind(IO.read_file(win_src), {rf} =>`,
          `		IO.bind(IO.write_file(out_path, if (rf.fst == "Ok") { rf.snd } else { "" }), {wf} =>`,
          `		IO.bind(IO.chmod_exec(out_path), {ch} => {`,
          `			let msg := cat("winner=", cat(win_name, cat(";slow=", cat(slow_val, cat(";fast=", cat(fast_val, cat(";wf=", cat(wf.fst, cat(";ch=", ch.fst)))))))))`,
          `			IO.bind(IO.print(msg), {_p} => IO.exit(0))`,
          `		})))`,
          `	})))`,
          `raw fw_main := run_fw`,
          ``,
        ].join("\n"),
        "utf8",
      )

      const fwDecls = parseProgram(readFileSync(fwSrcPath, "utf8"), fwSrcPath, { session: s, raw: true })
      const fwMain = fwDecls.find(d => d.kind === "Def" && d.name === "fw_main")
      if (!fwMain || fwMain.kind !== "Def") throw new Error("missing fw_main")

      let ioTree = fwMain.tree as unknown as number
      for (const a of [
        encodeBytes(slowDef.bytes),
        encodeList(slowDef.tconsts),
        encodeBytes(fastDef.bytes),
        encodeList(fastDef.tconsts),
      ]) {
        ioTree = ws.apply(ioTree, a)
      }

      const idEntry = new Uint8Array([0x48, 0x8b, 0x06, 0xc3])
      let fwElfTree = ws.apply(elfEmitter.emitIo, encodeBytes(idEntry))
      fwElfTree = ws.apply(fwElfTree, encodeList([]))
      fwElfTree = ws.apply(fwElfTree, encodeList([ioTree]))
      const fwElfBytes = ws.x86DecodeDispBytes!(fwElfTree)

      const fwBinPath = join(dir, "disp_flywheel_elf")
      const winnerBinPath = join(dir, "winner_elf")
      writeFileSync(fwBinPath, fwElfBytes)
      chmodSync(fwBinPath, 0o755)

      // Execute the standalone zero-libc flywheel binary on Linux silicon!
      const fwRun = spawnSync(fwBinPath, [slowChildPath, fastChildPath, winnerBinPath], { encoding: "utf8", timeout: 15_000 })
      expect(fwRun.error).toBeUndefined()
      expect(fwRun.status, fwRun.stderr).toBe(0)

      const kv = new Map<string, string>()
      for (const part of fwRun.stdout.trim().split(";")) {
        const eq = part.indexOf("=")
        if (eq > 0) kv.set(part.slice(0, eq), part.slice(eq + 1))
      }
      expect(kv.get("slow")).toBe(expectedRev)
      expect(kv.get("fast")).toBe(expectedRev)
      expect(kv.get("winner")).toBe("difflist")
      expect(existsSync(winnerBinPath)).toBe(true)

      // Execute the winning child ELF64 binary written & chmod'd by the standalone flywheel itself!
      const childRun = spawnSync(winnerBinPath, [], { encoding: "utf8", timeout: 10_000 })
      expect(childRun.error).toBeUndefined()
      expect(childRun.status, childRun.stderr).toBe(0)
      expect(childRun.stdout).toBe(expectedRev)

      console.log(
        `[x86-w2] Test 3 standalone zero-libc ELF64 flywheel=${fwElfBytes.length}B -> `
        + `winner=${kv.get("winner")}, emitted child ELF64=${readFileSync(winnerBinPath).length}B -> "${childRun.stdout}"`,
      )
    } finally {
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120_000)
})
