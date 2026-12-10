// End-to-End Verification Suite for Disp's Full Native x86-64 Self-Improvement Pipeline:
//   1. 100% pure-Disp compilation (`frontend.disp` -> `core_extract.disp` -> `fo_x86.disp`, ZERO `auto-compile.ts`)
//      + CompCert-style O(|AST|) zero-trust structural certification (`verifyX86StructuralDisp`)
//      + automatic `strictKernel: true` installation & execution of certified `@x86` views
//   2. Big-graph self-improvement tournament (`selfImproveX86Target`: `fw_propose_fo_candidates` × `x86_opt_pseudo`
//      + real silicon `x86BenchTreeCycles` + Red/Blue team + 2-hop `spotwiseApply`)
//      + Stage-1 -> Stage-2 self-optimization fixpoint of `x86_emit_fo_mod_opt` on itself
//   3. Standalone zero-libc Linux ELF64 binary with packed-word DAG `.rodata` + full `lib/io.disp`
//      syscall runtime + in-binary `IO.bench_x86` RWX+RDTSCP self-benchmarking + `IO.chmod_exec` child binary
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { chmodSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { spawnSync } from "node:child_process"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import {
  decodeNat,
  decodeStr,
  encodeNat,
  encodeStr,
  loadNativeFrontend,
} from "../src/frontend/native_driver.js"
import {
  auditGraph,
  createX86NativeRunner,
  GraphStore,
  HostRegistry,
  seedRepoGraph,
  spotwiseApply,
  type TrustPolicy,
} from "../src/graph/index.js"
import { RefinementStore } from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import {
  compileDispFileNativeX86,
  createX86Compiler,
  encodeX86ViewCode,
  loadX86CertHarness,
  selfImproveX86Target,
  verifyX86StructuralDisp,
  type X86NativeCompiler,
} from "../src/x86/backend.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

describe.skipIf(!wasmEvalAvailable())("Native x86-64 self-improvement pipeline (Items 1-4)", () => {
  let compiler: X86NativeCompiler
  let x86Ok = false

  beforeAll(() => {
    const probe = wasmEvalBackend.createSession()
    try {
      x86Ok = probe.x86Supported?.() ?? false
    } finally {
      probe.dispose()
    }
    if (x86Ok) {
      compiler = createX86Compiler({ bootstrap: true })
    }
  }, 120_000)

  afterAll(() => {
    compiler?.dispose()
  })

  it("1. pure-Disp native x86-64 compile + zero-trust structural certification + strictKernel auto-install", () => {
    if (!x86Ok) return
    const storeDir = mkdtempSync("/tmp/disp-x86-si-cert-")
    const ws = wasmEvalBackend.createSession()
    try {
      const store = new RefinementStore(storeDir)
      const fe = loadNativeFrontend(ws as unknown as Session<Tree>, { accelerateWasm: false, accelerateX86: false })
      const harness = loadX86CertHarness(ws, ROOT)

      const t0 = performance.now()
      const natRes = compileDispFileNativeX86(ws, join(ROOT, "lib/nat.disp"), ["Nat.mul"], {
        store,
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        certify: true,
      })
      const utilRes = compileDispFileNativeX86(ws, join(ROOT, "lib/raw_util.disp"), ["raw_rev", "raw_nat_to_str"], {
        store,
        compiler,
        frontend: fe,
        certHarness: harness,
        raw: true,
        optimize: true,
        certify: true,
      })
      const totalMs = performance.now() - t0

      expect(natRes.skipped).toEqual([])
      expect(utilRes.skipped).toEqual([])
      const all = [...natRes.compiled, ...utilRes.compiled]
      expect(all.map(c => c.name)).toEqual(["Nat.mul", "raw_rev", "raw_nat_to_str"])

      for (const def of all) {
        expect(def.certResult?.ok).toBe(true)
        expect(def.certResult?.stage).toBe("ok")
        expect(def.certKind).toBe("kernel-certified")
        expect(def.certResult?.certName).toBe("lib/x86/proofs.disp:x86_structural_opt_v1")
        expect(def.storedView?.proof.kind).toBe("kernel-certified")
      }

      // Negative tamper checks: zero-trust certifier MUST reject forged machine code or mismatched entry handle
      const revDef = utilRes.compiled.find(c => c.name === "raw_rev")!
      const badBytes = new Uint8Array(revDef.bytes)
      badBytes[badBytes.length - 1] ^= 0xff
      const tamperBytes = verifyX86StructuralDisp(ws, harness, compiler, {
        entryHandle: revDef.handle,
        rawFoModH: revDef.rawFoModH,
        optFoModH: revDef.optFoModH,
        provenanceH: revDef.provenanceH,
        bytes: badBytes,
        tconsts: revDef.tconsts,
        optimized: true,
      })
      expect(tamperBytes.ok).toBe(false)
      expect(tamperBytes.stage).toBe("x86-emit-mismatch")

      const tamperEntry = verifyX86StructuralDisp(ws, harness, compiler, {
        entryHandle: ws.leaf(),
        rawFoModH: revDef.rawFoModH,
        optFoModH: revDef.optFoModH,
        provenanceH: revDef.provenanceH,
        bytes: revDef.bytes,
        tconsts: revDef.tconsts,
        optimized: true,
      })
      expect(tamperEntry.ok).toBe(false)
      expect(tamperEntry.stage).toBe("cir-core-to-tree-mismatch")

      // Reload into a fresh `strictKernel: true` session: certified views install automatically with ZERO bypass
      const sReload = wasmEvalBackend.createSession({ strictKernel: true })
      try {
        const installer = createOptInstaller(sReload as unknown as Session<Tree>, {
          objective: "x86-cycles",
          target: "x86-64",
          storeDir,
        })
        expect(installer).not.toBeNull()
        const decls = parseProgram(
          [
            `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
            `open use raw "${join(ROOT, "lib/nat.disp")}"`,
            `open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
            `ans_mul := Nat.mul(6, 7)`,
            `ans_rev := raw_rev("disp")`,
            `ans_str := raw_nat_to_str(2026)`,
          ].join("\n") + "\n",
          join(ROOT, "test", "_x86_si_strict_reload.disp"),
          { session: sReload as unknown as Session<Tree>, onItem: installer!.onParseItem },
        )
        expect(installer!.installed.some(x => x.startsWith("Nat.mul(") && x.endsWith("@x86)"))).toBe(true)
        expect(installer!.installed.some(x => x.startsWith("raw_rev(") && x.endsWith("@x86)"))).toBe(true)
        expect(installer!.installed.some(x => x.startsWith("raw_nat_to_str(") && x.endsWith("@x86)"))).toBe(true)

        const byName = new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
        expect(decodeNat(sReload as unknown as Session<Tree>, byName.get("ans_mul")!)).toBe(42)
        expect(decodeStr(sReload as unknown as Session<Tree>, byName.get("ans_rev")!)).toBe("psid")
        expect(decodeStr(sReload as unknown as Session<Tree>, byName.get("ans_str")!)).toBe("2026")
      } finally {
        sReload.dispose()
      }

      console.log(
        `[x86-si] Test 1 pure-Disp compile+certify (3 defs) in ${totalMs.toFixed(0)}ms: `
        + all.map(c => `${c.name}=${c.bytes.length}B(cert=${c.certResult!.ms.toFixed(0)}ms)`).join(", "),
      )
    } finally {
      ws.dispose()
      rmSync(storeDir, { recursive: true, force: true })
    }
  }, 120_000)

  it("2. big-graph self-improvement tournament (FO tactics × x86_opt_pseudo × silicon cycles) + Stage-1->Stage-2 self-opt fixpoint", () => {
    if (!x86Ok) return
    const graphDir = mkdtempSync("/tmp/disp-x86-si-graph-")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const store = new GraphStore(graphDir)
      const seeded = seedRepoGraph(store)
      const registry = new HostRegistry()
        .bind(seeded.machines.extX86Native.id, createX86NativeRunner(ws))

      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: false })
      const harness = loadX86CertHarness(ws, ROOT)

      // Deliberately buggy tree-ABI function: `mov rax, 1; ret` (always returns Leaf regardless of input)
      const buggyTreeBytes = new Uint8Array([0xb8, 0x01, 0x00, 0x00, 0x00, 0xc3])
      const buggyCode = encodeX86ViewCode(ws, buggyTreeBytes, [], { kind: "x86-64-tree", tactic: "buggy-leaf" })

      const revInputs = ["", "a", "disp", "self-improve"].map(str => [encodeStr(s, str) as unknown as number])
      const revReport = selfImproveX86Target({
        store,
        registry,
        seeded,
        session: ws,
        filePath: join(ROOT, "lib/raw_util.disp"),
        fnName: "raw_rev",
        testTuples: revInputs,
        compiler,
        frontend: fe,
        certHarness: harness,
        extraBuggyCandidate: { label: "buggy-leaf", code: buggyCode, certName: "bogus" },
      })

      expect(revReport.graphReport.refutedEdges).toHaveLength(1)
      expect(revReport.graphReport.survivingEdges.length).toBeGreaterThanOrEqual(2)
      expect(revReport.graphReport.certifiedEdges.length).toBeGreaterThanOrEqual(2)
      expect(revReport.bestLabel).not.toBeNull()
      expect(revReport.bestCycles).not.toBeNull()
      expect(revReport.bestCycles!).toBeGreaterThan(0)

      const rawRevCand = revReport.candidates.find(c => c.label === "base+x86_raw")!
      const optRevCand = revReport.candidates.find(c => c.label === "base+x86_opt")!
      expect(rawRevCand).toBeDefined()
      expect(optRevCand).toBeDefined()
      expect(rawRevCand.certified).toBe(true)
      expect(optRevCand.certified).toBe(true)
      expect(optRevCand.bytes).toBeLessThan(rawRevCand.bytes)
      for (const c of revReport.candidates) {
        expect(c.x86Cycles).toBeGreaterThan(0)
        expect(c.bytes).toBeGreaterThan(0)
      }

      // Also run tournament on 2-arg `Nat.mul`
      const mulInputs: number[][] = [
        [0, 5],
        [1, 9],
        [4, 7],
        [6, 8],
      ].map(([a, b]) => [encodeNat(s, a!) as unknown as number, encodeNat(s, b!) as unknown as number])
      const mulReport = selfImproveX86Target({
        store,
        registry,
        seeded,
        session: ws,
        filePath: join(ROOT, "lib/nat.disp"),
        fnName: "Nat.mul",
        testTuples: mulInputs,
        compiler,
        frontend: fe,
        certHarness: harness,
      })
      expect(mulReport.graphReport.refutedEdges).toHaveLength(0)
      expect(mulReport.graphReport.certifiedEdges.length).toBeGreaterThanOrEqual(2)
      const rawMulCand = mulReport.candidates.find(c => c.label === "base+x86_raw")!
      const optMulCand = mulReport.candidates.find(c => c.label === "base+x86_opt")!
      expect(optMulCand.bytes).toBeLessThan(rawMulCand.bytes)
      expect(auditGraph(store).acyclic).toBe(true)

      // 2-hop `spotwiseApply` dispatches winning certified x86-64 tree view on real silicon
      const policy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([seeded.machines.extX86Native.id, seeded.machines.dispX86Exec.id]),
        objective: "x86-cycles",
      }
      const fastRev = spotwiseApply(store, registry, policy, s, revReport.specHandle as unknown as Tree, [
        encodeStr(s, "self-improve"),
      ])
      expect(fastRev.usedFastPath).toBe(true)
      expect(fastRev.runnerKey).toBe("x86-native")
      expect(decodeStr(s, fastRev.value)).toBe("evorpmi-fles")

      const fastMul = spotwiseApply(store, registry, policy, s, mulReport.specHandle as unknown as Tree, [
        encodeNat(s, 7),
        encodeNat(s, 9),
      ])
      expect(fastMul.usedFastPath).toBe(true)
      expect(fastMul.runnerKey).toBe("x86-native")
      expect(decodeNat(s, fastMul.value)).toBe(63)

      // Stage-1 -> Stage-2 -> Stage-3 self-optimization fixpoint of `x86_emit_fo_mod_opt` on itself!
      expect(compiler.selfOptReport).toBeDefined()
      const selfOpt = compiler.selfOptReport!
      expect(selfOpt.stage2Bytes).toBeLessThan(selfOpt.rawBytes)
      expect(selfOpt.stage3Bytes).toBe(selfOpt.stage2Bytes)
      expect(selfOpt.fixpoint).toBe(true)

      console.log(
        `[x86-si] Test 2 tournament: raw_rev ${rawRevCand.bytes}B->${optRevCand.bytes}B `
        + `(best=${revReport.bestLabel} ${revReport.bestCycles}cyc), `
        + `Nat.mul ${rawMulCand.bytes}B->${optMulCand.bytes}B (best=${mulReport.bestLabel} ${mulReport.bestCycles}cyc), `
        + `self-opt x86_emit_fo_mod_opt ${selfOpt.rawBytes}B->${selfOpt.stage2Bytes}B (Stage-2===Stage-3 fixpoint)`,
      )
    } finally {
      ws.dispose()
      rmSync(graphDir, { recursive: true, force: true })
    }
  }, 180_000)

  it("3. standalone zero-libc Linux ELF64 binary: packed-DAG + lib/io.disp + in-binary IO.bench_x86 + child ELF64", () => {
    if (!x86Ok || process.platform !== "linux" || process.arch !== "x64") return
    const tmpDir = mkdtempSync("/tmp/disp-x86-si-elf-")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      // Load `lib/x86/elf64.disp` helpers into `ws`
      const elfDecls = parseProgram(
        [
          `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `open use raw "${join(ROOT, "lib/x86/elf64.disp")}"`,
          `_pack_dag := elf64_pack_trees_dag`,
          `_emit_word_elf := x86_emit_elf64`,
          `_emit_io := x86_emit_elf64_io`,
        ].join("\n") + "\n",
        join(tmpDir, "_elf_helpers.disp"),
        { session: s },
      ) as unknown as Array<{ kind: string; name: string; tree: number }>
      const elfBy = new Map(elfDecls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
      const packDagFn = elfBy.get("_pack_dag")!
      const emitWordElfFn = elfBy.get("_emit_word_elf")!
      const emitIoFn = elfBy.get("_emit_io")!

      // A. Verify `elf64_pack_trees_dag` deduplicates a 20-level diamond (2,097,151 tree nodes) into 21 DAG words!
      let diamond = ws.leaf()
      for (let i = 0; i < 20; i++) diamond = ws.fork(diamond, diamond)
      const listOfOne = ws.fork(diamond, ws.leaf())
      const packedPair = ws.classify!(ws.apply(packDagFn, listOfOne))
      expect(packedPair.tag).toBe("fork")
      if (packedPair.tag !== "fork") throw new Error("elf64_pack_trees_dag did not return pair")
      let wordCount = 0
      let cur = packedPair.left
      while (ws.classify!(cur).tag === "fork") {
        wordCount++
        cur = (ws.classify!(cur) as { tag: "fork"; right: number }).right
      }
      expect(wordCount).toBe(20) // 20 distinct fork levels (Leaf=id 1 is pre-populated in arena[1])

      // Helper to encode a JS byte array or handle list into Disp lists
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

      // B. Build a 155-byte child standalone ELF64 binary (`mov eax, 42; ret` -> exit 42) via `x86_emit_elf64`
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: false })
      const childElfTree = ws.apply(emitWordElfFn, encodeBytes(new Uint8Array([0xb8, 42, 0, 0, 0, 0xc3])))

      // C. Write a pure-Disp `lib/io.disp` program exercising args, platform, exists, read_file, write_file,
      //    IO.bench_x86 (on real silicon via RWX mmap + lfence;rdtscp), chmod_exec, monotonic_ns, rdtsc, print, eprint, exit
      const progPath = join(tmpDir, "self_bench_io.disp")
      const progSrc = [
        `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/list.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/io.disp")}"`,
        ``,
        `// x86-64 word function: lea rax, [rdi + rsi]; ret (0x48 0x8d 0x04 0x37 0xc3)`,
        `raw let ADD_WORD_X86 := [72, 141, 4, 55, 195]`,
        `raw let cat := {a, b} => raw_append(a, b)`,
        ``,
        `raw let on_args := {child_elf, argv} => {`,
        `	let in_path := argv.head`,
        `	let out_path := argv.tail.head`,
        `	let child_path := argv.tail.tail.head`,
        `	IO.bind(IO.platform, {plat} => {`,
        `		IO.bind(IO.exists(in_path), {ex} => {`,
        `			IO.bind(IO.read_file(in_path), {rf} => {`,
        `				let rev_txt := if (rf.fst == "Ok") { raw_rev(rf.snd) } else { "READ_ERR" }`,
        `				IO.bind(IO.write_file(out_path, rev_txt), {wf1} => {`,
        `					IO.bind(IO.bench_x86(ADD_WORD_X86, [U64.of_nat(19), U64.of_nat(23)]), {br} => {`,
        `						let b_ok := br.fst == "Ok"`,
        `						let b_res := if (b_ok) { U64.to_nat(br.snd.fst) } else { 0 }`,
        `						let b_cyc_pos := if (b_ok) { U64.lt_u(U64.zero, br.snd.snd) } else { false }`,
        `						IO.bind(IO.write_file(child_path, child_elf), {wf2} => {`,
        `							IO.bind(IO.chmod_exec(child_path), {ch} => {`,
        `								IO.bind(IO.monotonic_ns, {mono} => {`,
        `									IO.bind(IO.rdtsc, {tsc} => {`,
        `										let s1 := cat("plat=", cat(plat, cat("\\nexists=", if (ex) { "1" } else { "0" })))`,
        `										let s2 := cat("\\nwf1=", cat(wf1.fst, cat("\\nbench_res=", raw_nat_to_str(b_res))))`,
        `										let s3 := cat("\\nbench_cyc_pos=", cat(if (b_cyc_pos) { "1" } else { "0" }, cat("\\nwf2=", wf2.fst)))`,
        `										let s4 := cat("\\nchmod=", cat(ch.fst, cat("\\nmono=", cat(mono, cat("\\ntsc=", tsc)))))`,
        `										IO.bind(IO.print(cat(s1, cat(s2, cat(s3, s4)))), {_0} => {`,
        `											IO.bind(IO.eprint("self-bench-stderr"), {_1} => IO.exit(0))`,
        `										})`,
        `									})`,
        `								})`,
        `							})`,
        `						})`,
        `					})`,
        `				})`,
        `			})`,
        `		})`,
        `	})`,
        `}`,
        ``,
        `raw elf_self_bench_main := {child_elf} =>`,
        `	pair("Op", pair(pair("Env", "args"), pair(pair(t, t), on_args(child_elf))))`,
      ].join("\n") + "\n"
      writeFileSync(progPath, progSrc, "utf8")

      const ioBuilt = compileDispFileNativeX86(ws, progPath, ["elf_self_bench_main"], {
        compiler,
        frontend: fe,
        raw: true,
        optimize: true,
      })
      expect(ioBuilt.skipped).toEqual([])
      const mainDef = ioBuilt.compiled[0]!

      let parentElfTree = ws.apply(emitIoFn, encodeBytes(mainDef.bytes))
      parentElfTree = ws.apply(parentElfTree, encodeList(mainDef.tconsts))
      parentElfTree = ws.apply(parentElfTree, encodeList([childElfTree]))
      const parentElfBytes = ws.x86DecodeDispBytes!(parentElfTree)
      expect(parentElfBytes[0]).toBe(0x7f)
      expect(parentElfBytes[1]).toBe(0x45) // 'E'
      expect(parentElfBytes[2]).toBe(0x4c) // 'L'
      expect(parentElfBytes[3]).toBe(0x46) // 'F'

      const parentBinPath = join(tmpDir, "self_bench_io")
      const inPath = join(tmpDir, "input.txt")
      const outPath = join(tmpDir, "output.txt")
      const childBinPath = join(tmpDir, "child_mul42")
      writeFileSync(inPath, "hello zero-libc disp!", "utf8")
      writeFileSync(parentBinPath, parentElfBytes)
      chmodSync(parentBinPath, 0o755)

      // Execute standalone zero-libc Linux ELF64 binary directly!
      const runParent = spawnSync(parentBinPath, [inPath, outPath, childBinPath], {
        encoding: "utf8",
        timeout: 15_000,
      })
      expect(runParent.error).toBeUndefined()
      expect(runParent.status).toBe(0)
      expect(runParent.stderr.trim()).toBe("self-bench-stderr")

      const lines = new Map(
        runParent.stdout.trim().split("\n").map(line => {
          const i = line.indexOf("=")
          return [line.slice(0, i), line.slice(i + 1)]
        }),
      )
      expect(lines.get("plat")).toBe("linux")
      expect(lines.get("exists")).toBe("1")
      expect(lines.get("wf1")).toBe("Ok")
      expect(lines.get("bench_res")).toBe("42")
      expect(lines.get("bench_cyc_pos")).toBe("1")
      expect(lines.get("wf2")).toBe("Ok")
      expect(lines.get("chmod")).toBe("Ok")
      expect(BigInt(lines.get("mono") ?? "0")).toBeGreaterThan(0n)
      expect(BigInt(lines.get("tsc") ?? "0")).toBeGreaterThan(0n)

      expect(readFileSync(outPath, "utf8")).toBe("!psid cbil-orez olleh")

      // Execute the child ELF64 binary that the standalone parent wrote & chmod'd itself!
      const runChild = spawnSync(childBinPath, [], { timeout: 10_000 })
      expect(runChild.error).toBeUndefined()
      expect(runChild.status).toBe(42)

      console.log(
        `[x86-si] Test 3 standalone zero-libc ELF64 IO+bench_x86: parent=${parentElfBytes.length}B, `
        + `bench_res=42, tsc=${lines.get("tsc")}, child_mul42 exit=${runChild.status}`,
      )
    } finally {
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 120_000)
})
