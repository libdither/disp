// End-to-End Integration Suite for Disp's Practical Native x86-64 Backend:
//   1. O(N) direct `x86_emit_fo_mod` compiler + Stage-1 bootstrap + bit-for-bit parity & speed
//   2. Persistent native x86-64 morphisms in Rust `Arena` (transparent dispatch, reflection,
//      partial application, trap fallback, `--strict-kernel` enforcement)
//   3. Full big-graph integration (`seedRepoGraph` -> `disp:X86.exec`/`ext:x86-native`,
//      `runX86CandidatesIntoGraph` Red/Blue flywheel with real hardware cycles,
//      2-hop `spotwiseApply` policy gating, `RefinementStore` reload + `createOptInstaller`)
//   4. Native Disp frontend (`lib/frontend/frontend.disp`) accelerated purely by x86-64 morphisms
//   5. Standalone zero-libc Linux ELF64 tree binaries (`x86_emit_elf64_tree_nat` / `_tree_str`)
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { chmodSync, mkdtempSync, rmSync, writeFileSync } from "node:fs"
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
  runNativeSource,
} from "../src/frontend/native_driver.js"
import {
  auditGraph,
  computeNodeId,
  createX86NativeRunner,
  decodeNatHandle,
  encodeNatHandle,
  GraphStore,
  HostRegistry,
  seedRepoGraph,
  spotwiseApply,
  type CodecNode,
  type TrustPolicy,
  type X86ViewCode,
} from "../src/graph/index.js"
import { RefinementStore } from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import {
  compileDispFileNativeX86,
  createX86Compiler,
  encodeX86ViewCode,
  type X86NativeCompiler,
} from "../src/x86/backend.js"
import { hydratePureWasmRuntime, pureCompileDispFiles } from "../evaluators/wasm-eval/flywheel/pure-wasm.js"
import { runX86CandidatesIntoGraph } from "../evaluators/wasm-eval/flywheel/graph-bridge.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

function encodeDispList(s: WasmEvalSession, items: readonly number[]): number {
  let acc = s.leaf()
  for (let i = items.length - 1; i >= 0; i--) acc = s.fork(items[i]!, acc)
  return acc
}

function encodeDispByteList(s: WasmEvalSession, bytes: Uint8Array): number {
  const leaf = s.leaf()
  const natCache = new Map<number, number>()
  const nat = (n: number): number => {
    const hit = natCache.get(n)
    if (hit !== undefined) return hit
    let cur = leaf
    for (let i = 0; i < n; i++) cur = s.fork(leaf, cur)
    natCache.set(n, cur)
    return cur
  }
  let acc = leaf
  for (let i = bytes.length - 1; i >= 0; i--) {
    acc = s.fork(nat(bytes[i]!), acc)
  }
  return acc
}

describe.skipIf(!wasmEvalAvailable())("x86-64 First-Class Backend Integration", () => {
  let compiler: X86NativeCompiler
  let x86Ok = false

  beforeAll(() => {
    const probe = wasmEvalBackend.createSession()
    x86Ok = Boolean(probe.x86Supported?.())
    probe.dispose()
    if (!x86Ok) return
    compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
  }, 120_000)

  afterAll(() => {
    compiler?.dispose()
  })

  it("1. O(N) x86_emit_fo_mod matches x86_compile_fo_mod + x86_emit bit-for-bit and compiles parse_disp_source cleanly", () => {
    if (!x86Ok) return
    expect(compiler.bootstrapped).toBe(true)
    expect(compiler.bootstrapMode).toBe("emit_fo_mod")
    expect(compiler.stage1Bytes?.length ?? 0).toBeGreaterThan(50_000)

    // Parity check on `raw_rev` (direct `x86_emit_fo_mod` === two-pass `x86_compile_fo_mod` + `x86_emit`)
    const s = wasmEvalBackend.createSession()
    try {
      const { compiled: revC } = pureCompileDispFiles(s, [join(ROOT, "lib/raw_util.disp")], {
        raw: true,
        filterNames: new Set(["raw_rev"]),
        x86Compiler: compiler,
        extractor: "x86",
      })
      const revDef = revC[0]!
      expect(revDef.extractorKind).toBe("x86-64")
      const direct = compiler.compileFoModHandle(s, revDef.optFoModH, { optimize: false })

      const items = parseProgram(
        `open use raw "${join(ROOT, "lib/x86/emit.disp")}"\nopen use raw "${join(ROOT, "lib/x86/fo_x86.disp")}"\n_comp := x86_compile_fo_mod\n_emit := x86_emit\n`,
        join(ROOT, "test", "_x86_int_parity.disp"),
        { session: s as unknown as Session<Tree> },
      ) as unknown as Array<{ kind: string; name: string; tree: number }>
      const compFn = items.find(i => i.kind === "Def" && i.name === "_comp")!.tree
      const emitFn = items.find(i => i.kind === "Def" && i.name === "_emit")!.tree
      const pair = s.classify!(s.apply(compFn, revDef.optFoModH))
      expect(pair.tag).toBe("fork")
      if (pair.tag !== "fork") return
      const refBytes = s.x86DecodeDispBytes!(s.apply(emitFn, pair.left))

      expect(Buffer.from(direct.bytes).equals(Buffer.from(refBytes))).toBe(true)
      expect(direct.bootstrapped).toBe(true)
      console.log(
        `[x86-int] bootstrap=${compiler.bootstrapMode} (${compiler.bootstrapMs.toFixed(0)}ms, `
        + `${compiler.stage1Bytes!.length}B), raw_rev=${direct.bytes.length}B in ${direct.compileMs.toFixed(1)}ms`,
      )
    } finally {
      s.dispose()
    }

    // Large real compiler workload: `parse_disp_source` (pure-Disp extracted -> ~498 KB machine code)
    const sParse = wasmEvalBackend.createSession()
    try {
      const { compiled: parseC } = pureCompileDispFiles(sParse, [join(ROOT, "lib/frontend/parse.disp")], {
        raw: true,
        filterNames: new Set(["parse_disp_source"]),
        x86Compiler: compiler,
        extractor: "x86",
      })
      const parseDef = parseC[0]!
      expect(parseDef.extractorKind).toBe("x86-64")
      const art = compiler.compileFoModHandle(sParse, parseDef.optFoModH, { optimize: false })
      expect(art.bytes.length).toBeGreaterThan(400_000)
      expect(art.compileMs).toBeLessThan(30_000)

      // Execute compiled `parse_disp_source` natively on x86-64 and compare against Disp reducer
      const srcStr = encodeStr(sParse as unknown as Session<Tree>, "a := 1\nb := a\n") as unknown as number
      const expected = sParse.apply(parseDef.handle, srcStr)
      const nativeRes = sParse.x86ExecTreeBytes!(art.bytes, art.tconsts, [srcStr])
      expect(nativeRes.status).toBe(0)
      expect(sParse.equal!(nativeRes.valueHandle, expected)).toBe(true)
      console.log(
        `[x86-int] parse_disp_source: ${parseDef.foModule.fns.length} fns -> `
        + `${art.bytes.length}B in ${art.compileMs.toFixed(0)}ms (native exec ${(nativeRes.execNs / 1e6).toFixed(2)}ms)`,
      )
    } finally {
      sParse.dispose()
    }
  }, 120_000)

  it("2. persistent native x86-64 morphisms: transparent dispatch, reflection, partial apply, trap fallback, strict-kernel", () => {
    if (!x86Ok) return
    const s = wasmEvalBackend.createSession()
    try {
      const fe2 = hydratePureWasmRuntime(s).frontend
      const natCompiled = compileDispFileNativeX86(s, join(ROOT, "lib/nat.disp"), ["Nat.add", "Nat.mul"], {
        compiler,
        frontend: fe2,
        raw: true,
        register: false,
      })
      const utilCompiled = compileDispFileNativeX86(s, join(ROOT, "lib/raw_util.disp"), ["raw_rev"], {
        compiler,
        frontend: fe2,
        raw: true,
        register: false,
      })
      const compiled = [...natCompiled.compiled, ...utilCompiled.compiled]
      const addDef = compiled.find(c => c.name === "Nat.add")!
      const mulDef = compiled.find(c => c.name === "Nat.mul")!
      const revDef = compiled.find(c => c.name === "raw_rev")!
      expect(addDef).toBeDefined()
      expect(mulDef).toBeDefined()
      expect(revDef).toBeDefined()

      // Snapshot combinator reflection shape BEFORE registration
      const addShapeBefore = s.classify!(addDef.handle).tag
      const addTernaryBefore = s.dumpTernary(addDef.handle)

      expect(s.registerX86Morphism!(addDef.handle, addDef.bytes, addDef.tconsts, addDef.arity, { isTree: true })).toBe(true)
      expect(s.registerX86Morphism!(mulDef.handle, mulDef.bytes, mulDef.tconsts, mulDef.arity, { isTree: true })).toBe(true)
      expect(s.registerX86Morphism!(revDef.handle, revDef.bytes, revDef.tconsts, revDef.arity, { isTree: true })).toBe(true)

      // Reflection is completely unaffected
      expect(s.classify!(addDef.handle).tag).toBe(addShapeBefore)
      expect(s.dumpTernary(addDef.handle)).toBe(addTernaryBefore)

      // Transparent native x86-64 dispatch + partial application
      const n19 = encodeNat(s as unknown as Session<Tree>, 19) as unknown as number
      const n23 = encodeNat(s as unknown as Session<Tree>, 23) as unknown as number
      const add19 = s.apply(addDef.handle, n19)
      const sum = s.apply(add19, n23)
      expect(decodeNat(s as unknown as Session<Tree>, sum as unknown as Tree)).toBe(42)

      const n6 = encodeNat(s as unknown as Session<Tree>, 6) as unknown as number
      const n7 = encodeNat(s as unknown as Session<Tree>, 7) as unknown as number
      const prod = s.apply(s.apply(mulDef.handle, n6), n7)
      expect(decodeNat(s as unknown as Session<Tree>, prod as unknown as Tree)).toBe(42)

      const revIn = encodeStr(s as unknown as Session<Tree>, "disp-x86") as unknown as number
      const revOut = s.apply(revDef.handle, revIn)
      expect(decodeStr(s as unknown as Session<Tree>, revOut as unknown as Tree)).toBe("68x-psid")

      // Trap fallback: register a 1-arg tree morphism that writes `status_out = 1` (`[rdi + 112] = 1; ret`)
      // mov qword ptr [rdi + 112], 1 (48 c7 47 70 01 00 00 00); xor eax, eax (31 c0); ret (c3)
      const trapBytes = new Uint8Array([0x48, 0xc7, 0x47, 0x70, 0x01, 0x00, 0x00, 0x00, 0x31, 0xc0, 0xc3])
      const sTrap = wasmEvalBackend.createSession()
      try {
        const { compiled: revC2 } = pureCompileDispFiles(sTrap, [join(ROOT, "lib/raw_util.disp")], {
          raw: true,
          filterNames: new Set(["raw_rev"]),
          x86Compiler: compiler,
          extractor: "x86",
        })
        const revH2 = revC2[0]!.handle
        expect(sTrap.registerX86Morphism!(revH2, trapBytes, [], 1, { isTree: true })).toBe(true)
        const inp = encodeStr(sTrap as unknown as Session<Tree>, "fallback") as unknown as number
        const out = sTrap.apply(revH2, inp)
        expect(decodeStr(sTrap as unknown as Session<Tree>, out as unknown as Tree)).toBe("kcabllaf")
      } finally {
        sTrap.dispose()
      }

      // Strict kernel gate refuses uncertified x86 morphisms and accepts kernel-certified ones
      const sStrict = wasmEvalBackend.createSession({ strictKernel: true })
      try {
        const { compiled: revC3 } = pureCompileDispFiles(sStrict, [join(ROOT, "lib/raw_util.disp")], {
          raw: true,
          filterNames: new Set(["raw_rev"]),
          x86Compiler: compiler,
          extractor: "x86",
        })
        const revH3 = revC3[0]!.handle
        const tconsts3 = revDef.viewCode.tconstsTernary?.map(t => sStrict.loadTernary(t)) ?? []
        expect(
          sStrict.registerX86Morphism!(revH3, revDef.bytes, tconsts3, 1, {
            isTree: true,
            certKind: "bounded-exhaustive",
          }),
        ).toBe(false)
        expect(
          sStrict.registerX86Morphism!(revH3, revDef.bytes, tconsts3, 1, {
            isTree: true,
            certKind: "kernel-certified",
          }),
        ).toBe(true)
        const out = sStrict.apply(revH3, encodeStr(sStrict as unknown as Session<Tree>, "strict") as unknown as number)
        expect(decodeStr(sStrict as unknown as Session<Tree>, out as unknown as Tree)).toBe("tcirts")
      } finally {
        sStrict.dispose()
      }
    } finally {
      s.dispose()
    }
  }, 60_000)

  it("3. big-graph integration: seedRepoGraph, runX86CandidatesIntoGraph, spotwiseApply 2-hop trust, and createOptInstaller", () => {
    if (!x86Ok) return
    const graphDir = mkdtempSync("/tmp/disp-x86-int-graph-")
    const storeDir = mkdtempSync("/tmp/disp-x86-int-store-")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const store = new GraphStore(graphDir)
      const seeded = seedRepoGraph(store)
      expect(seeded.machines.dispX86Exec.name).toBe("disp:X86.exec")
      expect(seeded.machines.extX86Native.name).toBe("ext:x86-native")
      expect(store.getName("machines/disp:X86.exec")).toBe(seeded.machines.dispX86Exec.id)
      expect(store.getName("machines/ext:x86-native")).toBe(seeded.machines.extX86Native.id)
      expect(auditGraph(store).acyclic).toBe(true)

      // Emit 3 word-domain x86-64 candidates via Disp's `emit.disp` & `opt.disp`:
      //   - buggy (a + b + 1) -> Red-team refutes
      //   - unopt (redundant Push/Pop) -> survives + Blue-team certified
      //   - opt (`x86_opt_peephole(unopt)`) -> survives + Blue-team certified + smaller bytes
      const src = `
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/nat.disp")}"
open use raw "${join(ROOT, "lib/x86/isa.disp")}"
open use raw "${join(ROOT, "lib/x86/emit.disp")}"
open use raw "${join(ROOT, "lib/x86/opt.disp")}"

spec_add := Nat.add
p_buggy := [XInstr.MovReg(Reg.RAX, Reg.RDI), XInstr.Add(Reg.RAX, Reg.RSI), XInstr.AddImm32(Reg.RAX, 1), XInstr.Ret]
p_unopt := [XInstr.MovReg(Reg.RAX, Reg.RDI), XInstr.Push(Reg.RAX), XInstr.Pop(Reg.RAX), XInstr.MovReg(Reg.R10, Reg.RSI), XInstr.Add(Reg.RAX, Reg.R10), XInstr.Ret]
p_opt := x86_opt_peephole(p_unopt)

b_buggy := x86_emit(p_buggy)
b_unopt := x86_emit(p_unopt)
b_opt := x86_emit(p_opt)
`
      const decls = parseProgram(src, join(ROOT, "test", "_x86_int_graph_cands.disp"), { session: s })
      const defs = new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]))
      const addHandle = defs.get("spec_add")!
      const buggyBytes = ws.x86DecodeDispBytes!(defs.get("b_buggy")!)
      const unoptBytes = ws.x86DecodeDispBytes!(defs.get("b_unopt")!)
      const optBytes = ws.x86DecodeDispBytes!(defs.get("b_opt")!)
      expect(optBytes.length).toBeLessThan(unoptBytes.length)

      const addNode = store.putTerm(s, addHandle as unknown as Tree, { label: "Nat.add" })
      const natU64Codec: CodecNode = store.putNode({
        kind: "codec",
        id: computeNodeId("codec", { fromType: "Nat", toType: "U64", equivName: "Nat_U64" }),
        fromType: "Nat",
        toType: "U64",
        equivName: "Nat_U64",
        guardedOverflow: true,
      })

      const mkWordCode = (bytes: Uint8Array, tactic: string): X86ViewCode =>
        encodeX86ViewCode(ws, bytes, [], { kind: "x86-64-word", tactic, cpuId: ws.x86CpuInfo?.()?.cpuId })

      const tuples: [Tree, Tree][] = [
        [encodeNatHandle(s, 0n)!, encodeNatHandle(s, 5n)!],
        [encodeNatHandle(s, 17n)!, encodeNatHandle(s, 25n)!],
        [encodeNatHandle(s, 40n)!, encodeNatHandle(s, 60n)!],
      ]

      const registry = new HostRegistry()
      const fwReport = runX86CandidatesIntoGraph(store, registry, ws, {
        specName: "Nat.add",
        specNodeId: addNode.id,
        specMachineId: seeded.machines.dispMachine.id,
        x86MachineId: seeded.machines.dispX86Exec.id,
        execMachineId: seeded.machines.extX86Native.id,
        metaCheckerId: seeded.checkers.H_FULL.id,
        arity: 2,
        testTuples: tuples,
        candidates: [
          { label: "buggy-off-by-1", code: mkWordCode(buggyBytes, "buggy"), codec: natU64Codec, certName: "bogus" },
          { label: "unopt-push-pop", code: mkWordCode(unoptBytes, "unopt"), codec: natU64Codec, certName: "lib/x86/proofs.disp:unopt_add" },
          { label: "peephole-opt", code: mkWordCode(optBytes, "x86_opt_peephole"), codec: natU64Codec, certName: "lib/x86/proofs.disp:cert_x86_opt_push_pop_cancel" },
        ],
      })

      expect(fwReport.refutedEdges).toHaveLength(1)
      expect(fwReport.survivingEdges).toHaveLength(2)
      expect(fwReport.certifiedEdges).toHaveLength(2)
      expect(fwReport.bestEdgeId).not.toBeNull()
      const bestEdge = store.getEdge(fwReport.bestEdgeId!)!
      expect(bestEdge.metrics?.x86Cycles).toBeGreaterThan(0)
      expect(bestEdge.metrics?.x86Bytes).toBeGreaterThan(0)
      expect(auditGraph(store).acyclic).toBe(true)

      // 2-hop `spotwiseApply`: `view @ disp:X86.exec —refines—> Nat.add` + `ext:x86-native —simulates—> disp:X86.exec`
      const spotRegistry = new HostRegistry()
        .bind(seeded.machines.extX86Native.id, createX86NativeRunner(ws))

      const allowX86Policy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([seeded.machines.extX86Native.id, seeded.machines.dispX86Exec.id]),
        objective: "x86-cycles",
      }
      const rFast = spotwiseApply(store, spotRegistry, allowX86Policy, s, addHandle as unknown as Tree, [
        encodeNatHandle(s, 17n)!,
        encodeNatHandle(s, 25n)!,
      ])
      expect(rFast.usedFastPath).toBe(true)
      expect(rFast.runnerKey).toBe("x86-native")
      expect(rFast.simulatesEdgeId).toBe(seeded.edges.x86SimEdge.id)
      expect(decodeNatHandle(s, rFast.value)).toBe(42n)

      // Removing `ext:x86-native` from policy immediately forces fallback to reference session!
      const noX86Policy: TrustPolicy = {
        allowedLogicalAnchors: new Set([seeded.checkers.lean4.id, seeded.checkers.rocq9.id]),
        allowedExecutionAnchors: new Set([seeded.machines.extRustEager.id]),
        objective: "x86-cycles",
      }
      const rFallback = spotwiseApply(store, spotRegistry, noX86Policy, s, addHandle as unknown as Tree, [
        encodeNatHandle(s, 17n)!,
        encodeNatHandle(s, 25n)!,
      ])
      expect(rFallback.usedFastPath).toBe(false)
      expect(rFallback.fellBack).toBe(true)
      expect(decodeNatHandle(s, rFallback.value)).toBe(42n)

      // Persist compiled x86-64 tree views to a fresh `RefinementStore` on disk and auto-install
      // into a brand-new `strictKernel: true` session via `createOptInstaller`!
      const refStore = new RefinementStore(storeDir)
      const sBuild = wasmEvalBackend.createSession()
      try {
        const feBuild = hydratePureWasmRuntime(sBuild).frontend
        const natBuilt = compileDispFileNativeX86(sBuild, join(ROOT, "lib/nat.disp"), ["Nat.mul"], {
          store: refStore,
          compiler,
          frontend: feBuild,
          raw: true,
          certify: true,
        })
        const utilBuilt = compileDispFileNativeX86(sBuild, join(ROOT, "lib/raw_util.disp"), ["raw_rev"], {
          store: refStore,
          compiler,
          frontend: feBuild,
          raw: true,
          certify: true,
        })
        const built = [...natBuilt.compiled, ...utilBuilt.compiled]
        expect(built.map(c => c.name).sort()).toEqual(["Nat.mul", "raw_rev"])
        expect(built.every(c => c.certKind === "kernel-certified")).toBe(true)
      } finally {
        sBuild.dispose()
      }

      const sReload = wasmEvalBackend.createSession({ strictKernel: true })
      try {
        const installer = createOptInstaller(sReload as unknown as Session<Tree>, {
          objective: "x86-cycles",
          target: "x86-64",
          storeDir,
        })
        expect(installer).not.toBeNull()
        const reloadDecls = parseProgram(
          [
            `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
            `open use raw "${join(ROOT, "lib/nat.disp")}"`,
            `open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
            `ans_mul := Nat.mul(6, 7)`,
            `ans_rev := raw_rev("hello")`,
          ].join("\n"),
          join(ROOT, "test", "_x86_int_reload.disp"),
          { session: sReload as unknown as Session<Tree>, onItem: installer!.onParseItem },
        )
        expect(installer!.installed.some(x => x.startsWith("Nat.mul(") && x.endsWith("@x86)"))).toBe(true)
        expect(installer!.installed.some(x => x.startsWith("raw_rev(") && x.endsWith("@x86)"))).toBe(true)
        const mulAns = reloadDecls.find(d => d.kind === "Def" && d.name === "ans_mul")!
        const revAns = reloadDecls.find(d => d.kind === "Def" && d.name === "ans_rev")!
        expect(mulAns.kind === "Def" && decodeNat(sReload as unknown as Session<Tree>, mulAns.tree)).toBe(42)
        expect(revAns.kind === "Def" && decodeStr(sReload as unknown as Session<Tree>, revAns.tree)).toBe("olleh")
      } finally {
        sReload.dispose()
      }
    } finally {
      ws.dispose()
      rmSync(graphDir, { recursive: true, force: true })
      rmSync(storeDir, { recursive: true, force: true })
    }
  }, 90_000) // Loads Fo cert harness for real verifyX86StructuralDisp certification

  it("4. native Disp frontend runs purely with x86-64 morphisms (accelerateX86: true, zero Cranelift)", () => {
    if (!x86Ok) return
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    try {
      const t0 = performance.now()
      const rt = loadNativeFrontend(s, { accelerateX86: true })
      const loadMs = performance.now() - t0
      expect(rt.accelerated.length).toBeGreaterThanOrEqual(4)
      expect(rt.accelerated.every(n => n.endsWith("@x86"))).toBe(true)

      const src = [
        `id := {x} => x`,
        `pair_id := {a, b} => t(id(a), id(b))`,
        `test id(t) = t`,
        `test pair_id(t, t(t)) = t(t, t(t))`,
      ].join("\n") + "\n"
      const t1 = performance.now()
      const res = runNativeSource(rt, src, join(ROOT, "test", "_x86_native_fe_sample.disp"), { raw: false })
      const runMs = performance.now() - t1

      expect(res.exports.has("id")).toBe(true)
      expect(res.exports.has("pair_id")).toBe(true)
      expect(res.tests).toHaveLength(2)
      for (const t of res.tests) {
        expect(ws.equal!(t.lhs as unknown as number, t.rhs as unknown as number)).toBe(true)
      }
      // Also verify `id` and `pair_id` match TS `parseProgram` bit-for-bit!
      const tsDecls = parseProgram(src, join(ROOT, "test", "_x86_native_fe_ref.disp"), { session: s })
      for (const d of tsDecls) {
        if (d.kind === "Def") {
          expect(ws.equal!(res.exports.get(d.name)! as unknown as number, d.tree as unknown as number)).toBe(true)
        }
      }
      console.log(
        `[x86-int] native frontend accelerateX86: ${rt.accelerated.length} fns [${rt.accelerated.join(", ")}] `
        + `load=${loadMs.toFixed(0)}ms, run=${runMs.toFixed(1)}ms`,
      )
    } finally {
      ws.dispose()
    }
  }, 120_000)

  it("5. standalone zero-libc Linux ELF64 tree binaries execute Nat.mul, raw_nat_to_str, and raw_rev directly on Linux", () => {
    if (!x86Ok || process.platform !== "linux" || process.arch !== "x64") return
    const tmpDir = mkdtempSync("/tmp/disp-elf64-tree-")
    const ws = wasmEvalBackend.createSession()
    try {
      const fe5 = hydratePureWasmRuntime(ws).frontend
      const nat5 = compileDispFileNativeX86(ws, join(ROOT, "lib/nat.disp"), ["Nat.mul"], {
        compiler,
        frontend: fe5,
        raw: true,
        register: false,
      })
      const util5 = compileDispFileNativeX86(ws, join(ROOT, "lib/raw_util.disp"), ["raw_nat_to_str", "raw_rev"], {
        compiler,
        frontend: fe5,
        raw: true,
        register: false,
      })
      const compiled = [...nat5.compiled, ...util5.compiled]
      const mulDef = compiled.find(c => c.name === "Nat.mul")!
      const natStrDef = compiled.find(c => c.name === "raw_nat_to_str")!
      const revDef = compiled.find(c => c.name === "raw_rev")!

      const elfDecls = parseProgram(
        [
          `open use raw "${join(ROOT, "lib/x86/elf64.disp")}"`,
          `_emit_nat := x86_emit_elf64_tree_nat`,
          `_emit_str := x86_emit_elf64_tree_str`,
        ].join("\n"),
        join(ROOT, "test", "_x86_int_elf64.disp"),
        { session: ws as unknown as Session<Tree> },
      ) as unknown as Array<{ kind: string; name: string; tree: number }>
      const emitNat = elfDecls.find(d => d.kind === "Def" && d.name === "_emit_nat")!.tree
      const emitStr = elfDecls.find(d => d.kind === "Def" && d.name === "_emit_str")!.tree

      const emitAndRun = (
        emitter: number,
        name: string,
        fnBytes: Uint8Array,
        tconsts: number[],
        args: number[],
      ) => {
        const fnBytesH = encodeDispByteList(ws, fnBytes)
        const tconstsH = encodeDispList(ws, tconsts)
        const argsH = encodeDispList(ws, args)
        const elfH = ws.apply(ws.apply(ws.apply(emitter, fnBytesH), tconstsH), argsH)
        const elfBytes = ws.x86DecodeDispBytes!(elfH)
        expect(elfBytes[0]).toBe(0x7f)
        expect(elfBytes[1]).toBe(0x45) // 'E'
        expect(elfBytes[2]).toBe(0x4c) // 'L'
        expect(elfBytes[3]).toBe(0x46) // 'F'
        const binPath = join(tmpDir, name)
        writeFileSync(binPath, elfBytes)
        chmodSync(binPath, 0o755)
        const run = spawnSync(binPath, [], { encoding: "utf-8", timeout: 5_000 })
        return { bytes: elfBytes.length, status: run.status, stdout: run.stdout, stderr: run.stderr }
      }

      const n6 = encodeNat(ws as unknown as Session<Tree>, 6) as unknown as number
      const n7 = encodeNat(ws as unknown as Session<Tree>, 7) as unknown as number
      const rMul = emitAndRun(emitNat, "nat_mul_6_7", mulDef.bytes, mulDef.tconsts, [n6, n7])
      expect(rMul.status).toBe(42)

      const n42 = encodeNat(ws as unknown as Session<Tree>, 42) as unknown as number
      const rNatStr = emitAndRun(emitStr, "nat_to_str_42", natStrDef.bytes, natStrDef.tconsts, [n42])
      expect(rNatStr.status).toBe(0)
      expect(rNatStr.stdout).toBe("42")

      const helloRev = encodeStr(ws as unknown as Session<Tree>, "!dlrow ,olleH") as unknown as number
      const rRev = emitAndRun(emitStr, "raw_rev_hello", revDef.bytes, revDef.tconsts, [helloRev])
      expect(rRev.status).toBe(0)
      expect(rRev.stdout).toBe("Hello, world!")

      console.log(
        `[x86-int] standalone ELF64 tree binaries: Nat.mul(6,7)=${rMul.status} (${rMul.bytes}B), `
        + `raw_nat_to_str(42)="${rNatStr.stdout}" (${rNatStr.bytes}B), `
        + `raw_rev="${rRev.stdout}" (${rRev.bytes}B)`,
      )
    } finally {
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 60_000)
})
