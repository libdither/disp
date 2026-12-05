// Self-Hosting Bootstrap Loop for Disp's Own Optimizer & Verified Compiler.
//
// Compiles Disp's native optimizer and compiler stack through the flywheel itself into
// Cranelift `WTModule`s (with O(1) Wasm-1 linear-memory lowering for associative union-find
// tables), persists them into `RefinementStore`, and benchmarks pure Disp vs bootstrapped
// native execution to verify exact output parity and self-compounding speedup (`G_k > 1`):
//   1. `lib/search/egraph.disp`   — pure-Disp e-graph saturation + cost extraction (O(1) linear-mem UF)
//   2. `lib/search/linmem.disp`   — verified linear-memory map & union-find (O(1) linear-mem UF)
//   3. `lib/wasm/fo_opt.disp`     — pure-Disp `FO_IR` optimizer (`fo_opt_mod`)
//   4. `lib/wasm/fo_compiler.disp` — pure-Disp verified compiler (`Fo.compile_mod_tce`, `Fo.verify_opt_mod`, `Fo.compile_mod`, `Fo.eval_mod`)

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { RefinementStore, hashTreeHandle } from "../../../src/opt/store.js"
import { buildWModule, treeBuilder } from "./ast.js"
import {
  autoCompileDispFiles,
  encodeFoModuleToDisp,
  type AutoCompiledDef,
  type FoModule,
} from "./auto-compile.js"
import { calibrateHardwareCostModel, predictModuleLatencyNs } from "./cost-model.js"

export const SELF_HOST_FO_COMPILER_TARGETS = new Set<string>([
  "Fo.compile_mod",
  "Fo.verify_opt_mod",
  "Fo.eval_mod",
])

export const SELF_HOST_EGRAPH_TARGETS = new Set<string>([
  "uf_find_go",
  "uf_find",
  "uf_same",
  "eg_canon_list",
  "eg_canon_node",
  "eg_class_nodes",
  "eg_unique_classes",
  "eg_sum_child_costs",
  "eg_add_node",
  "eg_merge",
  "eg_rebuild",
  "eg_match_node",
  "eg_match_class",
  "eg_instantiate",
  "eg_apply_rule",
  "eg_saturate_step",
  "eg_saturate",
  "eg_cost_pass",
  "eg_cost_fix",
  "eg_build_term",
  "eg_extract_best",
  "eg_optimize_term",
])

export interface SelfHostBootstrapEntry {
  moduleFile: string
  specName: string
  arity: number
  ops: number
  linearMem: boolean
  memWords: number
  calibratedNs: number
  specHash: string
  viewHash: string
}

export interface SelfHostBootstrapReport {
  egraphCompiled: number
  egraphLinearMemFns: string[]
  linmemCompiled: number
  linmemLinearMemFns: string[]
  foOptCompiled: number
  foCompilerCompiled: number
  storedViews: number
  compileMs: number
  entries: SelfHostBootstrapEntry[]
}

/// Compile Disp's self-hosted optimizer (`egraph.disp`, `linmem.disp`, `fo_opt.disp`) and
/// verified compiler (`fo_compiler.disp`) into native Cranelift `WTModule`s and store them in `store`.
export function populateSelfHostBootstrapViews(
  store: RefinementStore,
  opts: {
    includeCompiler?: boolean
    includeEgraph?: boolean
    includeLinmem?: boolean
    includeFoOpt?: boolean
  } = {},
): SelfHostBootstrapReport {
  const t0 = performance.now()
  const includeEgraph = opts.includeEgraph ?? true
  const includeLinmem = opts.includeLinmem ?? true
  const includeFoOpt = opts.includeFoOpt ?? true
  const includeCompiler = opts.includeCompiler ?? true

  const entries: SelfHostBootstrapEntry[] = []
  const egraphLinearMemFns: string[] = []
  const linmemLinearMemFns: string[] = []
  let egraphCompiled = 0
  let linmemCompiled = 0
  let foOptCompiled = 0
  let foCompilerCompiled = 0

  const calSess = wasmEvalBackend.createSession()
  const costModel = calibrateHardwareCostModel(calSess, { reps: 100 })
  calSess.dispose()

  const persistDefs = (
    s: WasmEvalSession,
    moduleFile: string,
    defs: AutoCompiledDef[],
    tag: string,
  ): number => {
    const hashMemo = new Map<number, string>()
    let count = 0
    for (const def of defs) {
      const specHash = hashTreeHandle(s, def.handle, hashMemo)
      const calibratedNs = predictModuleLatencyNs(def.wasmModule, costModel)
      const memWords = def.foModule.memWords ?? 0
      const view = store.put({
        specName: def.name,
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: def.arity,
        code: def.wasmModule,
        proof: {
          kind: "ts-validated",
          certName: `SelfHost.${tag}(${def.name})`,
        },
        representation: def.linearMemApplied
          ? {
              fromType: "List(Pair(Nat, Tree))",
              toType: `LinearMem(Tree, ${memWords || 256})`,
              equivName: "Fo.mem_load_store_raw + lowerAssocListToLinearMem",
              guardedOverflow: true,
            }
          : undefined,
        metrics: {
          wasmOps: def.ops,
          instrCount: def.ops,
          calibratedNs,
          jitNs: calibratedNs,
        },
      })
      entries.push({
        moduleFile,
        specName: def.name,
        arity: def.arity,
        ops: def.ops,
        linearMem: !!def.linearMemApplied,
        memWords,
        calibratedNs,
        specHash,
        viewHash: view.viewHash,
      })
      count++
    }
    return count
  }

  if (includeEgraph) {
    const s = wasmEvalBackend.createSession()
    const res = autoCompileDispFiles(s, ["lib/search/egraph.disp"], {
      raw: true,
      linearMemMaps: true,
      filterNames: SELF_HOST_EGRAPH_TARGETS,
    })
    for (const d of res.compiled) {
      if (d.linearMemApplied) egraphLinearMemFns.push(d.name)
    }
    egraphCompiled = persistDefs(s, "lib/search/egraph.disp", res.compiled, "egraph")
    s.dispose()
  }

  if (includeLinmem) {
    const s = wasmEvalBackend.createSession()
    const res = autoCompileDispFiles(s, ["lib/search/linmem.disp"], {
      raw: false,
      linearMemMaps: true,
      filterNames: new Set(["lm_get", "lm_get_or", "lm_uf_find_go", "lm_uf_find", "lm_uf_union", "lm_uf_same"]),
    })
    for (const d of res.compiled) {
      if (d.linearMemApplied) linmemLinearMemFns.push(d.name)
    }
    linmemCompiled = persistDefs(s, "lib/search/linmem.disp", res.compiled, "linmem")
    s.dispose()
  }

  if (includeFoOpt) {
    const s = wasmEvalBackend.createSession()
    const res = autoCompileDispFiles(s, ["lib/wasm/fo_opt.disp"], {
      raw: true,
      linearMemMaps: true,
    })
    foOptCompiled = persistDefs(s, "lib/wasm/fo_opt.disp", res.compiled, "fo_opt")
    s.dispose()
  }

  if (includeCompiler) {
    const s = wasmEvalBackend.createSession()
    const res = autoCompileDispFiles(s, ["lib/wasm/fo_compiler.disp"], {
      raw: false,
      filterNames: SELF_HOST_FO_COMPILER_TARGETS,
    })
    foCompilerCompiled = persistDefs(s, "lib/wasm/fo_compiler.disp", res.compiled, "fo_compiler")
    s.dispose()
  }

  return {
    egraphCompiled,
    egraphLinearMemFns,
    linmemCompiled,
    linmemLinearMemFns,
    foOptCompiled,
    foCompilerCompiled,
    storedViews: entries.length,
    compileMs: performance.now() - t0,
    entries,
  }
}

export interface SelfHostBenchItem {
  name: string
  pureDispMs: number
  pureDispSteps: number
  nativeSelfHostMs: number
  nativeSelfHostSteps: number
  speedup: number
  parityOk: boolean
  morphismHits: number
}

export interface SelfHostBenchReport {
  foOpt: SelfHostBenchItem
  egraph: SelfHostBenchItem
  foCompiler: SelfHostBenchItem
}

/// Measure pure Disp vs Cranelift-bootstrapped self-hosted execution across all three stages
/// of Disp's own compiler/optimizer stack (`fo_opt_mod`, `eg_optimize_term`, `Fo.compile_mod_tce`).
export function benchmarkSelfHostBootstrap(
  store: RefinementStore,
  opts: { reps?: number } = {},
): SelfHostBenchReport {
  const reps = opts.reps ?? 10

  // Helper: install every matching stored view from `store` into `s` for a map of `name -> handle`
  const installFromStore = (s: WasmEvalSession, handles: Map<string, number>): number => {
    const hashMemo = new Map<number, string>()
    let installed = 0
    for (const [, h] of handles) {
      const sh = hashTreeHandle(s, h, hashMemo)
      const hit = store.bestFor(sh, "x86-latency")
      if (!hit) continue
      const prog = buildWModule(s, hit.view.code as Parameters<typeof buildWModule>[1])
      if (s.registerWasmMorphism(h, prog, hit.view.arity)) installed++
    }
    return installed
  }

  // ---- 1. Self-hosted `FO_IR` optimizer (`lib/wasm/fo_opt.disp`: `fo_opt_mod`)
  const foOpt = (() => {
    const s = wasmEvalBackend.createSession()
    const decls = parseProgram(
      `open use raw "lib/wasm/fo_opt.disp"\n_fo_opt_mod := fo_opt_mod\n`,
      resolve("_selfhost_bench_fo_opt.disp"),
      { session: s as unknown as Session<Tree> },
    )
    const byName = new Map(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const foOptMod = byName.get("_fo_opt_mod")!
    // Sample FO_IR module with Let copy-prop, dead pure Let, and Fst(Fork(x, Leaf)) cancellation
    const sampleMod: FoModule = {
      entry: 0,
      fns: [
        {
          name: "sample",
          params: ["x"],
          body: {
            tag: "let",
            name: "dead",
            val: { tag: "stem", a: { tag: "leaf" } },
            body: {
              tag: "let",
              name: "y",
              val: { tag: "var", name: "x" },
              body: {
                tag: "if",
                cond: { tag: "leaf" },
                then: { tag: "fst", x: { tag: "fork", l: { tag: "var", name: "y" }, r: { tag: "leaf" } } },
                els: { tag: "leaf" },
              },
            },
          },
        },
      ],
    }
    const { modHandle: modH } = encodeFoModuleToDisp(s, sampleMod)

    s.clearCaches?.()
    const st0 = s.stats!().steps
    const t0 = performance.now()
    let pureOut = 0
    for (let i = 0; i < reps; i++) {
      s.clearCaches?.()
      pureOut = s.apply(foOptMod, modH)
    }
    const pureDispMs = (performance.now() - t0) / reps
    const pureDispSteps = Math.round((s.stats!().steps - st0) / reps)

    // Register native compiled `fo_opt_mod` from store
    installFromStore(s, new Map([["fo_opt_mod", foOptMod]]))
    const hits0 = s.wasmCounters().morphismHits
    s.clearCaches?.()
    const st1 = s.stats!().steps
    const t1 = performance.now()
    let nativeOut = 0
    for (let i = 0; i < reps; i++) {
      s.clearCaches?.()
      nativeOut = s.apply(foOptMod, modH)
    }
    const nativeSelfHostMs = (performance.now() - t1) / reps
    const nativeSelfHostSteps = Math.round((s.stats!().steps - st1) / reps)
    const morphismHits = s.wasmCounters().morphismHits - hits0
    const parityOk = pureOut === nativeOut
    s.dispose()
    return {
      name: "fo_opt_mod",
      pureDispMs,
      pureDispSteps,
      nativeSelfHostMs,
      nativeSelfHostSteps,
      speedup: pureDispMs / Math.max(1e-6, nativeSelfHostMs),
      parityOk,
      morphismHits,
    }
  })()

  // ---- 2. Self-hosted e-graph saturation & extraction (`lib/search/egraph.disp`: `eg_optimize_term`)
  const egraph = (() => {
    const s = wasmEvalBackend.createSession()
    const decls = parseProgram(
      [
        `open use raw "lib/prelude.disp"`,
        `open use raw "lib/search/egraph.disp"`,
        `_opt := eg_optimize_term`,
        `_rules := [eg_rule(eg_pnode("add", [eg_pvar("x"), eg_pnode("0", [])]), eg_pvar("x")), eg_rule(eg_pnode("mul", [eg_pvar("x"), eg_pnode("1", [])]), eg_pvar("x")), eg_rule(eg_pnode("add", [eg_pvar("x"), eg_pvar("y")]), eg_pnode("add", [eg_pvar("y"), eg_pvar("x")]))]`,
        `_term := pair("add", [pair("0", []), pair("mul", [pair("add", [pair("a", []), pair("0", [])]), pair("1", [])])])`,
      ].join("\n") + "\n",
      resolve("_selfhost_bench_egraph.disp"),
      { session: s as unknown as Session<Tree> },
    )
    const byName = new Map(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const optFn = byName.get("_opt")!
    const rulesH = byName.get("_rules")!
    const termH = byName.get("_term")!
    const tb = treeBuilder(s)
    const fuelH = tb.nat(4)

    s.clearCaches?.()
    const st0 = s.stats!().steps
    const t0 = performance.now()
    let pureOut = 0
    for (let i = 0; i < reps; i++) {
      s.clearCaches?.()
      pureOut = s.apply(s.apply(s.apply(optFn, termH), rulesH), fuelH)
    }
    const pureDispMs = (performance.now() - t0) / reps
    const pureDispSteps = Math.round((s.stats!().steps - st0) / reps)

    installFromStore(s, new Map([["eg_optimize_term", optFn]]))
    const hits0 = s.wasmCounters().morphismHits
    s.clearCaches?.()
    const st1 = s.stats!().steps
    const t1 = performance.now()
    let nativeOut = 0
    for (let i = 0; i < reps; i++) {
      s.clearCaches?.()
      nativeOut = s.apply(s.apply(s.apply(optFn, termH), rulesH), fuelH)
    }
    const nativeSelfHostMs = (performance.now() - t1) / reps
    const nativeSelfHostSteps = Math.round((s.stats!().steps - st1) / reps)
    const morphismHits = s.wasmCounters().morphismHits - hits0
    const parityOk = pureOut === nativeOut
    s.dispose()
    return {
      name: "eg_optimize_term",
      pureDispMs,
      pureDispSteps,
      nativeSelfHostMs,
      nativeSelfHostSteps,
      speedup: pureDispMs / Math.max(1e-6, nativeSelfHostMs),
      parityOk,
      morphismHits,
    }
  })()

  // ---- 3. Self-hosted verified compiler (`lib/wasm/fo_compiler.disp`: `Fo.compile_mod`)
  const foCompiler = (() => {
    const s = wasmEvalBackend.createSession()
    const decls = parseProgram(
      `open use "lib/kernel/prelude.disp"\nopen use "lib/wasm/fo_compiler.disp"\n_compile_mod := Fo.compile_mod\n`,
      resolve("_selfhost_bench_fo_compiler.disp"),
      { session: s as unknown as Session<Tree> },
    )
    const byName = new Map(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const compileMod = byName.get("_compile_mod")!
    // Tail-recursive unary Nat addition module in FO_IR
    const addMod: FoModule = {
      entry: 0,
      fns: [
        {
          name: "add_tce",
          params: ["a", "b"],
          body: {
            tag: "triage",
            scrut: { tag: "var", name: "a" },
            onLeaf: { tag: "var", name: "b" },
            stemVar: "_",
            onStem: { tag: "var", name: "b" },
            forkL: "_l",
            forkR: "k",
            onFork: {
              tag: "call",
              fnIdx: 0,
              args: [
                { tag: "var", name: "k" },
                { tag: "fork", l: { tag: "leaf" }, r: { tag: "var", name: "b" } },
              ],
            },
          },
        },
      ],
    }
    const { modHandle: modH } = encodeFoModuleToDisp(s, addMod)

    const compReps = Math.max(3, Math.min(reps, 5))
    s.clearCaches?.()
    const st0 = s.stats!().steps
    const t0 = performance.now()
    let pureOut = 0
    for (let i = 0; i < compReps; i++) {
      s.clearCaches?.()
      pureOut = s.apply(compileMod, modH)
    }
    const pureDispMs = (performance.now() - t0) / compReps
    const pureDispSteps = Math.round((s.stats!().steps - st0) / compReps)

    installFromStore(s, new Map([["Fo.compile_mod", compileMod]]))
    const hits0 = s.wasmCounters().morphismHits
    s.clearCaches?.()
    const st1 = s.stats!().steps
    const t1 = performance.now()
    let nativeOut = 0
    for (let i = 0; i < compReps; i++) {
      s.clearCaches?.()
      nativeOut = s.apply(compileMod, modH)
    }
    const nativeSelfHostMs = (performance.now() - t1) / compReps
    const nativeSelfHostSteps = Math.round((s.stats!().steps - st1) / compReps)
    const morphismHits = s.wasmCounters().morphismHits - hits0
    const parityOk = pureOut === nativeOut
    s.dispose()
    return {
      name: "Fo.compile_mod",
      pureDispMs,
      pureDispSteps,
      nativeSelfHostMs,
      nativeSelfHostSteps,
      speedup: pureDispMs / Math.max(1e-6, nativeSelfHostMs),
      parityOk,
      morphismHits,
    }
  })()

  return { foOpt, egraph, foCompiler }
}
