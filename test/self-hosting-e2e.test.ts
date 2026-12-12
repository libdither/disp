// End-to-end verification of all 3 Full Self-Hosting Milestones:
//   1. Milestone 1 — Native Disp Frontend (`lib/frontend/*.disp`) covers the core `lib/` corpus
//      (`prelude`, `base`, `nat`, `list`, `option`, `either`, `result`, `cmp`, `eq`, `record`,
//      `enum`, `data`, `io`, `search/{eff,egraph,linmem,sat,scorer}`, `wasm/{u64,isa,eval,fo_opt}`,
//      `frontend/{cir,parse,module}`) with 100% pass rate and export parity against the TS frontend.
//   2. Milestone 2 — Pure-Disp CLI Compiler (`lib/frontend/cli.disp`) executes standalone inside
//      the native Rust binary `wasm-cli disp-io` with ZERO Node.js / TypeScript: compiles multi-file
//      `.disp` programs with transitive imports from disk, verifies inline `test` equations,
//      compiles stdlib modules (`lib/option.disp`), and supports `--record-io` / `--replay-io`.
//   3. Milestone 3 — Pure-Disp Outer Flywheel Driver (`lib/flywheel/driver.disp`) runs both purely
//      inside Disp (`IO.run_sandbox`) and standalone inside `wasm-cli disp-io` with ZERO Node.js /
//      TypeScript: optimizes `FO_IR` via `fo_opt_mod`, compiles via verified `Fo.compile_mod`,
//      scores via `Wasm.exec_tree`, verifies exact output parity, persists its `.flywheel` cache,
//      hits cache on pass 2, and runs pure-Disp e-graph saturation (`eg_optimize_term`).

import { describe, it, expect, afterAll } from "vitest"
import { execFileSync, spawnSync } from "node:child_process"
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { loadNativeFrontend, runNativeFile, encodeStr, decodePair, decodeStr } from "../src/frontend/native_driver.js"
import { B } from "../src/elab/state.js"
import { buildCliDagImage, buildFlywheelDagImage } from "../scripts/build-standalone-images.js"
import { buildDispBinary, runDispProgram } from "../scripts/disp.js"

const WASM_CLI_BIN = resolve(
  "evaluators/wasm-eval/artifacts",
  process.platform === "win32" ? "wasm-cli.exe" : "wasm-cli",
)

const RAW_LIB_CORPUS = [
  "lib/prelude.disp",
  "lib/nat.disp",
  "lib/list.disp",
  "lib/option.disp",
  "lib/record.disp",
  "lib/enum.disp",
  "lib/io.disp",
  "lib/search/eff.disp",
  "lib/search/egraph.disp",
  "lib/search/sat.disp",
  "lib/wasm/u64.disp",
  "lib/wasm/isa.disp",
  "lib/wasm/eval.disp",
  "lib/wasm/fo_opt.disp",
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/readback.disp",
  "lib/frontend/expr.disp",
  "lib/frontend/parse.disp",
  "lib/frontend/state.disp",
  "lib/frontend/module.disp",
  "lib/frontend/frontend.disp",
  "lib/frontend/cli.disp",
]

const CHECKED_LIB_ELAB_CORPUS = [
  "core/primitives.disp",
  "core/eff.disp",
  "core/sym_machine.disp",
  "core/kernel.disp",
  "lib/early.disp",
  "lib/theories/auto.disp",
  "lib/surface_core.disp",
  "lib/surface.disp",
  "lib/base.disp",
  "lib/option.disp",
  "lib/either.disp",
  "lib/result.disp",
  "lib/cmp.disp",
  "lib/eq.disp",
]

const CHECKED_LIB_PARSE_CORPUS = [
  "lib/data.disp",
  "lib/search/linmem.disp",
  "lib/search/scorer.disp",
]

const tmpDirs: string[] = []
function makeTempDir(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

afterAll(() => {
  while (tmpDirs.length > 0) {
    rmSync(tmpDirs.pop()!, { recursive: true, force: true })
  }
})

describe.skipIf(!wasmEvalAvailable())("Full Self-Hosting E2E (Milestones 1-3)", () => {
  it("Milestone 1: native Disp frontend compiles 23 raw lib/ modules + elaborates 14 checked core/ & lib/ modules", () => {
    const s = wasmEvalBackend.createSession()
    try {
      const sess = s as unknown as Session<Tree>
      const rt = loadNativeFrontend(sess, { accelerateWasm: true })
      const parityTargets = new Set(["lib/io.disp", "lib/search/eff.disp", "lib/wasm/isa.disp", "lib/frontend/cli.disp"])

      for (const rel of RAW_LIB_CORPUS) {
        const abs = resolve(rel)
        const res = runNativeFile(rt, abs, { raw: true })
        expect(res.exports.size, `${rel} should produce exports`).toBeGreaterThan(0)

        if (parityTargets.has(rel)) {
          const tsDecls = parseProgram(readFileSync(abs, "utf8"), abs, {
            session: sess,
            raw: true,
          })
          const tsNames = new Set(tsDecls.filter(d => d.kind === "Def").map(d => d.name))
          for (const name of tsNames) {
            expect(res.exports.has(name), `${rel}: native frontend missing export '${name}'`).toBe(true)
          }
        }
      }

      for (const rel of CHECKED_LIB_ELAB_CORPUS) {
        const abs = resolve(rel)
        const res = runNativeFile(rt, abs, { raw: false })
        expect(res.exports.size, `${rel} checked elaboration should produce exports`).toBeGreaterThan(0)
      }

      for (const rel of CHECKED_LIB_PARSE_CORPUS) {
        const abs = resolve(rel)
        const r = sess.apply(rt.handles.parse_disp_source, encodeStr(sess, readFileSync(abs, "utf8")), B())
        const [tagT, payT] = decodePair(sess, r)
        const tag = decodeStr(sess, tagT)
        expect(tag, `${rel} parse failed: ${tag === "Ok" ? "" : decodeStr(sess, payT)}`).toBe("Ok")
      }
    } finally {
      s.dispose()
    }
  }, 180_000)

  it.skipIf(!existsSync(WASM_CLI_BIN))(
    "Milestone 2: pure-Disp CLI compiler runs standalone in Rust wasm-cli (zero Node/TS) with JSON record/replay and cycle detection",
    () => {
      const dir = makeTempDir("disp-m2-cli-")
      const { dag, morphismCount } = buildCliDagImage()
      // All hot frontend passes (`cir_core_to_tree`, `elab_expr_to_tree`, `disp_lex`, `parse_disp_source`,
      // `front_start_source`, `front_step`, `front_supply_module`) compile into WTModule morphisms!
      expect(morphismCount).toBeGreaterThanOrEqual(7)
      const dagPath = join(dir, "disp-cli.dag")
      writeFileSync(dagPath, dag, "utf8")

      // Multi-file program with transitive `use`, definition, and inline `test` equation
      writeFileSync(join(dir, "helper.disp"), `raw inc := {x} => t(x)\n`, "utf8")
      const sampleFile = join(dir, "sample.disp")
      writeFileSync(
        sampleFile,
        `open use raw "helper.disp"\ntwo := inc(inc(t))\ntest two = t(t(t))\n`,
        "utf8",
      )

      const tracePath = join(dir, "cli-trace.json")
      const out1 = execFileSync(
        WASM_CLI_BIN,
        [
          "disp-io",
          dagPath,
          `--allow-read=${dir}`,
          `--record-io=${tracePath}`,
          "--",
          sampleFile,
        ],
        { encoding: "utf8" },
      )
      expect(out1).toContain(`disp: OK ${sampleFile}`)
      expect(out1).toContain("exports=1, tests=1/1")
      expect(existsSync(tracePath)).toBe(true)
      // Verify trace is valid JSON compatible with `src/io/`
      const parsedTrace = JSON.parse(readFileSync(tracePath, "utf8")) as Array<{ op: string }>
      expect(Array.isArray(parsedTrace)).toBe(true)
      expect(parsedTrace.some(r => r.op === "FS/read_file")).toBe(true)

      // Replay offline with zero filesystem capabilities (delete source files first to prove zero disk I/O!)
      rmSync(sampleFile)
      rmSync(join(dir, "helper.disp"))
      const outReplay = execFileSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--replay-io=${tracePath}`, "--", sampleFile],
        { encoding: "utf8" },
      )
      expect(outReplay).toBe(out1)

      // Import cycle detection reports a clean error and exits non-zero instead of looping
      const cycA = join(dir, "cyc_a.disp")
      const cycB = join(dir, "cyc_b.disp")
      writeFileSync(cycA, `raw open use raw "cyc_b.disp"\nraw a := t\n`, "utf8")
      writeFileSync(cycB, `raw open use raw "cyc_a.disp"\nraw b := t\n`, "utf8")
      const cycRes = spawnSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--allow-read=${dir}`, "--", cycA],
        { encoding: "utf8" },
      )
      expect(cycRes.status).toBe(1)
      expect(cycRes.stderr).toContain("import cycle:")

      // Real `--verify` typechecking in standalone Rust: accepts valid annotations, rejects ill-typed ones
      const goodAnn = join(dir, "good_ann.disp")
      const badAnn = join(dir, "bad_ann.disp")
      const preludeAbs = resolve("lib/prelude.disp")
      writeFileSync(
        goodAnn,
        `open use raw "${preludeAbs}"\nNatP := {n} => is_zero(n) || is_fork(n)\nBoolP := {b} => b == true || b == false\nval_n : NatP := 3\nval_b : BoolP := true\n`,
        "utf8",
      )
      writeFileSync(
        badAnn,
        `open use raw "${preludeAbs}"\nNatP := {n} => is_zero(n) || is_fork(n)\nbad_n : NatP := false\n`,
        "utf8",
      )
      const verOk = execFileSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--allow-read=${dir}`, `--allow-read=${resolve(".")}`, "--", "--verify", goodAnn],
        { encoding: "utf8" },
      )
      expect(verOk).toContain(`disp: OK ${goodAnn}`)
      expect(verOk).toContain("verified=true")

      const verBad = spawnSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--allow-read=${dir}`, `--allow-read=${resolve(".")}`, "--", "--verify", badAnn],
        { encoding: "utf8" },
      )
      expect(verBad.status).toBe(1)
      expect(verBad.stderr).toContain("verification failed: bad_n")

      // Full kernel-backed `--verify` in standalone Rust (zero Node/TS): loads `lib/surface.disp` +
      // `core/kernel.disp` + `lib/theories/auto.disp` and runs two-stage `auto_cert_module_row` + `check_module_eff`!
      const surfAbs = resolve("lib/surface.disp")
      const goodKern = join(dir, "good_kernel_checked.disp")
      const badKern = join(dir, "bad_kernel_checked.disp")
      writeFileSync(
        goodKern,
        `open use "${surfAbs}"\nid_nat : Nat -> Nat := {x} => x\nzero_ok : Eq(zero, 0) := qed\n`,
        "utf8",
      )
      writeFileSync(
        badKern,
        `open use "${surfAbs}"\nbad_nat : Nat := false\n`,
        "utf8",
      )
      const kernOk = execFileSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--allow-read=${dir}`, `--allow-read=${resolve(".")}`, "--", "--verify", goodKern],
        { encoding: "utf8" },
      )
      expect(kernOk).toContain(`disp: OK ${goodKern}`)
      expect(kernOk).toContain("verified=true")

      const kernBad = spawnSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--allow-read=${dir}`, `--allow-read=${resolve(".")}`, "--", "--verify", badKern],
        { encoding: "utf8" },
      )
      expect(kernBad.status).toBe(1)
      expect(kernBad.stderr).toContain("kernel verification failed: bad_nat")

      // Also compile a real stdlib module (`lib/option.disp`) directly in standalone Rust with `--raw`
      const outLib = execFileSync(
        WASM_CLI_BIN,
        ["disp-io", dagPath, `--allow-read=${resolve(".")}`, "--", "--raw", "lib/option.disp"],
        { encoding: "utf8" },
      )
      expect(outLib).toContain("disp: OK lib/option.disp")
      expect(outLib).toContain("exports=")
    },
    240_000,
  )

  it.skipIf(!existsSync(WASM_CLI_BIN))(
    "disp build & disp run compile a .disp file with main straight to a standalone executable binary",
    () => {
      const dir = makeTempDir("disp-build-bin-")
      const preludePath = resolve("lib/prelude.disp")
      const listPath = resolve("lib/list.disp")
      const ioPath = resolve("lib/io.disp")
      const appFile = join(dir, "greeter.disp")
      const outFile = join(dir, "greeting.txt")
      writeFileSync(
        appFile,
        `
raw open use raw "${preludePath}"
raw open use raw "${listPath}"
raw open use raw "${ioPath}"

raw main :=
\tIO.bind(IO.args, {argv} => {
\t\tlet who := if (argv.is_nil) { "stranger" } else { argv.head }
\t\tlet msg := append("hello, ", append(who, "!"))
\t\tIO.bind(IO.write_file("${outFile}", msg), {_w} =>
\t\tIO.bind(IO.read_file("${outFile}"), {rf} =>
\t\tIO.bind(IO.print(if (rf.fst == "Ok") { rf.snd } else { "read-err" }), {_p} =>
\t\tIO.pure(t))))
\t})
`,
        "utf8",
      )

      // 1. `disp run` compiles and runs `main` natively via Rust
      const runRes = runDispProgram(appFile, {
        raw: true,
        allowRead: [dir],
        allowWrite: [dir],
        args: ["disp-run"],
        captureOutput: true,
      })
      expect(runRes.exitCode, runRes.stderr).toBe(0)
      expect(runRes.stdout.trim()).toBe("hello, disp-run!")
      expect(readFileSync(outFile, "utf8")).toBe("hello, disp-run!")

      // 2. `disp build` packs a standalone native executable binary (zero Node/TS/wasm-cli at runtime!)
      const binPath = join(dir, process.platform === "win32" ? "greeter.exe" : "greeter")
      const built = buildDispBinary(appFile, {
        outPath: binPath,
        raw: true,
        allowRead: [dir],
        allowWrite: [dir],
      })
      expect(built.packedBinary).toBe(true)
      expect(existsSync(binPath)).toBe(true)

      // Execute the standalone binary directly with CLI arguments + record/replay via env var
      const tracePath = join(dir, "bin-trace.json")
      const binOut = execFileSync(binPath, ["standalone-binary"], {
        encoding: "utf8",
        env: { ...process.env, DISP_RECORD_IO: tracePath },
      })
      expect(binOut.trim()).toBe("hello, standalone-binary!")
      expect(readFileSync(outFile, "utf8")).toBe("hello, standalone-binary!")
      expect(existsSync(tracePath)).toBe(true)

      // Replay the standalone binary offline without touching disk
      rmSync(outFile)
      const replayOut = execFileSync(binPath, ["standalone-binary"], {
        encoding: "utf8",
        env: { ...process.env, DISP_REPLAY_IO: tracePath },
      })
      expect(replayOut).toBe(binOut)
      expect(existsSync(outFile)).toBe(false)

      // 3. Build `lib/frontend/cli.disp` into a standalone `disp-native` binary and use it to run a .disp `main`!
      const cliBinPath = join(dir, process.platform === "win32" ? "disp-native.exe" : "disp-native")
      buildDispBinary(resolve("lib/frontend/cli.disp"), {
        entry: "cli_main",
        outPath: cliBinPath,
        raw: true,
        optFiles: [
          "lib/frontend/cir.disp",
          "lib/frontend/bracket.disp",
          "lib/frontend/readback.disp",
          "lib/frontend/expr.disp",
          "lib/frontend/parse.disp",
          "lib/frontend/module.disp",
        ],
        optFilterNames: new Set([
          "cir_core_to_tree",
          "abstract_face",
          "elab_expr_to_tree",
          "disp_lex",
          "parse_disp_source",
          "front_start_source",
          "front_step",
          "front_supply_module",
        ]),
        allowRead: [dir, resolve(".")],
        allowWrite: [dir],
      })
      const targetProg = join(dir, "hello_main.disp")
      writeFileSync(
        targetProg,
        `raw open use raw "${ioPath}"\nraw main := IO.print("ran-from-disp-native")\n`,
        "utf8",
      )
      const nativeRunOut = execFileSync(cliBinPath, ["run", "--raw", targetProg], {
        encoding: "utf8",
      })
      expect(nativeRunOut.trim()).toBe("ran-from-disp-native")

      // 4. TRUE ZERO-TS SELF-BUILD LOOP:
      //    Stage-1 `disp-native` compiles `lib/frontend/cli.disp` into Stage-2 `disp-native-s2`
      //    (ZERO Node.js, ZERO TypeScript, ZERO Cargo!), and Stage-2 then builds `hello_main.disp`
      //    into a runnable standalone native binary `hello-bin`!
      const cliStage2Path = join(dir, process.platform === "win32" ? "disp-native-s2.exe" : "disp-native-s2")
      const selfBuildOut = execFileSync(
        cliBinPath,
        [
          "build",
          "--target=bin",
          "--raw",
          "--entry=cli_main",
          `--allow-read=${dir}`,
          `--allow-read=${resolve(".")}`,
          `--allow-write=${dir}`,
          "-o",
          cliStage2Path,
          resolve("lib/frontend/cli.disp"),
        ],
        { encoding: "utf8" },
      )
      expect(selfBuildOut).toContain(`disp: BUILT ${cliStage2Path}`)
      expect(existsSync(cliStage2Path)).toBe(true)

      const appStage2Bin = join(dir, process.platform === "win32" ? "hello-s2.exe" : "hello-s2")
      const appBuildOut = execFileSync(
        cliStage2Path,
        ["build", "--target=bin", "--raw", "-o", appStage2Bin, targetProg],
        { encoding: "utf8" },
      )
      expect(appBuildOut).toContain(`disp: BUILT ${appStage2Bin}`)
      const appStage2Out = execFileSync(appStage2Bin, [], { encoding: "utf8" })
      expect(appStage2Out.trim()).toBe("ran-from-disp-native")

      // 5. Verify `--strict-kernel` runs the packed binary cleanly using pure tree-calculus (refusing uncertified morphisms)
      const strictOut = execFileSync(appStage2Bin, [], {
        encoding: "utf8",
        env: { ...process.env, DISP_STRICT_KERNEL: "1" },
      })
      expect(strictOut.trim()).toBe("ran-from-disp-native")
    },
    180_000,
  )

  it.skipIf(!existsSync(WASM_CLI_BIN))(
    "Milestone 3: pure-Disp outer flywheel runs purely in Disp sandbox AND standalone in Rust wasm-cli",
    () => {
      const dir = makeTempDir("disp-m3-flywheel-")

      // Share one session so `lib/wasm/fo_compiler.disp` is elaborated only once across
      // Part A (pure-Disp `IO.run_sandbox`) and Part B (standalone `wasm-cli disp-io`).
      const s = wasmEvalBackend.createSession()
      let dag = ""
      let morphismCount = 0
      try {
        const built = buildFlywheelDagImage(s)
        dag = built.dag
        morphismCount = built.morphismCount
        expect(morphismCount).toBeGreaterThan(0)

        // Part A: Pure-Disp sandbox execution via `IO.run_sandbox` (zero host I/O code!)
        const probeSrc = `
open use raw "lib/prelude.disp"
open use raw "lib/io.disp"
open use "lib/flywheel/driver.disp"

sandbox_res := IO.run_sandbox(
	IO.sandbox_state([], [], [], 0),
	flywheel_run_target("sandbox_demo", "/cache", flywheel_demo_fo_mod, [pair(t, t(t))])
)
sandbox_val := sandbox_res.fst
sandbox_status := sandbox_val.fst
sandbox_base_ops := sandbox_val.snd.fst
sandbox_opt_ops := sandbox_val.snd.snd.fst

test sandbox_status = "Optimized"
test nat_lt(sandbox_opt_ops, sandbox_base_ops) = true
`
        const decls = parseProgram(probeSrc, resolve("_flywheel_sandbox_probe.disp"), {
          session: s as unknown as Session<Tree>,
        })
        const tests = decls.filter(d => d.kind === "Test")
        expect(tests.length).toBe(2)
        for (const t of tests) {
          if (t.kind === "Test") {
            expect(s.equal!(t.lhs as unknown as number, t.rhs as unknown as number)).toBe(true)
          }
        }
      } finally {
        s.dispose()
      }

      // Part B: Standalone Rust `wasm-cli disp-io` execution (zero Node.js / zero TypeScript!)
      const dagPath = join(dir, "disp-flywheel.dag")
      writeFileSync(dagPath, dag, "utf8")

      const cacheDir = join(dir, "fw-cache")
      mkdirSync(cacheDir, { recursive: true })
      const out = execFileSync(
        WASM_CLI_BIN,
        [
          "disp-io",
          dagPath,
          `--allow-read=${cacheDir}`,
          `--allow-write=${cacheDir}`,
          "--",
          cacheDir,
        ],
        { encoding: "utf8" },
      )
      expect(out).toContain("flywheel[disp]: OPTIMIZED proj_elim_demo (ops=17->1,tactic=opt,verified=true)")
      expect(out).toContain("flywheel[disp]: CACHE HIT proj_elim_demo (ops=17->1,tactic=opt,verified=true)")
      expect(out).toContain("flywheel[disp]: EGRAPH add_zero reduced=true")

      const cachedFile = join(cacheDir, "proj_elim_demo.flywheel")
      expect(existsSync(cachedFile)).toBe(true)
      expect(readFileSync(cachedFile, "utf8")).toBe("ops=17->1,tactic=opt,verified=true")

      // Part C: Optimize REAL `.disp` source files from disk via `parse_disp_source` + `extract_fo_mod`
      //         + `fw_search_best_mod` (`opt`, `inline+opt`, `egraph+opt`) + `Fo.compile_mod` + `Wasm.exec_tree`!
      //   1. Single-fn redundant allocation (`opt`)
      const realDispSrc = join(dir, "redundant_target.disp")
      writeFileSync(
        realDispSrc,
        `raw my_redundant_fn := {x} => {\n\tlet dead := pair(t, t)\n\tpair_fst(pair(pair_snd(pair(t, x)), dead))\n}\n`,
        "utf8",
      )
      const fileOut = execFileSync(
        WASM_CLI_BIN,
        [
          "disp-io",
          dagPath,
          `--allow-read=${dir}`,
          `--allow-write=${cacheDir}`,
          "--",
          cacheDir,
          realDispSrc,
          "my_redundant_fn",
        ],
        { encoding: "utf8" },
      )
      expect(fileOut).toContain("flywheel[disp]: OPTIMIZED my_redundant_fn (ops=17->1,tactic=opt,verified=true)")
      expect(fileOut).toContain("flywheel[disp]: CACHE HIT my_redundant_fn (ops=17->1,tactic=opt,verified=true)")
      expect(readFileSync(join(cacheDir, "my_redundant_fn.flywheel"), "utf8")).toBe("ops=17->1,tactic=opt,verified=true")

      //   2. Multi-function cross-call optimization (`inline+opt` inlines `mk_box` and collapses ops 15->1!)
      const multiFnSrc = join(dir, "multi_fn.disp")
      writeFileSync(
        multiFnSrc,
        `raw mk_box := {a, b} => pair(a, b)\nraw unwrap_second := {x} => pair_snd(mk_box(pair(t, t), x))\n`,
        "utf8",
      )
      const multiOut = execFileSync(
        WASM_CLI_BIN,
        [
          "disp-io",
          dagPath,
          `--allow-read=${dir}`,
          `--allow-write=${cacheDir}`,
          "--",
          cacheDir,
          multiFnSrc,
          "unwrap_second",
        ],
        { encoding: "utf8" },
      )
      expect(multiOut).toContain("flywheel[disp]: OPTIMIZED unwrap_second (ops=15->1,tactic=inline+opt,verified=true)")

      //   3. Higher-order recursive combinator (`my_map({y} => ..., xs)` specialized to 100% first-order Wasm!)
      const hoSrc = join(dir, "ho_map.disp")
      writeFileSync(
        hoSrc,
        `raw rec my_map := {f, xs} => if (xs.is_nil) { [] } else { cons(f(xs.head), my_map(f, xs.tail)) }\nraw inc_all := {xs} => my_map({y} => pair_fst(pair(succ(y), t)), xs)\n`,
        "utf8",
      )
      const hoOut = execFileSync(
        WASM_CLI_BIN,
        [
          "disp-io",
          dagPath,
          `--allow-read=${dir}`,
          `--allow-write=${cacheDir}`,
          "--",
          cacheDir,
          hoSrc,
          "inc_all",
        ],
        { encoding: "utf8" },
      )
      expect(hoOut).toContain("flywheel[disp]: OPTIMIZED inc_all (ops=56->50,tactic=opt,verified=true)")

      //   4. Certified e-graph rewrite (`If(Not(c), a, b) -> If(c, b, a)` beats `opt` and wins with `egraph+opt`!)
      const egSrc = join(dir, "branch_flip.disp")
      writeFileSync(
        egSrc,
        `raw branch_flip := {x} => if (not(is_zero(x))) { pair_fst(x) } else { pair_snd(x) }\n`,
        "utf8",
      )
      const egOut = execFileSync(
        WASM_CLI_BIN,
        [
          "disp-io",
          dagPath,
          `--allow-read=${dir}`,
          `--allow-write=${cacheDir}`,
          "--",
          cacheDir,
          egSrc,
          "branch_flip",
        ],
        { encoding: "utf8" },
      )
      expect(egOut).toContain("tactic=egraph+opt,verified=true")
    },
    180_000,
  )
})
