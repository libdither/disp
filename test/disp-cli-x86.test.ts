// End-to-End Verification Suite for Wave 1:
//   1. Zero-`raw` checked `main : IO(Unit)` through `executeDispMain` (accept + reject), `disp run`,
//      `bin/disp run -e ...` from `/tmp`, and `disp build --target=x86-elf --mode=io` (static zero-libc Linux ELF64).
//   2. Zero-`raw` checked `lib/std.disp` (exercising braced `open given { ... }` in `lib/frontend/parse.disp`)
//      compiled via `disp build --target=x86-elf --mode=str --certify` (zero-trust structural certifier).
//   3. Standalone zero-libc Linux ELF64 self-benchmarking binary using `IO.bench_x86_tree` (`lib/io.disp` + `lib/x86/elf64.disp`)
//      racing compiled tree-ABI x86-64 candidates (with `tconsts`), plus empty & trapping payloads.
//   4. Content-hashed persistent `.disp-cache/x86-bootstrap/` warm-hit timings across fresh sessions.
import { describe, it, expect } from "vitest"
import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { spawnSync } from "node:child_process"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { MemoryIoHost } from "../src/io/memory.js"
import { executeDispMain } from "../src/io/executor.js"
import {
  clearNativeFrontendCache,
  encodeNat,
  encodeStr,
  loadNativeFrontend,
} from "../src/frontend/native_driver.js"
import {
  compileDispFileNativeX86,
  createX86Compiler,
  loadX86CertHarness,
} from "../src/x86/backend.js"
import { buildDispBinary, runDispProgram } from "../scripts/disp.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const hasWasm = wasmEvalAvailable()
const hasX86 = hasWasm && process.platform === "linux" && process.arch === "x64"

describe("disp CLI, checked IO, IO.bench_x86_tree, and x86 disk cache", () => {
  it("1. zero-raw checked main : IO(Unit) works in executeDispMain, disp run, bin/disp -e, and --target=x86-elf", async () => {
    if (!hasWasm) return
    const dir = mkdtempSync("/tmp/disp-cli-x86-hello-")
    try {
      const helloFile = join(dir, "hello.disp")
      const helloSrc = [
        `open use "lib/surface.disp"`,
        `open use "lib/io.disp"`,
        ``,
        `main : IO(Unit) := IO.bind(IO.args, {argv} =>`,
        `	IO.print(if (argv.is_nil) { "Hello, world!" } else { argv.head }))`,
        ``,
      ].join("\n")
      writeFileSync(helloFile, helloSrc, "utf8")

      // 1a. Checked `executeDispMain` accepts well-typed `main : IO(Unit)` and runs it
      const s1 = wasmEvalBackend.createSession() as unknown as Session<Tree>
      try {
        const decls = parseProgram(helloSrc, helloFile, { session: s1 })
        const host = new MemoryIoHost({ args: ["Disp"] })
        const res = await executeDispMain(s1, decls, host)
        expect(res.exitCode).toBe(0)
        expect(host.stdoutText).toBe("Disp\n")
      } finally {
        s1.dispose()
      }

      // 1b. Checked `executeDispMain` rejects ill-typed `main : IO(Unit) := 42` via `core/kernel.disp`
      const badFile = join(dir, "bad.disp")
      const badSrc = [
        `open use "lib/surface.disp"`,
        `open use "lib/io.disp"`,
        `main : IO(Unit) := 42`,
        ``,
      ].join("\n")
      writeFileSync(badFile, badSrc, "utf8")
      const s2 = wasmEvalBackend.createSession() as unknown as Session<Tree>
      try {
        const badDecls = parseProgram(badSrc, badFile, { session: s2 })
        const host = new MemoryIoHost()
        await expect(executeDispMain(s2, badDecls, host)).rejects.toThrow(/core\/kernel\.disp|inhabit/)
      } finally {
        s2.dispose()
      }

      // 1c. `runDispProgram` (non-raw!) kernel-verifies and runs `hello.disp` natively via Rust
      const runRes = runDispProgram(helloFile, {
        args: ["Rust-IO"],
        captureOutput: true,
      })
      expect(runRes.exitCode, runRes.stderr).toBe(0)
      expect(runRes.stdout).toBe("Rust-IO\n")

      // 1d. `bin/disp run -e '...'` works from `/tmp` (resolving stdlib relative to repo root)
      const cliRes = spawnSync(
        join(ROOT, "bin/disp"),
        [
          "run",
          "-e",
          `open use "lib/surface.disp"\nopen use "lib/io.disp"\nmain : IO(Unit) := IO.print("Hello from -e!")`,
        ],
        { cwd: dir, encoding: "utf8", timeout: 60_000 },
      )
      expect(cliRes.status, cliRes.stderr).toBe(0)
      expect(cliRes.stdout).toBe("Hello from -e!\n")

      // 1e. `buildDispBinary --target=x86-elf --mode=io` (non-raw!) emits a static zero-libc Linux ELF64
      if (hasX86) {
        const elfPath = join(dir, "hello_elf")
        const built = buildDispBinary(helloFile, {
          outPath: elfPath,
          target: "x86-elf",
          mode: "io",
        })
        expect(built.target).toBe("x86-elf")
        expect(built.certified).toBe(true)
        expect(built.elfBytes).toBeGreaterThan(2000)
        expect(built.elfBytes).toBeLessThan(65536)
        expect(existsSync(elfPath)).toBe(true)
        const magic = readFileSync(elfPath).subarray(0, 4)
        expect([...magic]).toEqual([0x7f, 0x45, 0x4c, 0x46])

        const r0 = spawnSync(elfPath, [], { encoding: "utf8", timeout: 10_000 })
        expect(r0.status, r0.stderr).toBe(0)
        expect(r0.stdout).toBe("Hello, world!\n")

        const r1 = spawnSync(elfPath, ["Native-ELF64"], { encoding: "utf8", timeout: 10_000 })
        expect(r1.status, r1.stderr).toBe(0)
        expect(r1.stdout).toBe("Native-ELF64\n")

        console.log(`[disp-cli-x86] Test 1: checked hello ELF64 = ${built.elfBytes} B, certified=${built.certified}`)
      }
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120_000)

  it("2. zero-raw checked lib/list.disp (braced open given) compiles via --target=x86-elf --mode=str --certify", () => {
    if (!hasX86) return
    const dir = mkdtempSync("/tmp/disp-cli-x86-std-")
    try {
      const modFile = join(dir, "greeter.disp")
      writeFileSync(
        modFile,
        [
          `open use "lib/surface.disp"`,
          `open use "lib/list.disp"`,
          ``,
          `rec greet_cat : List(Nat) -> List(Nat) -> List(Nat) := {xs, ys} =>`,
          `	if (xs.is_nil) { ys } else { cons(xs.head, greet_cat(xs.tail, ys)) }`,
          ``,
          `greet : List(Nat) -> List(Nat) := {name} => greet_cat("Hello, ", name)`,
          ``,
        ].join("\n"),
        "utf8",
      )

      const elfPath = join(dir, "greeter_elf")
      const built = buildDispBinary(modFile, {
        entry: "greet",
        outPath: elfPath,
        target: "x86-elf",
        mode: "str",
        certify: true,
        elfArgs: [{ kind: "str", value: "world!\n" }],
      })
      expect(built.target).toBe("x86-elf")
      expect(built.certified).toBe(true)
      expect(built.elfBytes).toBeGreaterThan(1000)
      expect(built.elfBytes).toBeLessThan(32768)

      const run = spawnSync(elfPath, [], { encoding: "utf8", timeout: 10_000 })
      expect(run.status, run.stderr).toBe(0)
      expect(run.stdout).toBe("Hello, world!\n")

      console.log(`[disp-cli-x86] Test 2: checked lib/list.disp greet ELF64 = ${built.elfBytes} B (kernel-certified)`)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)

  it("3. standalone zero-libc ELF64 self-benchmarks tree-ABI x86-64 candidates via IO.bench_x86_tree", () => {
    if (!hasX86) return
    const dir = mkdtempSync("/tmp/disp-cli-x86-bxt-")
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    const compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const rawUtilPath = join(ROOT, "lib/raw_util.disp")

      // Compile `raw_rev` unopt vs opt, plus `raw_nat_to_str` (which carries non-empty `tconsts`)
      const revUnopt = compileDispFileNativeX86(ws, rawUtilPath, ["raw_rev"], {
        compiler,
        frontend: fe,
        raw: true,
        optimize: false,
        repoRoot: ROOT,
      }).compiled[0]!
      const revOpt = compileDispFileNativeX86(ws, rawUtilPath, ["raw_rev"], {
        compiler,
        frontend: fe,
        raw: true,
        optimize: true,
        repoRoot: ROOT,
      }).compiled[0]!
      const natStr = compileDispFileNativeX86(ws, rawUtilPath, ["raw_nat_to_str"], {
        compiler,
        frontend: fe,
        raw: true,
        optimize: true,
        repoRoot: ROOT,
      }).compiled[0]!
      expect(revUnopt.bytes.length).toBeGreaterThan(0)
      expect(revOpt.bytes.length).toBeGreaterThan(0)
      expect(natStr.tconsts.length).toBeGreaterThan(0)

      // Program compiled into a zero-libc Linux ELF64 that invokes `IO.bench_x86_tree` 5 times on silicon
      const driverPath = join(dir, "bench_tree_driver.disp")
      writeFileSync(
        driverPath,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/io.disp")}"`,
          ``,
          `raw let cat := {a, b} => raw_append(a, b)`,
          `raw let cyc_ok := {r} => if (r.fst == "Ok") { if (U64.lt_u(U64.zero, r.snd.snd)) { "1" } else { "0" } } else { "0" }`,
          `raw let val_or := {r, fallback} => if (r.fst == "Ok") { r.snd.fst } else { fallback }`,
          `raw let err_or := {r} => if (r.fst == "Err") { r.snd } else { "NO_ERR" }`,
          `// Deliberately sets ctx.status_out (offset 104 = 0x68) = 1; ret`,
          `raw let TRAP_X86 := [72, 199, 71, 104, 1, 0, 0, 0, 195]`,
          ``,
          `raw let bench_body := {c_u, tc_u, c_o, tc_o, c_n, tc_n} =>`,
          `	IO.bind(IO.bench_x86_tree(c_u, tc_u, ["disp-tree-abi"]), {r1} =>`,
          `	IO.bind(IO.bench_x86_tree(c_o, tc_o, ["disp-tree-abi"]), {r2} =>`,
          `	IO.bind(IO.bench_x86_tree(c_n, tc_n, [42]), {r3} =>`,
          `	IO.bind(IO.bench_x86_tree([], [], ["x"]), {r4} =>`,
          `	IO.bind(IO.bench_x86_tree(TRAP_X86, [], ["x"]), {r5} => {`,
          `		let s1 := cat("rev_u=", cat(val_or(r1, "ERR"), cat(";rev_u_cyc=", cyc_ok(r1))))`,
          `		let s2 := cat(";rev_o=", cat(val_or(r2, "ERR"), cat(";rev_o_cyc=", cyc_ok(r2))))`,
          `		let s3 := cat(";nat42=", cat(val_or(r3, "ERR"), cat(";nat42_cyc=", cyc_ok(r3))))`,
          `		let s4 := cat(";empty_err=", cat(err_or(r4), cat(";trap_err=", err_or(r5))))`,
          `		IO.bind(IO.print(cat(s1, cat(s2, cat(s3, s4)))), {_p} => IO.exit(0))`,
          `	})))))`,
          `raw bench_all := bench_body`,
          ``,
        ].join("\n"),
        "utf8",
      )

      const driverDecls = parseProgram(readFileSync(driverPath, "utf8"), driverPath, { session: s, raw: true })
      const benchAll = driverDecls.find(d => d.kind === "Def" && d.name === "bench_all")
      if (!benchAll || benchAll.kind !== "Def") throw new Error("missing bench_all")

      const elfDecls = parseProgram(
        `open use raw "${join(ROOT, "lib/prelude.disp")}"\nopen use raw "${join(ROOT, "lib/x86/elf64.disp")}"\n_emit_io := x86_emit_elf64_io\n`,
        join(dir, "_emit.disp"),
        { session: s },
      )
      const emitIo = elfDecls.find(d => d.kind === "Def" && d.name === "_emit_io")
      if (!emitIo || emitIo.kind !== "Def") throw new Error("missing x86_emit_elf64_io")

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

      let ioTree = benchAll.tree as unknown as number
      for (const a of [
        encodeBytes(revUnopt.bytes),
        encodeList(revUnopt.tconsts),
        encodeBytes(revOpt.bytes),
        encodeList(revOpt.tconsts),
        encodeBytes(natStr.bytes),
        encodeList(natStr.tconsts),
      ]) {
        ioTree = ws.apply(ioTree, a)
      }
      // 4-byte identity tree-ABI entry (`mov rax, [rsi]; ret`) returning `args[0] = ioTree`
      const idEntry = new Uint8Array([0x48, 0x8b, 0x06, 0xc3])
      let elfTree = ws.apply(emitIo.tree as unknown as number, encodeBytes(idEntry))
      elfTree = ws.apply(elfTree, encodeList([]))
      elfTree = ws.apply(elfTree, encodeList([ioTree]))
      const elfBytes = ws.x86DecodeDispBytes!(elfTree)

      const elfPath = join(dir, "bench_tree_elf")
      writeFileSync(elfPath, elfBytes)
      chmodSync(elfPath, 0o755)

      const run = spawnSync(elfPath, [], { encoding: "utf8", timeout: 15_000 })
      expect(run.error).toBeUndefined()
      expect(run.status, run.stderr).toBe(0)

      const kv = new Map<string, string>()
      for (const part of run.stdout.trim().split(";")) {
        const eq = part.indexOf("=")
        if (eq > 0) kv.set(part.slice(0, eq), part.slice(eq + 1))
      }
      expect(kv.get("rev_u")).toBe("iba-eert-psid")
      expect(kv.get("rev_u_cyc")).toBe("1")
      expect(kv.get("rev_o")).toBe("iba-eert-psid")
      expect(kv.get("rev_o_cyc")).toBe("1")
      expect(kv.get("nat42")).toBe("42")
      expect(kv.get("nat42_cyc")).toBe("1")
      expect(kv.get("empty_err")).toBe("empty")
      expect(kv.get("trap_err")).toBe("trap")

      console.log(
        `[disp-cli-x86] Test 3: standalone IO.bench_x86_tree ELF64 = ${elfBytes.length} B `
        + `(raw_rev unopt/opt + raw_nat_to_str[${natStr.tconsts.length} tconsts] + empty/trap)`,
      )
    } finally {
      compiler.dispose()
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120_000)

  it("4. content-hashed .disp-cache/x86-bootstrap/ delivers fast warm hits across fresh sessions", () => {
    if (!hasX86) return

    // Ensure caches are populated first
    const c0 = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    c0.dispose()
    const ws0 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      loadX86CertHarness(ws0, ROOT)
      loadNativeFrontend(ws0 as unknown as Session<Tree>, { accelerateWasm: false, accelerateX86: true })
    } finally {
      ws0.dispose()
    }

    // Measure fresh-session warm disk hits (bypass in-memory WeakMap via fresh sessions + clearNativeFrontendCache)
    clearNativeFrontendCache()

    const t0 = performance.now()
    const c1 = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    const compilerMs = performance.now() - t0
    c1.dispose()

    const ws1 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      const t1 = performance.now()
      loadX86CertHarness(ws1, ROOT)
      const certMs = performance.now() - t1

      const t2 = performance.now()
      const fe = loadNativeFrontend(ws1 as unknown as Session<Tree>, { accelerateWasm: false, accelerateX86: true })
      const feMs = performance.now() - t2
      expect(fe.accelerated.length).toBeGreaterThanOrEqual(8)

      // Cold takes 25-40s each; warm disk hits take ~10-100ms (generous CI ceiling prevents flake while catching regressions)
      expect(compilerMs).toBeLessThan(3000)
      expect(certMs).toBeLessThan(5000)
      expect(feMs).toBeLessThan(5000)

      console.log(
        `[disp-cli-x86] Test 4 warm disk hits: compiler=${compilerMs.toFixed(1)}ms, `
        + `certHarness=${certMs.toFixed(1)}ms, frontendX86=${feMs.toFixed(1)}ms`,
      )
    } finally {
      ws1.dispose()
    }
  }, 180_000)
})
