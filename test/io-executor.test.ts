/// End-to-end tests for Disp's General Cross-Platform IO-Supporting Executor (`src/io/`):
///   1. Cross-platform virtual path normalization & sandbox root enforcement (POSIX + Windows paths).
///   2. Capability-based sandboxing (`CapabilityGuardedHost` denying unauthorized FS/Env/Net/Rand ops).
///   3. Disp `lib/io.disp` algebraic-effect programs executing identically across:
///        - `MemoryIoHost` (deterministic browser-safe sandbox),
///        - `createNodeIoHost` (real OS filesystem & env in a sandboxed temp directory),
///        - `RecordingIoHost` → JSON → `ReplayIoHost` (zero-IO deterministic replay + divergence detection).
///   4. WebAssembly + WASI preview1 (`fd_write`, `clock_time_get`, `random_get`, `proc_exit`) and
///      `disp_io` modules executing via `executeWasmWithIo` against `MemoryIoHost` and record/replay.

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync, readFileSync } from "node:fs"
import { join } from "node:path"
import { tmpdir } from "node:os"
import { Readable, Writable } from "node:stream"
import { eagerBackend } from "../src/eval/eager.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { parseProgram } from "../src/compile.js"
import { elab } from "../src/elab/state.js"
import { treeToString } from "../src/elab/literals.js"
import {
  ALL_IO_CAPS,
  CapabilityGuardedHost,
  DEFAULT_STDIO_CAPS,
  IoCapabilityError,
  MemoryIoHost,
  RecordingIoHost,
  ReplayIoHost,
  executeDispEffTree,
  executeWasmWithIo,
  findMainDecl,
  isPathWithinRoots,
  normalizeVirtualPath,
} from "../src/io/index.js"
import { createNodeIoHost } from "../src/io/node.js"

// ─── Helper: build a minimal valid WASI preview1 `.wasm` binary ──────────────
// Imports:
//   0: wasi_snapshot_preview1.fd_write       (i32, i32, i32, i32) -> i32
//   1: wasi_snapshot_preview1.clock_time_get (i32, i64, i32) -> i32
//   2: wasi_snapshot_preview1.random_get     (i32, i32) -> i32
//   3: wasi_snapshot_preview1.proc_exit      (i32) -> ()
// Exports: memory (1 page), _start () -> ()
// Behavior:
//   - Writes "Hello WASI!\n" to stdout (fd=1) via fd_write
//   - Reads wall-clock time into mem[32..40] via clock_time_get(0, 0, 32)
//   - Reads 8 random bytes into mem[40..48] via random_get(40, 8)
//   - Exits cleanly with code 42 via proc_exit(42)

function uleb(n: number): number[] {
  const out: number[] = []
  let v = n >>> 0
  do {
    let b = v & 0x7f
    v >>>= 7
    if (v !== 0) b |= 0x80
    out.push(b)
  } while (v !== 0)
  return out
}

function sleb(n: number): number[] {
  const out: number[] = []
  let v = n | 0
  for (;;) {
    const b = v & 0x7f
    v >>= 7
    const done = (v === 0 && (b & 0x40) === 0) || (v === -1 && (b & 0x40) !== 0)
    out.push(done ? b : b | 0x80)
    if (done) break
  }
  return out
}

function encStr(s: string): number[] {
  const bytes = Array.from(new TextEncoder().encode(s))
  return [...uleb(bytes.length), ...bytes]
}

function section(id: number, body: number[]): number[] {
  return [id, ...uleb(body.length), ...body]
}

function buildTestWasiModule(): Uint8Array {
  const I32 = 0x7f
  const I64 = 0x7e
  // Type section:
  //   0: (i32, i32, i32, i32) -> i32
  //   1: (i32, i64, i32) -> i32
  //   2: (i32, i32) -> i32
  //   3: (i32) -> ()
  //   4: () -> ()
  const typeSec = section(1, [
    5,
    0x60, 4, I32, I32, I32, I32, 1, I32,
    0x60, 3, I32, I64, I32, 1, I32,
    0x60, 2, I32, I32, 1, I32,
    0x60, 1, I32, 0,
    0x60, 0, 0,
  ])

  const modName = "wasi_snapshot_preview1"
  const importSec = section(2, [
    4,
    ...encStr(modName), ...encStr("fd_write"), 0x00, 0,
    ...encStr(modName), ...encStr("clock_time_get"), 0x00, 1,
    ...encStr(modName), ...encStr("random_get"), 0x00, 2,
    ...encStr(modName), ...encStr("proc_exit"), 0x00, 3,
  ])

  // Function section: 1 local function (_start) of type 4
  const funcSec = section(3, [1, 4])
  // Memory section: 1 memory, min=1 page
  const memSec = section(5, [1, 0x00, 1])
  // Export section: memory (mem 0), _start (func 4)
  const expSec = section(7, [
    2,
    ...encStr("memory"), 0x02, 0,
    ...encStr("_start"), 0x00, 4,
  ])

  // Code section for _start:
  const body = [
    0, // 0 local decls
    // fd_write(1, 0, 1, 16) -> drop
    0x41, ...sleb(1),
    0x41, ...sleb(0),
    0x41, ...sleb(1),
    0x41, ...sleb(16),
    0x10, 0,
    0x1a,
    // clock_time_get(0, 0n, 32) -> drop
    0x41, ...sleb(0),
    0x42, 0,
    0x41, ...sleb(32),
    0x10, 1,
    0x1a,
    // random_get(40, 8) -> drop
    0x41, ...sleb(40),
    0x41, ...sleb(8),
    0x10, 2,
    0x1a,
    // proc_exit(42)
    0x41, ...sleb(42),
    0x10, 3,
    0x0b,
  ]
  const codeSec = section(10, [1, ...uleb(body.length), ...body])

  // Data section:
  //   seg 0 at offset 0: iovec { ptr=64 (u32le), len=12 (u32le) }
  //   seg 1 at offset 64: "Hello WASI!\n" (12 bytes)
  const msgBytes = Array.from(new TextEncoder().encode("Hello WASI!\n"))
  const iovBytes = [64, 0, 0, 0, msgBytes.length, 0, 0, 0]
  const dataSec = section(11, [
    2,
    0, 0x41, ...sleb(0), 0x0b, ...uleb(iovBytes.length), ...iovBytes,
    0, 0x41, ...sleb(64), 0x0b, ...uleb(msgBytes.length), ...msgBytes,
  ])

  return new Uint8Array([
    0x00, 0x61, 0x73, 0x6d,
    0x01, 0x00, 0x00, 0x00,
    ...typeSec,
    ...importSec,
    ...funcSec,
    ...memSec,
    ...expSec,
    ...codeSec,
    ...dataSec,
  ])
}

// ─── Helper: build a Disp program using `lib/io.disp` ────────────────────────

function elaborateDispIoProgram(source: string) {
  const session = eagerBackend.createSession()
  const prevCs = elab.cs
  elab.cs = session
  try {
    const decls = parseProgram(source, join(process.cwd(), "test-io-inline.disp"))
    const main = findMainDecl(decls)
    if (!main) throw new Error("expected `main` in test program")
    return { session, decls, main }
  } finally {
    elab.cs = prevCs
  }
}

describe("cross-platform IO executor (src/io/)", () => {
  let tmpDir: string

  beforeAll(() => {
    tmpDir = mkdtempSync(join(tmpdir(), "disp-io-exec-test-"))
  })

  afterAll(() => {
    if (tmpDir) rmSync(tmpDir, { recursive: true, force: true })
  })

  it("normalizes POSIX and Windows paths and blocks sandbox root escapes", () => {
    expect(normalizeVirtualPath("/a/b/../c/./d.txt")).toBe("/a/c/d.txt")
    expect(normalizeVirtualPath("C:\\Users\\alice\\..\\bob\\file.txt")).toBe("/C:/Users/bob/file.txt")
    expect(normalizeVirtualPath("../../etc/passwd")).toBe("../../etc/passwd")
    expect(normalizeVirtualPath("/../../etc/passwd")).toBe("/etc/passwd")

    expect(isPathWithinRoots("/sandbox/sub/a.txt", ["/sandbox"])).toBe(true)
    expect(isPathWithinRoots("/sandbox", ["/sandbox"])).toBe(true)
    expect(isPathWithinRoots("/sandbox-evil/a.txt", ["/sandbox"])).toBe(false)
    expect(isPathWithinRoots("/sandbox/../etc/passwd", ["/sandbox"])).toBe(false)
    expect(isPathWithinRoots("C:\\work\\proj\\a.txt", ["C:/work"])).toBe(true)
    expect(isPathWithinRoots("C:\\work\\..\\secret.txt", ["C:/work"])).toBe(false)
  })

  it("enforces fine-grained capabilities via CapabilityGuardedHost", async () => {
    const inner = new MemoryIoHost({
      cwd: "/app",
      files: { "/app/allowed.txt": "ok", "/etc/secret.txt": "nope" },
      env: { PUBLIC_VAR: "yes", SECRET_KEY: "hidden" },
      httpTable: { "https://example.com/ok": "hello", "https://evil.test/x": "bad" },
    })

    // Default stdio-only denies FS, Env, Rand, Net
    const stdioOnly = new CapabilityGuardedHost(inner, DEFAULT_STDIO_CAPS)
    await stdioOnly.print("hi")
    expect(inner.stdoutText).toBe("hi\n")
    await expect(stdioOnly.readFile("/app/allowed.txt")).rejects.toThrow(IoCapabilityError)
    await expect(stdioOnly.writeFile("/app/out.txt", "x")).rejects.toThrow(IoCapabilityError)
    await expect(stdioOnly.getEnv("PUBLIC_VAR")).rejects.toThrow(IoCapabilityError)
    await expect(stdioOnly.randomU64()).rejects.toThrow(IoCapabilityError)
    await expect(stdioOnly.httpGet("https://example.com/ok")).rejects.toThrow(IoCapabilityError)

    // Scoped capabilities allow only listed roots, env keys, and HTTP hosts
    const scoped = new CapabilityGuardedHost(inner, {
      ...DEFAULT_STDIO_CAPS,
      fs: { readRoots: ["/app"], writeRoots: ["/app"] },
      env: { allowVars: ["PUBLIC_VAR"] },
      net: { allowHosts: ["example.com"] },
      rand: { allowRandom: true },
    })
    expect(await scoped.readFile("/app/allowed.txt")).toBe("ok")
    await expect(scoped.readFile("/etc/secret.txt")).rejects.toThrow(IoCapabilityError)
    await expect(scoped.readFile("/app/../etc/secret.txt")).rejects.toThrow(IoCapabilityError)
    expect(await scoped.getEnv("PUBLIC_VAR")).toBe("yes")
    await expect(scoped.getEnv("SECRET_KEY")).rejects.toThrow(IoCapabilityError)
    expect((await scoped.httpGet("https://example.com/ok")).body).toBe("hello")
    await expect(scoped.httpGet("https://evil.test/x")).rejects.toThrow(IoCapabilityError)
    expect(typeof (await scoped.randomU64())).toBe("bigint")
  })

  it("executes a Disp lib/io.disp program identically on MemoryIoHost, NodeIoHost, and Recording/Replay", async () => {
    const filePath = join(tmpDir, "greeting.txt")
    const src = `
raw open use raw "lib/io.disp"

raw main :=
  IO.bind(IO.read_line, {name} =>
  IO.bind(IO.write_file(${JSON.stringify(filePath)}, name), {_w} =>
  IO.bind(IO.read_file(${JSON.stringify(filePath)}, ), {res} =>
  IO.bind(IO.now_ms, {ts} =>
  IO.bind(IO.random_u64, {rnd} =>
  IO.bind(IO.platform, {plat} =>
  IO.bind(IO.print(name), {_p1} =>
  IO.bind(IO.print(ts), {_p2} =>
  IO.bind(IO.print(rnd), {_p3} =>
  IO.bind(IO.print(plat), {_p4} =>
  IO.pure(name)))))))))))
`
    // Fix trailing comma in `IO.read_file(...)`
    const cleanSrc = src.replace(`(${JSON.stringify(filePath)}, )`, `(${JSON.stringify(filePath)})`)
    const { session, main } = elaborateDispIoProgram(cleanSrc)

    // 1. Run against deterministic MemoryIoHost wrapped in RecordingIoHost
    const mem = new MemoryIoHost({
      platformName: "browser",
      stdinLines: ["Disp Cross-Platform"],
      nowMs: 1_700_000_012_345,
      seed: 0x123456789abcdef0n,
    })
    const rec = new RecordingIoHost(mem)
    const rMem = await executeDispEffTree(session, main.tree, rec, { checkClosed: false })

    expect(rMem.exitCode).toBe(0)
    expect(rMem.performed).toBe(10)
    expect(treeToString(rMem.exit)).toBe("Disp Cross-Platform")
    expect(await mem.readFile(filePath)).toBe("Disp Cross-Platform")
    const lines = mem.stdoutText.trim().split("\n")
    expect(lines[0]).toBe("Disp Cross-Platform")
    expect(lines[1]).toBe("1700000012345")
    expect(lines[2]).toMatch(/^\d+$/)
    expect(lines[3]).toBe("browser")

    // 2. Round-trip the recorded JSON trace through ReplayIoHost (ZERO real IO!)
    const serialized = JSON.stringify(rec.trace)
    const replay = new ReplayIoHost(JSON.parse(serialized), "browser")
    const rReplay = await executeDispEffTree(session, main.tree, replay, { checkClosed: false })
    expect(rReplay.exitCode).toBe(0)
    expect(rReplay.performed).toBe(10)
    expect(treeToString(rReplay.exit)).toBe("Disp Cross-Platform")
    expect(replay.remaining).toBe(0)

    // 3. Divergence detection: replay rejects a program that tries a different sequence of ops
    const otherSrc = `
raw open use raw "lib/io.disp"
raw main := IO.print("diverged")
`
    const { session: s2, main: m2 } = elaborateDispIoProgram(otherSrc)
    const replayDiv = new ReplayIoHost(JSON.parse(serialized), "browser")
    await expect(executeDispEffTree(s2, m2.tree, replayDiv, { checkClosed: false })).rejects.toThrow(/divergence/i)

    // 4. Run the EXACT SAME Disp program on real OS filesystem via createNodeIoHost (sandboxed to tmpDir!)
    const nodeOut: string[] = []
    const outStream = new Writable({
      write(chunk, _enc, cb) {
        nodeOut.push(Buffer.isBuffer(chunk) ? chunk.toString("utf8") : String(chunk))
        cb()
      },
    })
    const nodeHost = createNodeIoHost(
      { ...ALL_IO_CAPS, fs: { readRoots: [tmpDir], writeRoots: [tmpDir] } },
      {
        stdin: Readable.from(["Real OS Host\n"]),
        stdout: outStream,
      },
    )
    const rNode = await executeDispEffTree(session, main.tree, nodeHost, { checkClosed: false })
    expect(rNode.exitCode).toBe(0)
    expect(treeToString(rNode.exit)).toBe("Real OS Host")
    expect(readFileSync(filePath, "utf8")).toBe("Real OS Host")
    expect(nodeOut.join("")).toContain("Real OS Host")
    expect(nodeOut.join("")).toContain(process.platform)
  })

  it("handles Proc/exit cleanly without terminating the host process", async () => {
    const src = `
raw open use raw "lib/io.disp"
raw main :=
  IO.bind(IO.print("before exit"), {_} =>
  IO.bind(IO.exit("7"), {_} =>
  IO.print("never reached")))
`
    const { session, main } = elaborateDispIoProgram(src)
    const mem = new MemoryIoHost()
    const res = await executeDispEffTree(session, main.tree, mem, { checkClosed: false })
    expect(res.exitCode).toBe(7)
    expect(res.performed).toBe(2)
    expect(mem.stdoutText).toBe("before exit\n")
  })

  it("executes a real WASI preview1 .wasm binary against MemoryIoHost and Recording/Replay", async () => {
    const wasm = buildTestWasiModule()
    const mem = new MemoryIoHost({
      nowMs: 1_712_345_678_901,
      seed: 0xdeadbeefcafebaben,
    })
    const rec = new RecordingIoHost(mem)
    const res = await executeWasmWithIo(wasm, rec)

    expect(res.exitCode).toBe(42)
    expect(mem.stdoutText).toBe("Hello WASI!\n")

    // Verify wall clock and deterministic PRNG bytes written directly into Wasm linear memory
    const memExport = res.exports.memory as WebAssembly.Memory
    const dv = new DataView(memExport.buffer)
    expect(dv.getBigUint64(32, true)).toBe(1_712_345_678_901n * 1_000_000n)
    const rndVal = dv.getBigUint64(40, true)
    expect(rndVal).not.toBe(0n)

    // Replay the exact WASI execution trace offline and verify identical linear memory + exitCode!
    const replay = new ReplayIoHost(JSON.parse(JSON.stringify(rec.trace)), "memory")
    const resReplay = await executeWasmWithIo(wasm, replay)
    expect(resReplay.exitCode).toBe(42)
    const dv2 = new DataView((resReplay.exports.memory as WebAssembly.Memory).buffer)
    expect(dv2.getBigUint64(32, true)).toBe(1_712_345_678_901n * 1_000_000n)
    expect(dv2.getBigUint64(40, true)).toBe(rndVal)
    expect(replay.remaining).toBe(0)
  })

  it("evaluates Disp IO effects purely inside Disp via IO.run_sandbox (custom effect evaluator, zero host IO)", () => {
    const src = `
raw open use raw "lib/prelude.disp"
raw open use raw "lib/io.disp"
raw open use raw "lib/list.disp"

raw let prog :=
  IO.bind(IO.read_line, {name} =>
  IO.bind(IO.write_file("/virtual/msg.txt", name), {_w} =>
  IO.bind(IO.read_file("/virtual/msg.txt"), {res} =>
  IO.bind(IO.print(name), {_p1} =>
  IO.bind(IO.platform, {plat} =>
  IO.bind(IO.print(plat), {_p2} =>
  IO.pure(res.snd)))))))

raw let st0 := IO.sandbox_state(cons("Pure Disp Effect", nil), nil, nil, "1700000000000")
raw main := IO.run_sandbox(st0, prog)
`
    const { session, main } = elaborateDispIoProgram(src)
    const prevCs = elab.cs
    elab.cs = session
    try {
      const top = session.classify!(main.tree)
      expect(top.tag).toBe("fork")
      if (top.tag === "fork") {
        expect(treeToString(top.left)).toBe("Pure Disp Effect")
        const statePair = session.classify!(top.right)
        expect(statePair.tag).toBe("fork")
        if (statePair.tag === "fork") {
          // stdout list: ["Pure Disp Effect", "disp-sandbox"]
          const l1 = session.classify!(statePair.left)
          expect(l1.tag).toBe("fork")
          if (l1.tag === "fork") {
            expect(treeToString(l1.left)).toBe("Pure Disp Effect")
            const l2 = session.classify!(l1.right)
            expect(l2.tag).toBe("fork")
            if (l2.tag === "fork") {
              expect(treeToString(l2.left)).toBe("disp-sandbox")
            }
          }
        }
      }
    } finally {
      elab.cs = prevCs
    }
  })

  it.skipIf(!wasmEvalAvailable())(
    "executes Disp lib/io.disp natively in Rust Arena (wasmExecDispIoMemory + wasmExecDispIoOs + record/replay)",
    () => {
      const session = wasmEvalBackend.createSession()
      const filePath = join(tmpDir, "rust-native-io.txt")
      const src = `
raw open use raw "lib/io.disp"

raw main :=
  IO.bind(IO.read_line, {line} =>
  IO.bind(IO.write_file(${JSON.stringify(filePath)}, line), {_w} =>
  IO.bind(IO.print(line), {_p} =>
  IO.pure(line))))
`
      const prevCs = elab.cs
      elab.cs = session as unknown as typeof elab.cs
      try {
        const decls = parseProgram(src, join(process.cwd(), "test-rust-io-inline.disp"), {
          session: session as unknown as typeof elab.cs,
        })
        const main = findMainDecl(decls)
        expect(main).toBeDefined()
        const root = main!.tree as unknown as number

        // 1. Capability denial in Rust (default stdio-only forbids FS/write_file)
        expect(() =>
          session.wasmExecDispIoMemory!(root, { stdinLines: ["Rust Native IO"] }),
        ).toThrow(/capability denied/i)

        // 2. Scoped write root succeeds in Rust MemoryIoHost + records trace
        const rMem = session.wasmExecDispIoMemory!(root, {
          stdinLines: ["Rust Native IO"],
          fsWriteRoots: [tmpDir],
          recordTrace: true,
        })!
        expect(rMem.exitCode).toBe(0)
        expect(rMem.performed).toBe(3)
        expect(rMem.stdout).toBe("Rust Native IO\n")
        expect(rMem.trace.length).toBe(3)

        // 3. Offline replay directly inside Rust ReplayIoHost
        const rRep = session.wasmExecDispIoMemory!(root, { replayTrace: rMem.trace })!
        expect(rRep.exitCode).toBe(0)
        expect(rRep.performed).toBe(3)
        expect(rRep.exitTree).toBe(rMem.exitTree)

        // 4. Native Rust OsIoHost writes real file sandboxed to tmpDir
        const rOs = session.wasmExecDispIoOs!(root, {
          stdinLines: ["Rust Real OS File"],
          fsWriteRoots: [tmpDir],
          captureStdio: true,
        })!
        expect(rOs.exitCode).toBe(0)
        expect(rOs.stdout).toBe("Rust Real OS File\n")
        expect(readFileSync(filePath, "utf8")).toBe("Rust Real OS File")
      } finally {
        elab.cs = prevCs
        session.dispose()
      }
    },
  )

  it("enforces Proc/exec allowlists and supports FS/rename + Proc/exec across Memory, Node, and Recording/Replay", async () => {
    const src = `
raw open use raw "lib/prelude.disp"
raw open use raw "lib/io.disp"

raw main :=
  IO.bind(IO.write_file("stage.tmp", "atomic-v1"), {_w} =>
  IO.bind(IO.rename("stage.tmp", "stage.final"), {_rn} =>
  IO.bind(IO.read_file("stage.final"), {rf} =>
  IO.bind(IO.exec("mock-llm", ["--mode", "disp"], "optimize"), {ex} =>
  IO.pure(pair(rf, ex))))))
`
    const s = eagerBackend.createSession()
    const prevCs = elab.cs
    elab.cs = s
    try {
      const decls = parseProgram(src, join(process.cwd(), "test-proc-exec-inline.disp"), { session: s })
      const main = findMainDecl(decls)!

      // 1. Default stdio-only capabilities deny FS/write_file and Proc/exec
      const deniedHost = new CapabilityGuardedHost(
        new MemoryIoHost({ cwd: "/work", execHandler: () => ({ exitCode: 0, stdout: "ok", stderr: "" }) }),
        { ...DEFAULT_STDIO_CAPS, fs: { allowAllRead: true, allowAllWrite: true } },
      )
      await expect(executeDispEffTree(s, main.tree, deniedHost, { checkClosed: false })).rejects.toThrow(
        IoCapabilityError,
      )

      // 2. Allowlist denies mismatched command name
      const wrongCmdHost = new CapabilityGuardedHost(
        new MemoryIoHost({ cwd: "/work", execHandler: () => ({ exitCode: 0, stdout: "ok", stderr: "" }) }),
        { ...DEFAULT_STDIO_CAPS, fs: { allowAllRead: true, allowAllWrite: true }, proc: { allowCommands: ["claude"] } },
      )
      await expect(executeDispEffTree(s, main.tree, wrongCmdHost, { checkClosed: false })).rejects.toThrow(
        IoCapabilityError,
      )

      // 3. Explicit allowlist succeeds + records deterministic trace + replays with zero real exec calls
      let execCalls = 0
      const mem = new MemoryIoHost({
        cwd: "/work",
        execHandler: (cmd, args, stdin) => {
          execCalls++
          return { exitCode: 0, stdout: `${cmd}:${args.join(",")}:${stdin}`, stderr: "" }
        },
      })
      const guarded = new CapabilityGuardedHost(mem, {
        ...DEFAULT_STDIO_CAPS,
        fs: { allowAllRead: true, allowAllWrite: true },
        proc: { allowCommands: ["mock-llm"] },
      })
      const rec = new RecordingIoHost(guarded)
      const r1 = await executeDispEffTree(s, main.tree, rec, { checkClosed: false })
      expect(r1.exitCode).toBe(0)
      expect(execCalls).toBe(1)
      expect(await mem.readFile("stage.final")).toBe("atomic-v1")
      expect(await mem.exists("stage.tmp")).toBe(false)

      const traceJson = JSON.stringify(rec.trace)
      const replay = new ReplayIoHost(JSON.parse(traceJson))
      const r2 = await executeDispEffTree(s, main.tree, replay, { checkClosed: false })
      expect(r2.exitCode).toBe(0)
      expect(execCalls).toBe(1) // zero real calls during replay
      expect(s.equal!(r1.exit, r2.exit)).toBe(true)

      // 4. Real NodeIoHost subprocess execution + relative-path sandboxed rename inside tmpDir
      const nodeSrc = `
raw open use raw "lib/io.disp"

raw main :=
  IO.bind(IO.write_file("sub/real.tmp", "hello-node"), {_w} =>
  IO.bind(IO.rename("sub/real.tmp", "sub/real.txt"), {_rn} =>
  IO.bind(IO.exec("cat", [], "echo-via-stdin"), {ex} =>
  IO.pure(ex))))
`
      const nodeDecls = parseProgram(nodeSrc, join(process.cwd(), "test-node-exec-inline.disp"), { session: s })
      const nodeMain = findMainDecl(nodeDecls)!
      const nodeHost = createNodeIoHost(
        {
          ...DEFAULT_STDIO_CAPS,
          fs: { readRoots: ["sub"], writeRoots: ["sub"] },
          proc: { allowCommands: ["cat"] },
        },
        { cwd: tmpDir },
      )
      const rn = await executeDispEffTree(s, nodeMain.tree, nodeHost, { checkClosed: false })
      expect(rn.exitCode).toBe(0)
      expect(readFileSync(join(tmpDir, "sub", "real.txt"), "utf8")).toBe("hello-node")
      await expect(nodeHost.writeFile("../escape.txt", "no")).rejects.toThrow(IoCapabilityError)
      const okPair = s.classify!(rn.exit)
      expect(okPair.tag).toBe("fork")
      if (okPair.tag === "fork") {
        expect(treeToString(okPair.left)).toBe("Ok")
        const inner = s.classify!(okPair.right)
        expect(inner.tag).toBe("fork")
        if (inner.tag === "fork") {
          const ioOut = s.classify!(inner.right)
          expect(ioOut.tag).toBe("fork")
          if (ioOut.tag === "fork") expect(treeToString(ioOut.left)).toBe("echo-via-stdin")
        }
      }
    } finally {
      elab.cs = prevCs
    }
  })

  it.skipIf(process.platform === "win32")("NodeIoHost.exec kills grandchild process groups on timeout without hanging on open stdout", async () => {
    const pidFile = join(tmpDir, "grandchild.pid")
    const host = createNodeIoHost(
      { ...DEFAULT_STDIO_CAPS, proc: { allowCommands: ["sh"] } },
      { cwd: tmpDir, execTimeoutMs: 250 },
    )
    const t0 = performance.now()
    await expect(
      host.exec!("sh", ["-c", `sleep 30 & echo $! > ${JSON.stringify(pidFile)}; wait`], ""),
    ).rejects.toThrow(/proc\.exec timed out after 250ms/)
    const elapsedMs = performance.now() - t0
    expect(elapsedMs).toBeLessThan(3000)

    const rawPid = readFileSync(pidFile, "utf8").trim()
    const grandPid = Number(rawPid)
    expect(Number.isInteger(grandPid) && grandPid > 0).toBe(true)
    // Process group SIGKILL must have terminated the grandchild `sleep 30` (poll briefly for kernel reap)
    let alive = true
    for (let i = 0; i < 20; i++) {
      try {
        process.kill(grandPid, 0)
        await new Promise<void>(r => setTimeout(r, 25))
      } catch {
        alive = false
        break
      }
    }
    expect(alive).toBe(false)
  })
})
