import { execFileSync } from "node:child_process"
import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { decodePair, decodeStr, encodeList, encodeNat, encodeStr, loadNativeFrontend, runNativeFile } from "../src/frontend/native_driver.js"
import {
  IDENTITY_TREE_FN_BYTES,
  createX86Compiler,
  emitStandaloneElf64IoWithJit,
  loadX86CertHarness,
  loadX86Elf64Emitter,
} from "../src/x86/backend.js"
import { buildStandaloneMetaOptElf64 } from "../scripts/meta-opt-x86.js"

const ROOT = resolve(import.meta.dirname, "..")

function x86LinuxNativeAvailable(): boolean {
  if (process.platform !== "linux" || process.arch !== "x64") return false
  if (!wasmEvalAvailable()) return false
  const s = wasmEvalBackend.createSession()
  try {
    return Boolean(s.x86Supported?.())
  } finally {
    s.dispose()
  }
}

function encodeBytesList(ws: ReturnType<typeof wasmEvalBackend.createSession>, bytes: Uint8Array): number {
  const leaf = ws.leaf()
  const natTbl = new Int32Array(256)
  natTbl[0] = leaf
  for (let i = 1; i < 256; i++) natTbl[i] = ws.fork(leaf, natTbl[i - 1]!)
  let acc = leaf
  for (let i = bytes.length - 1; i >= 0; i--) acc = ws.fork(natTbl[bytes[i]!]!, acc)
  return acc
}

describe.skipIf(!x86LinuxNativeAvailable())("Stage 4: Zero-Host Standalone Linux ELF64 Meta-Optimizer", () => {
  it("1. standalone ELF64 syscalls (mkdir/rename/list_dir/remove/env/exec), CallMemo DP, linmem, and bit-for-bit io_jit parity", () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-stage4-sys-"))
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    const compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      const elfEmitter = loadX86Elf64Emitter(ws, ROOT)

      // Compile `dp_dag` (opt vs memo) + `uf_find` (linmem) to test `CallMemo` & `linmem` in standalone `IO.bench_x86_tree`
      const benchFile = join(tmpDir, "bench_kernels.disp")
      writeFileSync(
        benchFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw rec dp_dag := {n} =>`,
          `  if (is_zero(n)) { 1 }`,
          `  else if (is_zero(nat_pred(n))) { 0 }`,
          `  else { pair(dp_dag(nat_pred(n)), dp_dag(nat_pred(nat_pred(n)))) }`,
        ].join("\n") + "\n",
      )
      const benchMod = runNativeFile(fe, benchFile, { raw: true })
      const dpExt = compiler.extractFromModArt(ws, benchMod.art as unknown as number, "dp_dag")
      expect(dpExt.ok).toBe(true)
      if (!dpExt.ok) return
      const dpOpt = compiler.compileFoModHandle(ws, dpExt.optFoModH, { optimize: true, memo: false })
      const dpMemo = compiler.compileFoModHandle(ws, dpExt.optFoModH, { optimize: true, memo: true })

      // Also extract & linmem-lower `uf_find` from `lib/search/egraph.disp` (`lowerLinmemModFn` returns `Option(FoMod)`)
      const egMod = runNativeFile(fe, join(ROOT, "lib/search/egraph.disp"), { raw: true })
      const ufExt = compiler.extractFromModArt(ws, egMod.art as unknown as number, "uf_find")
      expect(ufExt.ok).toBe(true)
      if (!ufExt.ok) return
      const ufLinOpt = ws.apply(harness.lowerLinmemModFn, ufExt.optFoModH)
      const [lmTagH, ufLinModH] = decodePair(s, ufLinOpt as unknown as Tree)
      expect(decodeStr(s, lmTagH)).toBe("Some")
      const ufArt = compiler.compileFoModHandle(ws, ufLinModH as unknown as number, { optimize: true, memWords: 256 })

      // Build a pure-Disp `lib/io.disp` test program exercising every Stage 4 syscall & runtime op
      const decls = parseProgram(
        [
          `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `open use raw "${join(ROOT, "lib/list.disp")}"`,
          `open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
          `open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
          `open use raw "${join(ROOT, "lib/io.disp")}"`,
          `open use raw "${join(ROOT, "lib/flywheel/meta_driver.disp")}"`,
          `raw let eff_bind := IO.bind`,
          `raw let rec list_has := {xs, want} =>`,
          `  if (xs.is_nil) { false } else if (xs.head == want) { true } else { list_has(xs.tail, want) }`,
          `raw prog := {bundle} => {`,
          `  let (dir, (dp_opt_b, (dp_opt_tc, (dp_memo_b, (dp_memo_tc, (uf_b, (uf_tc, (uf_arg0, uf_arg1)))))))) := bundle`,
          `  let sub := raw_str_concat([dir, "/nested/sub"])`,
          `  mk1 <- IO.mkdir(sub)`,
          `  mk2 <- IO.mkdir(sub)`, // idempotent -EEXIST check
          `  let f1 := raw_str_concat([sub, "/a.tmp"])`,
          `  let f2 := raw_str_concat([sub, "/b.txt"])`,
          `  _ <- IO.write_file(f1, "atomic-payload-42")`,
          `  rn <- IO.rename(f1, f2)`,
          `  ex1 <- IO.exists(f1)`,
          `  ex2 <- IO.exists(f2)`,
          `  rd <- IO.read_file(f2)`,
          `  ld <- IO.list_dir(sub)`,
          `  rm1 <- IO.remove(f2)`,
          `  rm2 <- IO.remove(sub)`,
          `  ev1 <- IO.get_env("DISP_STAGE4_ENV")`,
          `  ev2 <- IO.get_env("DISP_STAGE4_DEFINITELY_UNSET_999")`,
          `  ex_res <- IO.exec("sh", ["-c", "cat; echo ERR_LINE >&2; exit 7"], "hello-stdin")`,
          `  r_opt <- IO.bench_x86_tree(dp_opt_b, dp_opt_tc, [16])`,
          `  r_memo <- IO.bench_x86_tree(dp_memo_b, dp_memo_tc, [16])`,
          `  r_uf <- IO.bench_x86_tree(uf_b, uf_tc, [uf_arg0, uf_arg1])`,
          `  prof <- IO.read_profile`,
          `  let (ex_code, (ex_out, ex_err)) := ex_res.snd`,
          `  let (opt_v, opt_cyc) := r_opt.snd`,
          `  let (memo_v, memo_cyc) := r_memo.snd`,
          `  let (uf_v, _) := r_uf.snd`,
          `  _ <- IO.print(raw_str_concat(["mk=", mk1.fst, "/", mk2.fst, " rn=", rn.fst, " ex=", if (ex1) { "1" } else { "0" }, "/", if (ex2) { "1" } else { "0" }]))`,
          `  _ <- IO.print(raw_str_concat(["rd=", rd.snd, " has_b=", if (list_has(ld.snd, "b.txt")) { "1" } else { "0" }, " rm=", rm1.fst, "/", rm2.fst]))`,
          `  _ <- IO.print(raw_str_concat(["env=", ev1.fst, ":", ev1.snd, "/", ev2.fst]))`,
          `  _ <- IO.print(raw_str_concat(["exec=", ex_res.fst, " code=", raw_nat_to_str(ex_code), " out=", ex_out, " err=", ex_err]))`,
          `  let dp_fast_10x := U64.lt_u(U64.mul(memo_cyc, U64.of_nat(10)), opt_cyc)`,
          `  let dp_pos := U64.lt_u(U64.of_nat(0), memo_cyc)`,
          `  _ <- IO.print(raw_str_concat(["dp_eq=", if (opt_v == memo_v) { "1" } else { "0" }, " dp_fast_10x=", if (dp_fast_10x) { "1" } else { "0" }, " dp_pos=", if (dp_pos) { "1" } else { "0" }, " opt_cyc=", meta_u64_to_str(opt_cyc), " memo_cyc=", meta_u64_to_str(memo_cyc)]))`,
          `  _ <- IO.print(raw_str_concat(["uf_ok=", r_uf.fst, " uf_res=", raw_nat_to_str(uf_v), " prof_nil=", if (prof.is_nil) { "1" } else { "0" }]))`,
          `  IO.pure(pair(t, t))`,
          `}`,
        ].join("\n") + "\n",
        join(ROOT, "_stage4_sys_prog.disp"),
        { session: s },
      )
      const progFn = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === "prog")!.tree

      // Build UF parent assoc-list `[(0,1), (1,2), (2,3)]` and query `uf_find(tbl, 0) -> 3`
      const ufTbl = encodeList(s, [
        ws.fork(encodeNat(s, 0) as unknown as number, encodeNat(s, 1) as unknown as number) as unknown as Tree,
        ws.fork(encodeNat(s, 1) as unknown as number, encodeNat(s, 2) as unknown as number) as unknown as Tree,
        ws.fork(encodeNat(s, 2) as unknown as number, encodeNat(s, 3) as unknown as number) as unknown as Tree,
      ])
      const ufArg1 = encodeNat(s, 0)
      const bundle = ws.fork(
        encodeStr(s, tmpDir) as unknown as number,
        ws.fork(
          encodeBytesList(ws, dpOpt.bytes),
          ws.fork(
            encodeList(s, dpOpt.tconsts as unknown as Tree[]) as unknown as number,
            ws.fork(
              encodeBytesList(ws, dpMemo.bytes),
              ws.fork(
                encodeList(s, dpMemo.tconsts as unknown as Tree[]) as unknown as number,
                ws.fork(
                  encodeBytesList(ws, ufArt.bytes),
                  ws.fork(
                    encodeList(s, ufArt.tconsts as unknown as Tree[]) as unknown as number,
                    ws.fork(ufTbl as unknown as number, ufArg1 as unknown as number),
                  ),
                ),
              ),
            ),
          ),
        ),
      )
      const effTree = ws.apply(progFn as unknown as number, bundle)

      // Verify bit-for-bit parity between pure-Disp `x86_emit_elf64_io_jit` and `x86_emit_elf64_io_jit_split`
      const dummyCode = new Uint8Array([0x48, 0x8b, 0x06, 0xc3])
      const dummyFn = encodeStr(s, "__dummy_jit_fn") as unknown as number
      const pureLeaf = ws.fork(encodeStr(s, "Pure") as unknown as number, ws.leaf())
      const paritySplit = emitStandaloneElf64IoWithJit(ws, elfEmitter, {
        fnBytes: IDENTITY_TREE_FN_BYTES,
        tconsts: [],
        args: [pureLeaf],
        jitViews: [{ name: "dummy", fnHandle: dummyFn, arity: 1, tconsts: [ws.leaf()], bytes: dummyCode }],
      })
      const oneSpec = ws.fork(
        dummyFn,
        ws.fork(
          encodeNat(s, 1) as unknown as number,
          ws.fork(encodeList(s, [ws.leaf() as unknown as Tree]) as unknown as number, encodeBytesList(ws, dummyCode)),
        ),
      )
      let directRes = ws.apply(elfEmitter.emitIoJit, encodeBytesList(ws, IDENTITY_TREE_FN_BYTES))
      directRes = ws.apply(directRes, ws.leaf())
      directRes = ws.apply(directRes, ws.fork(pureLeaf, ws.leaf()))
      directRes = ws.apply(directRes, ws.fork(oneSpec, ws.leaf()))
      const parityDirect = ws.x86DecodeDispBytes!(directRes)
      expect(Buffer.compare(paritySplit, parityDirect)).toBe(0)

      const elfSplit = emitStandaloneElf64IoWithJit(ws, elfEmitter, {
        fnBytes: IDENTITY_TREE_FN_BYTES,
        tconsts: [],
        args: [effTree],
        jitViews: [{ name: "dummy", fnHandle: dummyFn, arity: 1, tconsts: [ws.leaf()], bytes: dummyCode }],
      })

      const binPath = join(tmpDir, "stage4_syscalls")
      writeFileSync(binPath, elfSplit)
      chmodSync(binPath, 0o755)

      const stdout = execFileSync(binPath, [], {
        encoding: "utf8",
        env: { ...process.env, DISP_STAGE4_ENV: "ok-val-123" },
        timeout: 30_000,
      })

      expect(stdout).toContain("mk=Ok/Ok rn=Ok ex=0/1")
      expect(stdout).toContain("rd=atomic-payload-42 has_b=1 rm=Ok/Ok")
      expect(stdout).toContain("env=Some:ok-val-123/None")
      expect(stdout).toContain("exec=Ok code=7 out=hello-stdin err=ERR_LINE")
      expect(stdout).toContain("dp_eq=1 dp_fast_10x=1 dp_pos=1")
      expect(stdout).toContain("uf_ok=Ok uf_res=3 prof_nil=1")

      const m = /opt_cyc=(\S+) memo_cyc=(\S+)/.exec(stdout)
      expect(m).not.toBeNull()
      console.log(
        `[stage4-t1] standalone ELF64 (${elfSplit.length}B): all syscalls OK, CallMemo dp_dag(16) `
        + `${m![1]} -> ${m![2]} (>10x verified in U64), uf_find(linmem)=3`,
      )
    } finally {
      compiler.dispose()
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 120_000)

  it("2. standalone ELF64 APPLY_MEMO, multi-arity live IO.install_x86 hot-swap, and Cheney epoch GC under low threshold", () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-stage4-gc-"))
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    const compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const elfEmitter = loadX86Elf64Emitter(ws, ROOT)

      // Compile two targets (arity-1 `rev_fast` and arity-2 `add_fast`) to dynamically hot-swap via `IO.install_x86`
      const targetFile = join(tmpDir, "hotswap_targets.disp")
      writeFileSync(
        targetFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
          `raw rev_target := {xs} => raw_rev(xs)`,
          `raw rec add_target := {a, b} => if (is_zero(a)) { b } else { succ(add_target(nat_pred(a), b)) }`,
        ].join("\n") + "\n",
      )
      const tMod = runNativeFile(fe, targetFile, { raw: true })
      const revFnH = tMod.exports.get("rev_target") as unknown as number
      const addFnH = tMod.exports.get("add_target") as unknown as number
      const revExt = compiler.extractFromModArt(ws, tMod.art as unknown as number, "rev_target")
      const addExt = compiler.extractFromModArt(ws, tMod.art as unknown as number, "add_target")
      expect(revExt.ok && addExt.ok).toBe(true)
      if (!revExt.ok || !addExt.ok) return
      const revArt = compiler.compileFoModHandle(ws, revExt.optFoModH, { optimize: true })
      const addArt = compiler.compileFoModHandle(ws, addExt.optFoModH, { optimize: true })

      const decls = parseProgram(
        [
          `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
          `open use raw "${join(ROOT, "lib/io.disp")}"`,
          `raw let eff_bind := IO.bind`,
          // Exponential pure tree-calculus combinator: without APPLY_MEMO, n=22 explodes; with APPLY_MEMO it is O(n)!
          `raw rec fib_memo_test := {n} =>`,
          `  if (is_zero(n)) { 1 }`,
          `  else if (is_zero(nat_pred(n))) { 1 }`,
          `  else { pair(fib_memo_test(nat_pred(n)), fib_memo_test(nat_pred(nat_pred(n)))) }`,
          `raw let rec gc_stress_loop := {n, acc, rev_fn, add_fn, probe_path} =>`,
          `  if (is_zero(n)) { IO.pure(acc) }`,
          `  else {`,
          `    _ <- IO.exists(probe_path)`,
          `    let tmp := rev_fn("abcdefghijklmnopqrstuvwxyz0123456789")`,
          `    let ok_s := if (tmp == "9876543210zyxwvutsrqponmlkjihgfedcba") { 1 } else { 0 }`,
          `    gc_stress_loop(nat_pred(n), add_fn(acc, ok_s), rev_fn, add_fn, probe_path)`,
          `  }`,
          `raw prog := {bundle} => {`,
          `  let (rev_fn, (rev_b, (rev_tc, (add_fn, (add_b, (add_tc, probe_path)))))) := bundle`,
          `  let f22 := fib_memo_test(22)`,
          `  let f_ok := f22 == fib_memo_test(22)`,
          `  i1 <- IO.install_x86(rev_fn, rev_b, rev_tc, 1, "kernel-certified")`,
          `  i2 <- IO.install_x86(add_fn, add_b, add_tc, 2, "kernel-certified")`,
          `  let r_before := rev_fn("hello-jit")`,
          `  let a_before := add_fn(17, 25)`,
          `  acc <- gc_stress_loop(180, 0, rev_fn, add_fn, probe_path)`,
          `  let r_after := rev_fn("post-gc-ok")`,
          `  let a_after := add_fn(20, 22)`,
          `  _ <- IO.print(raw_str_concat(["memo_ok=", if (f_ok) { "1" } else { "0" }, " inst=", i1.fst, "/", i2.fst]))`,
          `  _ <- IO.print(raw_str_concat(["before=", r_before, ":", raw_nat_to_str(a_before)]))`,
          `  _ <- IO.print(raw_str_concat(["gc_acc=", raw_nat_to_str(acc), " after=", r_after, ":", raw_nat_to_str(a_after)]))`,
          `  IO.pure(pair(t, t))`,
          `}`,
        ].join("\n") + "\n",
        join(ROOT, "_stage4_gc_prog.disp"),
        { session: s },
      )
      const progFn = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === "prog")!.tree
      const bundle = ws.fork(
        revFnH,
        ws.fork(
          encodeBytesList(ws, revArt.bytes),
          ws.fork(
            encodeList(s, revArt.tconsts as unknown as Tree[]) as unknown as number,
            ws.fork(
              addFnH,
              ws.fork(
                encodeBytesList(ws, addArt.bytes),
                ws.fork(
                  encodeList(s, addArt.tconsts as unknown as Tree[]) as unknown as number,
                  encodeStr(s, join(tmpDir, "nonexistent")) as unknown as number,
                ),
              ),
            ),
          ),
        ),
      )
      const effTree = ws.apply(progFn as unknown as number, bundle)
      const elfBytes = emitStandaloneElf64IoWithJit(ws, elfEmitter, {
        fnBytes: IDENTITY_TREE_FN_BYTES,
        tconsts: [],
        args: [effTree],
        jitViews: [],
      })
      const binPath = join(tmpDir, "stage4_gc_jit")
      writeFileSync(binPath, elfBytes)
      chmodSync(binPath, 0o755)

      // Force aggressive Cheney epoch GC every 4,096 nodes across 180 allocating IO iterations!
      const t0 = performance.now()
      const stdout = execFileSync(binPath, [], {
        encoding: "utf8",
        env: { ...process.env, DISP_ELF_GC_THRESHOLD: "4096" },
        timeout: 30_000,
      })
      const runMs = Math.round(performance.now() - t0)

      expect(stdout).toContain("memo_ok=1 inst=Ok/Ok")
      expect(stdout).toContain("before=tij-olleh:42")
      expect(stdout).toContain("gc_acc=180 after=ko-cg-tsop:42")
      console.log(`[stage4-t2] standalone ELF64 APPLY_MEMO(fib 22) + live arity-1/2 JIT + 180x Cheney GC (thresh=4096): ${runMs}ms`)
    } finally {
      compiler.dispose()
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 120_000)

  it("3. zero-host graduation: standalone ELF64 binary runs unchanged Stage 1-3 meta_outer_loop with TV, silicon racing, mock LLM via SYS_execve, atomic spec_active.disp, and live hot-swap", () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-stage4-meta-"))
    const stateDir = join(tmpDir, "state")
    const elfPath = join(tmpDir, "disp-meta-opt")
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    const compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    try {
      const heldoutFile = join(tmpDir, "heldout_dp.disp")
      writeFileSync(
        heldoutFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw rec dp_dag_s4 := {n} =>`,
          `  if (is_zero(n)) { 1 }`,
          `  else if (is_zero(nat_pred(n))) { 0 }`,
          `  else { pair(dp_dag_s4(nat_pred(n)), dp_dag_s4(nat_pred(nat_pred(n)))) }`,
        ].join("\n") + "\n",
      )

      // Mock LLM script invoked via real Linux `SYS_fork`/`SYS_execve`/`SYS_pipe`/`SYS_wait4` inside the ELF64 binary:
      // verifies stdin prompt arrived over the Linux pipe and proposes a certified `+use_memo` + `self_mov_elim` Disp patch.
      const mockLlm = join(tmpDir, "mock-llm.sh")
      const promptLog = join(tmpDir, "prompt_seen.txt")
      writeFileSync(
        mockLlm,
        [
          "#!/bin/sh",
          `cat > ${JSON.stringify(promptLog)}`,
          "cat <<'EOF'",
          "```disp",
          'tactic_sched := ["base", "opt", "inline+opt", "egraph+opt"]',
          "use_memo := true",
          'enable_peep := "self_mov_elim"',
          "```",
          "EOF",
        ].join("\n") + "\n",
      )
      chmodSync(mockLlm, 0o755)

      const built = buildStandaloneMetaOptElf64({
        session: ws,
        compiler,
        outPath: elfPath,
        mode: "outer",
        initSpec: "minimal",
        stateDir,
        llmCmd: mockLlm,
        llmArgs: [],
        outerRounds: 1,
        requireCert: true,
        installLive: true,
        enableZeroLlmProposals: false, // force promotion strictly via the Linux SYS_execve LLM proposal!
        minImprovePct: 102,
        includePostProbes: true,
        trainTargets: [
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_len",
            raw: true,
            makeSamples: sess => [
              [encodeStr(sess as unknown as Session<Tree>, "abcde") as unknown as number],
            ],
          },
        ],
        heldoutTargets: [
          {
            filePath: heldoutFile,
            fnName: "dp_dag_s4",
            raw: true,
            weight: 2,
            makeSamples: sess => [
              [encodeNat(sess as unknown as Session<Tree>, 14) as unknown as number],
              [encodeNat(sess as unknown as Session<Tree>, 16) as unknown as number],
            ],
          },
        ],
        repoRoot: ROOT,
      })

      expect(existsSync(elfPath)).toBe(true)
      expect(built.elfBytes).toBeGreaterThan(1_000_000)
      expect(built.embeddedJitViews.length).toBeGreaterThanOrEqual(11)

      // Execute the standalone zero-libc Linux ELF64 executable directly — ZERO Node, ZERO Rust, ZERO Wasm!
      const t0 = performance.now()
      const stdout = execFileSync(elfPath, [], {
        encoding: "utf8",
        timeout: 90_000,
      })
      const runMs = Math.round(performance.now() - t0)

      expect(stdout).toContain("[standalone-elf64] start mode=outer")
      expect(stdout).toContain("PROMOTED(llm:spec_patch)")
      expect(stdout).toContain("[standalone-elf64] outer done promoted=1 rolled_back=0 llm_calls=1 installed=1 all_cert=true")
      expect(stdout).toContain("[standalone-elf64] live_call dp_dag_s4 parity=ok")
      expect(existsSync(promptLog)).toBe(true)
      expect(readFileSync(promptLog, "utf8")).toContain("Held-out incumbent:")

      // Atomic persistence written directly by Linux `SYS_mkdir` + `SYS_write` + `SYS_rename`
      const activePath = join(stateDir, "spec_active.disp")
      const r0MetaPath = join(stateDir, "outer_r0.meta")
      expect(existsSync(activePath)).toBe(true)
      expect(existsSync(r0MetaPath)).toBe(true)
      const activeText = readFileSync(activePath, "utf8")
      expect(activeText).toContain("spec_version := 1")
      expect(activeText).toContain("use_memo := true")
      expect(activeText).toContain("self_mov_elim")

      console.log(
        `[stage4-t3] zero-host standalone ELF64 meta-optimizer (${(built.elfBytes / 1024 / 1024).toFixed(2)} MB, `
        + `${built.embeddedJitViews.length} static @x86 views, build=${Math.round(built.buildMs)}ms, run=${runMs}ms):\n`
        + stdout.trim(),
      )
    } finally {
      compiler.dispose()
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 180_000)

  it("4. multi-target 4-fn standalone ELF64 outer loop (1GB arena + per-target GC yield + certified linmem uf_find) & runtime CLI flags without re-emitting", () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-stage4-multi-"))
    const stateDir1 = join(tmpDir, "state1")
    const stateDir2 = join(tmpDir, "state2")
    const elfPath = join(tmpDir, "disp-meta-multi")
    const ws = wasmEvalBackend.createSession()
    const compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    try {
      const heldoutDpFile = join(tmpDir, "heldout_dp4.disp")
      writeFileSync(
        heldoutDpFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw rec dp_dag_m4 := {n} =>`,
          `  if (is_zero(n)) { 1 }`,
          `  else if (is_zero(nat_pred(n))) { 0 }`,
          `  else { pair(dp_dag_m4(nat_pred(n)), dp_dag_m4(nat_pred(nat_pred(n)))) }`,
        ].join("\n") + "\n",
      )

      // Standalone runtime-loaded Disp file (parsed from disk by the compiled ELF64 binary with ZERO rebuild!)
      const dynTargetFile = join(tmpDir, "dyn_target.disp")
      writeFileSync(
        dynTargetFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw let rec dyn_rev_go := {xs, acc} =>`,
          `  if (xs.is_nil) { acc } else { dyn_rev_go(xs.tail, cons(xs.head, acc)) }`,
          `raw dyn_rev := {xs} => dyn_rev_go(xs, [])`,
        ].join("\n") + "\n",
      )

      // Exact 5-peephole + full-schedule + memo + e-graph patch that previously overflowed the 240MB standalone arena
      const mockLlm = join(tmpDir, "mock-llm-multi.sh")
      writeFileSync(
        mockLlm,
        [
          "#!/bin/sh",
          "cat > /dev/null",
          "cat <<'EOF'",
          "```disp",
          "use_memo := true",
          "sim_top_k := 8",
          'tactic_sched := ["base", "opt", "inline+opt", "egraph+opt", "linmem+opt"]',
          'add_eg_rules := [eg_rule(eg_pnode("Fst", [eg_pnode("Fork", [eg_pvar("l"), eg_pvar("r")])]), eg_pvar("l")), eg_rule(eg_pnode("Snd", [eg_pnode("Fork", [eg_pvar("l"), eg_pvar("r")])]), eg_pvar("r"))]',
          'add_x86_peeps := [xp_rule("rev_mov_cancel", [xp_ins("MovReg", xp_pair(xp_var("a"), xp_var("b"))), xp_ins("MovReg", xp_pair(xp_var("b"), xp_var("a")))], [xp_ins("MovReg", xp_pair(xp_var("a"), xp_var("b")))]), xp_rule("dup_mov_idemp", [xp_ins("MovReg", xp_pair(xp_var("a"), xp_var("b"))), xp_ins("MovReg", xp_pair(xp_var("a"), xp_var("b")))], [xp_ins("MovReg", xp_pair(xp_var("a"), xp_var("b")))])]',
          'enable_peep := ["self_mov_elim", "dup_mov_cancel", "load_store_noop"]',
          "```",
          "EOF",
        ].join("\n") + "\n",
      )
      chmodSync(mockLlm, 0o755)

      const built = buildStandaloneMetaOptElf64({
        session: ws,
        compiler,
        outPath: elfPath,
        mode: "outer",
        initSpec: "minimal",
        stateDir: stateDir1,
        llmCmd: mockLlm,
        llmArgs: [],
        outerRounds: 1,
        requireCert: true,
        installLive: true,
        enableZeroLlmProposals: false,
        minImprovePct: 102,
        includePostProbes: true,
        trainTargets: [
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_len",
            raw: true,
            makeSamples: sess => [
              [encodeStr(sess as unknown as Session<Tree>, "disp-meta") as unknown as number],
            ],
          },
        ],
        heldoutTargets: [
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_rev",
            raw: true,
            weight: 2,
            makeSamples: sess => [
              [encodeStr(sess as unknown as Session<Tree>, "disp-multi-target-elf64") as unknown as number],
            ],
          },
          {
            filePath: "lib/nat.disp",
            fnName: "Nat.mul",
            raw: true,
            weight: 2,
            makeSamples: sess => [
              [encodeNat(sess as unknown as Session<Tree>, 7) as unknown as number, encodeNat(sess as unknown as Session<Tree>, 8) as unknown as number],
            ],
          },
          {
            filePath: "lib/search/egraph.disp",
            fnName: "uf_find",
            raw: true,
            weight: 2,
            makeSamples: sess => {
              const ss = sess as unknown as Session<Tree>
              const pairs: Tree[] = []
              for (let i = 0; i < 10; i++) {
                pairs.push(sess.fork(encodeNat(ss, i) as unknown as number, encodeNat(ss, i + 1) as unknown as number) as unknown as Tree)
              }
              return [[encodeList(ss, pairs) as unknown as number, encodeNat(ss, 0) as unknown as number]]
            },
          },
          {
            filePath: heldoutDpFile,
            fnName: "dp_dag_m4",
            raw: true,
            weight: 2,
            makeSamples: sess => [
              [encodeNat(sess as unknown as Session<Tree>, 14) as unknown as number],
              [encodeNat(sess as unknown as Session<Tree>, 16) as unknown as number],
            ],
          },
        ],
        repoRoot: ROOT,
      })
      expect(existsSync(elfPath)).toBe(true)

      // 4a. Execute 4-target outer loop inside standalone ELF64: ZERO crash, certified `uf_find` (`linmem+opt` or `opt`), 4/4 live parity!
      const t0 = performance.now()
      const stdout1 = execFileSync(elfPath, [], { encoding: "utf8", timeout: 120_000 })
      const runMs1 = Math.round(performance.now() - t0)
      expect(stdout1).toContain("PROMOTED(llm:spec_patch)")
      expect(stdout1).toContain("outer done promoted=1 rolled_back=0 llm_calls=1 installed=4 all_cert=true")
      expect(stdout1).toContain("live_call raw_rev parity=ok")
      expect(stdout1).toContain("live_call Nat.mul parity=ok")
      expect(stdout1).toContain("live_call uf_find parity=ok")
      expect(stdout1).toContain("live_call dp_dag_m4 parity=ok")
      expect(stdout1).toContain("target=uf_find,winner=linmem+opt+x86_")

      // 4b. Reuse the EXACT SAME compiled ELF64 binary with runtime CLI flags (`--help` & `--heldout-target` from disk, ZERO rebuild!)
      const helpOut = execFileSync(elfPath, ["--help"], { encoding: "utf8", timeout: 15_000 })
      expect(helpOut).toContain("disp-meta-opt standalone ELF64")
      expect(helpOut).toContain("--heldout-target=")

      const stdout2 = execFileSync(
        elfPath,
        [
          `--state-dir=${stateDir2}`,
          "--outer-rounds=1",
          "--no-zero-llm",
          "--llm=",
          "--minimal-spec",
          `--heldout-target=${dynTargetFile}:dyn_rev`,
          "--probe-str=hello-runtime-elf64",
        ],
        { encoding: "utf8", timeout: 60_000 },
      )
      expect(stdout2).toContain("[standalone-elf64] start mode=outer")
      expect(stdout2).toContain("target=dyn_rev")
      expect(stdout2).toContain("all_cert=true")
      expect(existsSync(join(stateDir2, "spec_active.disp"))).toBe(true)

      console.log(
        `[stage4-t4] 4-target standalone ELF64 (${(built.elfBytes / 1024 / 1024).toFixed(2)} MB, build=${Math.round(built.buildMs)}ms, `
        + `run=${runMs1}ms) + runtime CLI target loading OK`,
      )
    } finally {
      compiler.dispose()
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 240_000)
})
