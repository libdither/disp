#!/usr/bin/env -S tsx
/// Real end-to-end native Linux x86-64 ELF64 benchmark compiler, verifier, and timer
/// (`scripts/bench-x86-elf.ts`).
///
/// Compiles real `.disp` programs directly through Disp's pure-Disp x86-64 backend
/// (`lib/x86/lower.disp` -> `lib/x86/emit.disp` -> `lib/x86/elf64.disp` and `scripts/disp.ts`),
/// verifies exact output correctness on Linux x86-64, and measures real cold wall-clock time,
/// real Linux kernel `wait4` peak RSS (`ru_maxrss`), ELF64 binary size, and gzipped `.disp` size.

import { execFileSync, spawnSync } from "node:child_process"
import { createHash } from "node:crypto"
import { chmodSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { gzipSync } from "node:zlib"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { buildDispBinary } from "./disp.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

const MEASURE_C = `#define _GNU_SOURCE
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static int cmp_dbl(const void *a, const void *b) {
    double x = *(const double*)a, y = *(const double*)b;
    return (x > y) - (x < y);
}

int main(int argc, char **argv) {
    if (argc < 3) return 2;
    int reps = atoi(argv[1]);
    int devnull = open("/dev/null", O_WRONLY);
    double *ms = calloc(reps, sizeof(double));
    long max_rss_kb = 0;
    for (int i = 0; i < reps; i++) {
        struct timespec t0, t1;
        clock_gettime(CLOCK_MONOTONIC, &t0);
        pid_t pid = vfork();
        if (pid == 0) {
            dup2(devnull, 1);
            execv(argv[2], argv + 2);
            _exit(127);
        }
        int st = 0;
        struct rusage ru;
        wait4(pid, &st, 0, &ru);
        clock_gettime(CLOCK_MONOTONIC, &t1);
        if (!WIFEXITED(st) || WEXITSTATUS(st) != 0) {
            fprintf(stderr, "child failed status=%d\\n", st);
            return 1;
        }
        ms[i] = (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) * 1e-6;
        if (ru.ru_maxrss > max_rss_kb) max_rss_kb = ru.ru_maxrss;
    }
    qsort(ms, reps, sizeof(double), cmp_dbl);
    printf("%.3f %.3f %.3f %ld\\n", ms[reps / 2], ms[0], ms[(reps * 9) / 10], max_rss_kb);
    return 0;
}
`

export interface NativeElfBenchRow {
  key: string
  name: string
  category: "startup" | "integer" | "f64-sse2"
  sourceFile: string
  dispGzBytes: number
  elfBytes: number
  params: string
  cliArg: string
  reps: number
  medianMs: number
  minMs: number
  p90Ms: number
  maxRssKb: number
  maxRssMb: number
  verified: boolean
  sampleOutput: string
}

function compileMeasureHarness(tmpDir: string): string {
  const cPath = join(tmpDir, "measure.c")
  const binPath = join(tmpDir, "measure")
  writeFileSync(cPath, MEASURE_C, "utf8")
  execFileSync("cc", ["-O2", cPath, "-o", binPath], { stdio: "inherit" })
  return binPath
}

function measureBinary(
  measureBin: string,
  targetBin: string,
  args: string[],
  reps: number,
): { medianMs: number; minMs: number; p90Ms: number; maxRssKb: number } {
  const out = execFileSync(measureBin, [String(reps), targetBin, ...args], { encoding: "utf8" }).trim()
  const [med, min, p90, rss] = out.split(/\s+/).map(Number)
  return { medianMs: med!, minMs: min!, p90Ms: p90!, maxRssKb: rss! }
}

function compileXirBenchElf(
  ws: WasmEvalSession,
  relPath: string,
  defName: string,
  outPath: string,
): number {
  const absPath = resolve(ROOT, relPath)
  const src = readFileSync(absPath, "utf8")
  const decls = parseProgram(src, absPath, { session: ws as unknown as Session<Tree>, raw: true })
  const decl = decls.find(d => d.kind === "Def" && d.name === defName)
  if (!decl || decl.kind !== "Def") {
    throw new Error(`${relPath}: missing '${defName}'`)
  }
  const elfBytes = ws.x86DecodeDispBytes!(decl.tree as unknown as number)
  if (elfBytes[0] !== 0x7f || elfBytes[1] !== 0x45 || elfBytes[2] !== 0x4c || elfBytes[3] !== 0x46) {
    throw new Error(`${relPath}: emitted bytes missing ELF magic`)
  }
  writeFileSync(outPath, elfBytes)
  chmodSync(outPath, 0o755)
  return elfBytes.length
}

function referenceMandelbrotPbm(n: number): Buffer {
  const hdr = Buffer.from(`P4\n${n} ${n}\n`, "ascii")
  const rowBytes = Math.ceil(n / 8)
  const body = Buffer.alloc(n * rowBytes)
  const invN = 2.0 / n
  let pos = 0
  for (let y = 0; y < n; y++) {
    const ci = y * invN - 1.0
    let acc = 0
    let bits = 0
    for (let x = 0; x < n; x++) {
      const cr = x * invN - 1.5
      let zr = 0, zi = 0, tr = 0, ti = 0
      for (let it = 0; it < 50 && tr + ti <= 4.0; it++) {
        zi = 2.0 * zr * zi + ci
        zr = tr - ti + cr
        tr = zr * zr
        ti = zi * zi
      }
      acc = (acc << 1) | (tr + ti <= 4.0 ? 1 : 0)
      bits++
      if (bits === 8) {
        body[pos++] = acc
        acc = 0
        bits = 0
      }
    }
    if (bits > 0) body[pos++] = acc << (8 - bits)
  }
  return Buffer.concat([hdr, body.subarray(0, pos)])
}

async function main() {
  if (!wasmEvalAvailable()) {
    throw new Error("wasm-eval native addon not built")
  }
  const jsonOut = process.argv.includes("--json")
  const tmpDir = mkdtempSync("/tmp/disp-x86-bench-")
  try {
    const measureBin = compileMeasureHarness(tmpDir)
    const rows: NativeElfBenchRow[] = []

    // 1. Checked zero-raw `lib/bench/helloworld.disp` (`PLB 2025 helloworld`)
    const hwPath = join(tmpDir, "helloworld")
    const hwBuilt = buildDispBinary(resolve(ROOT, "lib/bench/helloworld.disp"), {
      outPath: hwPath,
      target: "x86-elf",
      mode: "io",
    })
    const hwOut = spawnSync(hwPath, [], { encoding: "utf8", timeout: 10_000 })
    if (hwOut.status !== 0 || hwOut.stdout !== "Hello world!\n") {
      throw new Error(`helloworld failed: status=${hwOut.status} stdout=${JSON.stringify(hwOut.stdout)}`)
    }
    const hwM = measureBinary(measureBin, hwPath, [], 100)
    rows.push({
      key: "helloworld",
      name: "helloworld",
      category: "startup",
      sourceFile: "lib/bench/helloworld.disp",
      dispGzBytes: gzipSync(readFileSync(resolve(ROOT, "lib/bench/helloworld.disp"))).length,
      elfBytes: hwBuilt.elfBytes!,
      params: "cold execve (100 runs)",
      cliArg: "",
      reps: 100,
      medianMs: hwM.medianMs,
      minMs: hwM.minMs,
      p90Ms: hwM.p90Ms,
      maxRssKb: hwM.maxRssKb,
      maxRssMb: +(hwM.maxRssKb / 1024).toFixed(2),
      verified: true,
      sampleOutput: hwOut.stdout.trim(),
    })

    // 2–7. Pure-Disp `XIr` -> `lib/x86/emit.disp` -> `lib/x86/elf64.disp` native ELF64 benchmarks
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      const specs: Array<{
        key: string
        name: string
        category: "integer" | "f64-sse2"
        sourceFile: string
        defName: string
        verifyArg: string
        benchArg: string
        params: string
        reps: number
        check: (buf: Buffer) => string
      }> = [
        {
          key: "sieve",
          name: "sieve",
          category: "integer",
          sourceFile: "lib/bench/sieve_x86.disp",
          defName: "sieve_x86_elf",
          verifyArg: "1000000",
          benchArg: "10000000",
          params: "N=10,000,000 (byte sieve)",
          reps: 11,
          check: buf => {
            const s = buf.toString("utf8").trim()
            if (s !== "78498") throw new Error(`sieve 1000000 expected 78498, got ${JSON.stringify(s)}`)
            return `pi(1e6)=${s}`
          },
        },
        {
          key: "fannkuchredux",
          name: "fannkuch-redux",
          category: "integer",
          sourceFile: "lib/bench/fannkuch_x86.disp",
          defName: "fannkuch_x86_elf",
          verifyArg: "10",
          benchArg: "11",
          params: "N=11 (39.9M perms)",
          reps: 5,
          check: buf => {
            const s = buf.toString("utf8")
            if (s !== "73196\nPfannkuchen(10) = 38\n") {
              throw new Error(`fannkuch 10 mismatch: ${JSON.stringify(s)}`)
            }
            return s.replace(/\n/g, " | ").trim()
          },
        },
        {
          key: "pidigits",
          name: "pidigits",
          category: "integer",
          sourceFile: "lib/bench/pidigits_x86.disp",
          defName: "pidigits_x86_elf",
          verifyArg: "50",
          benchArg: "2000",
          params: "N=2,000 digits (spigot)",
          reps: 7,
          check: buf => {
            const s = buf.toString("utf8").trim()
            const pi50 = "31415926535897932384626433832795028841971693993751"
            if (s !== pi50) throw new Error(`pidigits 50 mismatch: got ${JSON.stringify(s)}`)
            return `${s.slice(0, 16)}... (${s.length} digits exact)`
          },
        },
        {
          key: "mandelbrot",
          name: "mandelbrot",
          category: "f64-sse2",
          sourceFile: "lib/bench/mandelbrot_x86.disp",
          defName: "mandelbrot_x86_elf",
          verifyArg: "200",
          benchArg: "2000",
          params: "2000×2000 (PBM stdout)",
          reps: 7,
          check: buf => {
            const ref = referenceMandelbrotPbm(200)
            if (!buf.equals(ref)) {
              throw new Error(`mandelbrot 200 PBM mismatch: got ${buf.length}B vs ref ${ref.length}B`)
            }
            const h = createHash("sha256").update(buf).digest("hex").slice(0, 12)
            return `200×200 PBM ${buf.length}B sha256:${h} (exact)`
          },
        },
        {
          key: "spectralnorm",
          name: "spectral-norm",
          category: "f64-sse2",
          sourceFile: "lib/bench/spectralnorm_x86.disp",
          defName: "spectralnorm_x86_elf",
          verifyArg: "100",
          benchArg: "1000",
          params: "N=1,000 (10 iters)",
          reps: 7,
          check: buf => {
            const s = buf.toString("utf8").trim()
            if (s !== "1.274219991") throw new Error(`spectralnorm 100 expected 1.274219991, got ${JSON.stringify(s)}`)
            return `N=100 -> ${s}`
          },
        },
        {
          key: "nbody",
          name: "n-body",
          category: "f64-sse2",
          sourceFile: "lib/bench/nbody_x86.disp",
          defName: "nbody_x86_elf",
          verifyArg: "1000",
          benchArg: "5000000",
          params: "N=5,000,000 steps",
          reps: 5,
          check: buf => {
            const s = buf.toString("utf8").trim()
            if (s !== "-0.169075164\n-0.169087605") {
              throw new Error(`nbody 1000 mismatch: ${JSON.stringify(s)}`)
            }
            return s.replace(/\n/g, " -> ")
          },
        },
      ]

      for (const sp of specs) {
        const outBin = join(tmpDir, sp.key)
        const elfBytes = compileXirBenchElf(ws, sp.sourceFile, sp.defName, outBin)
        const vRun = spawnSync(outBin, [sp.verifyArg], { maxBuffer: 64 * 1024 * 1024, timeout: 60_000 })
        if (vRun.status !== 0) {
          throw new Error(`${sp.key} verify failed: status=${vRun.status} err=${vRun.stderr?.toString()}`)
        }
        const sampleOutput = sp.check(vRun.stdout)
        // Also sanity-check the benchmark input once
        const bCheck = spawnSync(outBin, [sp.benchArg], { maxBuffer: 64 * 1024 * 1024, timeout: 120_000 })
        if (bCheck.status !== 0) {
          throw new Error(`${sp.key} bench run failed: status=${bCheck.status}`)
        }
        const m = measureBinary(measureBin, outBin, [sp.benchArg], sp.reps)
        rows.push({
          key: sp.key,
          name: sp.name,
          category: sp.category,
          sourceFile: sp.sourceFile,
          dispGzBytes: gzipSync(readFileSync(resolve(ROOT, sp.sourceFile))).length,
          elfBytes,
          params: sp.params,
          cliArg: sp.benchArg,
          reps: sp.reps,
          medianMs: m.medianMs,
          minMs: m.minMs,
          p90Ms: m.p90Ms,
          maxRssKb: m.maxRssKb,
          maxRssMb: +(m.maxRssKb / 1024).toFixed(2),
          verified: true,
          sampleOutput,
        })
      }
    } finally {
      ws.dispose()
    }

    if (jsonOut) {
      console.log(JSON.stringify(rows, null, 2))
    } else {
      console.log("Benchmark       | Category | .disp gz | ELF64 B | Params                   | Median ms | Min ms  | Max RSS | Verified Output")
      console.log("----------------+----------+----------+---------+--------------------------+-----------+---------+---------+----------------")
      for (const r of rows) {
        console.log(
          `${r.name.padEnd(15)} | ${r.category.padEnd(8)} | ${String(r.dispGzBytes).padStart(6)} B | ${String(r.elfBytes).padStart(7)} | ${r.params.padEnd(24)} | ${r.medianMs.toFixed(2).padStart(9)} | ${r.minMs.toFixed(2).padStart(7)} | ${r.maxRssMb.toFixed(2).padStart(5)}MB | ${r.sampleOutput}`,
        )
      }
    }
  } finally {
    rmSync(tmpDir, { recursive: true, force: true })
  }
}

main().catch(err => {
  console.error(err)
  process.exit(1)
})
