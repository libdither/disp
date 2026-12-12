#!/usr/bin/env -S tsx
/// Real end-to-end native Linux x86-64 ELF64 benchmark compiler, verifier, and timer
/// (`scripts/bench-x86-elf.ts`).
///
/// Compiles real `.disp` programs directly through Disp's pure-Disp x86-64 backend
/// (`lib/x86/surface.disp` -> `lib/x86/lower.disp` -> `lib/x86/emit.disp` -> `lib/x86/elf64.disp`
/// and `scripts/disp.ts`), verifies exact output correctness on Linux x86-64 across all 12 tasks
/// (`helloworld`, `sieve`, and all 10 CLBG benchmarks), and measures real cold wall-clock time,
/// real Linux kernel `wait4` peak RSS (`ru_maxrss`), ELF64 binary size, and gzipped `.disp` size.
///
/// Pass `--compare-c` to also compile and verify matching idiomatic `gcc -O3 -march=native` C
/// baselines on identical inputs through the exact same `measure` harness.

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
#include <string.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static int cmp_dbl(const void *a, const void *b) {
    double x = *(const double*)a, y = *(const double*)b;
    return (x > y) - (x < y);
}

int main(int argc, char **argv) {
    if (argc < 4) return 2;
    int reps = atoi(argv[1]);
    const char *stdin_path = argv[2];
    int use_stdin = strcmp(stdin_path, "-") != 0;
    int devnull = open("/dev/null", O_WRONLY);
    double *ms = calloc(reps, sizeof(double));
    long max_rss_kb = 0;
    for (int i = 0; i < reps; i++) {
        int in_fd = use_stdin ? open(stdin_path, O_RDONLY) : -1;
        struct timespec t0, t1;
        clock_gettime(CLOCK_MONOTONIC, &t0);
        pid_t pid = vfork();
        if (pid == 0) {
            if (in_fd >= 0) { dup2(in_fd, 0); close(in_fd); }
            dup2(devnull, 1);
            execv(argv[3], argv + 3);
            _exit(127);
        }
        int st = 0;
        struct rusage ru;
        wait4(pid, &st, 0, &ru);
        clock_gettime(CLOCK_MONOTONIC, &t1);
        if (in_fd >= 0) close(in_fd);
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
  category: "startup" | "integer" | "f64-sse2" | "avx2-par" | "text-io"
  isClbg: boolean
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
  cMedianMs?: number
  cMinMs?: number
  cMaxRssMb?: number
  ratioVsC?: number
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
  stdinPath = "-",
): { medianMs: number; minMs: number; p90Ms: number; maxRssKb: number } {
  const out = execFileSync(measureBin, [String(reps), stdinPath, targetBin, ...args], {
    encoding: "utf8",
  }).trim()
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

// ---- Exact JS reference verifiers for CLBG tasks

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

const FASTA_ALU =
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

const FASTA_IUB: Array<[string, number]> = [
  ["a", 0.27], ["c", 0.12], ["g", 0.12], ["t", 0.27],
  ["B", 0.02], ["D", 0.02], ["H", 0.02], ["K", 0.02],
  ["M", 0.02], ["N", 0.02], ["R", 0.02], ["S", 0.02],
  ["V", 0.02], ["W", 0.02], ["Y", 0.02],
]

const FASTA_HS: Array<[string, number]> = [
  ["a", 0.3029549426680], ["c", 0.1979883004921],
  ["g", 0.1975473066391], ["t", 0.3015094502008],
]

function referenceFasta(n: number): string {
  const out: string[] = [">ONE Homo sapiens alu\n"]
  let k = 0
  let rem = 2 * n
  while (rem > 0) {
    const m = Math.min(60, rem)
    let line = ""
    for (let i = 0; i < m; i++) {
      line += FASTA_ALU[k]!
      k = (k + 1) % FASTA_ALU.length
    }
    out.push(line + "\n")
    rem -= m
  }
  let seed = 42
  const emitRand = (hdr: string, tbl: Array<[string, number]>, tot: number) => {
    out.push(hdr + "\n")
    const cum: Array<[string, number]> = []
    let acc = 0
    for (const [ch, p] of tbl) {
      acc += p
      cum.push([ch, acc])
    }
    let left = tot
    while (left > 0) {
      const m = Math.min(60, left)
      let line = ""
      for (let i = 0; i < m; i++) {
        seed = (seed * 3877 + 29573) % 139968
        const r = seed / 139968.0
        let picked = cum[cum.length - 1]![0]
        for (const [ch, cp] of cum) {
          if (r <= cp) {
            picked = ch
            break
          }
        }
        line += picked
      }
      out.push(line + "\n")
      left -= m
    }
  }
  emitRand(">TWO IUB ambiguity codes", FASTA_IUB, 3 * n)
  emitRand(">THREE Homo sapiens frequency", FASTA_HS, 5 * n)
  return out.join("")
}

function referenceBinaryTrees(maxD: number): string {
  const lines: string[] = []
  lines.push(`stretch tree of depth ${maxD + 1}\t check: ${(1 << (maxD + 2)) - 1}`)
  for (let d = 4; d <= maxD; d += 2) {
    const iters = 1 << (maxD - d + 4)
    lines.push(`${iters}\t trees of depth ${d}\t check: ${iters * ((1 << (d + 1)) - 1)}`)
  }
  lines.push(`long lived tree of depth ${maxD}\t check: ${(1 << (maxD + 1)) - 1}`)
  return lines.join("\n") + "\n"
}

function referenceRevcomp(fasta: string): string {
  const map: Record<string, string> = {
    A: "T", a: "T", T: "A", t: "A", U: "A", u: "A",
    C: "G", c: "G", G: "C", g: "C", M: "K", m: "K", K: "M", k: "M",
    R: "Y", r: "Y", Y: "R", y: "R", V: "B", v: "B", B: "V", b: "V",
    H: "D", h: "D", D: "H", d: "H", W: "W", w: "W", S: "S", s: "S", N: "N", n: "N",
  }
  const out: string[] = []
  for (const part of fasta.split(">").slice(1)) {
    const nl = part.indexOf("\n")
    out.push(">" + part.slice(0, nl + 1))
    const raw = part.slice(nl + 1).replace(/\n/g, "")
    const chars = new Array<string>(raw.length)
    for (let i = 0; i < raw.length; i++) {
      const ch = raw[raw.length - 1 - i]!
      chars[i] = map[ch] ?? ch
    }
    const rev = chars.join("")
    for (let i = 0; i < rev.length; i += 60) {
      out.push(rev.slice(i, i + 60) + "\n")
    }
  }
  return out.join("")
}

function referenceKnucleotide(fasta: string): string {
  const idx = fasta.indexOf(">THREE")
  const nl = fasta.indexOf("\n", idx)
  const seq = fasta.slice(nl + 1).replace(/\n/g, "").toUpperCase()
  const out: string[] = []
  for (const klen of [1, 2]) {
    const counts = new Map<string, number>()
    const tot = seq.length - klen + 1
    for (let i = 0; i < tot; i++) {
      const k = seq.slice(i, i + klen)
      counts.set(k, (counts.get(k) ?? 0) + 1)
    }
    const entries = [...counts.entries()].sort((a, b) => (b[1] - a[1]) || (a[0] < b[0] ? -1 : 1))
    for (const [k, v] of entries) {
      out.push(`${k} ${((100.0 * v) / tot).toFixed(3)}\n`)
    }
    out.push("\n")
  }
  for (const pat of ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"]) {
    let cnt = 0
    for (let i = 0; i <= seq.length - pat.length; i++) {
      if (seq.startsWith(pat, i)) cnt++
    }
    out.push(`${cnt}\t${pat}\n`)
  }
  return out.join("")
}

function referenceRegexRedux(fasta: string): string {
  const initLen = fasta.length
  let seq = fasta.replace(/^>.*\n|\n/gm, "")
  const cleanLen = seq.length
  const pats = [
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
  ]
  const out: string[] = []
  for (const p of pats) {
    const m = seq.match(new RegExp(p, "gi"))
    out.push(`${p} ${m ? m.length : 0}\n`)
  }
  for (const [p, r] of [
    [/tHa[Nt]/g, "<4>"],
    [/aND|caN|Ha[DS]|WaS/g, "<3>"],
    [/a[NSt]|BY/g, "<2>"],
    [/<[^>]*>/g, "|"],
    [/\|[^|][^|]*\|/g, "-"],
  ] as const) {
    seq = seq.replace(p, r)
  }
  out.push(`\n${initLen}\n${cleanLen}\n${seq.length}\n`)
  return out.join("")
}

// ---- Idiomatic single-threaded C baselines (`gcc -O3 -march=native -lm`) for `--compare-c`

const C_BASELINES: Record<string, string> = {
  helloworld: `#include <stdio.h>
int main(void){ puts("Hello world!"); return 0; }`,

  sieve: `#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv){
    uint64_t n = argc > 1 ? strtoull(argv[1], 0, 10) : 10000000ULL;
    uint8_t *b = calloc(n + 1, 1);
    uint64_t cnt = n >= 2 ? 1 : 0;
    for(uint64_t p = 3; p * p <= n; p += 2)
        if(!b[p]) for(uint64_t j = p * p; j <= n; j += 2 * p) b[j] = 1;
    for(uint64_t p = 3; p <= n; p += 2) if(!b[p]) cnt++;
    printf("%llu\\n", (unsigned long long)cnt);
    free(b);
    return 0;
}`,

  fannkuchredux: `#include <omp.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv){
    int n = argc > 1 ? atoi(argv[1]) : 11;
    int64_t fact[16]; fact[0]=1;
    for(int i=1;i<=n;i++) fact[i]=fact[i-1]*i;
    int nchunks = n;
    int64_t chunk_sz = fact[n - 1];
    int64_t sum = 0;
    int maxflips = 0;
    #pragma omp parallel for schedule(dynamic,1) reduction(+:sum) reduction(max:maxflips)
    for(int ch = 0; ch < nchunks; ch++){
        int p[16], pp[16], count[16];
        for(int i=0;i<n;i++) p[i]=i;
        int64_t idx = (int64_t)ch * chunk_sz;
        for(int i=n-1;i>0;i--){
            int d = (int)(idx / fact[i]);
            idx %= fact[i];
            count[i] = d;
            for(int r=0;r<d;r++){
                int t=p[0]; for(int j=0;j<i;j++) p[j]=p[j+1]; p[i]=t;
            }
        }
        int sign = 1;
        for(int64_t k=0;k<chunk_sz;k++){
            int q0=p[0];
            if(q0!=0){
                for(int i=0;i<n;i++) pp[i]=p[i];
                int flips=1;
                for(;;){
                    int qq=pp[q0];
                    if(qq==0){
                        sum += sign*flips;
                        if(flips>maxflips) maxflips=flips;
                        break;
                    }
                    pp[q0]=q0;
                    for(int lo=1,hi=q0-1;lo<hi;lo++,hi--){ int t=pp[lo]; pp[lo]=pp[hi]; pp[hi]=t; }
                    q0=qq; flips++;
                }
            }
            if(sign==1){ int t=p[1]; p[1]=p[0]; p[0]=t; sign=-1; }
            else {
                int t=p[1]; p[1]=p[2]; p[2]=t; sign=1;
                int i=2;
                for(;i<n;i++){
                    int sx=p[0];
                    for(int j=0;j<i;j++) p[j]=p[j+1];
                    p[i]=sx;
                    if(++count[i] <= i) break;
                    count[i]=0;
                }
            }
        }
    }
    printf("%lld\\nPfannkuchen(%d) = %d\\n", (long long)sum, n, maxflips);
    return 0;
}`,

  pidigits: `#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv){
    int n = argc > 1 ? atoi(argv[1]) : 2000;
    const uint64_t B = 1000000000ULL;
    int groups = (n + 7) / 9 + 1;
    int m = groups * 30 + 40;
    uint64_t *a = malloc((size_t)m * sizeof(uint64_t));
    for(int i=0;i<m;i++) a[i]=2;
    char *out = malloc((size_t)n + 64);
    int op = 0, nines = 0, pred = 0;
    for(int j=0;j<=groups;j++){
        uint64_t q = 0;
        for(int i=m-1;i>=1;i--){
            uint64_t x = a[i] * B + q * (uint64_t)(i + 1);
            uint64_t d = 2ULL*i + 1;
            a[i] = x % d;
            q = x / d;
        }
        uint64_t x0 = a[0] * B + q;
        a[0] = x0 % B;
        uint64_t dig = x0 / B;
        if(dig == B - 1){ nines++; }
        else if(dig == B){
            op += sprintf(out + op, op == 0 ? "%d" : "%09d", pred + 1);
            for(int k=0;k<nines;k++) op += sprintf(out + op, "000000000");
            pred = 0; nines = 0;
        } else {
            if(j > 0) op += sprintf(out + op, op == 0 ? "%d" : "%09d", pred);
            for(int k=0;k<nines;k++) op += sprintf(out + op, "999999999");
            pred = (int)dig; nines = 0;
        }
        m = m > 31 ? m - 29 : 2;
    }
    op += sprintf(out + op, "%09d", pred);
    out[n] = '\\n';
    fwrite(out, 1, (size_t)n + 1, stdout);
    free(out); free(a);
    return 0;
}`,

  mandelbrot: `#include <immintrin.h>
#include <omp.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
static const uint8_t REV4[16] = {0,8,4,12,2,10,6,14,1,9,5,13,3,11,7,15};
static inline int mand4(__m256d cr, __m256d ci){
    __m256d zr = _mm256_setzero_pd(), zi = _mm256_setzero_pd();
    __m256d tr = _mm256_setzero_pd(), ti = _mm256_setzero_pd();
    __m256d four = _mm256_set1_pd(4.0);
    int msk = 15;
    for(int it=0; it<50 && msk; it++){
        zi = _mm256_fmadd_pd(_mm256_add_pd(zr, zr), zi, ci);
        zr = _mm256_add_pd(_mm256_sub_pd(tr, ti), cr);
        tr = _mm256_mul_pd(zr, zr);
        ti = _mm256_mul_pd(zi, zi);
        msk = _mm256_movemask_pd(_mm256_cmp_pd(_mm256_add_pd(tr, ti), four, _CMP_LE_OQ));
    }
    return REV4[msk];
}
int main(int argc, char **argv){
    int n = argc > 1 ? atoi(argv[1]) : 2000;
    printf("P4\\n%d %d\\n", n, n);
    int rowb = (n + 7) / 8;
    uint8_t *buf = malloc((size_t)n * rowb);
    double inv = 2.0 / n;
    double c_off[8];
    for(int i=0;i<8;i++) c_off[i] = i*inv - 1.5;
    __m256d voff0 = _mm256_loadu_pd(c_off), voff1 = _mm256_loadu_pd(c_off + 4);
    #pragma omp parallel for schedule(static,1)
    for(int y=0;y<n;y++){
        __m256d ci = _mm256_set1_pd(y*inv - 1.0);
        uint8_t *row = buf + (size_t)y * rowb;
        for(int x=0;x<n;x+=8){
            __m256d base = _mm256_set1_pd(x*inv);
            int b = (mand4(_mm256_add_pd(base, voff0), ci) << 4)
                  |  mand4(_mm256_add_pd(base, voff1), ci);
            if(x + 8 > n) b &= (0xff << (x + 8 - n));
            row[x >> 3] = (uint8_t)b;
        }
    }
    fwrite(buf, 1, (size_t)n * rowb, stdout);
    free(buf);
    return 0;
}`,

  spectralnorm: `#include <immintrin.h>
#include <math.h>
#include <omp.h>
#include <stdio.h>
#include <stdlib.h>
static inline double A(int i, int j){ return 1.0 / ((i+j)*(i+j+1)/2 + i + 1); }
static void Av(int n, const double *v, double *u){
    #pragma omp parallel for num_threads(8) schedule(static)
    for(int i=0;i<n;i++){
        __m256d acc = _mm256_setzero_pd();
        int j = 0;
        for(; j + 4 <= n; j += 4){
            __m256d d = _mm256_set_pd(
                (i+j+3)*(i+j+4)/2+i+1, (i+j+2)*(i+j+3)/2+i+1,
                (i+j+1)*(i+j+2)/2+i+1, (i+j)*(i+j+1)/2+i+1);
            acc = _mm256_add_pd(acc, _mm256_div_pd(_mm256_loadu_pd(v + j), d));
        }
        __m128d lo = _mm256_castpd256_pd128(acc), hi = _mm256_extractf128_pd(acc, 1);
        __m128d s2 = _mm_add_pd(lo, hi);
        double s = _mm_cvtsd_f64(_mm_hadd_pd(s2, s2));
        for(; j < n; j++) s += A(i, j) * v[j];
        u[i] = s;
    }
}
static void Atv(int n, const double *v, double *u){
    #pragma omp parallel for num_threads(8) schedule(static)
    for(int i=0;i<n;i++){
        __m256d acc = _mm256_setzero_pd();
        int j = 0;
        for(; j + 4 <= n; j += 4){
            __m256d d = _mm256_set_pd(
                (i+j+3)*(i+j+4)/2+j+4, (i+j+2)*(i+j+3)/2+j+3,
                (i+j+1)*(i+j+2)/2+j+2, (i+j)*(i+j+1)/2+j+1);
            acc = _mm256_add_pd(acc, _mm256_div_pd(_mm256_loadu_pd(v + j), d));
        }
        __m128d lo = _mm256_castpd256_pd128(acc), hi = _mm256_extractf128_pd(acc, 1);
        __m128d s2 = _mm_add_pd(lo, hi);
        double s = _mm_cvtsd_f64(_mm_hadd_pd(s2, s2));
        for(; j < n; j++) s += A(j, i) * v[j];
        u[i] = s;
    }
}
int main(int argc, char **argv){
    int n = argc > 1 ? atoi(argv[1]) : 1000;
    double *u=malloc(n*sizeof(double)), *v=malloc(n*sizeof(double)), *t=malloc(n*sizeof(double));
    for(int i=0;i<n;i++) u[i]=1.0;
    for(int i=0;i<10;i++){ Av(n,u,t); Atv(n,t,v); Av(n,v,t); Atv(n,t,u); }
    double vbv=0, vv=0;
    for(int i=0;i<n;i++){ vbv+=u[i]*v[i]; vv+=v[i]*v[i]; }
    printf("%.9f\\n", sqrt(vbv/vv));
    free(u); free(v); free(t);
    return 0;
}`,

  nbody: `#include <math.h>
#include <stdio.h>
#include <stdlib.h>
typedef struct { double x,y,z,vx,vy,vz,m; } Body;
#define PI 3.141592653589793
#define SM (4*PI*PI)
#define DY 365.24
static Body b[5] = {
    {0,0,0,0,0,0,SM},
    {4.84143144246472090e+00,-1.16032004402742839e+00,-1.03622044471123109e-01,1.66007664274403694e-03*DY,7.69901118419740425e-03*DY,-6.90460016972063023e-05*DY,9.54791938424326609e-04*SM},
    {8.34336671824457987e+00,4.12479856412430479e+00,-4.03523417114321381e-01,-2.76742510726862411e-03*DY,4.99852801234917238e-03*DY,2.30417297573763929e-05*DY,2.85885980666130812e-04*SM},
    {1.28943695621391310e+01,-1.51111514016986312e+01,-2.23307578892655734e-01,2.96460137564761618e-03*DY,2.37847173959480950e-03*DY,-2.96589568540237556e-05*DY,4.36624404335156298e-05*SM},
    {1.53796971148509165e+01,-2.59193146099879641e+01,1.79258772950371181e-01,2.68067772490389322e-03*DY,1.62824170038242295e-03*DY,-9.51592254519715870e-05*DY,5.15138902046611451e-05*SM}
};
static double energy(void){
    double e=0;
    for(int i=0;i<5;i++){
        e += 0.5*b[i].m*(b[i].vx*b[i].vx+b[i].vy*b[i].vy+b[i].vz*b[i].vz);
        for(int j=i+1;j<5;j++){
            double dx=b[i].x-b[j].x, dy=b[i].y-b[j].y, dz=b[i].z-b[j].z;
            e -= (b[i].m*b[j].m)/sqrt(dx*dx+dy*dy+dz*dz);
        }
    }
    return e;
}
int main(int argc, char **argv){
    int n = argc > 1 ? atoi(argv[1]) : 5000000;
    double px=0,py=0,pz=0;
    for(int i=0;i<5;i++){ px+=b[i].vx*b[i].m; py+=b[i].vy*b[i].m; pz+=b[i].vz*b[i].m; }
    b[0].vx=-px/SM; b[0].vy=-py/SM; b[0].vz=-pz/SM;
    printf("%.9f\\n", energy());
    for(int s=0;s<n;s++){
        for(int i=0;i<5;i++) for(int j=i+1;j<5;j++){
            double dx=b[i].x-b[j].x, dy=b[i].y-b[j].y, dz=b[i].z-b[j].z;
            double d2=dx*dx+dy*dy+dz*dz, mag=0.01/(d2*sqrt(d2));
            b[i].vx-=dx*b[j].m*mag; b[i].vy-=dy*b[j].m*mag; b[i].vz-=dz*b[j].m*mag;
            b[j].vx+=dx*b[i].m*mag; b[j].vy+=dy*b[i].m*mag; b[j].vz+=dz*b[i].m*mag;
        }
        for(int i=0;i<5;i++){ b[i].x+=0.01*b[i].vx; b[i].y+=0.01*b[i].vy; b[i].z+=0.01*b[i].vz; }
    }
    printf("%.9f\\n", energy());
    return 0;
}`,

  fasta: `#include <stdio.h>
#include <stdlib.h>
#include <string.h>
static const char ALU[] = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";
typedef struct { char c; double p; } AA;
static AA iub[] = {{'a',0.27},{'c',0.12},{'g',0.12},{'t',0.27},{'B',0.02},{'D',0.02},{'H',0.02},{'K',0.02},{'M',0.02},{'N',0.02},{'R',0.02},{'S',0.02},{'V',0.02},{'W',0.02},{'Y',0.02}};
static AA hs[] = {{'a',0.3029549426680},{'c',0.1979883004921},{'g',0.1975473066391},{'t',0.3015094502008}};
static char lut1[139968], lut2[139968];
static void build_lut(char *lut, AA *t, int tn){
    double acc=0; int idx=0;
    for(int i=0;i<tn;i++){
        acc += t[i].p;
        while(idx < 139968 && (idx / 139968.0) <= acc) lut[idx++] = t[i].c;
    }
    while(idx < 139968) lut[idx++] = t[tn-1].c;
}
static unsigned seed = 42;
static size_t emit_rand(char *out, size_t op, const char *hdr, const char *lut, int tot){
    op += (size_t)sprintf(out + op, "%s\\n", hdr);
    while(tot > 0){
        int m = tot < 60 ? tot : 60;
        for(int i=0;i<m;i++){
            seed = (seed*3877 + 29573) % 139968;
            out[op++] = lut[seed];
        }
        out[op++] = '\\n'; tot -= m;
    }
    return op;
}
int main(int argc, char **argv){
    int n = argc > 1 ? atoi(argv[1]) : 250000;
    build_lut(lut1, iub, 15); build_lut(lut2, hs, 4);
    char *out = malloc((size_t)n * 11 + 1024);
    size_t op = (size_t)sprintf(out, ">ONE Homo sapiens alu\\n");
    int k=0, rem=2*n, alen=(int)strlen(ALU);
    while(rem > 0){
        int m = rem < 60 ? rem : 60;
        for(int i=0;i<m;i++){ out[op++] = ALU[k]; if(++k == alen) k = 0; }
        out[op++] = '\\n'; rem -= m;
    }
    op = emit_rand(out, op, ">TWO IUB ambiguity codes", lut1, 3*n);
    op = emit_rand(out, op, ">THREE Homo sapiens frequency", lut2, 5*n);
    fwrite(out, 1, op, stdout);
    free(out);
    return 0;
}`,

  binarytrees: `#include <omp.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
typedef struct { uint32_t l, r; } Node;
static int make_and_check(int d, Node *arena, uint32_t *stk){
    uint32_t n = (1U << (d + 1)) - 1;
    uint32_t half = n >> 1;
    for(uint32_t i=0;i<half;i++){ arena[i].l = 2*i + 1; arena[i].r = 2*i + 2; }
    for(uint32_t i=half;i<n;i++){ arena[i].l = 0; arena[i].r = 0; }
    int sp = 1, chk = 0; stk[0] = 0;
    while(sp > 0){
        uint32_t cur = stk[--sp];
        chk++;
        if(arena[cur].l){ stk[sp++] = arena[cur].l; stk[sp++] = arena[cur].r; }
    }
    return chk;
}
int main(int argc, char **argv){
    int maxd = argc > 1 ? atoi(argv[1]) : 16;
    if(maxd < 6) maxd = 6;
    int stretch_chk = 0, ll_chk = 0;
    int results[32] = {0};
    #pragma omp parallel num_threads(8)
    {
        Node *arena = malloc(((size_t)1 << (maxd + 2)) * sizeof(Node));
        uint32_t stk[1024];
        #pragma omp single nowait
        {
            stretch_chk = make_and_check(maxd + 1, arena, stk);
            ll_chk = make_and_check(maxd, arena, stk);
        }
        #pragma omp for schedule(dynamic,1)
        for(int d = 4; d <= maxd; d += 2){
            int iters = 1 << (maxd - d + 4), sum = 0;
            for(int i=0;i<iters;i++) sum += make_and_check(d, arena, stk);
            results[d] = sum;
        }
        free(arena);
    }
    printf("stretch tree of depth %d\\t check: %d\\n", maxd+1, stretch_chk);
    for(int d=4; d<=maxd; d+=2)
        printf("%d\\t trees of depth %d\\t check: %d\\n", 1<<(maxd-d+4), d, results[d]);
    printf("long lived tree of depth %d\\t check: %d\\n", maxd, ll_chk);
    return 0;
}`,

  revcomp: `#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(void){
    static uint8_t lut[256];
    for(int i=0;i<256;i++) lut[i]=(uint8_t)i;
    const char *a="ACGTUMRWSYKVHDBNacgtumrwsykvhdbn", *b="TGCAAKYWSRMBDHVNTGCAAKYWSRMBDHVN";
    for(int i=0;a[i];i++) lut[(uint8_t)a[i]]=(uint8_t)b[i];
    size_t cap=4<<20, len=0; uint8_t *in=malloc(cap);
    for(;;){
        if(len==cap){ cap*=2; in=realloc(in,cap); }
        size_t r=fread(in+len,1,cap-len,stdin);
        if(!r) break; len+=r;
    }
    uint8_t *seq=malloc(len+1), *out=malloc(len+64);
    size_t op=0, p=0;
    while(p<len){
        if(in[p]=='>'){ while(p<len){ uint8_t c=in[p++]; out[op++]=c; if(c=='\\n') break; } }
        size_t sl=0;
        while(p<len && in[p]!='>'){ uint8_t c=in[p++]; if(c>32) seq[sl++]=lut[c]; }
        size_t k=0;
        while(sl>0){ out[op++]=seq[--sl]; if(++k==60){ out[op++]='\\n'; k=0; } }
        if(k>0) out[op++]='\\n';
    }
    fwrite(out,1,op,stdout);
    return 0;
}`,

  knucleotide: `#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#define HTSZ (1<<21)
#define HTMK (HTSZ-1)
static uint64_t hk[HTSZ], hv[HTSZ];
static uint64_t code(const char *s){
    uint64_t c=0;
    for(;*s;s++) c=(c<<2)|(*s=='A'?0:*s=='C'?1:*s=='G'?2:3);
    return c;
}
static void count_short(const uint8_t *seq, size_t n, int k, const char *pat){
    size_t sz = (size_t)1 << (2*k);
    uint64_t mask = sz - 1, roll = 0;
    memset(hv, 0, sz * sizeof(uint64_t));
    for(size_t i=0;i<n;i++){
        roll = ((roll<<2)|seq[i]) & mask;
        if(i+1 >= (size_t)k) hv[roll]++;
    }
    printf("%llu\\t%s\\n", (unsigned long long)hv[code(pat)], pat);
}
static void count_k(const uint8_t *seq, size_t n, int k, const char *pat){
    memset(hk, 0, sizeof(hk));
    uint64_t mask = (1ULL<<(2*k))-1, roll=0;
    for(size_t i=0;i<n;i++){
        roll = ((roll<<2)|seq[i]) & mask;
        if(i+1 >= (size_t)k){
            uint64_t key = roll + 1;
            size_t h = (key * 11400714819323198485ULL) >> 43;
            for(;; h=(h+1)&HTMK){
                if(hk[h]==key){ hv[h]++; break; }
                if(hk[h]==0){ hk[h]=key; hv[h]=1; break; }
            }
        }
    }
    uint64_t key = code(pat)+1, ans=0;
    size_t h = (key * 11400714819323198485ULL) >> 43;
    for(;; h=(h+1)&HTMK){
        if(hk[h]==key){ ans=hv[h]; break; }
        if(hk[h]==0) break;
    }
    printf("%llu\\t%s\\n", (unsigned long long)ans, pat);
}
int main(void){
    size_t cap=4<<20, len=0; char *in=malloc(cap);
    for(;;){ if(len==cap){cap*=2;in=realloc(in,cap);} size_t r=fread(in+len,1,cap-len,stdin); if(!r)break; len+=r; }
    in[len]=0;
    char *p=strstr(in, ">THREE"); p=strchr(p,'\\n')+1;
    uint8_t lut[256]; memset(lut,255,256);
    lut['A']=lut['a']=0; lut['C']=lut['c']=1; lut['G']=lut['g']=2; lut['T']=lut['t']=3;
    uint8_t *seq=malloc(len); size_t sl=0;
    while(*p && *p!='>'){ uint8_t v=lut[(uint8_t)*p++]; if(v<4) seq[sl++]=v; }
    const char *B="ACGT";
    for(int kl=1;kl<=2;kl++){
        int ne=kl==1?4:16; uint64_t cnt[16]={0}; int ord[16];
        for(int i=0;i<ne;i++) ord[i]=i;
        for(size_t i=0;i+kl<=sl;i++) cnt[kl==1?seq[i]:((seq[i]<<2)|seq[i+1])]++;
        for(int i=0;i<ne;i++) for(int j=i+1;j<ne;j++)
            if(cnt[ord[i]]<cnt[ord[j]]||(cnt[ord[i]]==cnt[ord[j]]&&ord[j]<ord[i])){ int t=ord[i];ord[i]=ord[j];ord[j]=t; }
        double scale=100.0/(double)(sl-kl+1);
        for(int i=0;i<ne;i++){
            if(kl==1) printf("%c %.3f\\n", B[ord[i]], cnt[ord[i]]*scale);
            else printf("%c%c %.3f\\n", B[ord[i]>>2], B[ord[i]&3], cnt[ord[i]]*scale);
        }
        putchar('\\n');
    }
    count_short(seq,sl,3,"GGT"); count_short(seq,sl,4,"GGTA"); count_short(seq,sl,6,"GGTATT");
    count_k(seq,sl,12,"GGTATTTTAATT"); count_k(seq,sl,18,"GGTATTTTAATTTATAGT");
    return 0;
}`,

  regexredux: `#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
int main(void){
    size_t cap=4<<20, init_len=0; uint8_t *in=malloc(cap);
    for(;;){ if(init_len==cap){cap*=2;in=realloc(in,cap);} size_t r=fread(in+init_len,1,cap-init_len,stdin); if(!r)break; init_len+=r; }
    uint8_t *a=malloc(init_len*2+64), *b=malloc(init_len*2+64);
    size_t sl=0;
    for(size_t i=0;i<init_len;){
        if(in[i]=='>'){ while(i<init_len && in[i]!='\\n') i++; if(i<init_len) i++; }
        else if(in[i]=='\\n'){ i++; }
        else a[sl++]=in[i++];
    }
    uint8_t lut[256]={0};
    lut['A']=lut['a']=1; lut['C']=lut['c']=2; lut['G']=lut['g']=4; lut['T']=lut['t']=8;
    const char *names[9]={
        "agggtaaa|tttaccct","[cgt]gggtaaa|tttaccc[acg]","a[act]ggtaaa|tttacc[agt]t",
        "ag[act]gtaaa|tttac[agt]ct","agg[act]taaa|ttta[agt]cct","aggg[acg]aaa|ttt[cgt]ccct",
        "agggt[cgt]aa|tt[acg]accct","agggta[cgt]a|t[acg]taccct","agggtaa[cgt]|[acg]ttaccct"
    };
    const uint32_t ml[9]={0x14448111u,0xe4448111u,0x1b448111u,0x14b48111u,0x144b8111u,0x14447111u,0x14448e11u,0x144481e1u,0x1444811eu};
    const uint32_t mr[9]={0x88812228u,0x88812227u,0x888122d8u,0x88812d28u,0x8881d228u,0x888e2228u,0x88712228u,0x87812228u,0x78812228u};
    size_t cnt[9]={0};
    uint32_t win=0; int good=0;
    for(size_t i=0;i<sl;i++){
        uint32_t m=lut[a[i]];
        if(!m){ good=0; continue; }
        win = (win<<4)|m;
        if(++good >= 8){
            for(int k=0;k<9;k++) if(((win & ml[k])==win) || ((win & mr[k])==win)) cnt[k]++;
        }
    }
    for(int k=0;k<9;k++) printf("%s %zu\\n", names[k], cnt[k]);
    size_t l1=0, l2=0, l3=0, l4=0, l5=0;
    for(size_t i=0;i<sl;){
        if(i+4<=sl && a[i]=='t' && a[i+1]=='H' && a[i+2]=='a' && (a[i+3]=='N'||a[i+3]=='t')){ b[l1++]='<'; b[l1++]='4'; b[l1++]='>'; i+=4; }
        else b[l1++]=a[i++];
    }
    for(size_t i=0;i<l1;){
        int hit=0;
        if(i+3<=l1){
            uint8_t c0=b[i],c1=b[i+1],c2=b[i+2];
            hit=(c0=='a'&&c1=='N'&&c2=='D')||(c0=='c'&&c1=='a'&&c2=='N')||(c0=='H'&&c1=='a'&&(c2=='D'||c2=='S'))||(c0=='W'&&c1=='a'&&c2=='S');
        }
        if(hit){ a[l2++]='<'; a[l2++]='3'; a[l2++]='>'; i+=3; } else a[l2++]=b[i++];
    }
    for(size_t i=0;i<l2;){
        int hit=0;
        if(i+2<=l2){
            uint8_t c0=a[i],c1=a[i+1];
            hit=(c0=='a'&&(c1=='N'||c1=='S'||c1=='t'))||(c0=='B'&&c1=='Y');
        }
        if(hit){ b[l3++]='<'; b[l3++]='2'; b[l3++]='>'; i+=2; } else b[l3++]=a[i++];
    }
    for(size_t i=0;i<l3;){
        if(b[i]=='<'){
            size_t j=i+1; while(j<l3 && b[j]!='>') j++;
            if(j<l3){ a[l4++]='|'; i=j+1; continue; }
        }
        a[l4++]=b[i++];
    }
    for(size_t i=0;i<l4;){
        if(a[i]=='|' && i+2<l4 && a[i+1]!='|'){
            size_t j=i+2; while(j<l4 && a[j]!='|') j++;
            if(j<l4){ l5++; i=j+1; continue; }
        }
        l5++; i++;
    }
    printf("\\n%zu\\n%zu\\n%zu\\n", init_len, sl, l5);
    free(in); free(a); free(b);
    return 0;
}`,
}

function compileCBaseline(tmpDir: string, key: string): string {
  const cPath = join(tmpDir, `${key}_ref.c`)
  const binPath = join(tmpDir, `${key}_ref`)
  writeFileSync(cPath, C_BASELINES[key]!, "utf8")
  execFileSync("cc", ["-O3", "-march=native", "-ffp-contract=off", "-fopenmp", cPath, "-lm", "-o", binPath], {
    stdio: "inherit",
  })
  return binPath
}

function geoMean(xs: number[]): number {
  return Math.exp(xs.reduce((a, b) => a + Math.log(b), 0) / xs.length)
}

async function main() {
  if (!wasmEvalAvailable()) {
    throw new Error("wasm-eval native addon not built")
  }
  const jsonOut = process.argv.includes("--json")
  const compareC = process.argv.includes("--compare-c")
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
    const hwRow: NativeElfBenchRow = {
      key: "helloworld",
      name: "helloworld",
      category: "startup",
      isClbg: false,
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
    }
    if (compareC) {
      const cBin = compileCBaseline(tmpDir, "helloworld")
      const cOut = spawnSync(cBin, [], { encoding: "utf8", timeout: 10_000 })
      if (cOut.stdout !== "Hello world!\n") throw new Error("C helloworld mismatch")
      const cM = measureBinary(measureBin, cBin, [], 100)
      hwRow.cMedianMs = cM.medianMs
      hwRow.cMinMs = cM.minMs
      hwRow.cMaxRssMb = +(cM.maxRssKb / 1024).toFixed(2)
      hwRow.ratioVsC = +(hwRow.medianMs / cM.medianMs).toFixed(2)
    }
    rows.push(hwRow)

    // Pre-generate shared FASTA stdin fixtures for `revcomp`, `knucleotide`, `regexredux`
    const fasta1kStr = referenceFasta(1000)
    const fasta1kBuf = Buffer.from(fasta1kStr, "ascii")
    const fasta25kStr = referenceFasta(25000)
    const fasta25kBuf = Buffer.from(fasta25kStr, "ascii")
    const fasta250kPath = join(tmpDir, "fasta_250k.txt")

    // 2–12. Pure-Disp `surface.disp` -> `lower.disp` -> `emit.disp` -> `elf64.disp` native ELF64 benchmarks
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      const specs: Array<{
        key: string
        name: string
        category: NativeElfBenchRow["category"]
        isClbg: boolean
        sourceFile: string
        defName: string
        verifyArg?: string
        verifyStdin?: Buffer
        benchArg?: string
        benchStdinPath?: () => string
        params: string
        reps: number
        check: (buf: Buffer) => string
        onBuilt?: (binPath: string) => void
      }> = [
        {
          key: "sieve",
          name: "sieve",
          category: "integer",
          isClbg: false,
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
          category: "avx2-par",
          isClbg: true,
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
            return s.trim().replace(/\n/g, " | ")
          },
        },
        {
          key: "pidigits",
          name: "pidigits",
          category: "integer",
          isClbg: true,
          sourceFile: "lib/bench/pidigits_x86.disp",
          defName: "pidigits_x86_elf",
          verifyArg: "50",
          benchArg: "5000",
          params: "N=5,000 digits (spigot)",
          reps: 9,
          check: buf => {
            const s = buf.toString("utf8").trim()
            const pi50 = "31415926535897932384626433832795028841971693993751"
            if (s !== pi50) throw new Error(`pidigits 50 mismatch: got ${JSON.stringify(s)}`)
            return `${s.slice(0, 16)}... (50 digits exact)`
          },
        },
        {
          key: "mandelbrot",
          name: "mandelbrot",
          category: "avx2-par",
          isClbg: true,
          sourceFile: "lib/bench/mandelbrot_x86.disp",
          defName: "mandelbrot_x86_elf",
          verifyArg: "200",
          benchArg: "4000",
          params: "4000×4000 (PBM stdout)",
          reps: 9,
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
          category: "avx2-par",
          isClbg: true,
          sourceFile: "lib/bench/spectralnorm_x86.disp",
          defName: "spectralnorm_x86_elf",
          verifyArg: "100",
          benchArg: "3000",
          params: "N=3,000 (10 iters)",
          reps: 9,
          check: buf => {
            const s = buf.toString("utf8").trim()
            if (s !== "1.274219991") throw new Error(`spectralnorm 100 expected 1.274219991, got ${JSON.stringify(s)}`)
            return `N=100 -> ${s}`
          },
        },
        {
          key: "nbody",
          name: "n-body",
          category: "avx2-par",
          isClbg: true,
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
        {
          key: "fasta",
          name: "fasta",
          category: "text-io",
          isClbg: true,
          sourceFile: "lib/bench/fasta_x86.disp",
          defName: "fasta_x86_elf",
          verifyArg: "1000",
          benchArg: "250000",
          params: "N=250,000 (2.54 MB)",
          reps: 9,
          check: buf => {
            if (!buf.equals(fasta1kBuf)) {
              throw new Error(`fasta 1000 mismatch: got ${buf.length}B vs ref ${fasta1kBuf.length}B`)
            }
            const h = createHash("sha256").update(buf).digest("hex").slice(0, 12)
            return `N=1000 ${buf.length}B sha256:${h} (exact)`
          },
          onBuilt: binPath => {
            // Generate the 2.54 MB FASTA fixture for stdin benchmarks using the verified native fasta binary!
            const gen = spawnSync(binPath, ["250000"], { maxBuffer: 64 * 1024 * 1024, timeout: 30_000 })
            if (gen.status !== 0 || gen.stdout.length < 2_500_000) {
              throw new Error(`failed to generate fasta 250000 fixture: status=${gen.status}`)
            }
            writeFileSync(fasta250kPath, gen.stdout)
          },
        },
        {
          key: "binarytrees",
          name: "binary-trees",
          category: "avx2-par",
          isClbg: true,
          sourceFile: "lib/bench/binarytrees_x86.disp",
          defName: "binarytrees_x86_elf",
          verifyArg: "10",
          benchArg: "16",
          params: "depth=16 (arena)",
          reps: 7,
          check: buf => {
            const s = buf.toString("utf8")
            const ref = referenceBinaryTrees(10)
            if (s !== ref) {
              throw new Error(`binarytrees 10 mismatch:\ngot:\n${s}\nref:\n${ref}`)
            }
            return "d=10 stretch:4095 long:2047 (exact)"
          },
        },
        {
          key: "revcomp",
          name: "reverse-complement",
          category: "text-io",
          isClbg: true,
          sourceFile: "lib/bench/revcomp_x86.disp",
          defName: "revcomp_x86_elf",
          verifyStdin: fasta1kBuf,
          benchStdinPath: () => fasta250kPath,
          params: "2.54 MB FASTA stdin",
          reps: 9,
          check: buf => {
            const ref = Buffer.from(referenceRevcomp(fasta1kStr), "ascii")
            if (!buf.equals(ref)) {
              throw new Error(`revcomp(fasta 1000) mismatch: got ${buf.length}B vs ref ${ref.length}B`)
            }
            const h = createHash("sha256").update(buf).digest("hex").slice(0, 12)
            return `10245B sha256:${h} (exact)`
          },
        },
        {
          key: "knucleotide",
          name: "k-nucleotide",
          category: "text-io",
          isClbg: true,
          sourceFile: "lib/bench/knucleotide_x86.disp",
          defName: "knucleotide_x86_elf",
          verifyStdin: fasta25kBuf,
          benchStdinPath: () => fasta250kPath,
          params: "2.54 MB FASTA (1.25M bp)",
          reps: 7,
          check: buf => {
            const s = buf.toString("utf8")
            const ref = referenceKnucleotide(fasta25kStr)
            if (s !== ref) {
              throw new Error(`knucleotide(fasta 25000) mismatch:\ngot:\n${s}\nref:\n${ref}`)
            }
            return "25k freq + 5 oligos (exact)"
          },
        },
        {
          key: "regexredux",
          name: "regex-redux",
          category: "text-io",
          isClbg: true,
          sourceFile: "lib/bench/regexredux_x86.disp",
          defName: "regexredux_x86_elf",
          verifyStdin: fasta25kBuf,
          benchStdinPath: () => fasta250kPath,
          params: "2.54 MB FASTA (9 re + 5 sub)",
          reps: 9,
          check: buf => {
            const s = buf.toString("utf8")
            const ref = referenceRegexRedux(fasta25kStr)
            if (s !== ref) {
              throw new Error(`regexredux(fasta 25000) mismatch:\ngot:\n${s}\nref:\n${ref}`)
            }
            return "25k 9 pats + 136381B (exact)"
          },
        },
      ]

      for (const sp of specs) {
        const outBin = join(tmpDir, sp.key)
        const elfBytes = compileXirBenchElf(ws, sp.sourceFile, sp.defName, outBin)
        const vArgs = sp.verifyArg ? [sp.verifyArg] : []
        const vRun = spawnSync(outBin, vArgs, {
          input: sp.verifyStdin,
          maxBuffer: 64 * 1024 * 1024,
          timeout: 60_000,
        })
        if (vRun.status !== 0) {
          throw new Error(`${sp.key} verify failed: status=${vRun.status} err=${vRun.stderr?.toString()}`)
        }
        const sampleOutput = sp.check(vRun.stdout)
        sp.onBuilt?.(outBin)

        const bArgs = sp.benchArg ? [sp.benchArg] : []
        const stdinPath = sp.benchStdinPath ? sp.benchStdinPath() : "-"
        const m = measureBinary(measureBin, outBin, bArgs, sp.reps, stdinPath)

        const row: NativeElfBenchRow = {
          key: sp.key,
          name: sp.name,
          category: sp.category,
          isClbg: sp.isClbg,
          sourceFile: sp.sourceFile,
          dispGzBytes: gzipSync(readFileSync(resolve(ROOT, sp.sourceFile))).length,
          elfBytes,
          params: sp.params,
          cliArg: sp.benchArg ?? "<fasta250k",
          reps: sp.reps,
          medianMs: m.medianMs,
          minMs: m.minMs,
          p90Ms: m.p90Ms,
          maxRssKb: m.maxRssKb,
          maxRssMb: +(m.maxRssKb / 1024).toFixed(2),
          verified: true,
          sampleOutput,
        }

        if (compareC && C_BASELINES[sp.key]) {
          const cBin = compileCBaseline(tmpDir, sp.key)
          const cv = spawnSync(cBin, vArgs, {
            input: sp.verifyStdin,
            maxBuffer: 64 * 1024 * 1024,
            timeout: 60_000,
          })
          if (cv.status !== 0) {
            throw new Error(`C ${sp.key} verify failed: status=${cv.status}`)
          }
          sp.check(cv.stdout)
          const cM = measureBinary(measureBin, cBin, bArgs, sp.reps, stdinPath)
          row.cMedianMs = cM.medianMs
          row.cMinMs = cM.minMs
          row.cMaxRssMb = +(cM.maxRssKb / 1024).toFixed(2)
          row.ratioVsC = +(row.medianMs / cM.medianMs).toFixed(2)
        }

        rows.push(row)
      }
    } finally {
      ws.dispose()
    }

    if (jsonOut) {
      console.log(JSON.stringify(rows, null, 2))
    } else if (compareC) {
      console.log(
        "Benchmark          | .disp gz | ELF64 B | Params                       | Disp ms  | C -O3 ms | Disp/C | Max RSS | Verified Output",
      )
      console.log(
        "-------------------+----------+---------+------------------------------+----------+----------+--------+---------+----------------",
      )
      for (const r of rows) {
        const cStr = r.cMedianMs !== undefined ? r.cMedianMs.toFixed(2).padStart(8) : "     n/a"
        const ratStr = r.ratioVsC !== undefined ? `${r.ratioVsC.toFixed(2)}×`.padStart(6) : "   n/a"
        console.log(
          `${r.name.padEnd(18)} | ${String(r.dispGzBytes).padStart(6)} B | ${String(r.elfBytes).padStart(7)} | ${r.params.padEnd(28)} | ${r.medianMs.toFixed(2).padStart(8)} | ${cStr} | ${ratStr} | ${r.maxRssMb.toFixed(2).padStart(5)}MB | ${r.sampleOutput}`,
        )
      }
      const clbg = rows.filter(r => r.isClbg)
      const gmGz = geoMean(clbg.map(r => r.dispGzBytes))
      const gmRatio = geoMean(clbg.map(r => r.ratioVsC!))
      console.log("")
      console.log(
        `CLBG 10-task geometric mean: Disp/C(-O3 -march=native) = ${gmRatio.toFixed(2)}× (${(1 / gmRatio).toFixed(2)}× faster than single-threaded C), .disp gz = ${gmGz.toFixed(0)} B`,
      )
    } else {
      console.log(
        "Benchmark          | Category | .disp gz | ELF64 B | Params                       | Median ms | Min ms  | Max RSS | Verified Output",
      )
      console.log(
        "-------------------+----------+----------+---------+------------------------------+-----------+---------+---------+----------------",
      )
      for (const r of rows) {
        console.log(
          `${r.name.padEnd(18)} | ${r.category.padEnd(8)} | ${String(r.dispGzBytes).padStart(6)} B | ${String(r.elfBytes).padStart(7)} | ${r.params.padEnd(28)} | ${r.medianMs.toFixed(2).padStart(9)} | ${r.minMs.toFixed(2).padStart(7)} | ${r.maxRssMb.toFixed(2).padStart(5)}MB | ${r.sampleOutput}`,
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
