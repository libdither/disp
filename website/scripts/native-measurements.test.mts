import { readFileSync } from "node:fs"
import assert from "node:assert/strict"
import { test } from "node:test"
import { matchedResults, parseSamples, summarize, tasks, type NativeRecord, type NativeRun } from "../src/lib/status/native-measurements.js"

const hash = "a".repeat(64)
const row: NativeRecord = {
  key: "mandelbrot", name: "mandelbrot", category: "numeric", isClbg: true, workers: 1, cWorkers: 4, cEntry: "mandelbrot-gcc-6",
  sourceFile: "bench/clbg/mandelbrot.disp", cliArg: "200", params: "200×200 PBM", dispGzBytes: 999, elfBytes: 96000,
  sampleOutput: "5012 B", sourceSha256: hash, binarySha256: hash, cBinarySha256: hash, stdoutSha256: hash,
  samples: [[1000, 1024, 900], [4000, 2048, 3800], [2000, 512, 1700], [3000, 512, 2600]],
  cSamples: [[500, 2048, 470], [2000, 1024, 1800], [1000, 512, 900], [1500, 512, 1400]],
}

test("restores pair order, including odd pairs and single-program runs", () => {
  const lines = "1000000 12 100\n2000000 34 180\n3000000 56 211\n4000000 78 310\n"
  assert.deepEqual(parseSamples(lines, 2, true), {
    samples: [[1000, 12, 100], [4000, 78, 310]],
    cSamples: [[2000, 34, 180], [3000, 56, 211]],
  })
  assert.deepEqual(parseSamples(lines, 4, false).samples.map(s => s[0]), [1000, 2000, 3000, 4000])
  assert.throws(() => parseSamples(lines, 3, true))
  assert.throws(() => parseSamples("1000 -10 123", 1, false))
})

test("uses the median of both central samples, nearest-rank p90, peak RSS and paired intervals", () => {
  assert.partialDeepStrictEqual(summarize(row), {
    medianMs: 2.5, minMs: 1, p90Ms: 4, cMedianMs: 1.25, maxRssMb: 2, cMaxRssMb: 2,
    ratioVsC: 2, ratio95: [2, 2], reps: 4,
  })
})

test("rejects incomplete outputs, invalid observations and missing partners", () => {
  assert.throws(() => summarize({ ...row, stdoutSha256: "" }))
  assert.throws(() => summarize({ ...row, key: "regexredux" }))
  assert.throws(() => summarize({ ...row, samples: [[0, 32, 70]], cSamples: [[2, 16, 1]] }))
  assert.throws(() => summarize({ ...row, samples: row.samples.slice(1) }))
})

test("publishes only a complete matched suite, in canonical order", () => {
  const run: NativeRun = {
    version: 2, revision: hash.slice(0, 40), harnessSha256: hash, compilerSha256: hash,
    recordedAt: "2026-01-01T00:00:00Z", warmups: 2, order: "alternating, Disp first",
    units: "wall us, peak RSS KiB, CPU us",
    machine: { cpu: "test", logicalCpus: 16, cThreads: 4, compiler: "test", flags: [], node: "test", system: "Linux" },
    records: tasks.map(key => ({
      ...row, key, isClbg: key !== "helloworld", stdinSha256: hash,
      samples: Array(30).fill(row.samples[0]), cSamples: Array(30).fill(row.cSamples![0]),
    })).reverse(),
  }
  assert.deepEqual(matchedResults(run).map(r => r.key), tasks)
  assert.throws(() => matchedResults({ ...run, records: run.records.slice(1) }))
  run.records[0]!.cSamples = undefined
  assert.throws(() => matchedResults(run))
})

test("the published native ledger and startup value come from the same raw pairs", () => {
  const website = (file: string) => JSON.parse(readFileSync(new URL("../" + file, import.meta.url), "utf8"))
  const run: NativeRun = website("static/benchmarks/native.json")
  const expected = matchedResults(run)
  const summary = website("src/lib/status/lang-hypervolume.json")
  const ledger = website("src/lib/status/status-numbers.json")
  assert.deepEqual(summary.dispNativeSummary.rows, expected)
  assert.equal(summary.dispNativeSummary.revision, run.revision)
  assert.deepEqual(ledger.dispNativeElf, expected)
  assert.equal(ledger.dispD4[0].startupMs, expected.find(r => r.key === "helloworld")!.medianMs)
  const variants = website("src/lib/status/benchmark-variants.json").byBenchmark
  for (const r of expected.filter(r => r.isClbg)) {
    const entries: { id: string, langId: string, elapsedSec: number, calibrated?: boolean, gzBytes: number }[] = variants["d1:" + r.key]
    const m = r.cEntry?.match(/-(gcc|clang)-(\d+)$/)
    const anchor = (m && entries.find(v => v.id === `c:${m[1]}:${m[2]}`)) ??
      entries.filter(v => v.langId === "c").reduce((a, b) => (a.elapsedSec <= b.elapsedSec ? a : b))
    const disp = entries.find(v => v.langId === "disp-today")!
    assert.equal(disp.calibrated, true)
    assert.ok(Math.abs(disp.elapsedSec - Math.max(0.01, anchor.elapsedSec * r.ratioVsC!)) < 0.05)
    assert.equal(disp.gzBytes, r.dispGzBytes)
  }
})
