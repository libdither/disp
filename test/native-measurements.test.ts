import { readFileSync } from "node:fs"
import { expect, test } from "vitest"
import { matchedResults, parseSamples, summarize, tasks, type NativeRecord, type NativeRun } from "../scripts/native-measurements.js"

const hash = "a".repeat(64)
const row: NativeRecord = {
  key: "sieve", name: "sieve", category: "integer", isClbg: false, workers: 1,
  sourceFile: "sieve.disp", cliArg: "100", params: "N=100", dispGzBytes: 100, elfBytes: 200,
  sampleOutput: "25", sourceSha256: hash, binarySha256: hash, cBinarySha256: hash, stdoutSha256: hash,
  samples: [[1000, 1024, 900], [4000, 2048, 3800], [2000, 512, 1700], [3000, 512, 2600]],
  cSamples: [[500, 2048, 470], [2000, 1024, 1800], [1000, 512, 900], [1500, 512, 1400]],
}

test("restores pair order, including odd pairs and single-program runs", () => {
  const lines = "1000000 12 100\n2000000 34 180\n3000000 56 211\n4000000 78 310\n"
  expect(parseSamples(lines, 2, true)).toEqual({
    samples: [[1000, 12, 100], [4000, 78, 310]],
    cSamples: [[2000, 34, 180], [3000, 56, 211]],
  })
  expect(parseSamples(lines, 4, false).samples.map(s => s[0])).toEqual([1000, 2000, 3000, 4000])
  expect(() => parseSamples(lines, 3, true)).toThrow()
  expect(() => parseSamples("1000 -10 123", 1, false)).toThrow()
})

test("uses the median of both central samples, nearest-rank p90, peak RSS and paired intervals", () => {
  expect(summarize(row)).toMatchObject({
    medianMs: 2.5, minMs: 1, p90Ms: 4, cMedianMs: 1.25, maxRssMb: 2, cMaxRssMb: 2,
    ratioVsC: 2, ratio95: [2, 2], reps: 4,
  })
})

test("rejects incomplete outputs, invalid observations and missing partners", () => {
  expect(() => summarize({ ...row, stdoutSha256: "" })).toThrow()
  expect(() => summarize({ ...row, key: "regexredux" })).toThrow()
  expect(() => summarize({ ...row, samples: [[0, 32, 70]], cSamples: [[2, 16, 1]] })).toThrow()
  expect(() => summarize({ ...row, samples: row.samples.slice(1) })).toThrow()
})

test("publishes only a complete matched suite, in canonical order", () => {
  const run: NativeRun = {
    version: 1, revision: hash.slice(0, 40), harnessSha256: hash, evaluatorSha256: hash,
    recordedAt: "2026-01-01T00:00:00Z", warmups: 2, order: "alternating, Disp first",
    units: "wall us, peak RSS KiB, CPU us",
    machine: { cpu: "test", logicalCpus: 16, compiler: "test", flags: [], node: "test", system: "Linux" },
    records: tasks.map(key => ({
      ...row, key, isClbg: !["sieve", "helloworld"].includes(key), stdinSha256: hash,
      samples: Array(32).fill(row.samples[0]), cSamples: Array(32).fill(row.cSamples![0]),
    })).reverse(),
  }
  expect(matchedResults(run).map(r => r.key)).toEqual(tasks)
  expect(() => matchedResults({ ...run, records: run.records.slice(1) })).toThrow()
  run.records[0]!.cSamples = undefined
  expect(() => matchedResults(run)).toThrow()
})

test("the published native ledger and startup value come from the same raw pairs", () => {
  const website = (file: string) => JSON.parse(readFileSync(new URL("../website/" + file, import.meta.url), "utf8"))
  const run: NativeRun = website("static/benchmarks/native.json")
  const expected = matchedResults(run)
  const summary = website("src/lib/status/lang-hypervolume.json")
  const ledger = website("src/lib/status/status-numbers.json")
  expect(summary.dispNativeSummary.rows).toEqual(expected)
  expect(summary.dispNativeSummary.revision).toBe(run.revision)
  expect(ledger.dispNativeElf).toEqual(expected)
  expect(ledger.dispD4[0].startupMs).toBe(expected.find(r => r.key === "helloworld")!.medianMs)
  const variants = website("src/lib/status/benchmark-variants.json").byBenchmark
  for (const r of expected.filter(r => r.isClbg)) {
    const entries: { langId: string, elapsedSec: number, calibrated?: boolean, gzBytes: number }[] = variants["d1:" + r.key]
    const bestC = Math.min(...entries.filter(v => v.langId === "c").map(v => v.elapsedSec))
    const disp = entries.find(v => v.langId === "disp-today")!
    expect(disp.calibrated).toBe(true)
    expect(disp.elapsedSec).toBeCloseTo(Math.max(0.01, bestC * r.ratioVsC!), 2)
    expect(disp.gzBytes).toBe(r.dispGzBytes)
  }
})
