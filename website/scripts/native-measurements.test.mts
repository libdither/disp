import { existsSync, readFileSync } from "node:fs"
import assert from "node:assert/strict"
import { test } from "node:test"
import { AXIS_PRESETS, DEFAULT_X_SET, DEFAULT_Y_SET, PERF_Y_SET, buildAxisSpec } from "../src/lib/status/axis-composer.js"

const website = (file: string) => JSON.parse(readFileSync(new URL("../" + file, import.meta.url), "utf8"))

test("default /status plot is Performance (startup + compile + speed + memory) vs Code Size", () => {
  assert.deepEqual(DEFAULT_Y_SET, ["startup", "compileTime", "speed", "memory"])
  assert.deepEqual(DEFAULT_X_SET, ["size"])
  assert.equal(AXIS_PRESETS[0]?.id, "perf-size")
  assert.deepEqual(AXIS_PRESETS[0]?.y, PERF_Y_SET)
  assert.deepEqual(AXIS_PRESETS[0]?.x, ["size"])
  assert.equal(buildAxisSpec(DEFAULT_Y_SET, false).title, "Performance")
  assert.equal(buildAxisSpec(DEFAULT_X_SET, true).title, "Code Size")
})

test("legacy native.json and scripts/bench-clbg.py are retired and status summaries come directly from bench-suite.json", () => {
  assert.equal(existsSync(new URL("../static/benchmarks/native.json", import.meta.url)), false)
  assert.equal(existsSync(new URL("../../scripts/bench-clbg.py", import.meta.url)), false)

  const summary = website("src/lib/status/lang-hypervolume.json")
  const ledger = website("src/lib/status/status-numbers.json")
  const suite = website("src/lib/status/bench-suite.json")
  const variants = website("src/lib/status/benchmark-variants.json").byBenchmark

  assert.deepEqual(ledger.external.clbg, [])
  assert.deepEqual(ledger.external.plb, [])

  // Disp Native ELF64 rows come directly from bench-suite.json with preserved ELF64 sizes
  assert.ok(summary.dispNativeSummary && summary.dispNativeSummary.rows.length >= 11)
  assert.deepEqual(ledger.dispNativeElf, summary.dispNativeSummary.rows)
  assert.equal(summary.dispNativeSummary.revision, suite.gitRev)

  const matrixByTask = new Map<string, { gccMs: number; cells: Record<string, { ms: number; ratio: number; gzBytes: number; binaryBytes?: number; jitSteadyMs?: number | null }> }>(
    suite.runtimeMatrix.map((r: { task: string; gccMs: number; cells: Record<string, { ms: number; ratio: number; gzBytes: number; binaryBytes?: number; jitSteadyMs?: number | null }> }) => [r.task, r]),
  )

  for (const r of summary.dispNativeSummary.rows) {
    const m = matrixByTask.get(r.key)
    assert.ok(m, `bench-suite.json has task ${r.key}`)
    const dispCell = m.cells["disp"]
    assert.ok(dispCell, `bench-suite.json has disp cell for ${r.key}`)
    assert.equal(r.elfBytes, dispCell.binaryBytes ?? null)
    assert.equal(r.dispGzBytes, dispCell.gzBytes ?? null)
    assert.ok(Math.abs(r.medianMs - dispCell.ms) < 0.01)
  }

  for (const r of summary.dispNativeSummary.rows.filter((x: { isClbg: boolean }) => x.isClbg)) {
    const m = matrixByTask.get(r.key)!
    const dispCell = m.cells["disp"]!
    const entries: { id: string; langId: string; elapsedSec: number; calibrated?: boolean; gzBytes: number }[] = variants["d1:" + r.key]
    const dispStrict = entries.find(v => v.langId === "disp-today" && v.id.includes(":strict-algo")) ?? entries.find(v => v.langId === "disp-today")!
    assert.equal(dispStrict.calibrated, false)
    assert.ok(Math.abs(dispStrict.elapsedSec - (m.gccMs * dispCell.ratio) / 1000) < 0.002)
    assert.equal(dispStrict.gzBytes, dispCell.gzBytes)
  }

  const dispLang = summary.languages.find((l: { id: string }) => l.id === "disp-today")!
  assert.ok(dispLang.d1 && dispLang.d3 && dispLang.d4 && dispLang.d6, "Disp has direct D1, D3, D4, and D6 stats")
  assert.ok(dispLang.compileMs > 0, "Disp has direct paired compileMs")
  assert.equal(ledger.dispD4[0].startupMs, dispLang.d4.startupMs)

  // Every language with warmSpeed has jitMeasured=true and valid positive slowdown
  const warmLangs = summary.languages.filter((l: { warmSpeed?: { rawValue?: number } }) => Boolean(l.warmSpeed))
  assert.ok(warmLangs.length >= 1, "At least one JIT language exports warmSpeed")
  for (const wl of warmLangs) {
    assert.equal(wl.jitMeasured, true)
    assert.ok(wl.warmSpeed.rawValue > 0 && wl.warmSpeed.score >= 0 && wl.warmSpeed.score <= 100)
  }
})
