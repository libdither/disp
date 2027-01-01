import { existsSync, readFileSync, statSync } from "node:fs"
import assert from "node:assert/strict"
import { test } from "node:test"
import {
  ALL_METRIC_IDS,
  AXIS_PRESETS,
  DEFAULT_X_SET,
  DEFAULT_Y_SET,
  METRIC_DEFS,
  PERF_Y_SET,
  applyZoomWindow,
  autoFitDomain,
  buildAxisSpec,
  detectParetoPair,
  niceLinearTicks,
  niceLogTicks,
  parseMetricList,
  readLangMetric,
} from "../src/lib/status/axis-composer.js"

const website = (file: string) => JSON.parse(readFileSync(new URL("../" + file, import.meta.url), "utf8"))

test("default /status plot is Performance (startup + compile + speed + memory) vs Code Size with Pareto pairing", () => {
  assert.deepEqual(DEFAULT_Y_SET, ["startup", "compileTime", "speed", "memory"])
  assert.deepEqual(DEFAULT_X_SET, ["size"])
  assert.equal(AXIS_PRESETS[0]?.id, "perf-size")
  assert.deepEqual(AXIS_PRESETS[0]?.y, PERF_Y_SET)
  assert.deepEqual(AXIS_PRESETS[0]?.x, ["size"])
  assert.equal(buildAxisSpec(DEFAULT_Y_SET, false).title, "Performance")
  assert.equal(buildAxisSpec(DEFAULT_X_SET, true).title, "Code Size")
  assert.deepEqual(detectParetoPair(["size"], PERF_Y_SET), { kind: "suite-ps", swapped: false })
  assert.deepEqual(detectParetoPair(PERF_Y_SET, ["size"]), { kind: "suite-ps", swapped: true })
  assert.deepEqual(detectParetoPair(["assurance"], PERF_Y_SET), { kind: "suite-pa", swapped: false })
  assert.deepEqual(detectParetoPair(PERF_Y_SET, ["assurance"]), { kind: "suite-pa", swapped: true })
})

test("discrete T0-T4 safety tiers are retired in favor of Continuous Assurance (0-100)", () => {
  assert.equal((ALL_METRIC_IDS as string[]).includes("safety"), false, "legacy safety metric removed")
  assert.ok(ALL_METRIC_IDS.includes("assurance"), "continuous assurance metric present")
  assert.equal(METRIC_DEFS.assurance.scale, "linear")
  assert.equal(METRIC_DEFS.assurance.min, 0)
  assert.equal(METRIC_DEFS.assurance.max, 100)
  assert.deepEqual(parseMetricList("safety", ["size"]), ["assurance"], "legacy ?x=safety maps to assurance")
  assert.ok(AXIS_PRESETS.some(p => p.id === "perf-assurance" && p.x[0] === "assurance"))

  const summary = website("src/lib/status/lang-hypervolume.json")
  assert.ok(summary.assuranceMeta?.calibrationPresent, "blind Astra+Neon calibration present")
  assert.equal(summary.assuranceMeta?.calibration?.nCases, 50)
  for (const l of summary.languages) {
    assert.equal("tier" in l, false, `${l.id} has no legacy discrete tier`)
    assert.ok(l.assurance >= 0 && l.assurance <= 100, `${l.id} assurance in [0,100]`)
    assert.ok(l.assuranceLo <= l.assurance && l.assurance <= l.assuranceHi, `${l.id} valid CI`)
    assert.ok(l.assuranceBreakdown && typeof l.assuranceBreakdown.lang === "number", `${l.id} breakdown present`)
  }
  const byId = new Map<string, { assurance: number; d1?: { frontierPA?: [number, number][] } }>(
    summary.languages.map((l: { id: string; assurance: number; d1?: { frontierPA?: [number, number][] } }) => [l.id, l]),
  )
  assert.ok(byId.get("disp-today")!.assurance > byId.get("lean4")!.assurance)
  assert.ok(byId.get("lean4")!.assurance > byId.get("rust")!.assurance)
  assert.ok(byId.get("rust")!.assurance > byId.get("c")!.assurance)
  assert.ok((byId.get("c")!.d1?.frontierPA?.length ?? 0) >= 2, "C exposes multi-profile Perf vs Assurance trade-off")
})

test("autoFitDomain, applyZoomWindow, and adaptive tick generators tighten plot real estate", () => {
  const [xLo, xHi] = autoFitDomain([520, 1546], "log", 200, 3000, undefined, 0.08)
  assert.ok(xLo > 400 && xLo < 520, `tightened log min ${xLo}`)
  assert.ok(xHi > 1546 && xHi < 1900, `tightened log max ${xHi}`)

  const [yLo, yHi] = autoFitDomain([22.8, 94.4], "linear", 0, 100, [0, 100], 0.09)
  assert.ok(yLo >= 10 && yLo <= 20, `tightened linear min ${yLo}`)
  assert.equal(yHi, 100)

  const [zLo, zHi] = applyZoomWindow(xLo, xHi, "log", 0.25, 0.75)
  assert.ok(zLo > xLo && zHi < xHi)
  assert.ok(Math.abs(Math.log10(zLo * zHi) - Math.log10(xLo * xHi)) < 1e-6, "centered log zoom preserves geometric center")

  const tightTicks = niceLogTicks(520, 1150, 6)
  assert.ok(tightTicks.length >= 3, `sub-decade log span has >=3 ticks, got ${tightTicks}`)
  assert.ok(tightTicks.every(t => t > 520 && t < 1150))

  const linTicks = niceLinearTicks(60, 88, 5)
  assert.ok(linTicks.length >= 4 && linTicks.every(t => t >= 60 && t <= 88))
})

test("legacy native.json and scripts/bench-clbg.py are retired and status summaries come directly from bench-suite.json", () => {
  assert.equal(existsSync(new URL("../static/benchmarks/native.json", import.meta.url)), false)
  assert.equal(existsSync(new URL("../../scripts/bench-clbg.py", import.meta.url)), false)

  const summary = website("src/lib/status/lang-hypervolume.json")
  const ledger = website("src/lib/status/status-numbers.json")
  const suite = website("src/lib/status/bench-suite.json")
  assert.equal(existsSync(new URL("../src/lib/status/benchmark-variants.json", import.meta.url)), false, "monolithic benchmark-variants.json removed")
  const variants: Record<string, { id: string; langId: string; elapsedSec: number; calibrated?: boolean; gzBytes: number }[]> = {}
  for (const dom of ["d1", "d2", "d3", "d4", "d5", "d6"]) {
    Object.assign(variants, website(`src/lib/status/variants/${dom}.json`).byBenchmark)
  }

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
    const dispStrict =
      entries.find(v => v.langId === "disp-today" && v.id.includes(":opt:strict-algo")) ??
      entries.find(v => v.langId === "disp-today" && v.id.includes(":strict-algo")) ??
      entries.find(v => v.langId === "disp-today")!
    assert.ok(!dispStrict.calibrated)
    assert.ok(Math.abs(dispStrict.elapsedSec - (m.gccMs * dispCell.ratio) / 1000) < 0.002)
    assert.equal(dispStrict.gzBytes, dispCell.gzBytes)
  }

  const dispLang = summary.languages.find((l: { id: string }) => l.id === "disp-today")!
  assert.ok(dispLang.d1 && dispLang.d3 && dispLang.d4 && dispLang.d6, "Disp has direct D1, D3, D4, and D6 stats")
  assert.ok(dispLang.compileMs > 0, "Disp has direct paired compileMs")
  assert.equal(ledger.dispD4[0].startupMs, dispLang.d4.startupMs)

  // Every language with warmSpeed has jitMeasured=true and valid positive slowdown
  const warmLangs = summary.languages.filter((l: { warmSpeed?: { rawValue?: number } }) => Boolean(l.warmSpeed))
  assert.ok(warmLangs.length >= 10, `expected >= 10 JIT languages with warmSpeed, got ${warmLangs.length}`)
  let multiWarmCount = 0
  for (const wl of warmLangs) {
    assert.equal(wl.jitMeasured, true)
    assert.ok(wl.warmSpeed.rawValue > 0 && wl.warmSpeed.score >= 0 && wl.warmSpeed.score <= 100)
    assert.ok(wl.d1?.frontierPSWarm && wl.d1.frontierPSWarm.length >= 1, `${wl.id} has warm perf frontier`)
    if (wl.d1.frontierPSWarm.length >= 2) multiWarmCount++
  }
  assert.ok(multiWarmCount >= 14, `expected >= 14 multi-point warm perf frontiers, got ${multiWarmCount}`)

  // Every local bench/suite language has a monotonic weighted Performance Pareto curve
  const localLangs = summary.languages.filter((l: { localMeasured?: boolean; isIdeal?: boolean }) => l.localMeasured && !l.isIdeal)
  assert.ok(localLangs.length >= 34, `expected >= 34 local languages, got ${localLangs.length}`)
  let multiPsCount = 0
  for (const ll of localLangs) {
    const pts: [number, number][] = ll.d1?.frontierPS ?? []
    assert.ok(pts.length >= 1, `${ll.id} has frontierPS (got ${pts.length})`)
    if (pts.length >= 2) multiPsCount++
    for (let i = 1; i < pts.length; i++) {
      assert.ok(pts[i]![0] > pts[i - 1]![0], `${ll.id} frontierPS strictly increases in code size`)
      assert.ok(pts[i]![1] > pts[i - 1]![1], `${ll.id} frontierPS strictly increases in Performance`)
    }
    assert.equal(ll.d1.bestPerf, pts.at(-1)![1], `${ll.id} bestPerf matches top of frontierPS`)
  }
  assert.ok(multiPsCount >= 34, `expected >= 34 multi-point frontierPS languages, got ${multiPsCount}`)
})

test("per-domain variants/d{1..6}.json files exist, parse cleanly, cover all benchmarks, and stay under 1.5 MiB each", () => {
  const MAX_BYTES = 1.5 * 1024 * 1024
  const summary = website("src/lib/status/lang-hypervolume.json")
  const domains = ["d1", "d2", "d3", "d4", "d5", "d6"] as const
  const mergedKeys = new Set<string>()

  for (const dom of domains) {
    const fileUrl = new URL(`../src/lib/status/variants/${dom}.json`, import.meta.url)
    assert.equal(existsSync(fileUrl), true, `variants/${dom}.json exists`)
    const bytes = statSync(fileUrl).size
    assert.ok(bytes > 0 && bytes < MAX_BYTES, `variants/${dom}.json size ${bytes} bytes must be < 1.5 MiB`)
    const parsed = JSON.parse(readFileSync(fileUrl, "utf8")) as {
      generatedAt: string
      byBenchmark: Record<string, unknown[]>
    }
    assert.ok(typeof parsed.generatedAt === "string" && parsed.generatedAt.length > 0)
    const keys = Object.keys(parsed.byBenchmark)
    assert.ok(keys.length >= 1, `variants/${dom}.json has at least one benchmark`)
    for (const k of keys) {
      assert.ok(k.startsWith(`${dom}:`), `${k} belongs to ${dom}`)
      assert.ok(Array.isArray(parsed.byBenchmark[k]), `${k} rows is an array`)
      mergedKeys.add(k)
    }
  }

  for (const bm of summary.benchmarks as { id: string; domain: string }[]) {
    assert.ok(mergedKeys.has(bm.id), `benchmark ${bm.id} present in variants/${bm.domain}.json`)
  }
})

test("insRatio, compileRssMb metrics and Wave 7 language registry have zero duplicate IDs", () => {
  assert.ok(ALL_METRIC_IDS.includes("insRatio"))
  assert.ok(ALL_METRIC_IDS.includes("compileRssMb"))
  assert.equal(METRIC_DEFS.insRatio.label, "Retired Instructions")
  assert.equal(METRIC_DEFS.insRatio.lowerBetter, true)
  assert.equal(METRIC_DEFS.insRatio.scale, "log")
  assert.equal(METRIC_DEFS.compileRssMb.label, "Compile Peak RSS")
  assert.equal(METRIC_DEFS.compileRssMb.lowerBetter, true)
  assert.equal(METRIC_DEFS.compileRssMb.scale, "log")

  const summary = website("src/lib/status/lang-hypervolume.json")
  const ids = (summary.languages as { id: string }[]).map(l => l.id)
  assert.equal(new Set(ids).size, ids.length, "zero duplicate language IDs in lang-hypervolume.json")
  assert.equal(ids.filter(id => id === "verus").length, 1, "verus appears exactly once")

  const sampleWithOptional = { ...summary.languages[0], insRatio: 1.45, compileRssMb: 128 }
  const insCell = readLangMetric(sampleWithOptional, "insRatio", false)
  const rssCell = readLangMetric(sampleWithOptional, "compileRssMb", false)
  assert.equal(insCell.raw, 1.45)
  assert.ok(insCell.norm != null && insCell.norm > 0 && insCell.norm <= 100)
  assert.equal(rssCell.raw, 128)
  assert.ok(rssCell.norm != null && rssCell.norm > 0 && rssCell.norm <= 100)
})
