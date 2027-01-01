import assert from "node:assert/strict"
import { readFileSync } from "node:fs"
import { test } from "node:test"
import {
  AMORTIZATION_PRESETS,
  computeAmortizedTime,
  computeCrossoverCurves,
  extractAmortizationProfile,
  findExactCrossover,
  fmtDurationSec,
  rankLanguagesAmortized,
  resolveBaselineSpeed,
  type AmortizationProfile,
} from "./amortization.js"
import type { HvLangRow, StatusSummaryPayload } from "./benchmarks.js"

const summary = JSON.parse(
  readFileSync(new URL("./lang-hypervolume.json", import.meta.url), "utf8"),
) as StatusSummaryPayload

const syntheticScript: AmortizationProfile = {
  id: "script",
  label: "ScriptLang",
  family: "scripting",
  assurance: 58,
  isDisp: false,
  isIdeal: false,
  isCompiled: false,
  coldSec: 0,
  incrSec: 0,
  startupSec: 0.015,
  steadyRatio: 10.0,
}

const syntheticFastAot: AmortizationProfile = {
  id: "fast-aot",
  label: "FastAOT",
  family: "systems",
  assurance: 72,
  isDisp: false,
  isIdeal: false,
  isCompiled: true,
  coldSec: 0.4,
  incrSec: 0.2,
  startupSec: 0.001,
  steadyRatio: 1.0,
}

const syntheticSlowAot: AmortizationProfile = {
  id: "slow-aot",
  label: "SlowAOT",
  family: "verified",
  assurance: 95,
  isDisp: true,
  isIdeal: false,
  isCompiled: true,
  coldSec: 4.0,
  incrSec: 2.0,
  startupSec: 0.001,
  steadyRatio: 1.5,
}

test("computeAmortizedTime satisfies exact algebra and monotonicity in E, N, W", () => {
  const b0 = computeAmortizedTime(syntheticFastAot, { edits: 0, runs: 1, workSec: 0.1 })
  // 0.4 + 0*0.2 + 1*(0.001 + 0.1*1.0) = 0.501
  assert.ok(Math.abs(b0.totalSec - 0.501) < 1e-9)
  assert.equal(b0.coldSec, 0.4)
  assert.equal(b0.editsSec, 0)
  assert.equal(b0.startupSec, 0.001)
  assert.ok(Math.abs(b0.computeSec - 0.1) < 1e-9)
  assert.equal(b0.dominant, "cold")

  const moreEdits = computeAmortizedTime(syntheticFastAot, { edits: 10, runs: 1, workSec: 0.1 })
  assert.ok(moreEdits.totalSec > b0.totalSec, "strictly monotonic in E for compiled language")
  assert.equal(moreEdits.dominant, "edits")

  const moreRuns = computeAmortizedTime(syntheticFastAot, { edits: 0, runs: 50, workSec: 0.1 })
  assert.ok(moreRuns.totalSec > b0.totalSec, "strictly monotonic in N")
  assert.equal(moreRuns.dominant, "compute")

  const moreWork = computeAmortizedTime(syntheticFastAot, { edits: 0, runs: 1, workSec: 5.0 })
  assert.ok(moreWork.totalSec > b0.totalSec, "strictly monotonic in W")

  // Interpreted language has zero cold/edit cost regardless of E
  const s0 = computeAmortizedTime(syntheticScript, { edits: 0, runs: 10, workSec: 0.01 })
  const s100 = computeAmortizedTime(syntheticScript, { edits: 100, runs: 10, workSec: 0.01 })
  assert.equal(s0.totalSec, s100.totalSec, "interpreted language invariant to edit count E")
  assert.equal(s0.coldSec, 0)
  assert.equal(s0.editsSec, 0)

  // Shares sum to 1
  const sumShares = moreRuns.shares.cold + moreRuns.shares.edits + moreRuns.shares.startup + moreRuns.shares.compute
  assert.ok(Math.abs(sumShares - 1) < 1e-9)
})

test("findExactCrossover solves exact break-even algebra along both W and N", () => {
  // Along W with E=0, N=1:
  // Script: 0.015 + 10*W
  // FastAOT: 0.401 + 1*W
  // Crosses at W* = (0.401 - 0.015) / (10 - 1) = 0.386 / 9
  const paramsW = { edits: 0, runs: 1, workSec: 0.05 }
  const crossW = findExactCrossover(syntheticScript, syntheticFastAot, paramsW, "workSec")
  assert.ok(crossW, "expected valid W crossover")
  const expectedW = (0.401 - 0.015) / 9
  assert.ok(Math.abs(crossW.x - expectedW) < 1e-9, `expected W*=${expectedW}, got ${crossW.x}`)
  assert.equal(crossW.fasterBefore, "script")
  assert.equal(crossW.fasterAfter, "fast-aot")

  const evalA = computeAmortizedTime(syntheticScript, { ...paramsW, workSec: crossW.x }).totalSec
  const evalB = computeAmortizedTime(syntheticFastAot, { ...paramsW, workSec: crossW.x }).totalSec
  assert.ok(Math.abs(evalA - evalB) < 1e-9, "both curves match exactly at W*")
  assert.ok(Math.abs(evalA - crossW.y) < 1e-9)

  // Along N with E=5, W=0.05:
  // Script: 0 + N * (0.015 + 0.5) = 0.515 * N
  // FastAOT: (0.4 + 5*0.2) + N * (0.001 + 0.05) = 1.4 + 0.051 * N
  // Crosses at N* = 1.4 / (0.515 - 0.051) = 1.4 / 0.464
  const paramsN = { edits: 5, runs: 1, workSec: 0.05 }
  const crossN = findExactCrossover(syntheticScript, syntheticFastAot, paramsN, "runs")
  assert.ok(crossN, "expected valid N crossover")
  const expectedN = 1.4 / (0.515 - 0.051)
  assert.ok(Math.abs(crossN.x - expectedN) < 1e-9)
  assert.equal(crossN.fasterBefore, "script")
  assert.equal(crossN.fasterAfter, "fast-aot")

  const evalNA = computeAmortizedTime(syntheticScript, { ...paramsN, runs: crossN.x }).totalSec
  const evalNB = computeAmortizedTime(syntheticFastAot, { ...paramsN, runs: crossN.x }).totalSec
  assert.ok(Math.abs(evalNA - evalNB) < 1e-9, "both curves match exactly at N*")

  // Parallel curves (identical steadyRatio) never cross along W
  const clone = { ...syntheticFastAot, id: "clone", coldSec: 0.8 }
  assert.equal(findExactCrossover(syntheticFastAot, clone, paramsW, "workSec"), null)
})

test("presets produce sane orderings on synthetic and real status data", () => {
  assert.equal(AMORTIZATION_PRESETS.length, 4)
  const oneOff = AMORTIZATION_PRESETS.find(p => p.id === "one-off-cli")!
  const hotBatch = AMORTIZATION_PRESETS.find(p => p.id === "hot-batch")!
  const hiAssur = AMORTIZATION_PRESETS.find(p => p.id === "high-assurance")!

  // Synthetic sanity: scripting beats slow-AOT on One-off CLI; AOT beats scripting on Hot Batch
  const synOneOff = rankLanguagesAmortized([syntheticScript, syntheticSlowAot], oneOff.params)
  assert.equal(synOneOff[0]!.profile.id, "script")

  const synHot = rankLanguagesAmortized([syntheticScript, syntheticFastAot, syntheticSlowAot], hotBatch.params)
  assert.equal(synHot[0]!.profile.id, "fast-aot")
  assert.equal(synHot[synHot.length - 1]!.profile.id, "script")

  // Real data sanity against committed lang-hypervolume.json
  const baseline = resolveBaselineSpeed(summary.languages, { warmJit: true })
  assert.ok(baseline > 0)

  const realOneOff = rankLanguagesAmortized(summary.languages, oneOff.params, { warmJit: true })
  const jsIdx = realOneOff.findIndex(r => r.profile.id === "javascript")
  const pyIdx = realOneOff.findIndex(r => r.profile.id === "python")
  const zigIdx = realOneOff.findIndex(r => r.profile.id === "zig")
  const dispIdx = realOneOff.findIndex(r => r.profile.id === "disp-today")
  assert.ok(jsIdx >= 0 && pyIdx >= 0 && zigIdx >= 0 && dispIdx >= 0)
  assert.ok(jsIdx < zigIdx, "JS beats slow-build Zig on One-off CLI")
  assert.ok(pyIdx < dispIdx, "Python beats slow-build Disp on One-off CLI")

  const realHot = rankLanguagesAmortized(summary.languages, hotBatch.params, { warmJit: true })
  const hotTopIds = realHot.slice(0, 6).map(r => r.profile.id)
  assert.ok(hotTopIds.includes("c") || hotTopIds.includes("zig"), "fast AOT leads Hot Batch")
  const hotPyIdx = realHot.findIndex(r => r.profile.id === "python")
  const hotRustIdx = realHot.findIndex(r => r.profile.id === "rust")
  assert.ok(hotRustIdx < hotPyIdx, "Rust beats Python on Hot Batch")

  // High-Assurance Systems preset enforces minAssurance >= 65
  const realHi = rankLanguagesAmortized(summary.languages, hiAssur.params, {
    minAssurance: hiAssur.minAssurance,
    warmJit: true,
  })
  assert.ok(realHi.length >= 3, "at least 3 high-assurance languages measured")
  assert.ok(realHi.every(r => r.profile.assurance >= 65), "every ranked language meets assurance floor")
  assert.ok(realHi.some(r => r.profile.id === "disp-today"), "Disp included in High-Assurance Systems")
  assert.ok(realHi.some(r => r.profile.id === "rust"), "Rust included in High-Assurance Systems")
})

test("missing fields are handled gracefully and interpreted languages get zero compile cost", () => {
  const verus = summary.languages.find(l => l.id === "verus")
  assert.ok(verus, "verus exists in summary")
  // External-only Verus has no local runtime/startup yet → returns null cleanly
  if (!verus.localMeasured) {
    assert.equal(extractAmortizationProfile(verus), null)
  }

  const py = summary.languages.find(l => l.id === "python")!
  const pyProf = extractAmortizationProfile(py, { baselineSpeed: 1.6 })
  assert.ok(pyProf)
  assert.equal(pyProf.isCompiled, false)
  assert.equal(pyProf.coldSec, 0)
  assert.equal(pyProf.incrSec, 0)

  // Missing startup returns null cleanly without throwing
  const noStartup: HvLangRow = { ...py, d4: null }
  assert.equal(extractAmortizationProfile(noStartup), null)

  // computeCrossoverCurves returns monotonically ordered log points and valid intersections
  const curvesData = computeCrossoverCurves([syntheticScript, syntheticFastAot, syntheticSlowAot], {
    edits: 0,
    runs: 1,
    workSec: 0.05,
  })
  assert.equal(curvesData.curves.length, 3)
  assert.equal(curvesData.xValues.length, 60)
  for (let i = 1; i < curvesData.xValues.length; i++) {
    assert.ok(curvesData.xValues[i]! > curvesData.xValues[i - 1]!)
  }
  assert.ok(curvesData.intersections.length >= 1)
  assert.equal(fmtDurationSec(0.05), "50.0 ms")
  assert.equal(fmtDurationSec(125), "2m 5s")
})
