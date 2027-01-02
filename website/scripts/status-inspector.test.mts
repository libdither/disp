import assert from "node:assert/strict"
import { mkdtempSync, mkdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { describe, it } from "node:test"
import rawSummary from "../src/lib/status/lang-hypervolume.json" with { type: "json" }
import rawFrontierDetails from "../src/lib/status/frontier-details.json" with { type: "json" }
import rawStatusNumbers from "../src/lib/status/status-numbers.json" with { type: "json" }
import rawSuite from "../src/lib/status/bench-suite.json" with { type: "json" }
import rawD1 from "../src/lib/status/variants/d1.json" with { type: "json" }
import rawD2 from "../src/lib/status/variants/d2.json" with { type: "json" }
import rawD3 from "../src/lib/status/variants/d3.json" with { type: "json" }
import rawD4 from "../src/lib/status/variants/d4.json" with { type: "json" }
import rawD6 from "../src/lib/status/variants/d6.json" with { type: "json" }
import {
  AXIS_PRESETS,
  applyZoomWindow,
  evalAxisSet,
  PERF_Y_SET,
  readLangMetric,
  sameMetricSet,
  selectMemoryKey,
  selectSpeedKey,
} from "../src/lib/status/axis-composer.ts"
import {
  UNIT_ZOOM,
  acceptsPointerPreview,
  buildCurveAnimTracks,
  computeReversibleDuration,
  computeSheetTransform,
  createPointerPreviewState,
  easeOutCubic,
  evalCurveAnimTracks,
  isUnitZoom,
  maxTrackDisplacement,
  panZoomWindow,
  polylinePathD,
  recordPointerMove,
  resolveActiveDotIdx,
  stepPlotSelectionDot,
  suppressPointerPreview,
  toCommittedZoom,
  zoomFactorOf,
  zoomWindowAt,
} from "../src/lib/status/zoom-state.ts"
import { resolveSafeRepoFile } from "../src/lib/status/bench-sources.server.ts"
import { highlightCode, tokenizeCode } from "../src/lib/status/code-highlight.ts"
import { createSourceBundleCache } from "../src/lib/status/bench-source-cache.ts"
import { checkStatusOutputs } from "./build-lang-benchmarks.mts"
import type {
  BenchmarkVariantRow,
  BenchmarkVariantsPayload,
  FrontierDetailsPayload,
  FrontierKey,
  HvLangRow,
  StatusSummaryPayload,
} from "../src/lib/status/benchmarks.ts"
import {
  LANG_YEAR,
  computeCurvedPlotLayout,
  computeLanguageDeemphasis,
  computeLocalClutter,
  createCurvedLayoutCache,
} from "../src/lib/status/curved-labels.ts"
import {
  buildFrontierInspectorState,
  buildSingleBenchmarkInspectorState,
  buildSinglePointInspectorState,
  loadFrontierDetails,
  resetFrontierDetailsCache,
} from "../src/lib/status/dot-inspector-data.ts"

const summary = rawSummary as unknown as StatusSummaryPayload
const frontierDetails = rawFrontierDetails as unknown as FrontierDetailsPayload
const benchmarkById = new Map(summary.benchmarks.map(b => [b.id, b]))
const langById = new Map(summary.languages.map(l => [l.id, l]))

function geoMean(xs: number[]): number {
  if (xs.some(x => x <= 0)) return 0
  return Math.pow(xs.reduce((a, b) => a * b, 1), 1 / xs.length)
}

describe("frontier-details.json parity and provenance", () => {
  it("matches every frontier coordinate in lang-hypervolume.json", () => {
    let checkedDots = 0
    for (const l of summary.languages) {
      const entry = frontierDetails.byLang[l.id]
      const checks: [FrontierKey, [number, number][] | undefined][] = [
        ["ps", l.d1?.frontierPS],
        ["psWarm", l.d1?.frontierPSWarm],
        ["pa", l.d1?.frontierPA],
        ["paWarm", l.d1?.frontierPAWarm],
        ["ss", l.d1?.frontierSS],
        ["ssWarm", l.d1?.frontierSSWarm],
        ["sm", l.d1?.frontierSM],
        ["smWarm", l.d1?.frontierSMWarm],
        ["sc", l.frontierSC],
        ["web", l.d2?.frontierWeb],
      ]
      for (const [key, expected] of checks) {
        if (!expected?.length) continue
        assert.ok(entry, `missing frontierDetails entry for ${l.id}`)
        const actual = entry.frontiers[key]
        assert.ok(actual, `missing ${l.id}.${key}`)
        assert.equal(actual.length, expected.length, `${l.id}.${key} length mismatch`)
        for (let i = 0; i < expected.length; i++) {
          assert.equal(actual[i]!.x, expected[i]![0], `${l.id}.${key}[${i}].x mismatch`)
          assert.equal(actual[i]!.y, expected[i]![1], `${l.id}.${key}[${i}].y mismatch`)
          checkedDots++
        }
      }
    }
    assert.ok(checkedDots >= 900, `expected >= 900 checked dots, got ${checkedDots}`)
  })

  it("attaches exact strict-algo / verified fallback cells for every compile-time dot", () => {
    const fallbackAllowed = new Set(["disp-today", "lean4", "dafny"])
    let scDots = 0
    for (const [langId, entry] of Object.entries(frontierDetails.byLang)) {
      if (langId === "disp-ideal") continue
      for (const dot of entry.frontiers.sc ?? []) {
        scDots++
        const picks = (dot.pickIdx ?? []).map(i => entry.picks[i]!)
        assert.equal(picks.length, dot.nTasks, `${langId} ${dot.backend}:${dot.mode} pick count != nTasks`)
        let verifiedCount = 0
        for (const p of picks) {
          assert.notEqual(p.track, "tuned", `${langId} compile dot leaked tuned track on ${p.task}`)
          if (p.track === "verified") {
            assert.ok(fallbackAllowed.has(langId) && dot.mode === "opt", `unexpected verified track on ${langId} ${dot.mode}`)
            verifiedCount++
          } else {
            assert.equal(p.track, "strict-algo")
          }
        }
        assert.equal(verifiedCount, dot.verifiedTasks, `${langId} ${dot.backend}:${dot.mode} verifiedTasks mismatch`)
      }
    }
    assert.ok(scDots >= 60, `expected >= 60 compile dots, got ${scDots}`)
  })

  it("has zero stale bench/helloworld.disp paths in generated status data", () => {
    for (const [name, blob] of [
      ["lang-hypervolume.json", JSON.stringify(rawSummary)],
      ["status-numbers.json", JSON.stringify(rawStatusNumbers)],
      ["frontier-details.json", JSON.stringify(rawFrontierDetails)],
      ["variants/d4.json", JSON.stringify(rawD4)],
    ] as const) {
      assert.ok(!/(?<!lib\/)bench\/helloworld\.disp/.test(blob), `stale bench/helloworld.disp in ${name}`)
    }
  })
})

describe("dot-inspector-data scoring identities", () => {
  it("reproduces perf totals on every ps/pa frontier dot and separates dot vs language assurance", () => {
    for (const l of summary.languages) {
      for (const warmJit of [false, true]) {
        for (const pairKind of ["suite-ps", "suite-pa"] as const) {
          const pts = pairKind === "suite-ps"
            ? (warmJit && l.d1?.frontierPSWarm?.length ? l.d1.frontierPSWarm : l.d1?.frontierPS)
            : (warmJit && l.d1?.frontierPAWarm?.length ? l.d1.frontierPAWarm : l.d1?.frontierPA)
          if (!pts?.length) continue
          const st = buildFrontierInspectorState({
            lang: l,
            dotIdx: 0,
            plotTitle: "Test",
            pairKind,
            swapped: false,
            warmJit,
            xLabel: "X",
            yLabel: "Y",
            fmtX: String,
            fmtY: String,
            rawPts: pts,
            payload: frontierDetails,
            bounds: summary.bounds,
            benchmarkById,
          })
          for (const d of st.dots) {
            assert.notEqual(d.totalScore, null)
            const contribSum = d.components.reduce((s, c) => s + (c.contribution ?? 0), 0)
            assert.ok(
              Math.abs(contribSum - d.totalScore!) <= 0.35,
              `${l.id} ${pairKind} warm=${warmJit} dot=${d.dotIdx}: sum=${contribSum.toFixed(2)} vs total=${d.totalScore}`,
            )
            if (pairKind === "suite-pa") {
              assert.equal(d.assuranceBreakdown?.isDotSpecific, true)
            }
          }
        }
      }
    }

    // Specifically verify Disp's first PA dot separates its pick evidence from language-wide formal-proof
    const disp = langById.get("disp-today")!
    const dispPa = buildFrontierInspectorState({
      lang: disp,
      dotIdx: 0,
      plotTitle: "Perf vs Assurance",
      pairKind: "suite-pa",
      swapped: false,
      warmJit: false,
      xLabel: "Assurance",
      yLabel: "Performance",
      fmtX: String,
      fmtY: String,
      rawPts: disp.d1!.frontierPA!,
      payload: frontierDetails,
      bounds: summary.bounds,
      benchmarkById,
    })
    assert.equal(dispPa.dots[0]!.assuranceBreakdown?.isDotSpecific, true)
    assert.ok(dispPa.dots[0]!.assuranceBreakdown?.dotEvidenceSummary && !dispPa.dots[0]!.assuranceBreakdown.dotEvidenceSummary.includes("formal-proof"))
  })

  it("reproduces 3D Web HV on every tfb-web frontier dot", () => {
    let checked = 0
    for (const l of summary.languages) {
      const pts = l.d2?.frontierWeb
      if (!pts?.length) continue
      const st = buildFrontierInspectorState({
        lang: l,
        dotIdx: 0,
        plotTitle: "Web",
        pairKind: "tfb-web",
        swapped: false,
        warmJit: false,
        xLabel: "Tail",
        yLabel: "Throughput",
        fmtX: String,
        fmtY: String,
        rawPts: pts,
        payload: frontierDetails,
        bounds: summary.bounds,
        benchmarkById,
      })
      for (const d of st.dots) {
        if (d.totalScore == null) continue
        assert.equal(d.components.length, 3)
        const gm = geoMean(d.components.map(c => c.score))
        assert.ok(
          Math.abs(gm - d.totalScore) <= 0.25,
          `${l.id} web dot ${d.dotIdx}: gm=${gm.toFixed(2)} vs hv=${d.totalScore}`,
        )
        checked++
      }
    }
    assert.ok(checked >= 50)
  })

  it("reproduces Task HV across all single-benchmark domains in both Cold CLI and Warm JIT", () => {
    const payloads = [rawD1, rawD2, rawD3, rawD4, rawD6] as unknown as BenchmarkVariantsPayload[]
    let warmVerified = 0
    for (const payload of payloads) {
      for (const [bmId, rows] of Object.entries(payload.byBenchmark)) {
        const bm = benchmarkById.get(bmId)
        if (!bm) continue
        const byLang = new Map<string, BenchmarkVariantRow[]>()
        for (const r of rows) {
          const arr = byLang.get(r.langId) ?? []
          arr.push(r)
          byLang.set(r.langId, arr)
        }
        for (const [langId, lRows] of byLang.entries()) {
          const lang = langById.get(langId)
          if (!lang) continue
          const rawPts: [number, number][] = lRows.map(r => [r.gzBytes ?? r.memMb ?? r.latMaxMs ?? r.coldMs ?? 1, r.elapsedSec ?? r.timeMs ?? r.rps ?? r.incrLeafMs ?? 1])
          for (const warmJit of [false, true]) {
            const st = buildSingleBenchmarkInspectorState({
              lang,
              bm,
              rows: lRows,
              dotIdx: 0,
              plotTitle: bm.name,
              xLabel: "X",
              yLabel: "Y",
              fmtX: String,
              fmtY: String,
              rawPts,
              warmJit,
              bounds: summary.bounds,
            })
            for (let i = 0; i < st.dots.length; i++) {
              const d = st.dots[i]!
              const row = lRows[i]!
              if (d.totalScore == null || d.components.length < 2) continue
              const scores = d.components.map(c => c.score)
              const minScore = Math.min(...scores)
              const gm = geoMean(scores)
              // When a component is within 0.05 of 0 (e.g. speedRatio=99.91 vs 100x cap),
              // 1-decimal display rounding turns 0.02 into 0.0 while cbrt(0.0002*...) ≈ 3.2.
              if (minScore >= 0.5) {
                assert.ok(
                  Math.abs(gm - d.totalScore) <= 0.6,
                  `${bmId} ${langId} ${row.id} warm=${warmJit}: gm=${gm.toFixed(2)} vs total=${d.totalScore}`,
                )
              } else {
                assert.ok(
                  d.totalScore <= geoMean(scores.map(s => Math.max(s, 0.05))) + 0.6,
                  `${bmId} ${langId} ${row.id} warm=${warmJit}: total=${d.totalScore} inconsistent with near-zero component`,
                )
              }
              if (warmJit && (row.warmSpeedRatio != null || row.warmElapsedSec != null || row.warmTimeMs != null)) {
                assert.equal(d.totalLabel, "Warm Task HV")
                warmVerified++
              }
            }
          }
        }
      }
    }
    assert.ok(warmVerified >= 200, `expected >= 200 warm single-benchmark dots verified, got ${warmVerified}`)
  })

  it("matches evalAxisSet on custom Performance axes, keeps dual-axis bars <= 100%, and filters codeItems by domain", () => {
    for (const l of summary.languages) {
      for (const warmJit of [false, true]) {
        const evY = evalAxisSet(PERF_Y_SET, l, false, false, warmJit)
        if (!evY) continue
        const st = buildSinglePointInspectorState({
          lang: l,
          plotTitle: "Perf vs Startup",
          chartX: ["startup"],
          chartY: PERF_Y_SET,
          strictSafe: false,
          warmJit,
          xText: "1 ms",
          yText: evY.text,
          payload: frontierDetails,
          benchmarkById,
        })
        const ySec = st.dots[0]!.axisBreakdowns?.[0]
        assert.ok(ySec && ySec.components.length > 0, `missing Y perf components for ${l.id}`)
        const sum = ySec.components.reduce((a, c) => a + (c.contribution ?? 0), 0)
        assert.ok(
          Math.abs(sum - evY.norm) <= 0.4,
          `${l.id} custom Perf warm=${warmJit}: sum=${sum.toFixed(2)} vs evalAxisSet=${evY.norm}`,
        )
      }
    }

    // Dual multi-metric axes + duplicated metric on both axes
    const go = langById.get("go")!
    const dual = buildSinglePointInspectorState({
      lang: go,
      plotTitle: "Dual composite",
      chartX: ["speed", "webRps"],
      chartY: PERF_Y_SET,
      strictSafe: false,
      warmJit: false,
      xText: "70",
      yText: "80",
      payload: frontierDetails,
      benchmarkById,
    })
    const sections = dual.dots[0]!.axisBreakdowns ?? []
    assert.equal(sections.length, 2)
    for (const sec of sections) {
      const wSum = sec.components.reduce((a, c) => a + (c.weight ?? 0), 0)
      const cSum = sec.components.reduce((a, c) => a + (c.contribution ?? 0), 0)
      assert.ok(wSum <= 1.001, `axis ${sec.title} weights exceeded 100%: ${wSum}`)
      assert.ok(cSum <= 100.1, `axis ${sec.title} contributions exceeded 100%: ${cSum}`)
    }
    assert.ok(sections[0]!.components.some(c => c.label.startsWith("Speed")), "Speed missing from Y")
    assert.ok(sections[1]!.components.some(c => c.label === "Speed"), "Speed dropped from X when also on Y")

    // Startup vs idle RAM for Rust must ONLY include helloworld (no web frameworks or D1 tasks)
    const rust = langById.get("rust")!
    const startupSt = buildSinglePointInspectorState({
      lang: rust,
      plotTitle: "Startup vs Idle RAM",
      chartX: ["idleRam"],
      chartY: ["startup"],
      strictSafe: false,
      warmJit: false,
      xText: "1.0 MB",
      yText: "1.0 ms",
      payload: frontierDetails,
      benchmarkById,
    })
    assert.equal(startupSt.dots[0]!.codeItems.length, 1)
    assert.ok(startupSt.dots[0]!.codeItems[0]!.id.startsWith("helloworld::"))

    // Performance vs startup for Go must list ONLY the 10 D1 frontier picks + helloworld (zero D3 tasks)
    const perfStartupGo = buildSinglePointInspectorState({
      lang: go,
      plotTitle: "Performance vs Startup",
      chartX: ["startup"],
      chartY: PERF_Y_SET,
      strictSafe: false,
      warmJit: false,
      xText: "1.0 ms",
      yText: "79.0",
      payload: frontierDetails,
      benchmarkById,
    })
    const goTasks = perfStartupGo.dots[0]!.codeItems.map(it => it.id.split("::")[0]!)
    assert.equal(goTasks.length, 11)
    assert.ok(goTasks.includes("helloworld"))
    assert.ok(!goTasks.some(t => ["lru", "json_serde", "coro", "merkletrees"].includes(t)), "D3 tasks leaked into Performance vs Startup")

    // Locality vs compile for Rust must list the 15 exact strict-algo rustc opt cells (zero tuned tracks)
    const locCompileRust = buildSinglePointInspectorState({
      lang: rust,
      plotTitle: "Locality vs Compile",
      chartX: ["compileTime"],
      chartY: ["changeLocality"],
      strictSafe: false,
      warmJit: true,
      xText: "318 ms",
      yText: "244 ms",
      payload: frontierDetails,
      benchmarkById,
    })
    const rustCompileItems = locCompileRust.dots[0]!.codeItems
    assert.equal(rustCompileItems.length, 15)
    assert.ok(rustCompileItems.some(it => it.id.startsWith("helloworld::")))
    assert.ok(rustCompileItems.every(it => it.track === "strict-algo"), "tuned track leaked into compileTime")
    assert.ok(rustCompileItems.every(it => !(it.metrics ?? "").includes("warm")), "cold compileTime mislabeled warm")

    // Java & Haskell compile picks work even when opt isn't on the 2D sc frontier
    for (const lid of ["java", "haskell"]) {
      const lang = langById.get(lid)!
      const st = buildSinglePointInspectorState({
        lang,
        plotTitle: "Locality vs Compile",
        chartX: ["compileTime"],
        chartY: ["changeLocality"],
        strictSafe: false,
        warmJit: true,
        xText: "1 s",
        yText: "1 s",
        payload: frontierDetails,
        benchmarkById,
      })
      assert.ok(st.dots[0]!.codeItems.length >= 14, `${lid} missing compileTime picks`)
      assert.ok(st.dots[0]!.codeItems.every(it => it.track === "strict-algo"))
    }

    // webRps vs webTail: Rust webRps uses highest-RPS framework; webTail uses xitca-web (2.9 ms), NOT may-minihttp (8.2 ms)
    const webRpsSt = buildSinglePointInspectorState({
      lang: rust,
      plotTitle: "Web RPS vs Assurance",
      chartX: ["assurance"],
      chartY: ["webRps"],
      strictSafe: false,
      warmJit: false,
      xText: "65.2",
      yText: "1M/s",
      payload: frontierDetails,
      benchmarkById,
    })
    assert.equal(webRpsSt.dots[0]!.codeItems.length, 1)
    assert.ok(webRpsSt.dots[0]!.codeItems[0]!.id.startsWith("d2:fortune::"))
    const webTailSt = buildSinglePointInspectorState({
      lang: rust,
      plotTitle: "Web Tail vs Assurance",
      chartX: ["assurance"],
      chartY: ["webTail"],
      strictSafe: false,
      warmJit: false,
      xText: "65.2",
      yText: "2.9 ms",
      payload: frontierDetails,
      benchmarkById,
    })
    assert.equal(webTailSt.dots[0]!.codeItems.length, 1)
    assert.ok(webTailSt.dots[0]!.codeItems[0]!.label.includes("xitca-web"), `expected xitca-web for Rust webTail, got ${webTailSt.dots[0]!.codeItems[0]!.label}`)
    assert.ok((webTailSt.dots[0]!.codeItems[0]!.metrics ?? "").includes("2.9 ms tail"))

    // Go memory axis must include exact leanest-RAM runs (e.g. TinyGo fannkuch-redux <= 1.0 MB, NOT 2.5 MB tuned)
    const goMem = buildSinglePointInspectorState({
      lang: go,
      plotTitle: "Memory vs Assurance",
      chartX: ["assurance"],
      chartY: ["memory"],
      strictSafe: false,
      warmJit: false,
      xText: "59.1",
      yText: "1.0 MB",
      payload: frontierDetails,
      benchmarkById,
    })
    const goFann = goMem.dots[0]!.codeItems.find(it => it.id.startsWith("fannkuchredux::"))
    assert.ok(goFann, "missing Go fannkuchredux in memory picks")
    assert.ok((goFann.sublabel ?? "").toLowerCase().includes("tinygo"), `expected TinyGo leanest for Go memory, got ${goFann.sublabel}`)
    assert.equal(goMem.dots[0]!.codeItems.length, 15) // 10 d1 + 4 d3 + helloworld

    // Warm speed single-point for Java must show warm slowdowns (geomean ~2.44x), NOT cold 44.54x
    const java = langById.get("java")!
    const javaWarmSpd = buildSinglePointInspectorState({
      lang: java,
      plotTitle: "Speed vs Assurance",
      chartX: ["assurance"],
      chartY: ["speed"],
      strictSafe: false,
      warmJit: true,
      xText: "55.1",
      yText: "2.44×",
      payload: frontierDetails,
      benchmarkById,
    })
    const javaEntry = frontierDetails.byLang.java!
    const javaWarmSpeedPicks = (javaEntry.metricPicks?.speedWarm ?? []).map(i => javaEntry.picks[i]!)
    assert.equal(javaWarmSpd.dots[0]!.codeItems.length, javaWarmSpeedPicks.length)
    const javaWarmGm = geoMean(javaWarmSpeedPicks.map(p => p.speedRatio))
    assert.ok(Math.abs(javaWarmGm - (java.warmSpeed?.rawValue ?? 0)) < 0.15, `Java warm speed geomean ${javaWarmGm.toFixed(2)} != ${java.warmSpeed?.rawValue}`)
  })

  it("preserves every distinct variant across all built-in AXIS_PRESETS, filter modes, and axis swaps", () => {
    let checkedMeasured = 0
    let checkedWarmSafeJit = 0
    for (const preset of AXIS_PRESETS) {
      for (const l of summary.languages) {
        for (const strictSafe of [false, true]) {
          for (const warmJit of [false, true]) {
            const normal = buildSinglePointInspectorState({
              lang: l,
              plotTitle: preset.label,
              chartX: preset.x,
              chartY: preset.y,
              strictSafe,
              warmJit,
              xText: "X",
              yText: "Y",
              payload: frontierDetails,
              benchmarkById,
            })
            const swapped = buildSinglePointInspectorState({
              lang: l,
              plotTitle: preset.label,
              chartX: preset.y,
              chartY: preset.x,
              strictSafe,
              warmJit,
              xText: "Y",
              yText: "X",
              payload: frontierDetails,
              benchmarkById,
            })
            const normalIds = new Set(normal.dots[0]!.codeItems.map(it => it.id))
            const swappedIds = new Set(swapped.dots[0]!.codeItems.map(it => it.id))
            assert.deepEqual(
              normalIds,
              swappedIds,
              `${preset.id} ${l.id} safe=${strictSafe} warm=${warmJit}: swapping axes changed source set`,
            )

            if (l.isIdeal) continue
            const entry = frontierDetails.byLang[l.id]
            if (!entry) continue
            checkedMeasured++

            // Verify every metric's expected variantIds match the shared selection policy (zero silent drops!)
            const checkMetrics = [
              ...(sameMetricSet(preset.y, PERF_Y_SET) ? [] : preset.y),
              ...(sameMetricSet(preset.x, PERF_Y_SET) ? [] : preset.x),
            ]
            const mp = entry.metricPicks
            for (const m of checkMetrics) {
              const expectedIdxs =
                m === "speed" ? mp?.[selectSpeedKey(l, strictSafe, warmJit)]
                : m === "memory" ? mp?.[selectMemoryKey(l, strictSafe)]
                : m === "size" ? mp?.size
                : m === "compileTime" || m === "compileRssMb" || m === "insRatio" ? mp?.compile
                : m === "startup" || m === "idleRam" ? mp?.startup
                : undefined
              if (m === "speed" && readLangMetric(l, "speed", strictSafe, warmJit).raw != null) {
                assert.ok(
                  expectedIdxs && expectedIdxs.length > 0,
                  `${preset.id} ${l.id} safe=${strictSafe} warm=${warmJit}: missing active speed bucket ${selectSpeedKey(l, strictSafe, warmJit)}`,
                )
              }
              if (m === "memory" && readLangMetric(l, "memory", strictSafe, warmJit).raw != null) {
                assert.ok(
                  expectedIdxs && expectedIdxs.length > 0,
                  `${preset.id} ${l.id} safe=${strictSafe} warm=${warmJit}: missing active memory bucket ${selectMemoryKey(l, strictSafe)}`,
                )
              }
              for (const idx of expectedIdxs ?? []) {
                const p = entry.picks[idx]!
                const expectedKey = `${p.task}::${p.variantId}${p.warmMeasured ? "::warm" : ""}`
                assert.ok(
                  normalIds.has(expectedKey),
                  `${preset.id} ${l.id} safe=${strictSafe} warm=${warmJit}: dropped ${m} pick ${expectedKey}`,
                )
              }

              // Confirm listed Speed picks reproduce the plotted speed metric in all 4 (strictSafe, warmJit) modes
              if (m === "speed" && expectedIdxs?.length) {
                const plottedSpeed = readLangMetric(l, "speed", strictSafe, warmJit).raw
                if (plottedSpeed != null) {
                  const pickRatios = expectedIdxs.map(i => entry.picks[i]!.speedRatio)
                  const gm = geoMean(pickRatios)
                  const tol = Math.max(0.15, plottedSpeed * 0.02)
                  assert.ok(
                    Math.abs(gm - plottedSpeed) <= tol,
                    `${preset.id} ${l.id} safe=${strictSafe} warm=${warmJit}: speed picks geomean ${gm.toFixed(2)} != plotted ${plottedSpeed}`,
                  )
                }
                if (strictSafe && warmJit && l.warmSpeed) {
                  checkedWarmSafeJit++
                  const listedWarm = expectedIdxs.filter(i => entry.picks[i]!.warmMeasured).length
                  assert.ok(listedWarm > 0, `${preset.id} ${l.id}: strictSafe+warmJit fell back to cold picks`)
                }
              }
            }
          }
        }
      }
    }
    assert.ok(checkedMeasured > 0, "expected measured preset checks")
    assert.ok(checkedWarmSafeJit > 0, "expected strictSafe+warmJit speed checks across JIT languages")

    // Negative control: omitting an active bucket (e.g. speedWarm) must NOT silently fall back to cold speed
    const java = langById.get("java")!
    const javaEntry = frontierDetails.byLang.java!
    const strippedPayload: FrontierDetailsPayload = {
      ...frontierDetails,
      byLang: {
        ...frontierDetails.byLang,
        java: {
          ...javaEntry,
          metricPicks: { ...javaEntry.metricPicks, speedWarm: undefined },
        },
      },
    }
    const stripped = buildSinglePointInspectorState({
      lang: java,
      plotTitle: "Speed vs Assurance",
      chartX: ["assurance"],
      chartY: ["speed"],
      strictSafe: false,
      warmJit: true,
      xText: "Assurance",
      yText: "2.44×",
      payload: strippedPayload,
      benchmarkById,
    })
    assert.equal(stripped.dots[0]!.codeItems.length, 0, "missing speedWarm bucket must not silently fall back to cold speed")

    // Synthetic fixture covering speedSafe and memorySafe (both active and missing-bucket negative control)
    const rust = langById.get("rust")!
    const rustEntry = frontierDetails.byLang.rust!
    const safeLang: HvLangRow = {
      ...rust,
      qualitiesSafe: {
        speed: rust.qualities.speed,
        memory: rust.qualities.memory,
      },
    }
    const safePickIdx = rustEntry.metricPicks!.speed![0]!
    const safeMemIdx = rustEntry.metricPicks!.memory![0]!
    const safePayload: FrontierDetailsPayload = {
      ...frontierDetails,
      byLang: {
        ...frontierDetails.byLang,
        rust: {
          ...rustEntry,
          metricPicks: {
            ...rustEntry.metricPicks,
            speedSafe: [safePickIdx],
            memorySafe: [safeMemIdx],
          },
        },
      },
    }
    const withSafe = buildSinglePointInspectorState({
      lang: safeLang,
      plotTitle: "Speed vs Memory",
      chartX: ["memory"],
      chartY: ["speed"],
      strictSafe: true,
      warmJit: false,
      xText: "RAM",
      yText: "Speed",
      payload: safePayload,
      benchmarkById,
    })
    assert.equal(withSafe.dots[0]!.codeItems.length, safePickIdx === safeMemIdx ? 1 : 2)

    const missingSafePayload: FrontierDetailsPayload = {
      ...frontierDetails,
      byLang: {
        ...frontierDetails.byLang,
        rust: {
          ...rustEntry,
          metricPicks: {
            ...rustEntry.metricPicks,
            speedSafe: undefined,
            memorySafe: undefined,
          },
        },
      },
    }
    const missingSafe = buildSinglePointInspectorState({
      lang: safeLang,
      plotTitle: "Speed vs Memory",
      chartX: ["memory"],
      chartY: ["speed"],
      strictSafe: true,
      warmJit: false,
      xText: "RAM",
      yText: "Speed",
      payload: missingSafePayload,
      benchmarkById,
    })
    assert.equal(missingSafe.dots[0]!.codeItems.length, 0, "missing speedSafe/memorySafe must not silently fall back to unsafe buckets")
  })

  it("labels warm ONLY on individual picks with measured jitSteadyMs (never on cold fallbacks or compile dots)", () => {
    const suiteVariantHasWarm = new Set<string>()
    for (const row of (rawSuite as unknown as { runtimeMatrix: { cells: Record<string, { jitSteadyMs?: number | null }>; variants?: { id: string; backend: string; profile: string; track: string; jitSteadyMs?: number | null }[] }[] }).runtimeMatrix) {
      for (const v of row.variants ?? []) {
        const cellFb = v.track === "strict-algo" && v.profile === "opt" ? row.cells[v.backend] : undefined
        const jit = v.jitSteadyMs ?? cellFb?.jitSteadyMs ?? null
        if (typeof jit === "number" && Number.isFinite(jit) && jit > 0) suiteVariantHasWarm.add(v.id)
      }
    }

    let warmPickCount = 0
    let coldFallbackOnWarmCurve = 0
    for (const l of summary.languages) {
      if (l.isIdeal) continue
      const entry = frontierDetails.byLang[l.id]
      if (!entry) continue

      // Every compile-time dot and every cold frontier pick must NEVER be warmMeasured
      for (const dot of entry.frontiers.sc ?? []) {
        const picks = (dot.pickIdx ?? []).map(i => entry.picks[i]!)
        assert.ok(picks.every(p => !p.warmMeasured), `${l.id} sc dot marked warmMeasured`)
      }
      for (const fk of ["ps", "pa", "ss", "sm"] as const) {
        for (const dot of entry.frontiers[fk] ?? []) {
          const picks = (dot.pickIdx ?? []).map(i => entry.picks[i]!)
          assert.ok(picks.every(p => !p.warmMeasured), `${l.id} cold ${fk} dot marked warmMeasured`)
        }
      }

      // Every warm frontier pick's warmMeasured flag MUST match actual jitSteadyMs availability
      for (const fk of ["psWarm", "paWarm", "ssWarm", "smWarm"] as const) {
        const pairKind = fk === "psWarm" ? "suite-ps" : fk === "paWarm" ? "suite-pa" : fk === "ssWarm" ? "clbg-ss" : "clbg-sm"
        const pts = fk === "psWarm" ? l.d1?.frontierPSWarm : fk === "paWarm" ? l.d1?.frontierPAWarm : fk === "ssWarm" ? l.d1?.frontierSSWarm : l.d1?.frontierSMWarm
        if (!pts?.length) continue
        const st = buildFrontierInspectorState({
          lang: l,
          dotIdx: 0,
          plotTitle: fk,
          pairKind,
          swapped: false,
          warmJit: true,
          xLabel: "X",
          yLabel: "Y",
          fmtX: String,
          fmtY: String,
          rawPts: pts,
          payload: frontierDetails,
          bounds: summary.bounds,
          benchmarkById,
        })
        const dots = entry.frontiers[fk] ?? []
        for (let di = 0; di < dots.length; di++) {
          const picks = (dots[di]!.pickIdx ?? []).map(i => entry.picks[i]!)
          const uiDot = st.dots[di]!
          let anyWarm = false
          for (let pi = 0; pi < picks.length; pi++) {
            const p = picks[pi]!
            const actualWarm = suiteVariantHasWarm.has(p.variantId)
            assert.equal(Boolean(p.warmMeasured), actualWarm, `${l.id} ${fk}[${di}] ${p.variantId}: warmMeasured mismatch`)
            const uiLabeledWarm = /\bwarm\b/i.test(uiDot.codeItems[pi]!.metrics ?? "")
            assert.equal(uiLabeledWarm, actualWarm, `${l.id} ${fk}[${di}] ${p.variantId}: UI warm label mismatch`)
            if (actualWarm) {
              anyWarm = true
              warmPickCount++
            } else {
              coldFallbackOnWarmCurve++
            }
          }
          const speedComp = uiDot.components.find(c => c.label.startsWith("Speed"))
          if (speedComp) {
            assert.equal(speedComp.label === "Speed (Warm JIT)", anyWarm, `${l.id} ${fk}[${di}]: Speed component warm label mismatch`)
          }
        }
      }
    }
    assert.ok(warmPickCount > 0, "expected warm-measured picks")
    assert.ok(coldFallbackOnWarmCurve > 0, "expected cold fallback picks verified not labeled warm")
  })

  it("evicts failed loadFrontierDetails promise so retry succeeds", async () => {
    resetFrontierDetailsCache()
    await assert.rejects(
      loadFrontierDetails(() => Promise.reject(new Error("offline"))),
      /offline/,
    )
    const recovered = await loadFrontierDetails(() => Promise.resolve({ default: frontierDetails }))
    assert.equal(recovered, frontierDetails)
    resetFrontierDetailsCache()
  })
})

describe("curved-labels layout and zoom clipping", () => {
  const defaultCurves = summary.languages
    .filter((l: HvLangRow) => !l.isIdeal && l.d1?.frontierPS?.length)
    .map((l: HvLangRow) => {
      const rawPts = l.d1!.frontierPS!
      const pts = rawPts.map(([x, y]) => ({
        x: 54 + ((Math.log10(x) - Math.log10(450)) / (Math.log10(3000) - Math.log10(450))) * 628,
        y: 397 - ((y - 20) / 70) * 377,
      }))
      return { lang: l, pts, rawPts, score: l.execHv ?? 50 }
    })

  it("places all 39 scored labels with zero collisions on desktop and mobile", () => {
    for (const phone of [false, true]) {
      const bounds = phone
        ? { xMin: 48, xMax: 364, yMin: 18, yMax: 296 }
        : { xMin: 54, xMax: 682, yMin: 20, yMax: 397 }
      const curves = phone
        ? defaultCurves.map(c => ({
            ...c,
            pts: c.rawPts.map(([x, y]) => ({
              x: bounds.xMin + ((Math.log10(x) - Math.log10(450)) / (Math.log10(3000) - Math.log10(450))) * (bounds.xMax - bounds.xMin),
              y: bounds.yMax - ((y - 20) / 70) * (bounds.yMax - bounds.yMin),
            })),
          }))
        : defaultCurves
      const layout = computeCurvedPlotLayout({
        curves,
        bounds,
        phone,
        xBetterHigh: false,
        yBetterHigh: true,
        zoomFactor: 1,
        showIdeal: false,
      })
      assert.equal(layout.labels.length, defaultCurves.length, `phone=${phone} missing labels`)
      const scored = layout.labels.filter(l => /\(\d+\)$/.test(l.text))
      assert.equal(scored.length, defaultCurves.length, `phone=${phone} expected all ${defaultCurves.length} scored labels, got ${scored.length}`)
      const collided = layout.labels.filter(l => l.collided)
      assert.equal(collided.length, 0, `phone=${phone} collided labels: ${collided.map(l => l.text).join(", ")}`)
      const pathIds = new Set(layout.labels.map(l => l.pathId))
      assert.equal(pathIds.size, layout.labels.length, "duplicate SVG pathIds")
    }
  })

  it("clips long segments across a 25x zoomed viewport so crossing curves still receive labels", () => {
    const cpp = langById.get("cpp")!
    // Endpoints far outside a narrow viewport; chord passes cleanly through the center.
    const layout = computeCurvedPlotLayout({
      curves: [
        {
          lang: cpp,
          pts: [
            { x: -12000, y: 200 },
            { x: 12000, y: 200 },
          ],
          rawPts: [
            [500, 70],
            [1500, 70],
          ],
          score: 60,
        },
      ],
      bounds: { xMin: 54, xMax: 682, yMin: 20, yMax: 397 },
      phone: false,
      xBetterHigh: false,
      yBetterHigh: true,
      zoomFactor: 25,
      showIdeal: false,
    })
    assert.equal(layout.labels.length, 1)
    assert.equal(layout.labels[0]!.mode, "curved")
  })

  it("handles empty, single-point, duplicate-point, and colliding-char IDs safely", () => {
    const base = langById.get("rust")!
    const a: HvLangRow = { ...base, id: "foo/bar", label: "Foo/Bar" }
    const b: HvLangRow = { ...base, id: "foo:bar", label: "Foo:Bar" }
    const empty = computeCurvedPlotLayout({
      curves: [],
      bounds: { xMin: 54, xMax: 682, yMin: 20, yMax: 397 },
      phone: false,
      xBetterHigh: false,
      yBetterHigh: true,
    })
    assert.equal(empty.labels.length, 0)

    const edge = computeCurvedPlotLayout({
      curves: [
        { lang: a, pts: [{ x: 200, y: 200 }, { x: 200, y: 200 }], rawPts: [[1, 1], [1, 1]], score: 50 },
        { lang: b, pts: [{ x: 200, y: 200 }, { x: 350, y: 180 }], rawPts: [[1, 1], [2, 2]], score: 55 },
      ],
      bounds: { xMin: 54, xMax: 682, yMin: 20, yMax: 397 },
      phone: false,
      xBetterHigh: false,
      yBetterHigh: true,
    })
    assert.equal(edge.labels.length, 2)
    assert.notEqual(edge.labels[0]!.pathId, edge.labels[1]!.pathId)
  })
})

describe("bench-sources.server canonical path containment", () => {
  it("allows approved benchmark roots and legacy alias, and blocks traversal/symlinks", () => {
    const repoRoot = resolve(import.meta.dirname, "..", "..")
    assert.ok(resolveSafeRepoFile(repoRoot, "bench/helloworld.disp")?.endsWith("/lib/bench/helloworld.disp"))
    assert.ok(resolveSafeRepoFile(repoRoot, "lib/bench/helloworld.disp")?.endsWith("/lib/bench/helloworld.disp"))
    assert.equal(resolveSafeRepoFile(repoRoot, "package.json"), null)
    assert.equal(resolveSafeRepoFile(repoRoot, "website/vite.config.ts"), null)
    assert.equal(resolveSafeRepoFile(repoRoot, "../package.json"), null)
    assert.equal(resolveSafeRepoFile(repoRoot, "/etc/passwd"), null)

    // Test symlink escaping an approved root inside a temporary repo fixture
    const tmp = mkdtempSync(join(tmpdir(), "bench-src-test-"))
    try {
      mkdirSync(join(tmp, "bench", "suite", "impls", "rust"), { recursive: true })
      writeFileSync(join(tmp, "secret.txt"), "nope")
      writeFileSync(join(tmp, "bench", "suite", "impls", "rust", "main.rs"), "fn main() {}")
      symlinkSync(join(tmp, "secret.txt"), join(tmp, "bench", "suite", "impls", "rust", "escape.rs"))
      assert.ok(resolveSafeRepoFile(tmp, "bench/suite/impls/rust/main.rs"))
      assert.equal(resolveSafeRepoFile(tmp, "bench/suite/impls/rust/escape.rs"), null)
    } finally {
      rmSync(tmp, { recursive: true, force: true })
    }
  })
})

describe("code-highlight multi-language tokenizer and HTML renderer", () => {
  it("tokenizes every distinct benchmark source extension losslessly with real syntax spans", () => {
    const repoRoot = resolve(import.meta.dirname, "..", "..")
    const sampleByExt = new Map<string, string>()
    for (const entry of Object.values(frontierDetails.byLang)) {
      for (const p of entry.picks) {
        if (!p.sourceFile) continue
        const dot = p.sourceFile.lastIndexOf(".")
        if (dot < 0) continue
        const ext = p.sourceFile.slice(dot).toLowerCase()
        if (!sampleByExt.has(ext)) sampleByExt.set(ext, p.sourceFile)
      }
    }
    assert.ok(sampleByExt.size >= 35, `expected >= 35 benchmark extensions, got ${sampleByExt.size}`)

    for (const [ext, relPath] of sampleByExt) {
      const abs = resolveSafeRepoFile(repoRoot, relPath)
      assert.ok(abs, `missing source file ${relPath}`)
      const src = readFileSync(abs, "utf8")
      const tokens = tokenizeCode(src, relPath)
      assert.equal(tokens.map(t => t.text).join(""), src, `lossy tokenization on ${relPath}`)
      const html = highlightCode(src, relPath)
      assert.ok(html.includes('class="hl-'), `expected syntax spans for ${ext} (${relPath})`)
      const stripped = html
        .replaceAll(/<\/?span[^>]*>/g, "")
        .replaceAll("&#39;", "'")
        .replaceAll("&quot;", '"')
        .replaceAll("&lt;", "<")
        .replaceAll("&gt;", ">")
        .replaceAll("&amp;", "&")
      assert.equal(stripped, src, `HTML round-trip mismatch on ${relPath}`)
    }
  })

  it("escapes HTML/XSS payloads safely and handles tricky syntax edge cases", () => {
    const xss = `// <script>alert("xss")</script>\nfn main<'a>() -> &'a str { let x = 0..10; r#"<b>&'</b>"# }\n/* /* nested */ outer */`
    const rsHtml = highlightCode(xss, "main.rs")
    assert.ok(!rsHtml.includes("<script>"), "raw <script> leaked into highlighted HTML")
    assert.ok(!rsHtml.includes("<b>"), "raw <b> leaked into highlighted HTML")
    assert.ok(rsHtml.includes('<span class="hl-kw">fn</span>'))
    assert.ok(rsHtml.includes('<span class="hl-type">&#39;a</span>'))
    assert.ok(rsHtml.includes('<span class="hl-number">0</span><span class="hl-op">..</span><span class="hl-number">10</span>'))
    assert.ok(rsHtml.includes('<span class="hl-comment">/* /* nested */ outer */</span>'))

    // Unterminated string and unterminated nested comment terminate losslessly
    const broken = `fn f() { let s = "unterminated\n/* nested /* unclosed`
    assert.equal(tokenizeCode(broken, "broken.rs").map(t => t.text).join(""), broken)

    // Projected Disp views respect syntaxHint (including non-F# Forth fallback)
    const pyProj = highlightCode("def f(x):\n  return x + 1", "foo.disp", "python")
    assert.ok(pyProj.includes('<span class="hl-kw">def</span>'))
    const forthProj = highlightCode(": f ( x -- y ) <script> ;", "foo.disp", "forth")
    assert.ok(!forthProj.includes("<script>") && !forthProj.includes('class="hl-'))

    // Oversized input (>150k chars) and oversized .disp (>30k chars) fall back cleanly to escaped plain text
    const huge = "<tag>" + "a".repeat(160_000)
    const hugeHtml = highlightCode(huge, "huge.rs")
    assert.ok(hugeHtml.startsWith("&lt;tag&gt;") && !hugeHtml.includes('class="hl-'))
    const hugeDisp = "<tag>" + "a { ".repeat(8_000)
    const hugeDispHtml = highlightCode(hugeDisp, "huge.disp")
    assert.ok(hugeDispHtml.startsWith("&lt;tag&gt;") && !hugeDispHtml.includes('class="hl-'))

    // Real benchmark syntax edge cases: F# `(*)`, Perl `$#arr`, Lisp `#\"`, and escaped char `'\\'`/`'\''`
    const fsharp = "let sq x = (*) x x\nlet y = 42"
    const fsTokens = tokenizeCode(fsharp, "spectralnorm.fs")
    assert.ok(!fsTokens.some(t => t.cls === "comment"), "F# (*) operator must not open a block comment")
    const perl = "my $last = $#arr;\nmy $n = 10;"
    const plTokens = tokenizeCode(perl, "pidigits.pl")
    assert.ok(!plTokens.some(t => t.cls === "comment"), "Perl $#arr must not start a line comment")
    const lisp = `(let ((q #\\")) (print q))`
    const lispTokens = tokenizeCode(lisp, "json_serde.lisp")
    assert.ok(lispTokens.some(t => t.cls === "kw" && t.text === "let"))
    assert.ok(lispTokens.some(t => t.cls === "string" && t.text === '#\\"'))
    assert.ok(lispTokens.some(t => t.cls === "var" && t.text === "print"), "Lisp #\\\" must not swallow subsequent code as a string")

    // Linear-time stress check: 150k-char single line of 30k escaped char literals must not go quadratic
    const stressLine = `'\\n' `.repeat(30_000)
    const t0 = performance.now()
    const stressTokens = tokenizeCode(stressLine, "stress.rs")
    const elapsedMs = performance.now() - t0
    assert.equal(stressTokens.map(t => t.text).join(""), stressLine)
    assert.ok(elapsedMs < 1500, `expected linear-time char-literal scan, took ${elapsedMs.toFixed(1)} ms`)
  })
})

describe("build-lang-benchmarks --check output comparator", () => {
  it("ignores top-level generatedAt and rejects data drift, formatting drift, invalid JSON, and missing files", () => {
    const tmp = mkdtempSync(join(tmpdir(), "bench-check-unit-"))
    try {
      const fOk = join(tmp, "ok.json")
      const fDrift = join(tmp, "drift.json")
      const fSpace = join(tmp, "space.json")
      const fBad = join(tmp, "bad.json")
      const fMissing = join(tmp, "missing.json")
      writeFileSync(fOk, JSON.stringify({ generatedAt: "2020-01-01T00:00:00.000Z", v: 1 }, null, 2) + "\n")
      writeFileSync(fDrift, JSON.stringify({ generatedAt: "2020-01-01T00:00:00.000Z", v: 2 }) + "\n")
      writeFileSync(fSpace, JSON.stringify({ generatedAt: "2020-01-01T00:00:00.000Z", v: 1 }) + " \n")
      writeFileSync(fBad, "{not json")

      assert.deepEqual(
        checkStatusOutputs([{ path: fOk, payload: { generatedAt: "2027-01-01T00:00:00.000Z", v: 1 } as { generatedAt: string }, pretty: true }], tmp),
        [],
      )
      const issues = checkStatusOutputs(
        [
          { path: fDrift, payload: { generatedAt: "2027-01-01T00:00:00.000Z", v: 1 } as { generatedAt: string }, pretty: false },
          { path: fSpace, payload: { generatedAt: "2027-01-01T00:00:00.000Z", v: 1 } as { generatedAt: string }, pretty: false },
          { path: fBad, payload: { generatedAt: "2027-01-01T00:00:00.000Z", v: 1 } as { generatedAt: string }, pretty: false },
          { path: fMissing, payload: { generatedAt: "2027-01-01T00:00:00.000Z", v: 1 } as { generatedAt: string }, pretty: false },
        ],
        tmp,
      )
      assert.deepEqual(issues, ["drift.json", "space.json", "bad.json (invalid JSON)", "missing.json (missing)"])
    } finally {
      rmSync(tmp, { recursive: true, force: true })
    }
  })
})

describe("variable language de-emphasis and fullscreen curved layout", () => {
  const fullBounds = { xMin: 58, xMax: 1320, yMin: 22, yMax: 600 }
  const fullCurves = summary.languages
    .filter((l: HvLangRow) => !l.isIdeal && l.d1?.frontierPS?.length)
    .map((l: HvLangRow) => {
      const rawPts = l.d1!.frontierPS!
      const pts = rawPts.map(([x, y]) => ({
        x: fullBounds.xMin + ((Math.log10(x) - Math.log10(450)) / (Math.log10(3000) - Math.log10(450))) * (fullBounds.xMax - fullBounds.xMin),
        y: fullBounds.yMax - ((y - 20) / 70) * (fullBounds.yMax - fullBounds.yMin),
      }))
      return { lang: l, pts, rawPts, score: l.execHv ?? 50 }
    })

  it("places all measured labels with zero collisions on a fullscreen 1360x640 canvas and honors includeScore", () => {
    const withScores = computeCurvedPlotLayout({
      curves: fullCurves,
      bounds: fullBounds,
      phone: false,
      xBetterHigh: false,
      yBetterHigh: true,
      zoomFactor: 1,
      showIdeal: false,
      includeScore: true,
    })
    assert.equal(withScores.labels.length, fullCurves.length)
    assert.equal(withScores.labels.filter(l => /\(\d+\)$/.test(l.text)).length, fullCurves.length)
    assert.equal(withScores.labels.filter(l => l.collided).length, 0)
    const sizes = withScores.labels.map(l => l.fontSize).sort((a, b) => a - b)
    const medianFs = sizes[Math.floor(sizes.length / 2)]!
    assert.ok(sizes[0]! >= 6.5, `min fullscreen label font too small: ${sizes[0]}`)
    assert.ok(medianFs >= 8.5, `median fullscreen label font too small: ${medianFs}`)

    const namesOnly = computeCurvedPlotLayout({
      curves: fullCurves,
      bounds: fullBounds,
      phone: false,
      xBetterHigh: false,
      yBetterHigh: true,
      zoomFactor: 1,
      showIdeal: false,
      includeScore: false,
    })
    assert.equal(namesOnly.labels.length, fullCurves.length)
    assert.equal(namesOnly.labels.filter(l => /\(\d+\)$/.test(l.text)).length, 0)
    assert.equal(namesOnly.labels.filter(l => l.collided).length, 0)
  })

  it("greys out languages variably by unimportance, local clutter, and age, and lifts greying on zoom", () => {
    const disp = langById.get("disp-today")!
    const rust = langById.get("rust")!
    const zig = langById.get("zig")!
    const fortran = langById.get("fortran")!
    const ada = langById.get("ada")!
    assert.ok(disp && rust && zig && fortran && ada)
    assert.ok(LANG_YEAR[fortran.id]! < 1970 && LANG_YEAR[zig.id]! >= 2015)

    // Disp is never greyed out
    const dispFade = computeLanguageDeemphasis({ lang: disp, frontLayer: 3, clutter: 1, zoomFactor: 1 })
    assert.equal(dispFade.greyMix, 0)

    // Older, less mainstream languages grey out more than modern mainstream ones at equal layer & clutter
    const rustFade = computeLanguageDeemphasis({ lang: rust, frontLayer: 1, clutter: 0.5, zoomFactor: 1 })
    const zigFade = computeLanguageDeemphasis({ lang: zig, frontLayer: 1, clutter: 0.5, zoomFactor: 1 })
    const fortranFade = computeLanguageDeemphasis({ lang: fortran, frontLayer: 1, clutter: 0.5, zoomFactor: 1 })
    const adaFade = computeLanguageDeemphasis({ lang: ada, frontLayer: 1, clutter: 0.5, zoomFactor: 1 })
    assert.ok(fortranFade.greyMix > zigFade.greyMix, `Fortran (${fortranFade.greyMix}) should grey out more than Zig (${zigFade.greyMix})`)
    assert.ok(adaFade.greyMix > rustFade.greyMix, `Ada (${adaFade.greyMix}) should grey out more than Rust (${rustFade.greyMix})`)
    assert.ok(fortranFade.ageFactor > zigFade.ageFactor)

    // Higher local clutter increases greying; Pareto front 0 reduces greying; zooming in lifts greying
    const sparse = computeLanguageDeemphasis({ lang: ada, frontLayer: 2, clutter: 0.05, zoomFactor: 1 })
    const crowded = computeLanguageDeemphasis({ lang: ada, frontLayer: 2, clutter: 0.95, zoomFactor: 1 })
    const front = computeLanguageDeemphasis({ lang: ada, frontLayer: 0, clutter: 0.95, zoomFactor: 1 })
    const zoomed = computeLanguageDeemphasis({ lang: ada, frontLayer: 2, clutter: 0.95, zoomFactor: 4 })
    assert.ok(crowded.greyMix > sparse.greyMix, "crowded regions should grey out more than sparse regions")
    assert.ok(front.greyMix < crowded.greyMix, "Pareto front languages should stay brighter than dominated layers")
    assert.ok(zoomed.greyMix < crowded.greyMix, "zooming in should lift greying to reveal crowded detail")

    // Local clutter detects the dense cluster vs isolated points
    const clutter = computeLocalClutter(fullCurves, fullBounds)
    assert.equal(clutter.size, fullCurves.length)
    const vals = [...clutter.values()]
    assert.ok(Math.max(...vals) > 0.7 && Math.min(...vals) < 0.35, "clutter should span from isolated to crowded regions")
  })
})

describe("zoom-state live window math and sheet transform", () => {
  it("zooms out continuously past 1x without looping back to the committed window", () => {
    // Simulate a committed zoomed window (e.g. 2.6x) followed by 14 continuous zoom-out wheel steps
    let committed = zoomWindowAt(UNIT_ZOOM, 1 / 2.6, 0.45, 0.72)
    assert.ok(!isUnitZoom(committed))
    let live = committed
    let prevFactor = zoomFactorOf(live)
    for (let i = 0; i < 14; i++) {
      live = zoomWindowAt(live, 1.25, 0.45, 0.72)
      const f = zoomFactorOf(live)
      assert.ok(f <= prevFactor + 1e-9, `zoom-out step ${i} jumped back up: ${prevFactor} -> ${f}`)
      prevFactor = f
    }
    assert.ok(isUnitZoom(live), "continuous zoom-out must settle cleanly at UNIT_ZOOM")
    assert.equal(zoomFactorOf(live), 1)
    assert.equal(toCommittedZoom(live), null)

    // Live affine transform returning from committed 2.6x back to UNIT_ZOOM must map points to exact 1x coords
    const innerW = 1267
    const innerH = 556
    const xBase: [number, number] = [450, 3100]
    const yBase: [number, number] = [20, 92]
    const [bx0, bx1] = applyZoomWindow(xBase[0], xBase[1], "log", committed.x0, committed.x1)
    const [by0, by1] = applyZoomWindow(yBase[0], yBase[1], "linear", committed.y0, committed.y1)
    const sampleX = 1167
    const sampleY = 82.1
    const basePxX = ((Math.log10(sampleX) - Math.log10(bx0)) / (Math.log10(bx1) - Math.log10(bx0))) * innerW
    const basePxY = (1 - (sampleY - by0) / (by1 - by0)) * innerH
    const fitPxX = ((Math.log10(sampleX) - Math.log10(xBase[0])) / (Math.log10(xBase[1]) - Math.log10(xBase[0]))) * innerW
    const fitPxY = (1 - (sampleY - yBase[0]) / (yBase[1] - yBase[0])) * innerH

    const tf = computeSheetTransform(committed, live, innerW, innerH, true)
    assert.ok(Math.abs(tf.tx + tf.sx * basePxX - fitPxX) < 0.01, "live return-to-fit X mismatch")
    assert.ok(Math.abs(tf.ty + tf.sy * basePxY - fitPxY) < 0.01, "live return-to-fit Y mismatch")
  })

  it("clamps pan windows to [0, 1] without distorting span and produces identity at matching windows", () => {
    const start = zoomWindowAt(UNIT_ZOOM, 0.25, 0.5, 0.5)
    const panned = panZoomWindow(start, 10, -10, true)
    assert.ok(Math.abs((panned.x1 - panned.x0) - (start.x1 - start.x0)) < 1e-9)
    assert.ok(Math.abs((panned.y1 - panned.y0) - (start.y1 - start.y0)) < 1e-9)
    assert.ok(panned.x0 >= 0 && panned.x1 <= 1 && panned.y0 >= 0 && panned.y1 <= 1)
    assert.equal(computeSheetTransform(start, start, 1200, 560, true).css, "")
  })

  it("ignores stationary pointer hover after keyboard/modal selection until actual pointer motion", () => {
    let ps = createPointerPreviewState()
    assert.equal(acceptsPointerPreview(ps), true)

    // 1. User hovers dot 1 at (500, 300)
    ps = recordPointerMove(ps, 500, 300)
    assert.equal(acceptsPointerPreview(ps), true)

    // 2. User presses ArrowRight, Enter, then Escape with pointer stationary at (500, 300)
    ps = suppressPointerPreview(ps)
    assert.equal(acceptsPointerPreview(ps), false)
    // Synthetic mouseenter / 0-px jitter under the stationary cursor must remain suppressed
    ps = recordPointerMove(ps, 500, 300)
    assert.equal(acceptsPointerPreview(ps), false)
    ps = recordPointerMove(ps, 500.5, 300.5)
    assert.equal(acceptsPointerPreview(ps), false)

    // 3. Real pointer motion (>= 2 px) restores hover preview
    ps = recordPointerMove(ps, 506, 302)
    assert.equal(acceptsPointerPreview(ps), true)
  })

  it("commits hovered language and dot index atomically on keyboard step and never bleeds dot index across languages", () => {
    const pinnedRust = { langId: "rust", dotIdx: 1 }
    // Hovering Python's curve (without a specific dot) must NOT inherit Rust's dotIdx=1
    assert.equal(resolveActiveDotIdx("python", 4, pinnedRust, { langId: "python", dotIdx: null }), 3)
    // Hovering Python dot 0 resolves to 0
    const curPythonDot = resolveActiveDotIdx("python", 4, pinnedRust, { langId: "python", dotIdx: 0 })
    assert.equal(curPythonDot, 0)
    // Pressing ArrowRight while hovering Python dot 0 commits Python dot 1 atomically
    const stepped = stepPlotSelectionDot("python", 4, curPythonDot, 1)
    assert.deepEqual(stepped, { langId: "python", dotIdx: 1 })
    // After transient hover clears, the committed selection stays on Python dot 1 (never reverts to Rust)
    assert.equal(resolveActiveDotIdx(stepped!.langId, 4, stepped!, null), 1)
  })

  it("reverses in-flight 2D curve animations smoothly from exact current positions with proportional duration", () => {
    const mkCurve = (id: string, pts: { x: number; y: number }[], rawPts: [number, number][], score: number) => ({
      id,
      lang: id,
      pts,
      dotPts: pts,
      rawPts,
      isKey: true,
      score,
      alpha: 1,
    })
    // Include BOTH unequal-length directions: splitting (javascript 5->6) and merging (java 7->5),
    // plus a stationary AOT curve (rust 3->3).
    const cold = [
      mkCurve(
        "java",
        [
          { x: 100, y: 420 }, { x: 130, y: 400 }, { x: 165, y: 392 }, { x: 195, y: 380 },
          { x: 230, y: 375 }, { x: 265, y: 365 }, { x: 300, y: 358 },
        ],
        [[700, 38], [800, 40], [900, 41], [1000, 42], [1100, 43], [1200, 44], [1300, 45]],
        45,
      ),
      mkCurve(
        "javascript",
        [{ x: 110, y: 310 }, { x: 155, y: 295 }, { x: 210, y: 280 }, { x: 260, y: 274 }, { x: 315, y: 270 }],
        [[710, 50], [820, 52], [940, 54], [1060, 55], [1180, 56]],
        56,
      ),
      mkCurve(
        "rust",
        [{ x: 120, y: 180 }, { x: 260, y: 160 }, { x: 340, y: 150 }],
        [[720, 74], [1000, 79], [1300, 81]],
        81,
      ),
    ]
    const warm = [
      mkCurve(
        "java",
        [{ x: 100, y: 260 }, { x: 150, y: 245 }, { x: 205, y: 236 }, { x: 255, y: 230 }, { x: 300, y: 224 }],
        [[700, 62], [850, 64], [1000, 66], [1150, 67], [1300, 68]],
        68,
      ),
      mkCurve(
        "javascript",
        [
          { x: 110, y: 240 }, { x: 145, y: 226 }, { x: 185, y: 215 },
          { x: 225, y: 209 }, { x: 270, y: 204 }, { x: 315, y: 200 },
        ],
        [[710, 64], [800, 66], [900, 68], [1000, 69], [1100, 70], [1180, 71]],
        71,
      ),
      mkCurve(
        "rust",
        [{ x: 120, y: 180 }, { x: 260, y: 160 }, { x: 340, y: 150 }],
        [[720, 74], [1000, 79], [1300, 81]],
        81,
      ),
    ]

    const fwdTracks = buildCurveAnimTracks(cold, warm)
    const fwdDisp = maxTrackDisplacement(fwdTracks)
    assert.ok(fwdDisp.maxPx > 130, `expected >130px full displacement, got ${fwdDisp.maxPx}`)
    const fullDur = computeReversibleDuration(fwdDisp.maxPx, fwdDisp.maxAlpha, fwdDisp.maxPx, false)
    assert.equal(fullDur, 240)

    // Frame 0 must preserve EVERY original vertex verbatim (0.0 px jump) for both splitting and merging curves,
    // keep interactive dotPts strictly 1-to-1 with destination rawPts, and preserve stationary AOT identity.
    const frame0 = evalCurveAnimTracks(fwdTracks, 0)
    for (const orig of cold) {
      const f0 = frame0.find(c => c.id === orig.id)!
      const dest = warm.find(c => c.id === orig.id)!
      assert.equal(f0.dotPts.length, dest.rawPts.length, `${orig.id} interactive dotPts must match rawPts length`)
      const allFrame0Dots = [...f0.dotPts, ...(f0.mergingPts ?? [])]
      for (const op of orig.pts) {
        const nearest = Math.min(...allFrame0Dots.map(p => Math.hypot(p.x - op.x, p.y - op.y)))
        assert.ok(nearest < 1e-9, `${orig.id} frame-0 dot jumped ${nearest}px from original vertex (${op.x},${op.y})`)
      }
    }
    const java0 = frame0.find(c => c.id === "java")!
    assert.equal(java0.dotPts.length, 5)
    assert.equal(java0.mergingPts?.length, 2)
    const js0 = frame0.find(c => c.id === "javascript")!
    assert.equal(js0.dotPts.length, 6)
    assert.equal(js0.mergingPts, undefined)

    // Reversing BEFORE frame 1 on unequal-length curves must have 0.0 px displacement and settle immediately.
    const immediateRevTracks = buildCurveAnimTracks(frame0, cold)
    const immediateRevDisp = maxTrackDisplacement(immediateRevTracks)
    assert.ok(immediateRevDisp.maxPx < 1e-9, `expected 0px pre-frame-1 reversal jump, got ${immediateRevDisp.maxPx}`)
    assert.equal(computeReversibleDuration(immediateRevDisp.maxPx, immediateRevDisp.maxAlpha, fwdDisp.maxPx, true), 0)

    const rust0 = frame0.find(c => c.id === "rust")!
    const midFrame = evalCurveAnimTracks(fwdTracks, easeOutCubic(0.2))
    const rustMid = midFrame.find(c => c.id === "rust")!
    assert.equal(rust0, rustMid, "stationary AOT curves should preserve object identity across animation frames")

    // Interrupt at 20% raw time and reverse back to Cold
    const midJavaY0 = midFrame.find(c => c.id === "java")!.pts[0]!.y
    assert.ok(midJavaY0 < 420 && midJavaY0 > 260)

    const revTracks = buildCurveAnimTracks(midFrame, cold)
    const revDisp = maxTrackDisplacement(revTracks)
    assert.ok(revDisp.maxPx < fwdDisp.maxPx, "mid-flight reversal displacement must be smaller than full")
    const revDur = computeReversibleDuration(revDisp.maxPx, revDisp.maxAlpha, fwdDisp.maxPx, true)
    assert.ok(revDur >= 85 && revDur < fullDur, `expected proportional reversal duration < ${fullDur}, got ${revDur}`)

    // Reversal frame 0 must match exact mid-flight positions with 0 px jump, then end at Cold
    const rev0 = evalCurveAnimTracks(revTracks, 0).find(c => c.id === "java")!
    assert.equal(rev0.dotPts.length, 7, "reversal back to 7-point Cold Java must expose all 7 interactive dots")
    assert.ok(Math.abs(rev0.pts[0]!.y - midJavaY0) < 1e-6, "reversal frame 0 must not jump")
    const revEnd = evalCurveAnimTracks(revTracks, 1).find(c => c.id === "java")!
    assert.ok(Math.abs(revEnd.pts[0]!.y - 420) < 1e-6, "reversal frame 1 must settle at Cold")

    // Removing a 7->5 merging curve mid-flight via filters must fade out the exact same
    // interactive dots AND merging dots with 0.0 px jump.
    const midJava = midFrame.find(c => c.id === "java")!
    const exitTracks = buildCurveAnimTracks(midFrame, warm.filter(c => c.id !== "java"))
    const exitJava0 = evalCurveAnimTracks(exitTracks, 0).find(c => c.id === "java")!
    assert.equal(exitJava0.exiting, true)
    assert.deepEqual(exitJava0.dotPts, midJava.dotPts, "exiting mid-merge curve must keep exact interactive dot positions")
    assert.deepEqual(exitJava0.mergingPts, midJava.mergingPts, "exiting mid-merge curve must keep exact merging dot positions")

    // Zero displacement settles immediately
    const noopTracks = buildCurveAnimTracks(cold, cold)
    const noopDisp = maxTrackDisplacement(noopTracks)
    assert.equal(computeReversibleDuration(noopDisp.maxPx, noopDisp.maxAlpha, fwdDisp.maxPx, false), 0)
    assert.equal(polylinePathD([{ x: 10.24, y: 20.56 }, { x: 30, y: 40 }]), "M10.2,20.6L30.0,40.0")
  })

  it("caches curved plot layouts losslessly by geometry/score and evicts LRU entries past capacity", () => {
    const cache = createCurvedLayoutCache(2)
    const rust = langById.get("rust")!
    const java = langById.get("java")!
    const baseOpts = {
      curves: [
        { lang: rust, pts: [{ x: 200, y: 120 }, { x: 340, y: 100 }], rawPts: [[800, 82], [1200, 86]] as [number, number][], score: 82.499 },
        { lang: java, pts: [{ x: 220, y: 360 }, { x: 360, y: 330 }], rawPts: [[850, 42], [1250, 48]] as [number, number][], score: 42 },
      ],
      bounds: { xMin: 56, xMax: 1280, yMin: 18, yMax: 560 },
      phone: false,
      xBetterHigh: false,
      yBetterHigh: true,
      zoomFactor: 1,
      showIdeal: false,
      includeScore: true,
    }
    assert.equal(cache.peek(baseOpts), null)
    const first = cache.get(baseOpts)
    assert.equal(cache.peek(baseOpts), first, "identical inputs must hit layout cache")
    assert.equal(cache.size(), 1)
    assert.match(first.labels.find(l => l.lang.id === "rust")!.text, /\(82\)/)

    // Rounding-boundary scores (82.499 vs 82.5) must NOT collide in the cache key
    const roundedUpOpts = {
      ...baseOpts,
      curves: [
        { ...baseOpts.curves[0]!, score: 82.5 },
        baseOpts.curves[1]!,
      ],
    }
    assert.equal(cache.peek(roundedUpOpts), null, "distinct rounding-boundary scores must not share a cache key")
    const second = cache.get(roundedUpOpts)
    assert.notEqual(second, first)
    assert.match(second.labels.find(l => l.lang.id === "rust")!.text, /\(83\)/)
    assert.equal(cache.size(), 2)

    // Touch first so second becomes LRU, then insert third
    assert.equal(cache.peek(baseOpts), first)
    const third = cache.get({ ...baseOpts, includeScore: false })
    assert.notEqual(third, first)
    assert.equal(cache.size(), 2)
    assert.equal(cache.peek(baseOpts), first, "recently touched layout must remain cached")
    assert.equal(cache.peek(roundedUpOpts), null, "LRU entry must be evicted past capacity")
  })

  it("attempts silent source prefetch once per language, recovers on explicit load, and serves cached code synchronously", async () => {
    let calls = 0
    let online = false
    const cache = createSourceBundleCache(async langId => {
      calls++
      if (!online) throw new Error("offline")
      return { [`bench/${langId}.rs`]: `fn main() { /* ${langId} */ }` }
    })

    // Offline silent prefetch tries once and does not loop on repeated hovers
    cache.prefetchBundle("rust")
    await Promise.resolve()
    await Promise.resolve()
    cache.prefetchBundle("rust")
    cache.prefetchBundle("rust")
    assert.equal(calls, 1)
    assert.equal(cache.peekSource({ langId: "rust", variant: "opt", sourceFile: "bench/rust.rs" }), null)

    // Skipping disp-ideal makes zero network requests
    cache.prefetchBundle("disp-ideal")
    assert.equal(calls, 1)

    // Once back online, explicit loadBundle recovers and populates synchronous peekSource
    online = true
    const bundle = await cache.loadBundle("rust")
    assert.equal(calls, 2)
    assert.equal(bundle?.["bench/rust.rs"], "fn main() { /* rust */ }")
    const hit = cache.peekSource({ langId: "rust", variant: "opt", sourceFile: "bench/rust.rs" })
    assert.deepEqual(hit, { filename: "bench/rust.rs", code: "fn main() { /* rust */ }" })

    // Online silent prefetch populates peekSource without an extra request on subsequent prefetch
    cache.prefetchBundle("go")
    await new Promise(r => setTimeout(r, 0))
    assert.equal(calls, 3)
    cache.prefetchBundle("go")
    assert.equal(calls, 3)
    assert.deepEqual(
      cache.peekSource({ langId: "go", variant: "opt", sourceFile: "bench/go.rs" }),
      { filename: "bench/go.rs", code: "fn main() { /* go */ }" },
    )
  })

  it("caches highlightCode output cleanly across syntax hints and skips caching >50k sources", () => {
    const snippet = "fn main() { let x = 42; }"
    const a = highlightCode(snippet, "demo.rs")
    const b = highlightCode(snippet, "demo.rs")
    assert.equal(a, b)
    assert.match(a, /hl-kw/)
    // Different filename/language must not return cached Rust spans
    const py = highlightCode(snippet, "demo.py")
    assert.notEqual(py, a)
    // Large (>50k) inputs still highlight safely without corrupting or throwing
    const big = "let x = 1;\n".repeat(5000)
    assert.ok(big.length > 50_000)
    const bigHtml = highlightCode(big, "big.rs")
    assert.match(bigHtml, /hl-kw/)
  })
})
