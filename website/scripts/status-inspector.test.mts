import assert from "node:assert/strict"
import { mkdtempSync, mkdirSync, rmSync, symlinkSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { describe, it } from "node:test"
import rawSummary from "../src/lib/status/lang-hypervolume.json" with { type: "json" }
import rawFrontierDetails from "../src/lib/status/frontier-details.json" with { type: "json" }
import rawStatusNumbers from "../src/lib/status/status-numbers.json" with { type: "json" }
import rawD1 from "../src/lib/status/variants/d1.json" with { type: "json" }
import rawD2 from "../src/lib/status/variants/d2.json" with { type: "json" }
import rawD3 from "../src/lib/status/variants/d3.json" with { type: "json" }
import rawD4 from "../src/lib/status/variants/d4.json" with { type: "json" }
import rawD6 from "../src/lib/status/variants/d6.json" with { type: "json" }
import { evalAxisSet, PERF_Y_SET, type MetricId } from "../src/lib/status/axis-composer.ts"
import { resolveSafeRepoFile } from "../src/lib/status/bench-sources.server.ts"
import type {
  BenchmarkVariantRow,
  BenchmarkVariantsPayload,
  FrontierDetailsPayload,
  FrontierKey,
  HvLangRow,
  StatusSummaryPayload,
} from "../src/lib/status/benchmarks.ts"
import { computeCurvedPlotLayout } from "../src/lib/status/curved-labels.ts"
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

    // Startup vs idle RAM for Rust must ONLY include d4:helloworld (no web frameworks or D1 tasks)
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
    assert.deepEqual(
      startupSt.dots[0]!.codeItems.map(it => it.id),
      ["d4:helloworld"],
    )

    // Performance vs startup for Go must list ONLY the 10 D1 frontier picks + d4:helloworld (zero D3 tasks)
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
    const goIds = perfStartupGo.dots[0]!.codeItems.map(it => it.id)
    assert.equal(goIds.filter(id => id.startsWith("d1:")).length, 10)
    assert.equal(goIds.filter(id => id.startsWith("d3:")).length, 0, "D3 tasks leaked into Performance vs Startup")
    assert.ok(goIds.includes("d4:helloworld"))
    assert.equal(goIds.length, 11)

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
    assert.equal(rustCompileItems.filter(it => it.id.startsWith("d1:")).length, 10)
    assert.equal(rustCompileItems.filter(it => it.id.startsWith("d3:")).length, 4)
    assert.ok(rustCompileItems.some(it => it.id === "d4:helloworld"))
    assert.ok(rustCompileItems.every(it => it.track === "strict-algo"), "tuned track leaked into compileTime")
    assert.ok(rustCompileItems.every(it => !(it.metrics ?? "").includes("warm")), "cold compileTime mislabeled warm")

    // Java & Haskell compilePickIdx work even when opt isn't on the 2D sc frontier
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

    // webRps custom axis must list ONLY d2:fortune (not d2:db or d2:json)
    const webOnly = buildSinglePointInspectorState({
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
    assert.deepEqual(
      webOnly.dots[0]!.codeItems.map(it => it.id),
      ["d2:fortune"],
    )

    // memory custom axis includes d1, d3, and d4:helloworld
    const memOnly = buildSinglePointInspectorState({
      lang: rust,
      plotTitle: "Memory vs Assurance",
      chartX: ["assurance"],
      chartY: ["memory"],
      strictSafe: false,
      warmJit: false,
      xText: "65.2",
      yText: "2 MB",
      payload: frontierDetails,
      benchmarkById,
    })
    const memIds = memOnly.dots[0]!.codeItems.map(it => it.id)
    assert.equal(memIds.filter(id => id.startsWith("d1:")).length, 10)
    assert.equal(memIds.filter(id => id.startsWith("d3:")).length, 4)
    assert.ok(memIds.includes("d4:helloworld"))
  })

  it("never labels cold compile-time or AOT fallback curves as warm when Warm JIT is toggled on", () => {
    for (const l of summary.languages) {
      if (l.frontierSC?.length) {
        const sc = buildFrontierInspectorState({
          lang: l,
          dotIdx: 0,
          plotTitle: "Speed vs Compile",
          pairKind: "suite-sc",
          swapped: false,
          warmJit: true,
          xLabel: "Compile",
          yLabel: "Speed",
          fmtX: String,
          fmtY: String,
          rawPts: l.frontierSC,
          payload: frontierDetails,
          bounds: summary.bounds,
          benchmarkById,
        })
        for (const d of sc.dots) {
          assert.ok(d.components.every(c => !/warm/i.test(c.label)), `${l.id} sc component labeled warm`)
          assert.ok(d.codeItems.every(it => !/\bwarm\b/i.test(it.metrics ?? "")), `${l.id} sc pick labeled warm`)
        }
      }
      // AOT language without warm frontier must never label cold ps picks/components as warm
      if (l.d1?.frontierPS?.length && !l.d1.frontierPSWarm?.length) {
        const ps = buildFrontierInspectorState({
          lang: l,
          dotIdx: 0,
          plotTitle: "Perf vs Size",
          pairKind: "suite-ps",
          swapped: false,
          warmJit: true,
          xLabel: "Size",
          yLabel: "Perf",
          fmtX: String,
          fmtY: String,
          rawPts: l.d1.frontierPS,
          payload: frontierDetails,
          bounds: summary.bounds,
          benchmarkById,
        })
        for (const d of ps.dots) {
          assert.ok(d.components.every(c => !/warm/i.test(c.label)), `AOT ${l.id} ps component labeled warm`)
          assert.ok(d.codeItems.every(it => !/\bwarm\b/i.test(it.metrics ?? "")), `AOT ${l.id} ps pick labeled warm`)
        }
      }
    }

    // JIT language with psWarm MUST label warm curve components and picks as warm
    const java = langById.get("java")!
    const javaWarm = buildFrontierInspectorState({
      lang: java,
      dotIdx: 0,
      plotTitle: "Perf vs Size",
      pairKind: "suite-ps",
      swapped: false,
      warmJit: true,
      xLabel: "Size",
      yLabel: "Perf",
      fmtX: String,
      fmtY: String,
      rawPts: java.d1!.frontierPSWarm!,
      payload: frontierDetails,
      bounds: summary.bounds,
      benchmarkById,
    })
    assert.ok(javaWarm.dots[0]!.components.some(c => c.label === "Speed (Warm JIT)"))
    assert.ok(javaWarm.dots[0]!.codeItems.every(it => (it.metrics ?? "").includes("warm")))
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
