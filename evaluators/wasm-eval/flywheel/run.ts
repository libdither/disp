// The flywheel end to end: cold synthesis (Round 0) on the word and tree targets, training and
// held-out; library compression of the training winners, saved to library.json; library-guided
// synthesis (Round 1, the library reloaded from library.json) on the held-out targets only; cost
// calibration (Q3), the locality benchmark, the emitted overlays (Bridge 1, path B) and the real
// lib/ benchmarks (bench-lib.ts: run time and kernel checking time).
//
//   tsx evaluators/wasm-eval/flywheel/run.ts           Markdown tables
//   tsx evaluators/wasm-eval/flywheel/run.ts --json    the same numbers as JSON
//   tsx evaluators/wasm-eval/flywheel/run.ts --no-bench   skip bench-lib.ts
//
// Needs the addon (evaluators/wasm-eval/build-native.sh).

import { dirname, join, relative } from "node:path"
import { fileURLToPath } from "node:url"
import { wasmEvalAvailable, wasmEvalArtifactPath } from "../../../src/eval/wasm-eval.js"
import { parseProgram } from "../../../src/compile.js"
import { formatWFunc, instrCount } from "./ast.js"
import { applyOptManifest, emitLibOptDisp, emitU64CertDisp, type OptEntry } from "./apply.js"
import { benchA, benchB, freeSession, reportA, reportB } from "./bench-lib.js"
import { compress, formatLibrary, loadLibrary, saveLibrary } from "./library.js"
import { coldProposer, libraryProposer } from "./proposer.js"
import {
  Flywheel, HELD_OUT, LIBRARY_TRAIN, TARGETS, TRAIN, TREE_HELD_OUT, TREE_TRAIN, eSearch, q3, type Calibration, type SearchResult,
} from "./verifier.js"

const HERE = dirname(fileURLToPath(import.meta.url))
export const LIBRARY_PATH = join(HERE, "library.json")
export const EMITTED = { overlay: join(HERE, "emitted", "lib.flywheel.opt.disp"), u64: join(HERE, "emitted", "u64_certs.disp") }

const ms = (x: number | null) => (x === null ? "—" : x < 10 ? x.toFixed(2) : x < 1000 ? x.toFixed(1) : x.toFixed(0))
const ns = (x: number) => (Number.isNaN(x) ? "—" : x < 100 ? x.toFixed(1) : x.toFixed(0))
const pct = (x: number) => (x === 0 ? "0" : x < 0.001 ? x.toExponential(2) : x.toFixed(4))
const table = (head: string[], rows: (string | number)[][]) =>
  [`| ${head.join(" | ")} |`, `|${head.map(() => "---").join("|")}|`, ...rows.map(r => `| ${r.join(" | ")} |`)].join("\n")

/// Pooled over targets: Σverified / Σproposed, Σleaked / Σbad, E_search from pooled per-candidate costs.
function pooled(rs: SearchResult[]) {
  const s = (f: (r: SearchResult) => number) => rs.reduce((n, r) => n + f(r), 0)
  const proposed = s(r => r.proposed), verified = s(r => r.verified), bad = s(r => r.totalBad), leaked = s(r => r.badSurvivedFast)
  return {
    proposed, verified, p: verified / proposed, q: bad ? leaked / bad : 0,
    eSearchMs: eSearch(proposed, verified, leaked, bad, s(r => r.cPropMs), s(r => r.cFastMs), s(r => r.cVerMs), s(r => r.stage3Runs)),
    searchMs: s(r => r.cPropMs + r.cFastMs),
    wallMs: s(r => r.wallMs),
  }
}

const OPT_LIBS: Record<string, OptEntry["lib"]> = { wt_nat_add: "Nat.add", wt_list_len: "List.len", wt_list_rev: "List.rev" }

/// progress on stderr, so a long run shows where it is
const T0 = performance.now()
const phase = (what: string) => console.error(`[${((performance.now() - T0) / 1000).toFixed(0)} s] ${what}`)

export async function runFlywheel(opts: { bench?: boolean } = {}) {
  const fw = new Flywheel()
  phase(`host loaded (${ms(fw.hostMs)} ms)`)
  let out
  try {
    const round0: Record<string, SearchResult> = {}
    for (const name of [...TRAIN, ...HELD_OUT, "add_checked"]) {
      const t = TARGETS[name]
      round0[name] = await fw.search(t, coldProposer({ arity: t.arity }), { round: "R0" })
    }
    phase("word R0 done")
    const loopBaseline = await fw.search(TARGETS.sum_to_n, coldProposer({ arity: 1, families: ["loop"] }), { round: "R0 loop family" })
    for (const name of [...TREE_TRAIN, ...TREE_HELD_OUT]) {
      const t = TARGETS[name]
      round0[name] = await fw.search(t, coldProposer({ arity: t.arity, tree: true }), { round: "R0" })
    }

    phase("tree R0 done")
    // compress the training winners (word and tree), persist, and reload what Round 1 uses
    const trained = compress([...LIBRARY_TRAIN, ...TREE_TRAIN].map(n => round0[n].winner!.fn))
    saveLibrary(LIBRARY_PATH, trained)
    const library = loadLibrary(LIBRARY_PATH)!
    const round1: Record<string, SearchResult> = {}
    for (const name of [...HELD_OUT, ...TREE_HELD_OUT]) {
      const t = TARGETS[name]
      round1[name] = await fw.search(t, libraryProposer(library, { arity: t.arity, tree: t.kind === "tree" }), { round: "R1" })
    }

    phase("R1 done")
    const calibration: Record<string, Calibration> = {}
    for (const name of [...TRAIN, ...HELD_OUT, "add_checked", ...TREE_TRAIN, ...TREE_HELD_OUT]) {
      const w = (round1[name] ?? round0[name]).winner
      const t = TARGETS[name]
      if (w) calibration[name] = t.kind === "tree" ? await fw.calibrateTree(t, w.fn) : await fw.calibrate(t, w.fn)
    }
    const sum = TARGETS.sum_to_n
    const closed = round0.sum_to_n.winner!.fn, loop = loopBaseline.winner!.fn
    const scorer = {
      closed: { program: formatWFunc(closed), instrs: instrCount(closed), gradedOps: fw.gradedOps(sum, closed) },
      loop: { program: formatWFunc(loop), instrs: instrCount(loop), gradedOps: fw.gradedOps(sum, loop), calibration: await fw.calibrate(sum, loop) },
    }
    const locality = await fw.locality()
    phase("calibration and locality done")

    // Bridge 1, path B: the overlay (loaded through its guards here, its manifest registered) and
    // the word winners' kernel checks as a .disp file (loaded, every cert_ok_* must be true)
    const winner = (n: string) => (round1[n] ?? round0[n]).winner!.fn
    const entries = Object.entries(OPT_LIBS).map(([n, lib]) => ({ lib, target: TARGETS[n], fn: winner(n) }))
    emitLibOptDisp(entries, EMITTED.overlay)
    let t0 = performance.now()
    const od = parseProgram(`open use "${relative(join(HERE, "emitted"), EMITTED.overlay)}"\nmanifest := wasm_morphism_manifest\n`, join(HERE, "emitted", "_host.disp"), { session: fw.s as never }) as unknown as { kind: string; name: string; tree: number }[]
    const overlay = { ms: performance.now() - t0, manifest: applyOptManifest(fw.s, od.find(d => d.name === "manifest")!.tree) }
    fw.s.clearWasmMorphisms()
    const wordWinners = [...TRAIN, ...HELD_OUT, "add_checked"].filter(n => TARGETS[n].kernel).map(n => ({ target: TARGETS[n], fn: winner(n) }))
    emitU64CertDisp(wordWinners, EMITTED.u64)
    t0 = performance.now()
    const ud = parseProgram(`open use "${relative(join(HERE, "emitted"), EMITTED.u64)}"\n${wordWinners.map(w => `ok_${w.target.name} := cert_ok_${w.target.name}`).join("\n")}\n`, join(HERE, "emitted", "_host2.disp"), { session: fw.s as never }) as unknown as { kind: string; name: string; tree: number }[]
    const u64Certs = { ms: performance.now() - t0, ok: ud.filter(d => d.kind === "Def" && d.name.startsWith("ok_")).map(d => ({ name: d.name.slice(3), ok: fw.s.equal!(d.tree, fw.s.leaf()) })) }

    phase("emitted files loaded")
    out = {
      hostMs: fw.hostMs, round0, loopBaseline, library, round1, calibration, scorer, locality, overlay, u64Certs,
      pooled0: pooled(HELD_OUT.map(n => round0[n])), pooled1: pooled(HELD_OUT.map(n => round1[n])),
      treePooled0: pooled(TREE_HELD_OUT.map(n => round0[n])), treePooled1: pooled(TREE_HELD_OUT.map(n => round1[n])),
    }
  } finally {
    await freeSession(fw)
  }
  // the benchmarks make their own sessions: run them once the flywheel's is freed
  let bench = null
  if (opts.bench !== false) {
    const a = await benchA()
    phase("benchmark A done")
    bench = { a, b: await benchB() }
    phase("benchmark B done")
  }
  return { ...out, bench }
}

function report(r: Awaited<ReturnType<typeof runFlywheel>>): string {
  const out: string[] = []
  const split = (n: string) => ([...LIBRARY_TRAIN, ...TREE_TRAIN].includes(n) ? "train (library)" : TRAIN.includes(n) ? "train" : [...HELD_OUT, ...TREE_HELD_OUT].includes(n) ? "held-out" : "extra")
  const searchRow = (n: string, s: SearchResult) => [
    n, split(n), s.winner ? `\`${formatWFunc(s.winner.fn)}\`` : "—", s.winner?.size ?? "—", s.winner?.family ?? "—",
    s.proposed, `${s.killedQuick} / ${s.killedProbe}`, s.fastSurvived, s.verified, pct(s.p), pct(s.q),
    ms(s.cPropMs), ms(s.cFastMs), ms(s.cVerMs), s.verification?.certKind ?? "—", ms(s.eSearchMs),
  ]
  const searchHead = ["target", "split", "winner", "size", "family", "proposed", "killed quick / probe", "survived fast", "verified", "p", "q", "C_prop ms", "C_fast ms", "C_ver ms", "certKind", "E_search ms"]
  const isTree = (n: string) => TARGETS[n]?.kind === "tree"

  out.push(`# Flywheel run\n\nhost load (kernel prelude, lib/nat.disp, lib/list.disp, lib/wasm incl. proofs.disp, on wasm-eval): ${ms(r.hostMs)} ms\n`)
  out.push(`## Round 0: cold synthesis\n`)
  out.push(table(searchHead, [
    ...Object.entries(r.round0).filter(([n]) => !isTree(n)).map(([n, s]) => searchRow(n, s)), searchRow("sum_to_n (loop family only)", r.loopBaseline),
    ...Object.entries(r.round0).filter(([n]) => isTree(n)).map(([n, s]) => searchRow(n, s)),
  ]))

  out.push(`\n## Stage 3: what the kernel checked\n`)
  out.push(table(["target", "winner", "certKind", "kernel checks (ms)", "grid inputs (graded + V8)", "closed-form edge checks", "stage 3 ms"],
    [...Object.entries(r.round0), ...Object.entries(r.round1).map(([n, s]) => [`${n} (R1)`, s] as const)].filter(([, s]) => s.verification).map(([n, s]) => {
      const v = s.verification!
      const lemmas = v.kernel.lemmas?.map(l => `${l.name} ${l.ok ? "✓" : "✗"} ${ms(l.ms)}`).join("; ") ?? (v.kernel.why ? `n/a (${v.kernel.why})` : "n/a")
      return [n, `\`${formatWFunc(s.winner!.fn)}\``, v.certKind ?? "—", lemmas, v.gridInputs, v.edgeInputs, ms(v.ms)]
    })))
  const counts = (names: string[], rounds = [r.round0, r.round1]) => {
    const c: Record<string, number> = {}
    for (const n of names) { const s = rounds.map(x => x[n]).filter(Boolean).pop()!; const k = s.verification?.certKind ?? "none"; c[k] = (c[k] ?? 0) + 1 }
    return Object.entries(c).map(([k, v]) => `${v} ${k}`).join(", ")
  }
  out.push(`\nword targets (final winners): ${counts([...TRAIN, ...HELD_OUT, "add_checked"])}; tree targets: ${counts([...TREE_TRAIN, ...TREE_HELD_OUT])}`)

  const L = r.library
  out.push(`\n## Library compression (from ${[...LIBRARY_TRAIN, ...TREE_TRAIN].join(", ")}; saved to and reloaded from library.json)\n`)
  out.push(formatLibrary(L).map(l => `- \`${l.split("  ")[0]}\` ${l.split("  ")[1] ?? ""}`).join("\n"))
  out.push(`\nraw winner nodes ${L.report.rawNodes}; template nodes ${L.report.templateNodes}; per-winner encodings ${L.report.encodingNodes}; library + encodings ${L.report.compressedNodes} (ratio ${L.report.ratio.toFixed(2)})`)

  out.push(`\n## Round 0 → Round 1 on held-out targets\n`)
  out.push(table(["target", "R1 winner", "template", "R0 proposed", "R1 proposed", "p0", "p1", "C_prop+C_fast R0 → R1 ms", "E_search0 ms", "E_search1 ms", "speedup"],
    [...HELD_OUT, ...TREE_HELD_OUT].map(n => {
      const a = r.round0[n], b = r.round1[n]
      return [n, b.winner ? `\`${formatWFunc(b.winner.fn)}\`` : "—", b.winner?.template ?? b.winner?.family ?? "—", a.proposed, b.proposed, pct(a.p), pct(b.p), `${ms(a.cPropMs + a.cFastMs)} → ${ms(b.cPropMs + b.cFastMs)}`, ms(a.eSearchMs), ms(b.eSearchMs),
        a.eSearchMs && b.eSearchMs ? `${(a.eSearchMs / b.eSearchMs).toFixed(1)}×` : "—"]
    })))
  for (const [label, p0, p1] of [["word", r.pooled0, r.pooled1], ["tree", r.treePooled0, r.treePooled1]] as const)
    out.push(`\n${label}, pooled: p0 = ${pct(p0.p)} (${p0.verified}/${p0.proposed}) → p1 = ${pct(p1.p)} (${p1.verified}/${p1.proposed}); q0 = ${pct(p0.q)}, q1 = ${pct(p1.q)}; C_prop + C_fast = ${ms(p0.searchMs)} ms → ${ms(p1.searchMs)} ms; E_search0 = ${ms(p0.eSearchMs)} ms → E_search1 = ${ms(p1.eSearchMs)} ms`)
  out.push(`\nA tree target's induction (and bridge) lemmas are checked once per run: Round 1 reuses Round 0's (0 ms above), so a tree E_search1 with kernel lemmas is not comparable to its E_search0; compare proposals and C_prop + C_fast.`)

  out.push(`\n## Q3: cost calibration and break-even\n`)
  out.push(table(["target", "spec ns (disp eager)", "graded ns", "Cranelift ns", "V8 ns", "ops", "misses", "ΔT ms", "E_search ms", "break-even calls"],
    Object.entries(r.calibration).map(([n, c]) => {
      const s = r.round1[n] ?? r.round0[n]
      const q = q3(s, c)
      return [n + (r.round1[n] ? " (R1)" : ""), ns(c.specNs), ns(c.gradeNs), ns(c.jitNs), ns(c.v8Ns), c.ops, c.misses, q.deltaTMs.toFixed(4), ms(q.eSearchMs), q.breakEvenN ?? "—"]
    })))
  out.push(`\nTree workloads: Nat 200 (and 150), a 200-item list; V8 runs tree programs with the session's trees behind env.t_* imports, so its time is mostly those host calls.`)

  const sc = r.scorer
  out.push(`\n## sum_to_n: the graded scorer\n`)
  out.push(table(["program", "instrs", "graded ops (workload mean)", "Cranelift ns", "picked"], [
    [`\`${sc.closed.program}\``, sc.closed.instrs, sc.closed.gradedOps, ns(r.calibration.sum_to_n.jitNs), sc.closed.gradedOps < sc.loop.gradedOps ? "yes" : ""],
    [`\`${sc.loop.program}\``, sc.loop.instrs, sc.loop.gradedOps, ns(sc.loop.calibration.jitNs), sc.loop.gradedOps < sc.closed.gradedOps ? "yes" : ""],
  ]))

  out.push(`\n## Locality: sequential vs strided\n`)
  out.push(table(["buffer", "layout", "loads", "ops", "graded misses", "graded ns", "Cranelift ns (raw / reset / net)", "V8 ns"],
    r.locality.map(l => [l.label, l.layout, l.count, l.ops, l.misses, ns(l.gradeNs), `${ns(l.jitNs)} / ${ns(l.jitResetNs)} / ${ns(l.jitNetNs)}`, ns(l.v8Ns)])))
  out.push(`\nCranelift's raw time includes wasmMeasure resetting the whole memory image before each rep; "reset" is the same program with 0 loads, "net" the difference.`)

  out.push(`\n## Bridge 1, path B: emitted files\n`)
  out.push(`- \`${relative(HERE, EMITTED.overlay)}\`: loaded through its guards in ${ms(r.overlay.ms)} ms; manifest registered ${r.overlay.manifest.registered.length} morphisms (${r.overlay.manifest.registered.join(", ")})${r.overlay.manifest.skipped.length ? `; skipped ${JSON.stringify(r.overlay.manifest.skipped)}` : ""}`)
  out.push(`- \`${relative(HERE, EMITTED.u64)}\`: loaded in ${ms(r.u64Certs.ms)} ms; kernel accepted ${r.u64Certs.ok.filter(c => c.ok).length}/${r.u64Certs.ok.length} (${r.u64Certs.ok.map(c => `${c.name} ${c.ok ? "✓" : "✗"}`).join(", ")})`)

  if (r.bench) {
    out.push(`\n## Benchmark A: real lib/ at run time (first call on unseen inputs, memo cleared)\n`)
    out.push(reportA(r.bench.a))
    out.push(`\n## Benchmark B: kernel checking time (cold sessions; without vs with the morphisms)\n`)
    out.push(reportB(r.bench.b))
  }
  return out.join("\n")
}

if (process.argv[1] && import.meta.url.endsWith(process.argv[1].split("/").pop()!)) {
  if (!wasmEvalAvailable()) {
    console.error(`wasm-eval artifact missing: ${wasmEvalArtifactPath()} (run evaluators/wasm-eval/build-native.sh)`)
    process.exit(1)
  }
  const r = await runFlywheel({ bench: !process.argv.includes("--no-bench") })
  if (process.argv.includes("--json")) console.log(JSON.stringify(r, (_k, v) => (typeof v === "bigint" ? v.toString() : v), 2))
  else console.log(report(r))
}
