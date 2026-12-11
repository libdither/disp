<script lang="ts">
  import { onMount, tick } from 'svelte'
  import { base } from '$app/paths'
  import rawNumbers from '$lib/status/status-numbers.json'
  import rawGraph from '$lib/status/graph-data.json'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import type { StatusNumbersPayload } from '$lib/status/benchmarks'

  const REPO = 'https://github.com/libdither/disp/blob/main'
  const numbers = rawNumbers as unknown as StatusNumbersPayload

  interface InternalBenchPayload {
    generatedAt: string
    kernelHash: string
    benchmarks: {
      unisonRawStdlib: { coldMs: number; hydrateMs: number; speedup: number }
      unisonCheckedNat: { coldMs: number; hydrateMs: number; speedup: number; dagBlobs: number }
      kernelHydration: { compileMs: number; hydrateBlobMs: number; speedup: number }
      materialize: { natAddMs: number; lines: number }
      evaluators?: {
        backend: string
        note: string
        add200Ms: number
        mul25Ms: number
        rev40Ms: number
        totalSteps: number
      }[]
    }
  }
  const graphBench = rawGraph as unknown as InternalBenchPayload

  interface CellTarget {
    raw: string
    table: string
    row: string
    col?: string
  }

  let target = $state<CellTarget | null>(null)
  let pulseKey = $state(0)
  let copied = $state(false)
  let extTab = $state<'clbg' | 'tfb' | 'plb' | 'd5'>('clbg')
  let extOpen = $state(false)
  let legacyOpen = $state(false)
  let extQuery = $state('')

  const nativeRows = numbers.dispNativeElf ?? []
  const nativeClbgRows = nativeRows.filter(r => r.isClbg)
  const nativeGeoRatio = (() => {
    const xs = nativeClbgRows.map(r => r.ratioVsC).filter((x): x is number => typeof x === 'number' && x > 0)
    return xs.length > 0 ? Math.exp(xs.reduce((a, b) => a + Math.log(b), 0) / xs.length) : null
  })()
  const nativeGeoGz =
    nativeClbgRows.length > 0
      ? Math.round(Math.exp(nativeClbgRows.reduce((a, r) => a + Math.log(r.dispGzBytes), 0) / nativeClbgRows.length))
      : null

  function parseHash(): CellTarget | null {
    if (typeof window === 'undefined') return null
    const h = window.location.hash.replace(/^#/, '')
    if (!h) return null
    const m = h.match(/^cell=(.+)$/)
    if (!m) return null
    const decoded = decodeURIComponent(m[1]!)
    const parts = decoded.split(':')
    if (parts.length < 2) return null
    return {
      raw: decoded,
      table: parts[0]!,
      row: parts[1]!,
      col: parts[2],
    }
  }

  async function applyHash(scroll: boolean) {
    if (typeof window !== 'undefined') {
      const rawHash = window.location.hash.replace(/^#/, '')
      if (rawHash === 'disp-d1' || rawHash === 'disp-d3' || rawHash === 'legacy-wasm-ast') {
        legacyOpen = true
      }
    }
    const parsed = parseHash()
    target = parsed
    if (!parsed) return

    if (parsed.table === 'disp-d1' || parsed.table === 'disp-d3') {
      legacyOpen = true
    } else if (parsed.table === 'ext-clbg') {
      extOpen = true
      extTab = 'clbg'
    } else if (parsed.table === 'ext-tfb') {
      extOpen = true
      extTab = 'tfb'
    } else if (parsed.table === 'ext-plb') {
      extOpen = true
      extTab = 'plb'
    } else if (parsed.table === 'ext-d5') {
      extOpen = true
      extTab = 'd5'
    }

    pulseKey++
    if (scroll) {
      await tick()
      const exactSel = parsed.col
        ? `[data-cell-id="${CSS.escape(parsed.raw)}"]`
        : `[data-row-id="${CSS.escape(`${parsed.table}:${parsed.row}`)}"]`
      const el =
        document.querySelector<HTMLElement>(exactSel) ??
        document.querySelector<HTMLElement>(`[data-row-id="${CSS.escape(`${parsed.table}:${parsed.row}`)}"]`) ??
        document.getElementById(parsed.table)
      if (el) {
        const rect = el.getBoundingClientRect()
        const inView = rect.top >= 64 && rect.bottom <= window.innerHeight - 24
        if (!inView) el.scrollIntoView({ behavior: 'smooth', block: 'center' })
      }
    }
  }

  onMount(() => {
    void applyHash(true)
    const onHash = () => void applyHash(true)
    window.addEventListener('hashchange', onHash)
    return () => window.removeEventListener('hashchange', onHash)
  })

  function selectCell(table: string, row: string, col?: string) {
    const id = col ? `${table}:${row}:${col}` : `${table}:${row}`
    target = { raw: id, table, row, col }
    pulseKey++
    copied = false
    if (typeof window !== 'undefined') {
      history.replaceState(null, '', `#cell=${encodeURIComponent(id)}`)
    }
  }

  function clearHighlight() {
    target = null
    copied = false
    if (typeof window !== 'undefined') {
      history.replaceState(null, '', window.location.pathname + window.location.search)
    }
  }

  async function copyCellLink() {
    if (!target || typeof window === 'undefined') return
    try {
      await navigator.clipboard.writeText(window.location.href)
      copied = true
      setTimeout(() => (copied = false), 1800)
    } catch {
      /* ignore clipboard refusal */
    }
  }

  const isRowHit = (table: string, row: string) => target?.table === table && target?.row === row
  const isCellHit = (table: string, row: string, col: string) =>
    target?.table === table && target?.row === row && target?.col === col

  const highlightContext = $derived.by<{ title: string; detail: string; sourceFile?: string } | null>(() => {
    if (!target) return null
    if (target.table === 'disp-d1') {
      const r = numbers.dispClbg.find(x => x.key === target!.row)
      if (!r) return null
      const colVal =
        target.col === 'craneliftSimdMs'
          ? `Cranelift SIMD = ${r.craneliftSimdMs} ms (${r.params})`
          : target.col === 'craneliftScalarMs'
            ? `Cranelift Scalar = ${r.craneliftScalarMs} ms (${r.params})`
            : target.col === 'v8WasmMs'
              ? `V8 Wasm = ${r.v8WasmMs} ms (${r.params})`
              : `Cranelift SIMD ${r.craneliftSimdMs} ms · ${r.speedupVsJs}× vs inline JS (${r.params})`
      return {
        title: `wasm-eval TS Wasm-AST Microbenchmark · ${r.name}`,
        detail: `${colVal} · 3-way parity verified (NOT compiled from .disp; excluded from /status rankings)`,
        sourceFile: r.sourceFile,
      }
    }
    if (target.table === 'disp-d3') {
      const r = numbers.dispD3.find(x => x.key === target!.row)
      if (!r) return null
      const colVal =
        target.col === 'v8WasmMs'
          ? `V8 Wasm = ${r.v8WasmMs} ms (${r.params})`
          : `Cranelift JIT = ${r.craneliftMs} ms (${r.speedupVsJs}× vs inline JS ${r.jsRefMs} ms · ${r.params})`
      return {
        title: `wasm-eval TS Wasm-AST Microbenchmark · ${r.name}`,
        detail: `${colVal} · ${r.variant} · NOT compiled from ${r.dispSpecFile} yet (excluded from /status rankings)`,
        sourceFile: r.sourceFile ?? r.dispSpecFile,
      }
    }
    if (target.table === 'disp-d4') {
      const r = numbers.dispD4.find(x => x.key === target!.row)
      if (!r) return null
      return {
        title: `Disp Cold Startup (ELF64) · ${r.key}`,
        detail: `${r.startupMs.toFixed(2)} ms cold execve · ${r.minRamMb.toFixed(2)} MB peak RSS · ${r.mode}`,
        sourceFile: r.sourceFile,
      }
    }
    if (target.table === 'disp-native-elf') {
      const r = (numbers.dispNativeElf ?? []).find(x => x.key === target!.row)
      if (!r) return null
      return {
        title: `Disp Standalone x86-64 ELF64 · ${r.name}`,
        detail: `${r.medianMs.toFixed(2)} ms median (${r.minMs.toFixed(2)} ms min) · ${r.maxRssMb.toFixed(2)} MB kernel RSS · ${r.elfBytes.toLocaleString()} B ELF64 · ${r.dispGzBytes} B .disp gz · ${r.params}`,
        sourceFile: r.sourceFile,
      }
    }
    if (target.table === 'disp-d5') {
      if (target.row === 'summary') {
        const s = numbers.dispD5Summary
        return {
          title: 'Disp Formal Proofs & Kernel TCB',
          detail: `${s.tcbLoc}-LOC kernel proved in Lean 4 & Rocq 9 · ${s.pilotPassed}/${s.pilotTotal} VerifyThis/Vericoding pilot theorems checked`,
          sourceFile: target.col === 'tcbLoc' ? s.kernelFile : s.pilotFile,
        }
      }
      const th = numbers.dispD5Pilot.find(x => x.name === target!.row)
      if (!th) return null
      return {
        title: `Disp Proof #${th.id} · ${th.name}`,
        detail: `${th.category}: ${th.statement}`,
        sourceFile: th.file,
      }
    }
    if (target.table === 'bounds-ref') {
      return {
        title: 'Disp (goal) · Unmeasured North-Star Target',
        detail: 'Models Disp’s end-state target against the fixed reference bounds below (not yet measured in this domain).',
      }
    }
    if (target.table === 'disp-internal') {
      return {
        title: `Disp Internal Runtime · ${target.row}`,
        detail: `Measured in GraphStore / evaluator suite (kernel ${graphBench.kernelHash.slice(0, 12)}…)`,
      }
    }
    return {
      title: `Highlighted cell: ${target.raw}`,
      detail: 'Click any other cell to inspect or copy a direct permalink.',
    }
  })

  const filteredClbg = $derived.by(() => {
    const q = extQuery.trim().toLowerCase()
    if (!q) return numbers.external.clbg
    return numbers.external.clbg.filter(
      r => r.langLabel.toLowerCase().includes(q) || r.task.toLowerCase().includes(q) || r.clbgLang.toLowerCase().includes(q),
    )
  })
  const filteredTfb = $derived.by(() => {
    const q = extQuery.trim().toLowerCase()
    if (!q) return numbers.external.tfb
    return numbers.external.tfb.filter(
      r => r.langLabel.toLowerCase().includes(q) || r.task.toLowerCase().includes(q) || r.framework.toLowerCase().includes(q),
    )
  })
  const filteredPlb = $derived.by(() => {
    const q = extQuery.trim().toLowerCase()
    if (!q) return numbers.external.plb
    return numbers.external.plb.filter(
      r => r.langLabel.toLowerCase().includes(q) || r.task.toLowerCase().includes(q) || r.code.toLowerCase().includes(q),
    )
  })

  const fmtDate = (iso: string) => iso.slice(0, 10)
</script>

<svelte:head>
  <title>Raw Benchmark Numbers · Status · disp</title>
  <meta
    name="description"
    content="Complete ledger of every self-run Disp benchmark measurement and external corpus snapshot backing /status, with per-cell permalinks."
  />
</svelte:head>

<div class="num-shell">
  <!-- Breadcrumb & quiet header -->
  <div class="top-nav">
    <a class="back-link" href={`${base}/status/`}>← Back to Status &amp; Capabilities</a>
    <span class="mono muted meta-stamp">
      Generated {fmtDate(numbers.generatedAt)} · click any cell to highlight &amp; link
    </span>
  </div>

  <header class="page-head">
    <h1>Benchmark Numbers Ledger</h1>
    <p class="lead">
      Every self-run Disp measurement and external benchmark snapshot behind
      <a href={`${base}/status/`}>/status</a>. External languages on <code>/status</code> link out directly to
      CLBG, TechEmpower, or PLB; self-run Disp benchmarks link here and highlight the exact cell.
    </p>
  </header>

  <!-- Active Cell Highlight Banner -->
  {#if highlightContext && target}
    {#key pulseKey}
      <div class="hit-banner" role="status" aria-live="polite">
        <div class="hit-main">
          <div class="kicker">HIGHLIGHTED DATUM · {target.raw}</div>
          <div class="hit-title">{highlightContext.title}</div>
          <div class="hit-detail">{highlightContext.detail}</div>
        </div>
        <div class="hit-actions">
          {#if highlightContext.sourceFile}
            <a class="act-btn" href={`${REPO}/${highlightContext.sourceFile}`} target="_blank" rel="noreferrer">
              Source: {highlightContext.sourceFile}
            </a>
          {/if}
          <button type="button" class="act-btn" onclick={copyCellLink}>
            {copied ? 'Copied link ✓' : 'Copy cell link'}
          </button>
          <button type="button" class="act-btn quiet" onclick={clearHighlight}>Clear</button>
        </div>
      </div>
    {/key}
  {/if}

  <!-- Quick Table Jump Strip -->
  <nav class="jump-strip mono" aria-label="Jump to benchmark table">
    <span class="kicker">MEASURED DISP:</span>
    <a href="#disp-native-elf">Native x86-64 ELF64 ({nativeRows.length})</a>
    <a href="#disp-d5">Formal Proofs ({numbers.dispD5Pilot.length})</a>
    <a href="#disp-internal">Runtime &amp; Evaluators</a>
    <span class="sep">·</span>
    <a href="#legacy-wasm-ast" onclick={() => (legacyOpen = true)}>Archived Wasm-AST ({numbers.dispClbg.length + numbers.dispD3.length})</a>
    <a href="#external-snapshots" onclick={() => (extOpen = true)}>External Snapshots ({numbers.external.clbg.length + numbers.external.tfb.length + numbers.external.plb.length + numbers.external.d5.length})</a>
    <a href="#bounds-ref">Reference Bounds</a>
  </nav>

  <!-- ═══ TABLE 0: REAL STANDALONE x86-64 ELF64 .DISP BENCHMARKS (GENUINELY MEASURED) ═══ -->
  {#if nativeRows.length > 0}
    <section id="disp-native-elf" class="sec-block">
      <div class="sec-head">
        <div>
          <span>DISP · STANDALONE ZERO-LIBC x86-64 ELF64 BENCHMARKS ({nativeRows.length} COMPILED FROM .DISP)</span>
          <InfoTip
            align="left"
            title="Real standalone Linux ELF64 executables vs matched gcc -O3 -fopenmp C"
            text="Every row compiles a real .disp file via Disp's pure-Disp x86-64 backend (lib/x86/) into a standalone zero-libc Linux ELF64 binary, verifies exact output on Linux x86-64, and times both Disp and a matched-algorithm, matched-thread gcc -O3 -march=native -fopenmp C baseline on identical inputs through the same vfork/execv/wait4 harness (scripts/bench-x86-elf.ts --compare-c). The 10 CLBG ratios calibrate Disp (today) onto the /status Numeric Pareto charts."
          />
        </div>
        <a class="ext-link mono" href={`${REPO}/scripts/bench-x86-elf.ts`} target="_blank" rel="noreferrer">
          scripts/bench-x86-elf.ts
        </a>
      </div>
      <div class="tbl-wrap" id="disp-d4">
        <table class="data-tbl">
          <thead>
            <tr>
              <th>Benchmark</th>
              <th>Pipeline</th>
              <th>Workload</th>
              <th class="r">.disp gz</th>
              <th class="r">ELF64 B</th>
              <th class="r">Disp Median</th>
              <th class="r">Matched C -O3</th>
              <th class="r">Disp / C</th>
              <th class="r">Peak RSS</th>
              <th>Verified Output</th>
            </tr>
          </thead>
          <tbody>
            {#each nativeRows as r (r.key)}
              {@const tbl = r.key === 'helloworld' ? 'disp-d4' : 'disp-native-elf'}
              {@const timeCol = r.key === 'helloworld' ? 'startupMs' : 'medianMs'}
              <tr
                data-row-id={`${tbl}:${r.key}`}
                class:row-hit={isRowHit(tbl, r.key) || isRowHit('disp-native-elf', r.key)}
              >
                <td class="mono bold">
                  <a href={`${REPO}/${r.sourceFile}`} target="_blank" rel="noreferrer">{r.name}</a>
                </td>
                <td class="mono muted">{r.category === 'startup' ? 'checked IO' : r.category}</td>
                <td class="mono muted">{r.params}</td>
                <td
                  class="r mono muted click-cell"
                  data-cell-id={`${tbl}:${r.key}:dispGzBytes`}
                  class:cell-hit={isCellHit(tbl, r.key, 'dispGzBytes')}
                  onclick={() => selectCell(tbl, r.key, 'dispGzBytes')}
                >{r.dispGzBytes.toLocaleString()} B</td>
                <td
                  class="r mono muted click-cell"
                  data-cell-id={`${tbl}:${r.key}:elfBytes`}
                  class:cell-hit={isCellHit(tbl, r.key, 'elfBytes')}
                  onclick={() => selectCell(tbl, r.key, 'elfBytes')}
                >{r.elfBytes.toLocaleString()} B</td>
                <td
                  class="r mono ok click-cell"
                  data-cell-id={`${tbl}:${r.key}:${timeCol}`}
                  class:cell-hit={isCellHit(tbl, r.key, timeCol)}
                  onclick={() => selectCell(tbl, r.key, timeCol)}
                >{r.medianMs >= 1000 ? `${(r.medianMs / 1000).toFixed(2)} s` : `${r.medianMs.toFixed(2)} ms`}</td>
                <td class="r mono muted">
                  {#if r.cMedianMs != null}
                    {r.cMedianMs >= 1000 ? `${(r.cMedianMs / 1000).toFixed(2)} s` : `${r.cMedianMs.toFixed(2)} ms`}
                  {:else}
                    —
                  {/if}
                </td>
                <td
                  class="r mono click-cell"
                  class:ok={r.ratioVsC != null && r.ratioVsC <= 1}
                  data-cell-id={`${tbl}:${r.key}:ratioVsC`}
                  class:cell-hit={isCellHit(tbl, r.key, 'ratioVsC')}
                  onclick={() => selectCell(tbl, r.key, 'ratioVsC')}
                >{r.ratioVsC != null ? `${r.ratioVsC.toFixed(2)}×` : '—'}</td>
                <td
                  class="r mono click-cell"
                  data-cell-id={`${tbl}:${r.key}:maxRssMb`}
                  class:cell-hit={isCellHit(tbl, r.key, 'maxRssMb')}
                  onclick={() => selectCell(tbl, r.key, 'maxRssMb')}
                >{r.maxRssMb.toFixed(2)} MB</td>
                <td class="mono muted">{r.sampleOutput}</td>
              </tr>
            {/each}
          </tbody>
          {#if nativeGeoRatio != null && nativeGeoGz != null}
            <tfoot>
              <tr class="summary-row">
                <td class="mono bold" colspan="3">CLBG 10-task geometric mean (excludes helloworld &amp; sieve)</td>
                <td class="r mono bold">{nativeGeoGz.toLocaleString()} B</td>
                <td class="r mono muted">—</td>
                <td class="r mono muted">—</td>
                <td class="r mono muted">matched C</td>
                <td class="r mono bold" class:ok={nativeGeoRatio <= 1}>{nativeGeoRatio.toFixed(2)}×</td>
                <td class="r mono muted" colspan="2">
                  {nativeGeoRatio <= 1
                    ? `${(1 / nativeGeoRatio).toFixed(2)}× faster than matched OpenMP/AVX2 gcc -O3 C`
                    : `${nativeGeoRatio.toFixed(2)}× of matched OpenMP/AVX2 gcc -O3 C`}
                </td>
              </tr>
            </tfoot>
          {/if}
        </table>
      </div>
      <p class="table-note muted">
        <strong>Calibration &amp; comparison note:</strong> <code>Matched C -O3</code> baselines use the same algorithms, SIMD (AVX2+FMA), and thread counts as Disp, compiled with <code>gcc -O3 -march=native -ffp-contract=off -fopenmp -lm</code> so the <code>Disp / C</code> ratio isolates pure codegen overhead rather than single-threaded vs. multi-core skew. On <code>/status</code>, each CLBG task’s calibrated time is <code>CLBG C fastest × (Disp / Matched C)</code>, calibrated RAM scales with CLBG C’s working set (floored at Disp’s measured RSS), and code size is the direct uncalibrated gzipped <code>.disp</code> source (<code>raw</code> x86-64 surface DSL).
      </p>
    </section>
  {/if}

  <!-- ═══ TABLE 1: DISP FORMAL PROOFS PILOT (GENUINELY MEASURED .disp) ═══ -->
  <section id="disp-d5" class="sec-block">
    <div class="sec-head">
      <span>DISP · FORMAL PROOFS — KERNEL TCB &amp; {numbers.dispD5Pilot.length}-THEOREM PILOT (REAL .DISP)</span>
      <a class="ext-link mono" href={`${REPO}/${numbers.dispD5Summary.pilotFile}`} target="_blank" rel="noreferrer">
        {numbers.dispD5Summary.pilotFile}
      </a>
    </div>

    <div class="d5-summary-strip" data-row-id="disp-d5:summary" class:row-hit={isRowHit('disp-d5', 'summary')}>
      <button
        type="button"
        class="d5-stat click-cell"
        data-cell-id="disp-d5:summary:tcbLoc"
        class:cell-hit={isCellHit('disp-d5', 'summary', 'tcbLoc')}
        onclick={() => selectCell('disp-d5', 'summary', 'tcbLoc')}
      >
        <span class="kicker">TRUSTED KERNEL TCB</span>
        <strong class="mono ok">{numbers.dispD5Summary.tcbLoc} LOC</strong>
        <span class="muted">core/kernel.disp · proved sound in Lean 4 &amp; Rocq 9</span>
      </button>
      <button
        type="button"
        class="d5-stat click-cell"
        data-cell-id="disp-d5:summary:pilotPassed"
        class:cell-hit={isCellHit('disp-d5', 'summary', 'pilotPassed')}
        onclick={() => selectCell('disp-d5', 'summary', 'pilotPassed')}
      >
        <span class="kicker">PILOT THEOREMS PASSED</span>
        <strong class="mono ok">{numbers.dispD5Summary.pilotPassed} / {numbers.dispD5Summary.pilotTotal}</strong>
        <span class="muted">kernel-checked .disp theorems in lib/bench/verify_pilot.disp</span>
      </button>
      <div class="d5-stat">
        <span class="kicker">VERICODING 12K SUITE</span>
        <strong class="mono muted">Unmeasured</strong>
        <span class="muted">12,504-spec automated suite not yet run on Disp</span>
      </div>
    </div>

    <div class="tbl-wrap">
      <table class="data-tbl">
        <thead>
          <tr>
            <th>#</th>
            <th>Certificate</th>
            <th>Category</th>
            <th>Universally Quantified Specification</th>
            <th class="r">Kernel</th>
          </tr>
        </thead>
        <tbody>
          {#each numbers.dispD5Pilot as th (th.id)}
            <tr
              data-row-id={`disp-d5:${th.name}`}
              class:row-hit={isRowHit('disp-d5', th.name)}
              onclick={() => selectCell('disp-d5', th.name)}
              style="cursor:pointer"
            >
              <td class="mono muted">{th.id}</td>
              <td class="mono bold">{th.name}</td>
              <td class="muted">{th.category}</td>
              <td class="mono">{th.statement}</td>
              <td class="r mono ok">PROVED ✓</td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
  </section>

  <!-- ═══ TABLE 2: DISP INTERNAL RUNTIME, HYDRATION & EVALUATORS (MEASURED) ═══ -->
  <section id="disp-internal" class="sec-block">
    <div class="sec-head">
      <span>DISP · INTERNAL RUNTIME, GRAPHSTORE HYDRATION &amp; EVALUATORS (MEASURED)</span>
      <span class="mono muted">direct measurements from repo test harness (kernel {graphBench.kernelHash.slice(0, 10)}…)</span>
    </div>
    <div class="tbl-wrap">
      <table class="data-tbl">
        <thead>
          <tr>
            <th>GraphStore Hydration</th>
            <th class="r">Cold</th>
            <th class="r">Hydrate</th>
            <th class="r">Speedup</th>
          </tr>
        </thead>
        <tbody>
          <tr data-row-id="disp-internal:unisonRawStdlib" class:row-hit={isRowHit('disp-internal', 'unisonRawStdlib')}>
            <td class="mono">Raw stdlib load</td>
            <td class="r mono muted">{graphBench.benchmarks.unisonRawStdlib.coldMs.toFixed(1)} ms</td>
            <td
              class="r mono ok click-cell"
              data-cell-id="disp-internal:unisonRawStdlib:hydrateMs"
              class:cell-hit={isCellHit('disp-internal', 'unisonRawStdlib', 'hydrateMs')}
              onclick={() => selectCell('disp-internal', 'unisonRawStdlib', 'hydrateMs')}
            >{graphBench.benchmarks.unisonRawStdlib.hydrateMs.toFixed(2)} ms</td>
            <td class="r mono ok">{graphBench.benchmarks.unisonRawStdlib.speedup.toFixed(1)}×</td>
          </tr>
          <tr data-row-id="disp-internal:unisonCheckedNat" class:row-hit={isRowHit('disp-internal', 'unisonCheckedNat')}>
            <td class="mono">Checked Nat ({graphBench.benchmarks.unisonCheckedNat.dagBlobs} DAG blobs)</td>
            <td class="r mono muted">{graphBench.benchmarks.unisonCheckedNat.coldMs.toFixed(1)} ms</td>
            <td
              class="r mono ok click-cell"
              data-cell-id="disp-internal:unisonCheckedNat:hydrateMs"
              class:cell-hit={isCellHit('disp-internal', 'unisonCheckedNat', 'hydrateMs')}
              onclick={() => selectCell('disp-internal', 'unisonCheckedNat', 'hydrateMs')}
            >{graphBench.benchmarks.unisonCheckedNat.hydrateMs.toFixed(2)} ms</td>
            <td class="r mono ok">{graphBench.benchmarks.unisonCheckedNat.speedup.toFixed(0)}×</td>
          </tr>
          <tr data-row-id="disp-internal:kernelHydration" class:row-hit={isRowHit('disp-internal', 'kernelHydration')}>
            <td class="mono">Kernel blob hydration</td>
            <td class="r mono muted">{graphBench.benchmarks.kernelHydration.compileMs.toFixed(1)} ms</td>
            <td
              class="r mono ok click-cell"
              data-cell-id="disp-internal:kernelHydration:hydrateBlobMs"
              class:cell-hit={isCellHit('disp-internal', 'kernelHydration', 'hydrateBlobMs')}
              onclick={() => selectCell('disp-internal', 'kernelHydration', 'hydrateBlobMs')}
            >{graphBench.benchmarks.kernelHydration.hydrateBlobMs.toFixed(2)} ms</td>
            <td class="r mono ok">{graphBench.benchmarks.kernelHydration.speedup.toFixed(0)}×</td>
          </tr>
        </tbody>
      </table>
    </div>

    {#if graphBench.benchmarks.evaluators && graphBench.benchmarks.evaluators.length > 0}
      <div class="tbl-wrap" style="margin-top:0.75rem">
        <table class="data-tbl">
          <thead>
            <tr>
              <th>Disp Evaluator Backend</th>
              <th>Role</th>
              <th class="r">add(200)</th>
              <th class="r">mul(25)</th>
              <th class="r">rev(40)</th>
              <th class="r">Total Steps</th>
            </tr>
          </thead>
          <tbody>
            {#each graphBench.benchmarks.evaluators as ev (ev.backend)}
              <tr data-row-id={`disp-internal:${ev.backend}`} class:row-hit={isRowHit('disp-internal', ev.backend)}>
                <td class="mono bold">{ev.backend}</td>
                <td class="muted">{ev.note}</td>
                <td
                  class="r mono click-cell"
                  data-cell-id={`disp-internal:${ev.backend}:add200Ms`}
                  class:cell-hit={isCellHit('disp-internal', ev.backend, 'add200Ms')}
                  onclick={() => selectCell('disp-internal', ev.backend, 'add200Ms')}
                >{ev.add200Ms.toFixed(3)} ms</td>
                <td
                  class="r mono click-cell"
                  data-cell-id={`disp-internal:${ev.backend}:mul25Ms`}
                  class:cell-hit={isCellHit('disp-internal', ev.backend, 'mul25Ms')}
                  onclick={() => selectCell('disp-internal', ev.backend, 'mul25Ms')}
                >{ev.mul25Ms.toFixed(3)} ms</td>
                <td
                  class="r mono click-cell"
                  data-cell-id={`disp-internal:${ev.backend}:rev40Ms`}
                  class:cell-hit={isCellHit('disp-internal', ev.backend, 'rev40Ms')}
                  onclick={() => selectCell('disp-internal', ev.backend, 'rev40Ms')}
                >{ev.rev40Ms.toFixed(3)} ms</td>
                <td class="r mono muted">{ev.totalSteps.toLocaleString()}</td>
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
    {/if}
  </section>

  <!-- ═══ ARCHIVED WASM-EVAL BACKEND MICROBENCHMARKS (COLLAPSIBLE, UNRANKED) ═══ -->
  <section id="legacy-wasm-ast" class="sec-block">
    <div class="sec-head">
      <button type="button" class="toggle-head" onclick={() => (legacyOpen = !legacyOpen)}>
        <span>{legacyOpen ? '▾' : '▸'} ARCHIVED BACKEND MICROBENCHMARKS · TS WASM-AST (UNRANKED, NOT COMPILED FROM .DISP)</span>
        <span class="mono muted">
          (CLBG Wasm-AST {numbers.dispClbg.length} · Dynamic Wasm-AST {numbers.dispD3.length})
        </span>
      </button>
    </div>

    {#if legacyOpen}
      <div class="honesty-banner" style="margin-top:0;margin-bottom:0.85rem">
        <div class="kicker">BACKEND MICROBENCHMARKS ONLY · EXCLUDED FROM /STATUS LANGUAGE RANKINGS</div>
        <p>{numbers.calibrationNote}</p>
      </div>

      <!-- ═══ TABLE 3: WASM-EVAL CLBG MICROBENCHMARKS (TS WASM-AST) ═══ -->
      <div id="disp-d1" style="margin-bottom:1.1rem">
        <div class="sec-head">
          <div>
            <span>WASM-EVAL BACKEND · CLBG 10-TASK MICROBENCHMARKS (TS WASM-AST)</span>
            <InfoTip
              align="left"
              title="Backend microbenchmarks, not .disp programs"
              text="Hand-constructed TypeScript Wasm-AST modules in evaluators/wasm-eval/flywheel/clbg-bench.ts running on reduced in-memory inputs. Superseded by the native .disp ELF64 table above and excluded from /status rankings."
            />
          </div>
          <a class="ext-link mono" href={`${REPO}/evaluators/wasm-eval/flywheel/clbg-bench.ts`} target="_blank" rel="noreferrer">
            clbg-bench.ts
          </a>
        </div>
    <div class="tbl-wrap">
      <table class="data-tbl">
        <thead>
          <tr>
            <th>Benchmark</th>
            <th>Input Size</th>
            <th class="r">Inline JS Ref</th>
            <th class="r">Cranelift Scalar</th>
            <th class="r">Cranelift SIMD</th>
            <th class="r">V8 Wasm</th>
            <th class="r">.wasm B</th>
            <th class="r">SIMD Gain</th>
            <th class="r">vs JS</th>
          </tr>
        </thead>
        <tbody>
          {#each numbers.dispClbg as r (r.key)}
            <tr
              data-row-id={`disp-d1:${r.key}`}
              class:row-hit={isRowHit('disp-d1', r.key)}
            >
              <td class="mono bold">{r.name}</td>
              <td class="mono muted">{r.params}</td>
              <td
                class="r mono muted click-cell"
                data-cell-id={`disp-d1:${r.key}:jsRefMs`}
                class:cell-hit={isCellHit('disp-d1', r.key, 'jsRefMs')}
                onclick={() => selectCell('disp-d1', r.key, 'jsRefMs')}
              >{r.jsRefMs.toFixed(2)} ms</td>
              <td
                class="r mono click-cell"
                data-cell-id={`disp-d1:${r.key}:craneliftScalarMs`}
                class:cell-hit={isCellHit('disp-d1', r.key, 'craneliftScalarMs')}
                onclick={() => selectCell('disp-d1', r.key, 'craneliftScalarMs')}
              >{r.craneliftScalarMs < 0.1 ? r.craneliftScalarMs.toFixed(3) : r.craneliftScalarMs.toFixed(2)} ms</td>
              <td
                class="r mono click-cell"
                class:ok={r.hasSimd}
                data-cell-id={`disp-d1:${r.key}:craneliftSimdMs`}
                class:cell-hit={isCellHit('disp-d1', r.key, 'craneliftSimdMs')}
                onclick={() => selectCell('disp-d1', r.key, 'craneliftSimdMs')}
              >{r.craneliftSimdMs < 0.01 ? r.craneliftSimdMs.toFixed(3) : r.craneliftSimdMs.toFixed(2)} ms</td>
              <td
                class="r mono click-cell"
                data-cell-id={`disp-d1:${r.key}:v8WasmMs`}
                class:cell-hit={isCellHit('disp-d1', r.key, 'v8WasmMs')}
                onclick={() => selectCell('disp-d1', r.key, 'v8WasmMs')}
              >{r.v8WasmMs < 0.1 ? r.v8WasmMs.toFixed(3) : r.v8WasmMs.toFixed(2)} ms</td>
              <td
                class="r mono muted click-cell"
                data-cell-id={`disp-d1:${r.key}:simdWasmBytes`}
                class:cell-hit={isCellHit('disp-d1', r.key, 'simdWasmBytes')}
                onclick={() => selectCell('disp-d1', r.key, 'simdWasmBytes')}
              >{r.simdWasmBytes.toLocaleString()} B</td>
              <td class="r mono ok">{r.simdSpeedup ? `${r.simdSpeedup.toFixed(2)}×` : '—'}</td>
              <td class="r mono" class:ok={r.speedupVsJs >= 2}>{r.speedupVsJs.toFixed(r.speedupVsJs >= 10 ? 1 : 2)}×</td>
            </tr>
          {/each}
          </tbody>
        </table>
      </div>
      </div>

      <!-- ═══ TABLE 4: WASM-EVAL DYNAMIC MICROBENCHMARKS (TS WASM-AST) ═══ -->
      <div id="disp-d3">
        <div class="sec-head">
          <div>
            <span>WASM-EVAL BACKEND · DYNAMIC 4-TASK MICROBENCHMARKS (TS WASM-AST)</span>
            <InfoTip
              align="left"
              title="Hand-built Wasm-AST kernels alongside real .disp specs"
              text="The .disp spec files on disk are real and gzipped directly, but the timed Wasm kernels are still hand-built in TypeScript (domain3-bench.ts) on reduced inputs with no measured RSS. Excluded from /status rankings."
            />
          </div>
          <a class="ext-link mono" href={`${REPO}/evaluators/wasm-eval/flywheel/domain3-bench.ts`} target="_blank" rel="noreferrer">
            domain3-bench.ts
          </a>
        </div>
    <div class="tbl-wrap">
      <table class="data-tbl">
        <thead>
          <tr>
            <th>Benchmark</th>
            <th>.disp Spec (uncompiled)</th>
            <th class="r">Spec Gz</th>
            <th class="r">Inline JS Ref</th>
            <th class="r">Cranelift</th>
            <th class="r">V8 Wasm</th>
            <th class="r">.wasm B</th>
            <th class="r">vs JS</th>
            <th class="r">Parity</th>
          </tr>
        </thead>
        <tbody>
          {#each numbers.dispD3 as r (r.key)}
            <tr
              data-row-id={`disp-d3:${r.key}`}
              class:row-hit={isRowHit('disp-d3', r.key)}
            >
              <td class="mono bold">
                {r.name}
                <div class="sub-note muted">{r.variant} · {r.params}</div>
              </td>
              <td class="mono">
                <a class="ext-link" href={`${REPO}/${r.dispSpecFile}`} target="_blank" rel="noreferrer">{r.dispSpecFile}</a>
              </td>
              <td class="r mono">{r.dispSpecGzBytes} B</td>
              <td class="r mono muted">{r.jsRefMs.toFixed(2)} ms</td>
              <td
                class="r mono ok click-cell"
                data-cell-id={`disp-d3:${r.key}:craneliftMs`}
                class:cell-hit={isCellHit('disp-d3', r.key, 'craneliftMs')}
                onclick={() => selectCell('disp-d3', r.key, 'craneliftMs')}
              >{r.craneliftMs.toFixed(2)} ms</td>
              <td
                class="r mono click-cell"
                data-cell-id={`disp-d3:${r.key}:v8WasmMs`}
                class:cell-hit={isCellHit('disp-d3', r.key, 'v8WasmMs')}
                onclick={() => selectCell('disp-d3', r.key, 'v8WasmMs')}
              >{r.v8WasmMs.toFixed(2)} ms</td>
              <td class="r mono muted">{r.wasmBytes.toLocaleString()} B</td>
              <td class="r mono ok">{r.speedupVsJs.toFixed(2)}×</td>
              <td class="r mono ok">{r.verified ? '3-WAY ✓' : 'FAIL'}</td>
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
      </div>
    {/if}
  </section>

  <!-- ═══ EXTERNAL CORPUS SNAPSHOTS (COLLAPSIBLE & SEARCHABLE) ═══ -->
  <section id="external-snapshots" class="sec-block">
    <div class="sec-head">
      <button type="button" class="toggle-head" onclick={() => (extOpen = !extOpen)}>
        <span>{extOpen ? '▾' : '▸'} EXTERNAL CORPUS SNAPSHOTS USED FOR SCORING</span>
        <span class="mono muted">
          (CLBG {numbers.external.clbg.length} · TechEmpower {numbers.external.tfb.length} · PLB {numbers.external.plb.length} · Vericoding {numbers.external.d5.length})
        </span>
      </button>
    </div>

    {#if extOpen}
      <div class="ext-toolbar">
        <div class="sw-group">
          <button type="button" class="sw-btn" class:active={extTab === 'clbg'} onclick={() => (extTab = 'clbg')}>
            Numeric · CLBG ({numbers.external.clbg.length})
          </button>
          <button type="button" class="sw-btn" class:active={extTab === 'tfb'} onclick={() => (extTab = 'tfb')}>
            Web · TechEmpower ({numbers.external.tfb.length})
          </button>
          <button type="button" class="sw-btn" class:active={extTab === 'plb'} onclick={() => (extTab = 'plb')}>
            Dynamic &amp; Startup · PLB ({numbers.external.plb.length})
          </button>
          <button type="button" class="sw-btn" class:active={extTab === 'd5'} onclick={() => (extTab = 'd5')}>
            Proofs · Vericoding ({numbers.external.d5.length})
          </button>
        </div>
        {#if extTab !== 'd5'}
          <input
            type="search"
            class="ext-search mono"
            placeholder="Filter language or task…"
            bind:value={extQuery}
          />
        {/if}
      </div>

      {#if extTab === 'clbg'}
        <div class="tbl-wrap ext-scroll">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Task</th>
                <th>Language</th>
                <th class="r">Fastest Time</th>
                <th class="r">RAM</th>
                <th class="r">Fastest Source</th>
                <th class="r">Compact Source</th>
                <th class="r">Subs</th>
              </tr>
            </thead>
            <tbody>
              {#each filteredClbg as r (`${r.task}:${r.langId}`)}
                <tr>
                  <td class="mono">{r.task}</td>
                  <td class="mono">{r.langLabel}</td>
                  <td class="r mono">{r.fastestSec.toFixed(3)} s</td>
                  <td class="r mono muted">{r.fastestMemMb.toFixed(1)} MB</td>
                  <td class="r mono">
                    <a class="ext-link" href={r.fastestUrl} target="_blank" rel="noreferrer">
                      {r.clbgLang} #{r.fastestId} ({r.fastestGzBytes} B)
                    </a>
                  </td>
                  <td class="r mono">
                    <a class="ext-link" href={r.compactUrl} target="_blank" rel="noreferrer">
                      #{r.compactId} ({r.compactGzBytes} B)
                    </a>
                  </td>
                  <td class="r mono muted">{r.subsCount}</td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {:else if extTab === 'tfb'}
        <div class="tbl-wrap ext-scroll">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Task</th>
                <th>Language</th>
                <th>Top Realistic Framework</th>
                <th class="r">Throughput</th>
                <th class="r">Avg Lat</th>
                <th class="r">Max Tail</th>
                <th class="r">Source</th>
              </tr>
            </thead>
            <tbody>
              {#each filteredTfb as r (`${r.task}:${r.langId}`)}
                <tr>
                  <td class="mono">{r.task}</td>
                  <td class="mono">{r.langLabel}</td>
                  <td class="mono">{r.framework}</td>
                  <td class="r mono">{r.rps.toLocaleString()} /s</td>
                  <td class="r mono muted">{r.latAvgMs.toFixed(2)} ms</td>
                  <td class="r mono">{r.latMaxMs.toFixed(2)} ms</td>
                  <td class="r mono">
                    <a class="ext-link" href={r.taskUrl} target="_blank" rel="noreferrer">TFB R23</a>
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {:else if extTab === 'plb'}
        <div class="tbl-wrap ext-scroll">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Domain</th>
                <th>Task</th>
                <th>Language</th>
                <th class="r">Time (ms)</th>
                <th class="r">RAM (MB)</th>
                <th>Audit</th>
                <th class="r">Submission</th>
              </tr>
            </thead>
            <tbody>
              {#each filteredPlb as r (`${r.domain}:${r.task}:${r.langId}`)}
                <tr>
                  <td class="mono muted">{r.domain === 'd3' ? 'Dynamic' : 'Startup'}</td>
                  <td class="mono">{r.task}</td>
                  <td class="mono">{r.langLabel}</td>
                  <td class="r mono">{r.timeMs.toFixed(1)}</td>
                  <td class="r mono muted">{r.memMb.toFixed(1)}</td>
                  <td class="mono" class:warn={!r.safe}>{r.safe ? 'safe' : 'unsafe/FFI'}</td>
                  <td class="r mono">
                    <a class="ext-link" href={r.url} target="_blank" rel="noreferrer">{r.code}</a>
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {:else}
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Prover</th>
                <th class="r">Vericoding Pass</th>
                <th class="r">TCB LOC</th>
                <th class="r">Verified Speed</th>
                <th class="r">Proofs HV</th>
                <th>Reference</th>
              </tr>
            </thead>
            <tbody>
              {#each numbers.external.d5 as r (r.langId)}
                <tr>
                  <td class="mono bold">{r.langLabel}</td>
                  <td class="r mono">{r.passPct != null ? `${r.passPct.toFixed(1)}%` : '—'}</td>
                  <td class="r mono">{r.tcbLoc != null ? r.tcbLoc.toLocaleString() : '—'}</td>
                  <td class="r mono">{r.verifSpeed != null ? `${r.verifSpeed}×` : '—'}</td>
                  <td class="r mono">{r.hv != null ? r.hv.toFixed(1) : '—'}</td>
                  <td>
                    <a class="ext-link" href={r.url} target="_blank" rel="noreferrer">{r.src}</a>
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      {/if}
    {/if}
  </section>

  <!-- ═══ FIXED REFERENCE BOUNDS & METHODOLOGY ═══ -->
  <section id="bounds-ref" class="sec-block">
    <div class="sec-head">
      <span>FIXED REFERENCE BOXES &amp; NORMALIZATION BOUNDS</span>
      <span class="mono muted">Score = 100 · HV_d(P_L)^(1/d) · IIA guaranteed</span>
    </div>
    <div class="bounds-grid">
      <div class="bound-card">
        <div class="kicker">NUMERIC &amp; SYSTEMS · CLBG (3D LOG BOX)</div>
        <div class="mono">Time: [best, 100× best]</div>
        <div class="mono">RAM (+{numbers.bounds.d1.memFloorMb} MB floor): [{numbers.bounds.d1.memFloorMb}, {numbers.bounds.d1.memMaxMb}] MB</div>
        <div class="mono">Gzipped Size: [{numbers.bounds.d1.gzMinB}, {numbers.bounds.d1.gzMaxB}] B</div>
      </div>
      <div class="bound-card">
        <div class="kicker">WEB I/O &amp; TAIL · TECHEMPOWER (3D LOG BOX)</div>
        <div class="mono">RPS: [{numbers.bounds.d2.rpsFloorFrac * 100}% best, 100% best]</div>
        <div class="mono">Avg Latency: [{numbers.bounds.d2.latAvgMs[0]}, {numbers.bounds.d2.latAvgMs[1]}] ms</div>
        <div class="mono">Max Tail: [{numbers.bounds.d2.latMaxMs[0]}, {numbers.bounds.d2.latMaxMs[1]}] ms</div>
      </div>
      <div class="bound-card">
        <div class="kicker">DYNAMIC &amp; COLD STARTUP · PLB 2025 (2D LOG BOXES)</div>
        <div class="mono">Dynamic Time: [best, 100× best] · RAM (+{numbers.bounds.d3.memFloorMb} MB): [{numbers.bounds.d3.memFloorMb}, {numbers.bounds.d3.memMaxMb}] MB</div>
        <div class="mono">Startup Time: [{numbers.bounds.d4.startupMs[0]}, {numbers.bounds.d4.startupMs[1]}] ms</div>
        <div class="mono">Startup RSS: [{numbers.bounds.d4.minRamMb[0]}, {numbers.bounds.d4.minRamMb[1]}] MB</div>
      </div>
      <div class="bound-card">
        <div class="kicker">FORMAL PROOFS · VERICODING &amp; TCB (3D BOX)</div>
        <div class="mono">Pass Rate (linear): [0%, 100%]</div>
        <div class="mono">TCB LOC (log): [{numbers.bounds.d5.tcbLoc[0]}, {numbers.bounds.d5.tcbLoc[1].toLocaleString()}]</div>
        <div class="mono">Verified Speed (log): [{numbers.bounds.d5.verifSpeed[0]}×, {numbers.bounds.d5.verifSpeed[1]}×]</div>
      </div>
    </div>
  </section>
</div>

<style>
  .num-shell {
    width: 100%;
    max-width: 1180px;
    margin: 0 auto;
    padding: 1.1rem 1.25rem 3.5rem;
    font-size: 0.85rem;
    color: var(--fg);
  }
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .r { text-align: right; }
  .ok { color: var(--ok); }
  .warn { color: var(--warn); }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.67rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }

  .top-nav {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.5rem 1rem;
    padding-bottom: 0.6rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 1rem;
  }
  .back-link {
    font-size: 0.84rem;
    font-weight: 500;
    color: var(--accent);
    text-decoration: none;
  }
  .back-link:hover { text-decoration: underline; }
  .meta-stamp { font-size: 0.72rem; }

  .page-head { margin-bottom: 1rem; }
  .page-head h1 {
    font-family: var(--font-display);
    font-size: clamp(1.45rem, 2.6vw, 1.9rem);
    margin: 0 0 0.3rem;
    font-weight: 600;
    letter-spacing: -0.02em;
  }
  .lead {
    margin: 0;
    max-width: 72ch;
    color: var(--fg-muted);
    line-height: 1.5;
  }
  .lead a { color: var(--accent); }

  /* Highlighted cell callout banner */
  .hit-banner {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.75rem 1.2rem;
    padding: 0.8rem 1rem;
    margin-bottom: 1rem;
    border: 1.5px solid var(--accent);
    border-left-width: 4px;
    background: color-mix(in oklab, var(--accent) 9%, var(--bg-elev));
    animation: hit-flash 0.7s ease-out;
  }
  @keyframes hit-flash {
    0% { background: color-mix(in oklab, var(--accent) 24%, var(--bg-elev)); }
    100% { background: color-mix(in oklab, var(--accent) 9%, var(--bg-elev)); }
  }
  .hit-title { font-weight: 650; font-size: 0.92rem; margin: 0.15rem 0 0.1rem; }
  .hit-detail { font-size: 0.8rem; color: var(--fg-muted); }
  .hit-actions { display: flex; flex-wrap: wrap; gap: 0.45rem; align-items: center; }
  .act-btn {
    display: inline-flex;
    align-items: center;
    padding: 0.3rem 0.65rem;
    border: 1px solid var(--border-strong);
    background: var(--bg);
    color: var(--fg);
    font-family: var(--font-mono);
    font-size: 0.72rem;
    text-decoration: none;
    cursor: pointer;
  }
  .act-btn:hover { border-color: var(--accent); color: var(--accent); }
  .act-btn.quiet { color: var(--fg-muted); }

  .jump-strip {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.45rem 0.9rem;
    padding: 0.55rem 0.85rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-size: 0.75rem;
    margin-bottom: 1.3rem;
  }
  .jump-strip a { color: var(--fg); text-decoration: none; border-bottom: 1px dotted var(--border-strong); }
  .jump-strip a:hover { color: var(--accent); border-bottom-color: var(--accent); }
  .sep { color: var(--fg-faint); }

  .sec-block { margin-top: 1.65rem; scroll-margin-top: 64px; }
  .sec-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    letter-spacing: 0.05em;
    color: var(--fg-muted);
    border-bottom: 1px solid var(--border-strong);
    padding-bottom: 0.45rem;
    margin-bottom: 0.6rem;
  }
  .toggle-head {
    display: inline-flex;
    flex-wrap: wrap;
    gap: 0.45rem;
    background: none;
    border: none;
    padding: 0;
    font: inherit;
    color: var(--fg);
    cursor: pointer;
    letter-spacing: 0.05em;
  }
  .toggle-head:hover { color: var(--accent); }

  .tbl-wrap { overflow-x: auto; border: 1px solid var(--border); background: var(--bg-elev); }
  .ext-scroll { max-height: 460px; overflow-y: auto; }
  table.data-tbl { width: 100%; border-collapse: collapse; font-size: 0.79rem; }
  table.data-tbl th {
    text-align: left;
    padding: 0.52rem 0.62rem;
    font-family: var(--font-mono);
    font-size: 0.67rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong);
    white-space: nowrap;
    background: var(--bg-panel);
  }
  table.data-tbl th.r { text-align: right; }
  table.data-tbl td {
    padding: 0.46rem 0.62rem;
    border-bottom: 1px solid var(--border);
    vertical-align: top;
  }
  table.data-tbl td.r,
  .ext-link {
    white-space: nowrap;
  }
  table.data-tbl tbody tr:last-child td { border-bottom: none; }
  table.data-tbl tbody tr:hover td { background: var(--bg-panel); }

  .sub-note { font-family: var(--font-body); font-size: 0.72rem; font-weight: 400; margin-top: 0.1rem; }

  /* Row & Cell highlight states */
  tr.row-hit td,
  .d5-summary-strip.row-hit {
    background: color-mix(in oklab, var(--accent) 8%, var(--bg-elev)) !important;
  }
  .click-cell { cursor: pointer; position: relative; }
  .click-cell:hover {
    outline: 1px dashed var(--accent);
    outline-offset: -1px;
  }
  .cell-hit {
    background: color-mix(in oklab, var(--accent) 22%, var(--bg-elev)) !important;
    outline: 2px solid var(--accent) !important;
    outline-offset: -2px;
    font-weight: 700;
    animation: cell-pulse 0.9s ease-out;
  }
  @keyframes cell-pulse {
    0% { box-shadow: 0 0 0 6px color-mix(in oklab, var(--accent) 35%, transparent); }
    100% { box-shadow: 0 0 0 0 transparent; }
  }


  .d5-summary-strip {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    border: 1px solid var(--border);
    background: var(--bg-elev);
    margin-bottom: 0.75rem;
  }
  @media (max-width: 720px) { .d5-summary-strip { grid-template-columns: minmax(0, 1fr); } }
  .d5-stat {
    text-align: left;
    background: none;
    border: none;
    border-right: 1px solid var(--border);
    padding: 0.75rem 0.9rem;
    display: flex;
    flex-direction: column;
    gap: 0.15rem;
    font: inherit;
    color: inherit;
  }
  .d5-stat:last-child { border-right: none; }
  .d5-stat strong { font-size: 1.25rem; }
  .d5-stat span.muted { font-size: 0.74rem; }

  .ext-toolbar {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.6rem 1rem;
    margin-bottom: 0.6rem;
  }
  .sw-group { display: flex; flex-wrap: wrap; gap: 0.85rem; }
  .sw-btn {
    background: none;
    border: none;
    border-bottom: 1.5px solid transparent;
    padding: 0.2rem 0;
    font: inherit;
    font-size: 0.79rem;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .sw-btn:hover { color: var(--fg); }
  .sw-btn.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }
  .ext-search {
    padding: 0.3rem 0.6rem;
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    color: var(--fg);
    font-size: 0.76rem;
    min-width: 210px;
  }

  .ext-link {
    color: var(--accent-2);
    text-decoration: none;
  }
  .ext-link:hover { text-decoration: underline; }

  .bounds-grid {
    display: grid;
    grid-template-columns: repeat(2, minmax(0, 1fr));
    gap: 0.75rem;
  }
  @media (max-width: 720px) { .bounds-grid { grid-template-columns: minmax(0, 1fr); } }
  .bound-card {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    padding: 0.7rem 0.85rem;
    display: flex;
    flex-direction: column;
    gap: 0.2rem;
    font-size: 0.75rem;
  }
  .honesty-banner {
    margin-top: 1.5rem;
    padding: 0.72rem 0.95rem;
    border: 1px solid var(--border-strong);
    border-left: 3px solid var(--warn);
    background: color-mix(in oklab, var(--warn) 6%, var(--bg-elev));
    font-size: 0.79rem;
    line-height: 1.48;
  }
  .honesty-banner p { margin: 0.25rem 0 0; color: var(--fg-muted); }
  .summary-row td {
    border-top: 1.5px solid var(--border-strong);
    background: color-mix(in oklab, var(--ok) 5%, var(--bg-elev));
    font-size: 0.77rem;
  }
  .table-note {
    margin: 0.55rem 0 0;
    font-size: 0.75rem;
    line-height: 1.5;
  }
</style>
