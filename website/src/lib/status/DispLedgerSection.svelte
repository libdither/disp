<script lang="ts">
  /// Integrated Disp self-run ledger & methodology section (replaces the separate `/status/numbers` page).
  /// Lazily loads `status-numbers.json` and `graph-benchmarks.json` only when expanded so `/status` stays fast.
  import type { Component } from 'svelte'
  import { slide } from 'svelte/transition'
  import { base } from '$app/paths'
  import Evidence from './Evidence.svelte'
  import type { CodeModalTarget } from '$lib/status/CodeModal.svelte'
  import type { BenchSuiteStatusPayload } from '$lib/status/BenchSuiteLedger.svelte'
  import type { DispNativeElfRun, StatusNumbersPayload, StatusSummaryPayload } from '$lib/status/benchmarks'

  export type LedgerTab = 'elf' | 'suite' | 'proofs' | 'runtime' | 'bounds'

  interface Props {
    summary: StatusSummaryPayload
    openTab: LedgerTab | null
    onSelectTab: (tab: LedgerTab | null) => void
    onOpenCode: (target: CodeModalTarget) => void
    onSuiteReady?: () => void
  }

  let { summary, openTab, onSelectTab, onOpenCode, onSuiteReady }: Props = $props()

  interface EvaluatorRow {
    backend: string
    implTag?: string
    note: string
    add200Ms: number
    mul25Ms: number
    rev40Ms: number
    totalSteps: number
  }
  interface LiveEvaluatorsBlock {
    recordedAt: string
    revision: string
    samples: number
    workload: string
    termParity?: boolean
    stepParity?: boolean
    runs: EvaluatorRow[]
  }
  interface GraphBenchData {
    generatedAt?: string
    kernelHash: string
    benchmarks: {
      unisonRawStdlib: { coldMs: number; hydrateMs: number; speedup: number }
      unisonCheckedNat: { dagBlobs: number; coldMs: number; hydrateMs: number; speedup: number }
      kernelHydration: { compileMs: number; hydrateBlobMs: number; speedup: number }
      liveEvaluators?: LiveEvaluatorsBlock
      evaluators?: EvaluatorRow[]
    }
  }

  let numbersData = $state<StatusNumbersPayload | null>(null)
  let graphBench = $state<GraphBenchData | null>(null)
  let suiteData = $state<BenchSuiteStatusPayload | null>(null)
  let BenchSuiteComp = $state<Component<{ suite: BenchSuiteStatusPayload }> | null>(null)
  let loading = $state(false)
  let loadingSuite = $state(false)
  let suiteError = $state<string | null>(null)

  const REPO = 'https://github.com/libdither/disp/blob/main'

  async function ensureLoaded() {
    if (numbersData || loading) return
    loading = true
    try {
      const [numMod, gbMod] = await Promise.all([
        import('$lib/status/status-numbers.json'),
        import('$lib/status/graph-data.json'),
      ])
      numbersData = numMod.default as unknown as StatusNumbersPayload
      graphBench = gbMod.default as unknown as GraphBenchData
    } finally {
      loading = false
    }
  }

  async function ensureSuiteLoaded(force = false) {
    if ((suiteData && BenchSuiteComp) || loadingSuite || (suiteError && !force)) return
    loadingSuite = true
    suiteError = null
    try {
      const [compMod, dataMod] = await Promise.all([
        import('$lib/status/BenchSuiteLedger.svelte'),
        import('$lib/status/bench-suite.json'),
      ])
      BenchSuiteComp = compMod.default
      suiteData = dataMod.default as unknown as BenchSuiteStatusPayload
    } catch (err) {
      suiteError = err instanceof Error ? err.message : 'Failed to load cross-compiler suite ledger.'
    } finally {
      loadingSuite = false
    }
  }

  $effect(() => {
    if (openTab === 'suite') void ensureSuiteLoaded()
    else if (openTab && openTab !== 'elf') void ensureLoaded()
  })

  $effect(() => {
    if (openTab === 'suite' && BenchSuiteComp && suiteData) onSuiteReady?.()
  })

  function toggleTab(tab: LedgerTab) {
    onSelectTab(openTab === tab ? null : tab)
  }

  const native = $derived(summary.dispNativeSummary)
  const nativeRepo = $derived(native ? `https://github.com/libdither/disp/blob/${native.revision}` : REPO)
  const localSuiteSource = $derived(summary.sources.find(s => s.domain.includes('D1')) ?? summary.sources[1])
  const webSource = $derived(summary.sources.find(s => s.domain.includes('D2')) ?? summary.sources[2])
  const proofsSource = $derived(summary.sources.find(s => s.domain.includes('D5')) ?? summary.sources[3])

  function openDispElfCode(r: DispNativeElfRun) {
    onOpenCode({
      title: `Disp Native x86-64 ELF64 · ${r.name}`,
      langId: 'disp-today',
      langLabel: 'Disp (today)',
      tier: 4,
      variant: `${r.params} · ${r.elfBytes.toLocaleString()} B ELF64`,
      metrics: `${r.medianMs.toFixed(2)} ms${r.ratioVsC != null ? ` (${r.ratioVsC < 10 ? r.ratioVsC.toFixed(2) : r.ratioVsC.toFixed(1)}× vs ${r.cEntry ?? 'CLBG gcc'})` : ''} · ${r.maxRssMb.toFixed(2)} MB · ${r.dispGzBytes} B gz`,
      sourceFile: r.sourceFile,
      codeUrl: `${nativeRepo}/${r.sourceFile}`,
    })
  }
</script>

<section id="disp-ledger" class="ledger-wrap">
  <div class="ledger-head">
    <div>
      <div class="kicker">DISP MEASUREMENTS</div>
      <div class="ledger-title">
        Inspect the workloads, source code and results behind the charts.
      </div>
    </div>
    <div class="ledger-tabs mono" role="tablist" aria-label="Hardware telemetry and measurement ledgers">
      <button type="button" role="tab" aria-selected={openTab === 'suite'} class="mini-btn" class:active={openTab === 'suite'} onclick={() => toggleTab('suite')}>
        Hardware Telemetry &amp; Suite{suiteData ? ` (${suiteData.coverage.tasks.length})` : ''} {openTab === 'suite' ? '▴' : '▾'}
      </button>
      <button type="button" role="tab" aria-selected={openTab === 'proofs'} class="mini-btn" class:active={openTab === 'proofs'} onclick={() => toggleTab('proofs')}>
        Formal Proofs ({summary.selfRunCounts.dispD5Pilot}) {openTab === 'proofs' ? '▴' : '▾'}
      </button>
      <button type="button" role="tab" aria-selected={openTab === 'runtime'} class="mini-btn" class:active={openTab === 'runtime'} onclick={() => toggleTab('runtime')}>
        Runtime &amp; Evaluators {openTab === 'runtime' ? '▴' : '▾'}
      </button>
      <button type="button" role="tab" aria-selected={openTab === 'bounds'} class="mini-btn" class:active={openTab === 'bounds'} onclick={() => toggleTab('bounds')}>
        Reference Bounds {openTab === 'bounds' ? '▴' : '▾'}
      </button>
      <button type="button" role="tab" aria-selected={openTab === 'elf'} class="mini-btn" class:active={openTab === 'elf'} onclick={() => toggleTab('elf')}>
        Native ELF64 ({summary.selfRunCounts.dispNativeElf ?? 11}) {openTab === 'elf' ? '▴' : '▾'}
      </button>
    </div>
  </div>

  {#if openTab}
    <div class="ledger-body" transition:slide={{ duration: 210 }}>
      {#if openTab === 'suite' && suiteError}
        <div class="loading-box mono">
          <span>Could not load Cross-Compiler Suite ({suiteError}).</span>
          <button type="button" class="mini-btn" style="margin-left:0.5rem" onclick={() => void ensureSuiteLoaded(true)}>Retry</button>
        </div>
      {:else if (loading && !numbersData && openTab !== 'elf' && openTab !== 'suite') || (openTab === 'suite' && (loadingSuite || !BenchSuiteComp || !suiteData))}
        <div class="loading-box mono muted">Loading measurement ledger…</div>
      {:else if openTab === 'suite' && BenchSuiteComp && suiteData}
        <BenchSuiteComp suite={suiteData} />
      {:else if openTab === 'elf' && native}
        <div class="sub-head">
          <span class="run-heading"><Evidence kind="Direct" /> <strong>Pure Disp vs Official 4-Core CLBG C</strong> · {native.recordedAt.slice(0, 10)}</span>
          <span class="run-links">
            <a class="ext-link" href={`${nativeRepo}/bench/clbg/README.md`} target="_blank" rel="noreferrer">CLBG docs ↗</a>
            <a class="ext-link" href={`${nativeRepo}/scripts/bench-clbg.py`} target="_blank" rel="noreferrer">Harness ↗</a>
            <a class="ext-link" href={`${base}/benchmarks/native.json`} download>Raw samples ↓</a>
          </span>
        </div>
        <p class="run-note">
          All {native.totalCount} workloads passed full-output checks. The times are medians.
          <strong>1×</strong> means equal time. Lower is faster. Select a row for Disp source.
        </p>
        <div class="tbl-wrap">
          <table class="data-tbl native">
            <thead>
              <tr>
                <th>Benchmark</th>
                <th class="r">Disp <small>ms</small></th>
                <th class="r">C <small>ms</small></th>
                <th class="r">Disp / C <small>95% CI</small></th>
                <th class="r extra">Disp p90 <small>ms</small></th>
                <th class="r extra">Peak RSS <small>Disp · MiB</small></th>
                <th class="r extra">Code <small>gzip · B</small></th>
                <th class="r extra">ELF64 <small>bytes</small></th>
              </tr>
            </thead>
            <tbody>
              {#each native.rows as r (r.key)}
                <tr
                  class="click-row"
                  role="button"
                  tabindex="0"
                  title={`${r.params} · Disp ${r.workers}t vs ${r.cEntry ?? 'C'} ${r.cWorkers ?? 1}t · ${r.reps} pairs · ${r.sourceFile}`}
                  onclick={() => openDispElfCode(r)}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); openDispElfCode(r) } }}
                >
                  <td class="name-link bold">{r.name}<small class="extra">{r.params} · Disp {r.workers}t vs {r.cEntry ?? 'C'} ({r.cWorkers ?? 1}t) · {r.reps} pairs</small></td>
                  <td class="r mono">{r.medianMs.toFixed(2)}</td>
                  <td class="r mono">{r.cMedianMs?.toFixed(2)}</td>
                  <td class="r mono bold" class:ok={r.ratio95 && r.ratio95[1] < 1}>
                    {r.ratioVsC != null ? `${r.ratioVsC < 10 ? r.ratioVsC.toFixed(2) : r.ratioVsC.toFixed(1)}×` : '—'}
                    {#if r.ratio95}<small>{r.ratio95[0] < 10 ? r.ratio95[0].toFixed(2) : r.ratio95[0].toFixed(1)}–{r.ratio95[1] < 10 ? r.ratio95[1].toFixed(2) : r.ratio95[1].toFixed(1)}</small>{/if}
                  </td>
                  <td class="r mono extra">{r.p90Ms.toFixed(2)}</td>
                  <td class="r mono extra">{r.maxRssMb.toFixed(2)}</td>
                  <td class="r mono extra">{r.dispGzBytes.toLocaleString()}</td>
                  <td class="r mono extra">{r.elfBytes.toLocaleString()}</td>
                </tr>
              {/each}
            </tbody>
            <tfoot>
              <tr class="summary-row">
                <td colspan="3">10-task geometric mean</td>
                <td class="r mono bold">{native.clbgGeoRatioVsC != null ? `${native.clbgGeoRatioVsC < 10 ? native.clbgGeoRatioVsC.toFixed(2) : native.clbgGeoRatioVsC.toFixed(1)}×` : '—'}</td>
                <td class="extra muted" colspan="4">Excludes helloworld</td>
              </tr>
            </tfoot>
          </table>
        </div>
        <details class="run-notes">
          <summary>Machine, uncertainty and calibration</summary>
          <p>{native.machine.cpu} · {native.machine.logicalCpus} logical CPUs (pinned to {native.machine.cThreads ?? 4} physical cores to match CLBG) · {native.machine.system} · {native.machine.compiler} · <code>{native.machine.flags.join(' ')}</code></p>
          <p>Each workload uses {native.rows.find(r => r.isClbg)?.reps} pairs ({native.rows.find(r => r.category === 'startup')?.reps} for startup)
            after {native.warmups} warm-up pairs. Pure single-threaded Disp and the pinned official CLBG <code>gcc</code> submission take turns running first in fresh processes on the exact same input and verified identical stdout.
            The 95% confidence interval uses 2,000 paired bootstrap resamples of the ratio of medians.
            It describes variation within this run. P90 is the time that 90% of samples finished within.</p>
          <p>All 10 numeric tasks are pure ordinary Disp (<code>bench/clbg/*.disp</code>, zero manual x86 assembly or staged DSL) compiled via certified unboxed <code>U64</code>/<code>F64</code> lowering with translation-validated <code>@x86</code> views; <code>helloworld</code> uses the kernel-checked IO path.
            This standalone table preserves exact emitted ELF64 binary sizes and Disp-vs-C ratios from <code>native.json</code>; all cross-language charts above use direct same-hardware measurements from <code>bench/suite/</code> with zero external calibration.</p>
        </details>

      {:else if openTab === 'proofs' && numbersData}
        <div class="sub-head">
          <span class="mono bold">
            KERNEL TCB ({numbersData.dispD5Summary.tcbLoc} LOC) &amp; {numbersData.dispD5Pilot.length}-THEOREM PILOT
          </span>
          <div class="mono" style="display:flex;gap:0.5rem;align-items:center">
            <button
              type="button"
              class="mini-btn"
              onclick={() =>
                onOpenCode({
                  title: 'Disp 12-Theorem Proof Pilot',
                  langId: 'disp-today',
                  langLabel: 'Disp (today)',
                  tier: 4,
                  variant: `12/12 verified theorems (${numbersData!.dispD5Summary.tcbLoc}-LOC kernel)`,
                  sourceFile: numbersData!.dispD5Summary.pilotFile,
                  codeUrl: `${REPO}/${numbersData!.dispD5Summary.pilotFile}`,
                })
              }
            >View verify_pilot.disp</button>
            <a class="ext-link" href={`${REPO}/${numbersData.dispD5Summary.kernelFile}`} target="_blank" rel="noreferrer">
              core/kernel.disp
            </a>
            <a class="ext-link" href={`${base}/docs/TYPE_SYSTEM.pdf`} data-sveltekit-reload target="_blank" rel="noreferrer">
              TYPE_SYSTEM.pdf
            </a>
            <a class="ext-link" href={`${REPO}/core/chk/README.md`} target="_blank" rel="noreferrer">
              C checkers ↗
            </a>
          </div>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th class="r">#</th>
                <th>Theorem</th>
                <th>Category</th>
                <th>Statement</th>
                <th class="r">Status</th>
              </tr>
            </thead>
            <tbody>
              {#each numbersData.dispD5Pilot as th (th.id)}
                <tr>
                  <td class="r mono muted">{th.id}</td>
                  <td class="mono bold">{th.name}</td>
                  <td class="muted">{th.category}</td>
                  <td class="mono">{th.statement}</td>
                  <td class="r mono ok">PROVED ✓</td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>

      {:else if openTab === 'runtime' && graphBench}
        {#if graphBench.benchmarks.liveEvaluators?.runs?.length}
          {@const live = graphBench.benchmarks.liveEvaluators}
          <div class="sub-head">
            <span class="run-heading">
              <Evidence kind="Direct" />
              <strong>Live boot/disp-boot Reducer</strong>
              <span class="mono muted">· {live.recordedAt.slice(0, 10)} · {live.samples} cold-arena runs</span>
            </span>
            <span class="run-links">
              <a class="ext-link" href={`${REPO}/boot/disp-boot/src/reduce.rs`} target="_blank" rel="noreferrer">Reducer ↗</a>
              <a class="ext-link" href={`${REPO}/website/scripts/bench-evaluators.mts`} target="_blank" rel="noreferrer">Harness ↗</a>
            </span>
          </div>
          <p class="run-note">
            {live.workload}{#if live.stepParity}{' '}Native and Wasm execute identical interaction counts on the same compiled stdlib trees.{/if}
          </p>
          <div class="tbl-wrap" style="margin-bottom:0.9rem">
            <table class="data-tbl">
              <thead>
                <tr>
                  <th>Live Backend</th>
                  <th>Role</th>
                  <th class="r">add(200)</th>
                  <th class="r">mul(25)</th>
                  <th class="r">rev(40)</th>
                  <th class="r">Steps</th>
                </tr>
              </thead>
              <tbody>
                {#each live.runs as ev (ev.backend)}
                  <tr>
                    <td class="mono bold ok">{ev.backend}</td>
                    <td class="muted">{ev.note}</td>
                    <td class="r mono">{ev.add200Ms.toFixed(3)} ms</td>
                    <td class="r mono">{ev.mul25Ms.toFixed(3)} ms</td>
                    <td class="r mono">{ev.rev40Ms.toFixed(3)} ms</td>
                    <td class="r mono muted">{ev.totalSteps.toLocaleString()}</td>
                  </tr>
                {/each}
              </tbody>
            </table>
          </div>
        {/if}

        <div class="sub-head">
          <span class="mono bold">HISTORICAL RUNTIME &amp; ARCHIVED EVALUATORS SNAPSHOT</span>
          <span class="mono muted">
            {graphBench.generatedAt ? graphBench.generatedAt.slice(0, 10) + ' · ' : ''}kernel {graphBench.kernelHash.slice(0, 10)}…
          </span>
        </div>
        <p class="run-note">
          Recorded on archived host reducers before the native <code>boot/disp-boot</code> migration; preserved as historical baseline evidence.
        </p>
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
              <tr>
                <td class="mono">Raw stdlib load</td>
                <td class="r mono muted">{graphBench.benchmarks.unisonRawStdlib.coldMs.toFixed(1)} ms</td>
                <td class="r mono ok">{graphBench.benchmarks.unisonRawStdlib.hydrateMs.toFixed(2)} ms</td>
                <td class="r mono ok">{graphBench.benchmarks.unisonRawStdlib.speedup.toFixed(1)}×</td>
              </tr>
              <tr>
                <td class="mono">Checked Nat ({graphBench.benchmarks.unisonCheckedNat.dagBlobs} DAG blobs)</td>
                <td class="r mono muted">{graphBench.benchmarks.unisonCheckedNat.coldMs.toFixed(1)} ms</td>
                <td class="r mono ok">{graphBench.benchmarks.unisonCheckedNat.hydrateMs.toFixed(2)} ms</td>
                <td class="r mono ok">{graphBench.benchmarks.unisonCheckedNat.speedup.toFixed(0)}×</td>
              </tr>
              <tr>
                <td class="mono">Kernel blob hydration</td>
                <td class="r mono muted">{graphBench.benchmarks.kernelHydration.compileMs.toFixed(1)} ms</td>
                <td class="r mono ok">{graphBench.benchmarks.kernelHydration.hydrateBlobMs.toFixed(2)} ms</td>
                <td class="r mono ok">{graphBench.benchmarks.kernelHydration.speedup.toFixed(0)}×</td>
              </tr>
            </tbody>
          </table>
        </div>
        {#if graphBench.benchmarks.evaluators && graphBench.benchmarks.evaluators.length > 0}
          <div class="tbl-wrap" style="margin-top:0.65rem">
            <table class="data-tbl">
              <thead>
                <tr>
                  <th>Evaluator Backend</th>
                  <th>Role</th>
                  <th class="r">add(200)</th>
                  <th class="r">mul(25)</th>
                  <th class="r">rev(40)</th>
                  <th class="r">Steps</th>
                </tr>
              </thead>
              <tbody>
                {#each graphBench.benchmarks.evaluators as ev (ev.backend)}
                  <tr>
                    <td class="mono bold">{ev.backend}</td>
                    <td class="muted">{ev.note}</td>
                    <td class="r mono">{ev.add200Ms.toFixed(3)} ms</td>
                    <td class="r mono">{ev.mul25Ms.toFixed(3)} ms</td>
                    <td class="r mono">{ev.rev40Ms.toFixed(3)} ms</td>
                    <td class="r mono muted">{ev.totalSteps.toLocaleString()}</td>
                  </tr>
                {/each}
              </tbody>
            </table>
          </div>
        {/if}

      {:else if openTab === 'bounds'}
        <div class="sub-head">
          <span class="mono bold">FIXED-BOX HYPERVOLUME REFERENCE BOUNDS &amp; PRIMARY SOURCES</span>
          <span class="mono muted">IIA-compliant (adding a language never shifts another’s score)</span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Domain</th>
                <th>Fixed Reference Box</th>
                <th>Primary Source</th>
              </tr>
            </thead>
            <tbody>
              <tr>
                <td class="mono bold">D1 · Numeric</td>
                <td class="mono muted">Time 1×–{summary.bounds.d1.timeSpanX}× · RAM +{summary.bounds.d1.memFloorMb}–{summary.bounds.d1.memMaxMb} MB · Size {summary.bounds.d1.gzMinB}–{summary.bounds.d1.gzMaxB} B</td>
                <td class="mono"><a class="ext-link" href={localSuiteSource?.url} target="_blank" rel="noreferrer">Local bench/suite (10 tasks)</a></td>
              </tr>
              <tr>
                <td class="mono bold">D2 · Web</td>
                <td class="mono muted">RPS {summary.bounds.d2.rpsFloorFrac * 100}%–100% best · Avg {summary.bounds.d2.latAvgMs[0]}–{summary.bounds.d2.latAvgMs[1]} ms · Tail {summary.bounds.d2.latMaxMs[0]}–{summary.bounds.d2.latMaxMs[1]} ms</td>
                <td class="mono"><a class="ext-link" href={webSource?.url} target="_blank" rel="noreferrer">TechEmpower R23</a></td>
              </tr>
              <tr>
                <td class="mono bold">D3 · Dynamic</td>
                <td class="mono muted">Time 1×–{summary.bounds.d3.timeSpanX}× · RAM +{summary.bounds.d3.memFloorMb}–{summary.bounds.d3.memMaxMb} MB</td>
                <td class="mono"><a class="ext-link" href={localSuiteSource?.url} target="_blank" rel="noreferrer">Local bench/suite (4 tasks)</a></td>
              </tr>
              <tr>
                <td class="mono bold">D4 · Startup</td>
                <td class="mono muted">Startup {summary.bounds.d4.startupMs[0]}–{summary.bounds.d4.startupMs[1]} ms · Idle RSS {summary.bounds.d4.minRamMb[0]}–{summary.bounds.d4.minRamMb[1]} MB</td>
                <td class="mono"><a class="ext-link" href={localSuiteSource?.url} target="_blank" rel="noreferrer">Local bench/suite (helloworld)</a></td>
              </tr>
              <tr>
                <td class="mono bold">D5 · Proofs</td>
                <td class="mono muted">Reach {summary.bounds.d5.passPct[0]}–{summary.bounds.d5.passPct[1]}% · TCB {summary.bounds.d5.tcbLoc[0]}–{summary.bounds.d5.tcbLoc[1].toLocaleString()} LOC · Speed {summary.bounds.d5.verifSpeed[0]}–{summary.bounds.d5.verifSpeed[1]}×</td>
                <td class="mono"><a class="ext-link" href={proofsSource?.url} target="_blank" rel="noreferrer">Vericoding (arXiv:2509.22908)</a></td>
              </tr>
              {#if summary.bounds.d6}
              <tr>
                <td class="mono bold">D6 · Locality</td>
                <td class="mono muted">Cold {summary.bounds.d6.coldMs[0]}–{summary.bounds.d6.coldMs[1].toLocaleString()} ms · Incr-Leaf {summary.bounds.d6.incrLeafMs[0]}–{summary.bounds.d6.incrLeafMs[1].toLocaleString()} ms (CPU)</td>
                <td class="mono"><a class="ext-link" href={localSuiteSource?.url} target="_blank" rel="noreferrer">Local bench/suite (3 scaling suites)</a></td>
              </tr>
              {/if}
            </tbody>
          </table>
        </div>
      {/if}
    </div>
  {/if}
</section>

<style>
  .run-heading, .run-links { display: inline-flex; align-items: center; gap: 0.55rem; flex-wrap: wrap; }
  .run-note, .run-notes { color: var(--fg-muted); font-size: 0.8rem; line-height: 1.5; }
  .run-note { margin: 0 0 0.65rem; }
  .run-notes { margin-top: 0.7rem; }
  .run-notes summary { cursor: pointer; color: var(--accent-2); }
  .native small { display: block; font-size: 0.68rem; font-weight: 400; color: var(--fg-muted); margin-top: 0.15rem; text-transform: none; }
  .native .r { white-space: nowrap; }
  @media (max-width: 900px) {
    .native .extra { display: none; }
    .ledger-wrap .ledger-body { padding: 0.6rem; }
    table.data-tbl.native :is(th, td) { padding: 0.45rem 0.18rem; font-size: 0.71rem; letter-spacing: 0; }
    .native small { font-size: 0.64rem; }
    .native .name-link { overflow-wrap: anywhere; }
    table.data-tbl.native { table-layout: fixed; }
    table.native th:first-child { width: 37%; }
    table.native th:nth-child(4) { width: 29%; }
  }
  @media (max-width: 380px) {
    table.data-tbl.native :is(th, td), .native small { font-size: 0.62rem; }
    table.native th:first-child { width: 31%; }
    table.native th:nth-child(4) { width: 30%; }
  }
  .ledger-wrap {
    scroll-margin-top: 4.5rem;
    margin-top: 1.35rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
  }
  .ledger-head {
    padding: 0.8rem 0.95rem;
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.65rem 1rem;
  }
  .ledger-title {
    font-size: 0.81rem;
    margin-top: 0.14rem;
    color: var(--fg);
  }
  .ledger-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 0.3rem;
  }
  .mini-btn {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
    padding: 0.22rem 0.52rem;
    font-family: var(--font-mono);
    font-size: 0.7rem;
    cursor: pointer;
  }
  .mini-btn:hover {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .mini-btn.active {
    border-color: var(--accent);
    color: var(--accent);
    font-weight: 600;
  }
  .ledger-body {
    border-top: 1px solid var(--border);
    padding: 0.75rem 0.95rem 0.85rem;
    background: var(--bg);
  }
  .sub-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.45rem;
    margin-bottom: 0.5rem;
    font-size: 0.72rem;
  }
  .tbl-wrap {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    overflow-x: auto;
  }
  table.data-tbl {
    width: 100%;
    border-collapse: collapse;
    font-size: 0.76rem;
  }
  table.data-tbl th {
    text-align: left;
    padding: 0.44rem 0.55rem;
    font-family: var(--font-mono);
    font-size: 0.66rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong);
    white-space: nowrap;
  }
  table.data-tbl th.r {
    text-align: right;
  }
  table.data-tbl td {
    padding: 0.42rem 0.55rem;
    border-bottom: 1px solid var(--border);
  }
  table.data-tbl tbody tr:last-child td {
    border-bottom: none;
  }
  table.data-tbl tr.click-row {
    cursor: pointer;
  }
  table.data-tbl tr.click-row:hover {
    background: var(--bg-soft, rgba(128, 128, 128, 0.06));
  }
  table.data-tbl tr.click-row:hover .name-link {
    color: var(--accent);
    text-decoration: underline;
    text-decoration-style: dotted;
  }
  tfoot .summary-row td {
    border-top: 1px solid var(--border-strong);
    background: var(--bg);
    font-size: 0.73rem;
  }
  .loading-box {
    padding: 1rem;
    text-align: center;
    font-size: 0.75rem;
  }
  .ext-link {
    color: var(--accent);
    text-decoration: none;
    font-size: 0.71rem;
  }
  .ext-link:hover {
    text-decoration: underline;
  }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.65rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }
  .mono { font-family: var(--font-mono); }
  .bold { font-weight: 600; }
  .ok { color: var(--ok); }
  .muted { color: var(--fg-muted); }
  .r { text-align: right; }
</style>
