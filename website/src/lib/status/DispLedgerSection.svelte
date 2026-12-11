<script lang="ts">
  /// Integrated Disp self-run ledger & methodology section (replaces the separate `/status/numbers` page).
  /// Lazily loads `status-numbers.json` and `graph-benchmarks.json` only when expanded so `/status` stays fast.
  import { slide } from 'svelte/transition'
  import InfoTip from '$lib/status/InfoTip.svelte'
  import type { CodeModalTarget } from '$lib/status/CodeModal.svelte'
  import type { DispNativeElfRun, StatusNumbersPayload, StatusSummaryPayload } from '$lib/status/benchmarks'

  export type LedgerTab = 'elf' | 'proofs' | 'runtime' | 'bounds'

  interface Props {
    summary: StatusSummaryPayload
    openTab: LedgerTab | null
    onSelectTab: (tab: LedgerTab | null) => void
    onOpenCode: (target: CodeModalTarget) => void
  }

  let { summary, openTab, onSelectTab, onOpenCode }: Props = $props()

  interface GraphBenchData {
    kernelHash: string
    benchmarks: {
      unisonRawStdlib: { coldMs: number; hydrateMs: number; speedup: number }
      unisonCheckedNat: { dagBlobs: number; coldMs: number; hydrateMs: number; speedup: number }
      kernelHydration: { compileMs: number; hydrateBlobMs: number; speedup: number }
      evaluators?: { backend: string; note: string; add200Ms: number; mul25Ms: number; rev40Ms: number; totalSteps: number }[]
    }
  }

  let numbersData = $state<StatusNumbersPayload | null>(null)
  let graphBench = $state<GraphBenchData | null>(null)
  let loading = $state(false)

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

  $effect(() => {
    if (openTab) void ensureLoaded()
  })

  function toggleTab(tab: LedgerTab) {
    onSelectTab(openTab === tab ? null : tab)
  }

  const nativeRows = $derived(numbersData?.dispNativeElf ?? summary.dispNativeSummary?.rows ?? [])
  const clbgNativeRows = $derived(nativeRows.filter(r => r.isClbg))
  const geoMean = (xs: number[]) => (xs.length ? Math.exp(xs.reduce((s, x) => s + Math.log(x), 0) / xs.length) : null)
  const nativeGeoRatio = $derived(
    geoMean(clbgNativeRows.map(r => r.ratioVsC).filter((x): x is number => typeof x === 'number' && x > 0)),
  )
  const nativeGeoGz = $derived(geoMean(clbgNativeRows.map(r => r.dispGzBytes)))

  function openDispElfCode(r: DispNativeElfRun) {
    onOpenCode({
      title: `Disp Native x86-64 ELF64 · ${r.name}`,
      langId: 'disp-today',
      langLabel: 'Disp (today)',
      tier: 4,
      variant: `${r.params} · ${r.elfBytes.toLocaleString()} B ELF64`,
      metrics: `${r.medianMs.toFixed(2)} ms${r.ratioVsC != null ? ` (${r.ratioVsC.toFixed(2)}× vs matched C)` : ''} · ${r.maxRssMb.toFixed(2)} MB · ${r.dispGzBytes} B gz`,
      sourceFile: r.sourceFile,
      codeUrl: `${REPO}/${r.sourceFile}`,
    })
  }
</script>

<section id="disp-ledger" class="ledger-wrap">
  <div class="ledger-head">
    <div>
      <div class="kicker">DISP SELF-RUN LEDGER &amp; METHODOLOGY</div>
      <div class="ledger-title">
        Auditable standalone ELF64 timings vs. matched OpenMP/AVX2 <code>gcc -O3</code> C, 12-theorem proof pilot, internal runtime, and reference bounds.
      </div>
    </div>
    <div class="ledger-tabs mono" role="tablist" aria-label="Disp raw measurement ledgers">
      <button type="button" class="mini-btn" class:active={openTab === 'elf'} onclick={() => toggleTab('elf')}>
        Native ELF64 ({summary.selfRunCounts.dispNativeElf ?? 12}) {openTab === 'elf' ? '▴' : '▾'}
      </button>
      <button type="button" class="mini-btn" class:active={openTab === 'proofs'} onclick={() => toggleTab('proofs')}>
        Formal Proofs ({summary.selfRunCounts.dispD5Pilot}) {openTab === 'proofs' ? '▴' : '▾'}
      </button>
      <button type="button" class="mini-btn" class:active={openTab === 'runtime'} onclick={() => toggleTab('runtime')}>
        Runtime &amp; Evaluators {openTab === 'runtime' ? '▴' : '▾'}
      </button>
      <button type="button" class="mini-btn" class:active={openTab === 'bounds'} onclick={() => toggleTab('bounds')}>
        Reference Bounds {openTab === 'bounds' ? '▴' : '▾'}
      </button>
    </div>
  </div>

  {#if openTab}
    <div class="ledger-body" transition:slide={{ duration: 210 }}>
      {#if loading && !numbersData && openTab !== 'elf'}
        <div class="loading-box mono muted">Loading self-run measurement ledger…</div>
      {:else if openTab === 'elf'}
        <div class="sub-head">
          <span class="mono bold">
            STANDALONE ZERO-LIBC x86-64 ELF64 BENCHMARKS ({nativeRows.length} COMPILED FROM .DISP)
            <InfoTip
              align="left"
              title="Matched OpenMP/AVX2 C Calibration"
              text="Every binary compiles from a real .disp file via Disp's pure-Disp x86-64 backend (lib/x86/) into a standalone zero-libc ELF64 executable, verified exact and timed against matched-algorithm, matched-thread gcc -O3 -march=native -fopenmp C on the same CPU. Click any row to inspect the .disp source."
            />
          </span>
          <a class="ext-link mono" href={`${REPO}/scripts/bench-x86-elf.ts`} target="_blank" rel="noreferrer">
            scripts/bench-x86-elf.ts
          </a>
        </div>
        <div class="tbl-wrap">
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
                <tr
                  class="click-row"
                  role="button"
                  tabindex="0"
                  title={`Click to view ${r.sourceFile}`}
                  onclick={() => openDispElfCode(r)}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); openDispElfCode(r) } }}
                >
                  <td class="mono bold name-link">{r.name}</td>
                  <td class="mono muted">{r.category === 'startup' ? 'checked IO' : r.category}</td>
                  <td class="mono muted">{r.params}</td>
                  <td class="r mono muted">{r.dispGzBytes.toLocaleString()} B</td>
                  <td class="r mono muted">{r.elfBytes.toLocaleString()} B</td>
                  <td class="r mono ok">{r.medianMs >= 1000 ? `${(r.medianMs / 1000).toFixed(2)} s` : `${r.medianMs.toFixed(2)} ms`}</td>
                  <td class="r mono muted">
                    {r.cMedianMs != null ? (r.cMedianMs >= 1000 ? `${(r.cMedianMs / 1000).toFixed(2)} s` : `${r.cMedianMs.toFixed(2)} ms`) : '—'}
                  </td>
                  <td class="r mono" class:ok={r.ratioVsC != null && r.ratioVsC <= 1}>
                    {r.ratioVsC != null ? `${r.ratioVsC.toFixed(2)}×` : '—'}
                  </td>
                  <td class="r mono">{r.maxRssMb.toFixed(2)} MB</td>
                  <td class="mono muted">{r.sampleOutput}</td>
                </tr>
              {/each}
            </tbody>
            {#if nativeGeoRatio != null && nativeGeoGz != null}
              <tfoot>
                <tr class="summary-row">
                  <td class="mono bold" colspan="3">CLBG 10-task geometric mean (excludes helloworld &amp; sieve)</td>
                  <td class="r mono bold">{Math.round(nativeGeoGz).toLocaleString()} B</td>
                  <td class="r mono muted">—</td>
                  <td class="r mono muted">—</td>
                  <td class="r mono muted">matched C</td>
                  <td class="r mono bold" class:ok={nativeGeoRatio <= 1}>{nativeGeoRatio.toFixed(2)}×</td>
                  <td class="r mono muted" colspan="2">{nativeGeoRatio.toFixed(2)}× of matched OpenMP/AVX2 gcc -O3 C · click any row for .disp code</td>
                </tr>
              </tfoot>
            {/if}
          </table>
        </div>
        <p class="table-note muted">
          <strong>Calibration note:</strong> <code>Matched C -O3</code> baselines use the same algorithms, SIMD (AVX2+FMA), and thread counts as Disp (<code>gcc -O3 -march=native -ffp-contract=off -fopenmp -lm</code>). Calibrated CLBG time = <code>CLBG C fastest × (Disp / Matched C)</code>; calibrated RAM scales with CLBG C’s working set (floored at Disp’s measured RSS); code size is direct uncalibrated gzipped <code>.disp</code> bytes.
        </p>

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
                  variant: '12/12 verified theorems (471-LOC kernel)',
                  sourceFile: numbersData!.dispD5Summary.pilotFile,
                  codeUrl: `${REPO}/${numbersData!.dispD5Summary.pilotFile}`,
                })
              }
            >View verify_pilot.disp</button>
            <a class="ext-link" href={`${REPO}/${numbersData.dispD5Summary.kernelFile}`} target="_blank" rel="noreferrer">
              core/kernel.disp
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
        <div class="sub-head">
          <span class="mono bold">INTERNAL RUNTIME, GRAPHSTORE HYDRATION &amp; EVALUATORS</span>
          <span class="mono muted">kernel {graphBench.kernelHash.slice(0, 10)}…</span>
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
                <td class="mono"><a class="ext-link" href={summary.sources[1]?.url} target="_blank" rel="noreferrer">CLBG data.csv</a></td>
              </tr>
              <tr>
                <td class="mono bold">D2 · Web</td>
                <td class="mono muted">RPS {summary.bounds.d2.rpsFloorFrac * 100}%–100% best · Avg {summary.bounds.d2.latAvgMs[0]}–{summary.bounds.d2.latAvgMs[1]} ms · Tail {summary.bounds.d2.latMaxMs[0]}–{summary.bounds.d2.latMaxMs[1]} ms</td>
                <td class="mono"><a class="ext-link" href={summary.sources[2]?.url} target="_blank" rel="noreferrer">TechEmpower R23</a></td>
              </tr>
              <tr>
                <td class="mono bold">D3 · Dynamic</td>
                <td class="mono muted">Time 1×–{summary.bounds.d3.timeSpanX}× · RAM +{summary.bounds.d3.memFloorMb}–{summary.bounds.d3.memMaxMb} MB</td>
                <td class="mono"><a class="ext-link" href={summary.sources[3]?.url} target="_blank" rel="noreferrer">PLB 2025</a></td>
              </tr>
              <tr>
                <td class="mono bold">D4 · Startup</td>
                <td class="mono muted">Startup {summary.bounds.d4.startupMs[0]}–{summary.bounds.d4.startupMs[1]} ms · Idle RSS {summary.bounds.d4.minRamMb[0]}–{summary.bounds.d4.minRamMb[1]} MB</td>
                <td class="mono"><a class="ext-link" href={summary.sources[3]?.url} target="_blank" rel="noreferrer">PLB helloworld</a></td>
              </tr>
              <tr>
                <td class="mono bold">D5 · Proofs</td>
                <td class="mono muted">Reach {summary.bounds.d5.passPct[0]}–{summary.bounds.d5.passPct[1]}% · TCB {summary.bounds.d5.tcbLoc[0]}–{summary.bounds.d5.tcbLoc[1].toLocaleString()} LOC · Speed {summary.bounds.d5.verifSpeed[0]}–{summary.bounds.d5.verifSpeed[1]}×</td>
                <td class="mono"><a class="ext-link" href={summary.sources[4]?.url} target="_blank" rel="noreferrer">Vericoding (arXiv:2509.22908)</a></td>
              </tr>
            </tbody>
          </table>
        </div>
      {/if}
    </div>
  {/if}
</section>

<style>
  .ledger-wrap {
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
  .table-note {
    margin: 0.5rem 0 0;
    font-size: 0.73rem;
    line-height: 1.5;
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
