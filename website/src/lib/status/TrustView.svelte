<script lang="ts">
  import type { Component } from 'svelte'
  import { onMount } from 'svelte'
  import { base } from '$app/paths'
  import {
    layoutTrustPoset,
    type TrustNodeIn,
    type TrustEdgeIn,
    type TrustEdgeKind,
  } from '$lib/status/trust-layout'
  import type { RawGraphSnapshot } from '$lib/status/canopy'

  interface NodeData {
    id: string
    shortId: string
    kind: string
    label: string
    sound: boolean
    logicalAnchors: string[]
    executionAnchors: string[]
    implTag?: string
    blobFormat?: string
    gzipped?: boolean
    byteLen?: number
    target?: string
    tier?: number
    strength?: string
    rankLabel?: string
    powerTier?: 'core' | 'unconditional' | 'relative' | 'anchor' | 'axiom-anchor'
    proverBase?: 'lean4' | 'rocq9'
    axiom?: string
    axiomLabel?: string
    modelInterface?: string
    citation?: string
    summary?: string
  }
  interface EdgeData {
    id: string
    kind: string
    src: string
    dst: string
    statusTag: 'proved_by' | 'refuted' | 'open' | 'anchor'
    certKind?: string
    note?: string
    codecId?: string
    metrics?: Record<string, number | string>
    relationKind?: 'encoded' | 'encoded-relative' | 'implication'
    axiom?: string
    citation?: string
  }
  interface LiveEvaluatorRow {
    backend: string
    implTag?: string
    note: string
    add200Ms: number
    mul25Ms: number
    rev40Ms: number
    totalSteps: number
  }
  interface GraphPayload {
    generatedAt: string
    kernelHash: string
    audit: {
      acyclic: boolean
      cycles: string[][]
      totalNodes: number
      totalEdges: number
      statusCounts: Record<string, number>
    }
    benchmarks?: {
      liveEvaluators?: {
        recordedAt: string
        revision: string
        samples: number
        workload: string
        termParity?: boolean
        stepParity?: boolean
        runs: LiveEvaluatorRow[]
      }
    }
    nodes: NodeData[]
    edges: EdgeData[]
  }

  let gData = $state<GraphPayload | null>(null)
  let trustSubView = $state<'canopy' | 'morph' | 'tower'>('canopy')
  let selectedCheckerId = $state<string | null>(null)

  let CanopyComp = $state<Component<any> | null>(null)
  let MorphComp = $state<Component<any> | null>(null)
  let TowerComp = $state<Component<any> | null>(null)

  async function ensureSubView(v: 'canopy' | 'morph' | 'tower') {
    if (v === 'canopy' && !CanopyComp) {
      CanopyComp = (await import('$lib/status/CanopyHorizon.svelte')).default
    } else if (v === 'morph' && !MorphComp) {
      MorphComp = (await import('$lib/status/TrustPosetMorph.svelte')).default
    } else if (v === 'tower' && !TowerComp) {
      TowerComp = (await import('$lib/status/PowerTower.svelte')).default
    }
  }

  onMount(() => {
    let alive = true
    void Promise.all([
      import('$lib/status/graph-data.json'),
      ensureSubView(trustSubView),
    ]).then(([gm]) => {
      if (!alive) return
      const payload = gm.default as unknown as GraphPayload
      gData = payload
      selectedCheckerId =
        payload.nodes.find(n => n.label === 'H_FULL')?.id ??
        payload.nodes.find(n => n.label === 'H_TG')?.id ??
        payload.nodes.find(n => n.kind === 'checker')?.id ??
        null
    })
    return () => {
      alive = false
    }
  })

  $effect(() => {
    void ensureSubView(trustSubView)
  })

  const nodeById = $derived(new Map((gData?.nodes ?? []).map(n => [n.id, n])))
  const checkerNodes = $derived((gData?.nodes ?? []).filter(n => n.kind === 'checker'))
  const anchorCheckers = $derived(
    checkerNodes.filter(n => n.implTag === 'external' && !n.label.startsWith('disp-kernel:')),
  )
  const bareAnchorCheckers = $derived(anchorCheckers.filter(n => n.powerTier !== 'axiom-anchor'))
  const axiomAnchorCheckers = $derived(anchorCheckers.filter(n => n.powerTier === 'axiom-anchor'))
  const soundCheckers = $derived(checkerNodes.filter(n => n.sound && !anchorCheckers.includes(n)))
  const rejectedCheckers = $derived(checkerNodes.filter(n => !n.sound))
  const machineNodes = $derived((gData?.nodes ?? []).filter(n => n.kind === 'machine'))

  const trustGraph = $derived.by(() => {
    if (!gData) return { nodesIn: [] as TrustNodeIn[], edgesIn: [] as TrustEdgeIn[] }
    const anchorSet = new Set(anchorCheckers.map(a => a.id))
    const checkerSet = new Set(checkerNodes.map(c => c.id))
    const isCoreCheck = (lbl: string) => lbl === 'check_cert' || lbl === 'check_module_eff'
    const shortLbl = (lbl: string) =>
      lbl.startsWith('disp-kernel:') ? 'disp-kernel' : isCoreCheck(lbl) ? 'check_cert' : lbl
    const nodesIn: TrustNodeIn[] = checkerNodes.map(n => ({
      id: n.id,
      label: shortLbl(n.label),
      kind:
        n.powerTier === 'axiom-anchor'
          ? 'axiom-anchor'
          : anchorSet.has(n.id)
            ? 'anchor'
            : n.powerTier === 'relative'
              ? 'sound-relative'
              : n.sound
                ? 'sound'
                : 'refuted',
      shortId: n.shortId,
      anchors: n.logicalAnchors,
      equivGroup:
        n.label === 'H_FULL' || isCoreCheck(n.label) || n.label.startsWith('disp-kernel:')
          ? 'core-kernel'
          : undefined,
      strength: n.strength,
      rankLabel: n.rankLabel,
      proverBase: n.proverBase,
      axiom: n.axiom,
    }))

    const rawEdges = gData.edges.filter(
      e => checkerSet.has(e.src) && checkerSet.has(e.dst) && (e.kind === 'reduces' || e.kind === 'implies'),
    )
    const pairKey = (a: string, b: string) => (a < b ? `${a}|${b}` : `${b}|${a}`)
    const soundDirSet = new Set(
      rawEdges.filter(e => e.kind === 'reduces' && e.statusTag !== 'refuted').map(e => `${e.src}->${e.dst}`),
    )
    const seenMutual = new Set<string>()
    const edgesIn: TrustEdgeIn[] = []

    for (const e of rawEdges) {
      const isSoundReduces = e.kind === 'reduces' && e.statusTag !== 'refuted'
      const rev = isSoundReduces && soundDirSet.has(`${e.dst}->${e.src}`)
      const srcN = nodeById.get(e.src)
      const dstN = nodeById.get(e.dst)
      const sameCoreEquiv =
        isSoundReduces &&
        srcN &&
        dstN &&
        (srcN.label === 'H_FULL' || isCoreCheck(srcN.label) || srcN.label.startsWith('disp-kernel:')) &&
        (dstN.label === 'H_FULL' || isCoreCheck(dstN.label) || dstN.label.startsWith('disp-kernel:'))
      if (rev || sameCoreEquiv) {
        const pk = pairKey(e.src, e.dst)
        if (seenMutual.has(pk)) continue
        seenMutual.add(pk)
        edgesIn.push({ id: e.id, source: e.src, target: e.dst, kind: 'mutual', label: 'mutual sim ⇔' })
      } else {
        const k: TrustEdgeKind =
          e.statusTag === 'refuted'
            ? 'refuted'
            : e.kind === 'implies' || e.relationKind === 'implication'
              ? 'implication'
              : e.relationKind === 'encoded-relative'
                ? 'encoded-relative'
                : 'encoded'
        edgesIn.push({
          id: e.id,
          source: e.src,
          target: e.dst,
          kind: k,
          label: e.note || e.kind,
          citation: e.citation,
          axiom: e.axiom,
        })
      }
    }
    return { nodesIn, edgesIn }
  })

  const trustPoset = $derived(
    trustSubView === 'morph' ? layoutTrustPoset(trustGraph.nodesIn, trustGraph.edgesIn) : null,
  )
</script>

<section class="view-body">
  <div class="plot-toolbar">
    <div class="sw-group">
      <span class="kicker">VIEW:</span>
      <button
        type="button"
        class="sw-btn"
        class:active={trustSubView === 'canopy'}
        data-testid="trust-view-canopy"
        onclick={() => (trustSubView = 'canopy')}
      >
        Canopy &amp; Horizon
      </button>
      <button
        type="button"
        class="sw-btn"
        class:active={trustSubView === 'morph'}
        data-testid="trust-view-morph"
        onclick={() => (trustSubView = 'morph')}
      >
        Poset Graph
      </button>
      <button
        type="button"
        class="sw-btn"
        class:active={trustSubView === 'tower'}
        data-testid="trust-view-tower"
        onclick={() => (trustSubView = 'tower')}
      >
        Structured Tower
      </button>
    </div>
    {#if gData}
      <span class="mono muted" style="font-size:0.72rem;display:inline-flex;gap:0.65rem;align-items:center;flex-wrap:wrap">
        <span>{soundCheckers.length} kernels · {bareAnchorCheckers.length}+{axiomAnchorCheckers.length} anchors · {rejectedCheckers.length} refuted</span>
        <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">TYPE_SYSTEM.pdf</a>
        <a href="https://github.com/libdither/disp/blob/main/core/chk/README.md" target="_blank" rel="noopener">C checkers</a>
      </span>
    {/if}
  </div>

  {#if !gData}
    <div class="loading-box mono muted">Loading trust poset &amp; soundness graph…</div>
  {:else if trustSubView === 'canopy'}
    {#if CanopyComp}
      <CanopyComp
        {checkerNodes}
        bind:selectedCheckerId
        kernelHash={gData.kernelHash}
        graphSnapshot={gData as unknown as RawGraphSnapshot}
      />
    {:else}
      <div class="loading-box mono muted">Loading Canopy &amp; Horizon map…</div>
    {/if}
  {:else if trustSubView === 'morph'}
    {#if MorphComp && trustPoset}
      <MorphComp
        poset={trustPoset}
        edgesIn={trustGraph.edgesIn}
        rawEdges={gData.edges}
        {checkerNodes}
        {nodeById}
        bind:selectedCheckerId
        kernelHash={gData.kernelHash}
        acyclic={gData.audit.acyclic}
      />
    {:else}
      <div class="loading-box mono muted">Loading Poset Graph…</div>
    {/if}
  {:else if TowerComp}
    <TowerComp
      {checkerNodes}
      {nodeById}
      bind:selectedCheckerId
      kernelHash={gData.kernelHash}
      acyclic={gData.audit.acyclic}
    />
  {:else}
    <div class="loading-box mono muted">Loading Structured Tower…</div>
  {/if}

  {#if gData}
    {#if gData.benchmarks?.liveEvaluators?.runs?.length}
      {@const live = gData.benchmarks.liveEvaluators}
      <div class="sec-block">
        <div class="sec-head">
          <span>LIVE REDUCER · BOOT/DISP-BOOT ({live.runs.length})</span>
          <span class="mono muted">
            {live.recordedAt.slice(0, 10)} · median of {live.samples} cold-arena runs · outputs verified
          </span>
        </div>
        <div class="tbl-wrap">
          <table class="data-tbl">
            <thead>
              <tr>
                <th>Backend</th>
                <th>Target</th>
                <th>Status</th>
                <th>Measured Workloads &amp; Notes</th>
              </tr>
            </thead>
            <tbody>
              {#each live.runs as ev (ev.backend)}
                <tr>
                  <td class="mono nowrap">{ev.backend}</td>
                  <td class="mono muted nowrap">{ev.implTag ?? 'native'}</td>
                  <td class="mono ok nowrap">LIVE</td>
                  <td class="muted">
                    <span class="mono">add(200) {ev.add200Ms.toFixed(3)} ms · mul(25) {ev.mul25Ms.toFixed(3)} ms · rev(40) {ev.rev40Ms.toFixed(3)} ms · {ev.totalSteps.toLocaleString()} steps</span>
                    — {ev.note}
                  </td>
                </tr>
              {/each}
            </tbody>
          </table>
        </div>
      </div>
    {/if}

    <!-- Compact Evaluators / Machines Ledger -->
    <div class="sec-block">
      <div class="sec-head">
        <span>ARCHIVED EVALUATORS &amp; EXECUTION MACHINES ({machineNodes.length})</span>
        <span class="mono muted">
          {gData.generatedAt.slice(0, 10)} historical snapshot · archived hosts (superseded by boot/disp-boot above)
        </span>
      </div>
      <div class="tbl-wrap">
        <table class="data-tbl">
          <thead>
            <tr>
              <th>Machine / Evaluator</th>
              <th>Implementation</th>
              <th>Status</th>
              <th>Simulates / Notes</th>
            </tr>
          </thead>
          <tbody>
            {#each machineNodes as m (m.id)}
              {@const simEdges = gData.edges.filter(e => e.src === m.id || e.dst === m.id)}
              {@const hasRefuted = simEdges.some(e => e.src === m.id && e.statusTag === 'refuted')}
              <tr>
                <td class="mono nowrap">{m.label}</td>
                <td class="mono muted nowrap">{m.implTag ?? 'external'}</td>
                <td class="mono nowrap" class:ok={m.sound && !hasRefuted} class:err={!m.sound || hasRefuted}>
                  {!m.sound || hasRefuted ? 'REFUTED' : 'SOUND'}
                </td>
                <td class="muted">
                  {simEdges
                    .map(e => {
                      const other = nodeById.get(e.src === m.id ? e.dst : e.src)?.label ?? ''
                      return `${e.kind} ${other}${e.note ? ` (${e.note})` : ''}`
                    })
                    .join(' · ') || 'reference machine'}
                </td>
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
    </div>
  {/if}
</section>

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .nowrap { white-space: nowrap; }
  .muted { color: var(--fg-muted); }
  .ok { color: var(--ok); }
  .err { color: var(--err); }
  button {
    font: inherit;
    color: inherit;
    background: none;
    border: none;
    padding: 0;
    cursor: pointer;
  }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.68rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }
  .plot-toolbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem 1rem;
    padding: 0.25rem 0 0.5rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.65rem;
    font-size: 0.8rem;
  }
  .sw-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.45rem 0.85rem; }
  .sw-btn {
    color: var(--fg-muted);
    border-bottom: 1.5px solid transparent;
    padding: 0.15rem 0;
    font-size: 0.8rem;
    white-space: nowrap;
  }
  @media (max-width: 640px) {
    .plot-toolbar { gap: 0.35rem 0.6rem; padding: 0.15rem 0 0.45rem; }
    .sw-group { flex-wrap: nowrap; overflow-x: auto; max-width: 100%; scrollbar-width: none; gap: 0.65rem; }
    .sw-group::-webkit-scrollbar { display: none; }
    .sw-group .kicker { display: none; }
  }
  .sw-btn:hover { color: var(--fg); }
  .sw-btn.active { color: var(--fg); border-bottom-color: var(--accent); font-weight: 600; }
  .loading-box {
    padding: 2rem 1rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-size: 0.78rem;
    text-align: center;
  }
  .sec-block { margin-top: 1.5rem; content-visibility: auto; contain-intrinsic-size: 640px; }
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
    margin-bottom: 0.5rem;
  }
  .tbl-wrap { overflow-x: auto; border: 1px solid var(--border); }
  table.data-tbl {
    width: 100%;
    border-collapse: collapse;
    font-size: 0.8rem;
  }
  table.data-tbl th {
    text-align: left;
    padding: 0.55rem 0.65rem;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: var(--fg-faint);
    border-bottom: 1px solid var(--border-strong);
    white-space: nowrap;
  }
  table.data-tbl td {
    padding: 0.48rem 0.65rem;
    border-bottom: 1px solid var(--border);
  }
  table.data-tbl tbody tr:last-child td { border-bottom: none; }
  table.data-tbl tbody tr:hover td { background: var(--bg-panel); }
</style>
