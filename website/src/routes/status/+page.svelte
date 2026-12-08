<script lang="ts">
  import data from '$lib/status/graph-data.json'

  interface NodeData {
    id: string
    shortId: string
    kind: string
    label: string
    implTag?: string
    blobFormat?: string
    byteLen?: number
    gzipped?: boolean
    target?: string
    guardedOverflow?: boolean
    sound: boolean
    logicalAnchors: string[]
    executionAnchors: string[]
  }

  interface EdgeData {
    id: string
    kind: string
    src: string
    dst: string
    statusTag: string
    statusDetail: Record<string, unknown>
    metrics?: Record<string, unknown>
    sound: boolean
    logicalAnchors: string[]
    executionAnchors: string[]
  }

  const allNodes = data.nodes as NodeData[]
  const allEdges = data.edges as EdgeData[]

  // Filter state
  let statusFilter = $state<'all' | 'proved_by' | 'refuted' | 'open' | 'anchor'>('all')
  let kindFilter = $state<'all' | 'reduces' | 'refines' | 'simulates'>('all')
  let selectedNodeId = $state<string | null>(null)
  let selectedEdgeId = $state<string | null>(null)
  let hoveredNodeId = $state<string | null>(null)

  // Map node IDs for fast lookup
  const nodeById = new Map<string, NodeData>(allNodes.map(n => [n.id, n]))

  // Assign each node to one of 4 semantic lanes (left -> right):
  //   0: Logical Anchors (external checkers like Lean 4, Rocq 9)
  //   1: Checkers (H_FULL..H_PURE, C_leaf, C_stem, C_equiv_*, broken checkers)
  //   2: Terms, Refinements & Codecs (Nat.add, dbl, fast_dbl, buggy_dbl, Wasm.add_checked, Nat <-> U64)
  //   3: Machines & Evaluators (disp:Machine, disp:Wasm.exec, ext:rust-eager, ext:wasm-cranelift, ...)
  const LANE_META = [
    { key: 'anchors', title: 'Logical Anchors', x: 105 },
    { key: 'checkers', title: 'Checkers', x: 325 },
    { key: 'terms', title: 'Terms & Refinements', x: 585 },
    { key: 'machines', title: 'Machines & Runners', x: 855 },
  ] as const

  function laneOf(n: NodeData): number {
    if (n.kind === 'checker' && n.implTag === 'external' && !n.label.startsWith('disp-kernel:')) return 0
    if (n.kind === 'checker') return 1
    if (n.kind === 'machine') return 3
    return 2
  }

  // Filter visible edges & compute deterministic layered layout
  const visibleEdges = $derived(
    allEdges.filter(e => {
      if (statusFilter !== 'all' && e.statusTag !== statusFilter) return false
      if (kindFilter !== 'all' && e.kind !== kindFilter) return false
      return nodeById.has(e.src) && nodeById.has(e.dst)
    }),
  )

  const activeNodeIds = $derived.by(() => {
    if (statusFilter === 'all' && kindFilter === 'all') return new Set(allNodes.map(n => n.id))
    const s = new Set<string>()
    for (const e of visibleEdges) {
      s.add(e.src)
      s.add(e.dst)
    }
    return s
  })

  interface PositionedNode extends NodeData {
    lane: number
    x: number
    y: number
    w: number
    h: number
  }

  const NODE_W = 166
  const NODE_H = 34
  const TOP_PAD = 56
  const ROW_GAP = 46

  const layout = $derived.by(() => {
    const lanes: NodeData[][] = [[], [], [], []]
    for (const n of allNodes) {
      if (!activeNodeIds.has(n.id)) continue
      lanes[laneOf(n)]!.push(n)
    }
    // Sort within each lane for clean, deterministic visual reading order
    const checkerRank = (l: string) =>
      l === 'H_FULL' ? 0 : l === 'check_module_eff' ? 1 : l === 'H_IND' ? 2 : l === 'H_BASE' ? 3 : l === 'H_PURE' ? 4 :
      l.startsWith('disp-kernel') ? 5 : l.startsWith('C_equiv') ? 6 : l === 'C_leaf' || l === 'C_stem' ? 7 : 8
    lanes[0]!.sort((a, b) => a.label.localeCompare(b.label))
    lanes[1]!.sort((a, b) => checkerRank(a.label) - checkerRank(b.label) || a.label.localeCompare(b.label))
    lanes[2]!.sort((a, b) => a.kind.localeCompare(b.kind) || a.label.localeCompare(b.label))
    lanes[3]!.sort((a, b) => (a.implTag === 'term' ? 0 : 1) - (b.implTag === 'term' ? 0 : 1) || a.label.localeCompare(b.label))

    const maxRows = Math.max(1, ...lanes.map(l => l.length))
    const height = TOP_PAD + maxRows * ROW_GAP + 28
    const positioned: PositionedNode[] = []
    const byId = new Map<string, PositionedNode>()

    for (let li = 0; li < lanes.length; li++) {
      const col = lanes[li]!
      const totalH = col.length * ROW_GAP
      const startY = TOP_PAD + Math.max(0, (maxRows * ROW_GAP - totalH) / 2)
      for (let ri = 0; ri < col.length; ri++) {
        const n = col[ri]!
        const p: PositionedNode = {
          ...n,
          lane: li,
          x: LANE_META[li]!.x,
          y: startY + ri * ROW_GAP + NODE_H / 2,
          w: NODE_W,
          h: NODE_H,
        }
        positioned.push(p)
        byId.set(n.id, p)
      }
    }
    return { positioned, byId, height, width: 970 }
  })

  function edgePath(e: EdgeData, byId: Map<string, PositionedNode>): string {
    const a = byId.get(e.src)
    const b = byId.get(e.dst)
    if (!a || !b) return ''
    if (a.lane === b.lane) {
      // Same-lane arc curving smoothly along the right or left edge of the column
      const dir = a.y < b.y ? 1 : -1
      const xEdge = a.x + (dir > 0 ? a.w / 2 : -a.w / 2)
      const bow = 46 * dir
      const midY = (a.y + b.y) / 2
      return `M ${xEdge} ${a.y} Q ${xEdge + bow} ${midY} ${xEdge} ${b.y}`
    }
    const leftToRight = a.x < b.x
    const x1 = leftToRight ? a.x + a.w / 2 : a.x - a.w / 2
    const x2 = leftToRight ? b.x - b.w / 2 : b.x + b.w / 2
    const dx = (x2 - x1) * 0.45
    return `M ${x1} ${a.y} C ${x1 + dx} ${a.y}, ${x2 - dx} ${b.y}, ${x2} ${b.y}`
  }

  const focusNodeId = $derived(hoveredNodeId ?? selectedNodeId)
  const isEdgeHighlighted = (e: EdgeData) =>
    selectedEdgeId === e.id || (focusNodeId !== null && (e.src === focusNodeId || e.dst === focusNodeId))

  const selectedNode = $derived(selectedNodeId ? nodeById.get(selectedNodeId) ?? null : null)
  const selectedEdge = $derived(selectedEdgeId ? allEdges.find(e => e.id === selectedEdgeId) ?? null : null)

  function selectNode(id: string) {
    selectedEdgeId = null
    selectedNodeId = selectedNodeId === id ? null : id
  }

  function selectEdge(id: string) {
    selectedNodeId = null
    selectedEdgeId = selectedEdgeId === id ? null : id
  }

  function statusColor(tag: string): string {
    if (tag === 'proved_by') return 'var(--ok)'
    if (tag === 'refuted') return 'var(--err)'
    if (tag === 'open') return 'var(--warn)'
    return 'var(--accent-2)'
  }

  function statusLabel(tag: string): string {
    if (tag === 'proved_by') return 'ProvedBy'
    if (tag === 'refuted') return 'Refuted'
    if (tag === 'open') return 'Open'
    return 'Anchor'
  }

  const statusCounts = $derived({
    all: data.edges.length,
    proved_by: data.audit.provedEdges.length,
    refuted: data.audit.refutedEdges.length,
    open: data.audit.openEdges.length,
    anchor: data.audit.anchorEdges.length,
  })

  const maxEvalMs = Math.max(
    1,
    ...data.benchmarks.evaluators.map(e => Math.max(e.add200Ms, e.mul25Ms, e.rev40Ms)),
  )
  const logBar = (ms: number, maxVal: number) =>
    Math.max(4, Math.min(100, (Math.log10(ms + 1) / Math.log10(maxVal + 1)) * 100))

  const READINESS = [
    {
      area: 'Verified Core Kernel',
      state: 'Live',
      tone: 'ok',
      detail: 'Algebraic-effect core (H_PURE ⊂ H_BASE ⊂ H_IND ⊂ H_FULL) machine-checked in Lean 4 and Rocq 9; Merkle-locked in core/kernel.lock.json.',
    },
    {
      area: 'Unified GraphStore & Trust Auditor',
      state: 'Live',
      tone: 'ok',
      detail: 'Content-addressed nodes/edges, .tern and .dag.gz blobs, Gödel–Löb circular-trust detection, Veltman OR-choice equivalences, and separate logical vs. execution anchor cuts.',
    },
    {
      area: 'Unison Module Snapshots (.dag.gz)',
      state: 'Live',
      tone: 'ok',
      detail: `Checked lib/nat.disp drops from ${data.benchmarks.unisonCheckedNat.coldMs} ms to ${data.benchmarks.unisonCheckedNat.hydrateMs} ms (${data.benchmarks.unisonCheckedNat.speedup}×); comments & local renames keep identical TermNode hashes.`,
    },
    {
      area: 'Spotwise External Dispatch & CLI',
      state: 'Live',
      tone: 'ok',
      detail: 'spotwiseApply gates 2-hop (refines + simulates) dispatch by TrustPolicy with U64 overflow fallback; src/run.ts graph audit|ls|export-json|materialize and --graph-cache are wired.',
    },
    {
      area: 'Wasm-0/1 + E-Graph Flywheel Bridge',
      state: 'Partial',
      tone: 'warn',
      detail: 'Proof-producing Disp e-graph and Cranelift Wasm-0/1 candidates plug into optimizeTermInGraph; autonomous 0-LLM library compression across unseen modules is still in progress.',
    },
    {
      area: 'Per-Definition Unison & Surface Pretty-Print',
      state: 'Planned',
      tone: 'muted',
      detail: 'Snapshots are module-granularity today; materializeToDisp emits shared DAGs with ambient names and will later read back full idiomatic surface syntax.',
    },
  ] as const
</script>

<svelte:head>
  <title>Status &amp; Graph · disp</title>
  <meta
    name="description"
    content="Live epistemic graph, trust anchor cuts, Unison module caching benchmarks, and practical readiness of disp."
  />
</svelte:head>

<div class="container page">
  <header class="head">
    <h1>Status &amp; Trust Graph</h1>
    <p class="lede">
      Disp models programs, checkers, evaluators, and refinements as one content-addressed graph.
      Green edges are proved; red edges hold concrete counterexamples; yellow edges are empirically tested; blue edges name explicit trust anchors.
    </p>
  </header>

  <!-- Summary KPIs -->
  <section class="kpis" aria-label="Graph health summary">
    <div class="kpi">
      <span class="kpi-label">Trust Graph (Gödel–Löb)</span>
      <strong class="kpi-val" class:ok={data.audit.acyclic} class:err={!data.audit.acyclic}>
        {data.audit.acyclic ? 'Acyclic' : `${data.audit.cycles.length} cycle(s)`}
      </strong>
      <span class="kpi-sub">audited in {data.audit.auditMs} ms · lock {data.kernelLockVerified ? 'verified' : 'stale'}</span>
    </div>
    <div class="kpi">
      <span class="kpi-label">Graph Size</span>
      <strong class="kpi-val">{data.nodes.length} nodes · {data.edges.length} edges</strong>
      <span class="kpi-sub">
        {statusCounts.proved_by} proved · {statusCounts.refuted} refuted · {statusCounts.open} open · {statusCounts.anchor} anchor
      </span>
    </div>
    <div class="kpi">
      <span class="kpi-label">Checked Module Cache</span>
      <strong class="kpi-val ok">{data.benchmarks.unisonCheckedNat.speedup}× faster</strong>
      <span class="kpi-sub">
        lib/nat.disp: {data.benchmarks.unisonCheckedNat.coldMs} ms → {data.benchmarks.unisonCheckedNat.hydrateMs} ms (.dag.gz)
      </span>
    </div>
    <div class="kpi">
      <span class="kpi-label">Anchor Cut</span>
      <strong class="kpi-val">{data.audit.logicalAnchors.length} logical · {data.audit.executionAnchors.length} exec</strong>
      <span class="kpi-sub">Lean 4 + Rocq 9 · rust-eager + Cranelift</span>
    </div>
  </section>

  <!-- Interactive Graph Explorer -->
  <section class="section">
    <div class="section-head">
      <div>
        <h2>Epistemic Graph Explorer</h2>
        <p class="sub">Click any node or edge to inspect its Merkle hash, anchor cut, certificate, or counterexample.</p>
      </div>
      <div class="filters">
        <div class="pill-group" role="group" aria-label="Filter by edge status">
          {#each [
            ['all', `All (${statusCounts.all})`],
            ['proved_by', `ProvedBy (${statusCounts.proved_by})`],
            ['refuted', `Refuted (${statusCounts.refuted})`],
            ['open', `Open (${statusCounts.open})`],
            ['anchor', `Anchor (${statusCounts.anchor})`],
          ] as [val, lbl]}
            <button
              type="button"
              class="pill"
              class:active={statusFilter === val}
              data-status={val}
              onclick={() => { statusFilter = val as typeof statusFilter }}
            >{lbl}</button>
          {/each}
        </div>
        <div class="pill-group" role="group" aria-label="Filter by edge kind">
          {#each [
            ['all', 'All kinds'],
            ['reduces', 'reduces'],
            ['refines', 'refines'],
            ['simulates', 'simulates'],
          ] as [val, lbl]}
            <button
              type="button"
              class="pill"
              class:active={kindFilter === val}
              onclick={() => { kindFilter = val as typeof kindFilter }}
            >{lbl}</button>
          {/each}
        </div>
      </div>
    </div>

    <div class="explorer">
      <div class="canvas-wrap">
        <svg
          class="graph-svg"
          viewBox={`0 0 ${layout.width} ${layout.height}`}
          role="img"
          aria-label="Interactive disp theory, checker, term, and machine graph"
        >
          <defs>
            {#each [
              ['proved_by', 'var(--ok)'],
              ['refuted', 'var(--err)'],
              ['open', 'var(--warn)'],
              ['anchor', 'var(--accent-2)'],
            ] as [tag, col]}
              <marker
                id={`arrow-${tag}`}
                viewBox="0 0 10 10"
                refX="8.5"
                refY="5"
                markerWidth="5.5"
                markerHeight="5.5"
                orient="auto-start-reverse"
              >
                <path d="M 0 1.5 L 9 5 L 0 8.5 z" fill={col} />
              </marker>
            {/each}
          </defs>

          <!-- Lane column headers -->
          {#each LANE_META as lane}
            <text x={lane.x} y={24} text-anchor="middle" class="lane-title">{lane.title}</text>
            <line x1={lane.x} y1={34} x2={lane.x} y2={layout.height - 12} class="lane-guide" />
          {/each}

          <!-- Edges -->
          {#each visibleEdges as e (e.id)}
            {@const d = edgePath(e, layout.byId)}
            {@const hi = isEdgeHighlighted(e)}
            {@const dimmed = (focusNodeId !== null || selectedEdgeId !== null) && !hi}
            {#if d}
              <g class="edge-g" class:dimmed>
                <!-- Wide invisible hit target for easy clicking -->
                <path
                  {d}
                  fill="none"
                  stroke="transparent"
                  stroke-width="12"
                  class="edge-hit"
                  role="button"
                  tabindex="0"
                  aria-label={`${e.kind} edge (${e.statusTag})`}
                  onclick={() => selectEdge(e.id)}
                  onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectEdge(e.id) } }}
                />
                <path
                  {d}
                  fill="none"
                  stroke={statusColor(e.statusTag)}
                  stroke-width={hi ? 2.6 : 1.5}
                  stroke-dasharray={e.statusTag === 'open' ? '5 4' : e.statusTag === 'refuted' ? '2 3' : undefined}
                  marker-end={`url(#arrow-${e.statusTag})`}
                  class="edge-line"
                />
              </g>
            {/if}
          {/each}

          <!-- Nodes -->
          {#each layout.positioned as n (n.id)}
            {@const sel = selectedNodeId === n.id}
            {@const connected =
              focusNodeId === null ||
              focusNodeId === n.id ||
              visibleEdges.some(e => (e.src === focusNodeId && e.dst === n.id) || (e.dst === focusNodeId && e.src === n.id))}
            <g
              class="node-g"
              class:selected={sel}
              class:unsound={!n.sound}
              class:dimmed={focusNodeId !== null && !connected}
              transform={`translate(${n.x - n.w / 2}, ${n.y - n.h / 2})`}
              role="button"
              tabindex="0"
              aria-label={`${n.kind} ${n.label}`}
              onclick={() => selectNode(n.id)}
              onmouseenter={() => { hoveredNodeId = n.id }}
              onmouseleave={() => { hoveredNodeId = null }}
              onkeydown={ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); selectNode(n.id) } }}
            >
              <rect width={n.w} height={n.h} rx="8" class="node-rect" data-kind={n.kind} />
              <circle cx="12" cy={n.h / 2} r="3.5" class="node-dot" fill={n.sound ? 'var(--ok)' : 'var(--err)'} />
              <text x="22" y={n.h / 2 + 4} class="node-label">
                {n.label.length > 20 ? n.label.slice(0, 19) + '…' : n.label}
              </text>
            </g>
          {/each}
        </svg>

        <div class="legend">
          <span><i class="swatch" style="background: var(--ok)"></i> ProvedBy (certified)</span>
          <span><i class="swatch" style="background: var(--err)"></i> Refuted (counterexample)</span>
          <span><i class="swatch" style="background: var(--warn)"></i> Open (differential tested)</span>
          <span><i class="swatch" style="background: var(--accent-2)"></i> Anchor (explicit assumption)</span>
        </div>
      </div>

      <!-- Inspector Panel -->
      <aside class="inspector" aria-label="Selection inspector">
        {#if selectedNode}
          <div class="insp-head">
            <span class="tag">{selectedNode.kind}</span>
            <span class="badge" class:ok={selectedNode.sound} class:err={!selectedNode.sound}>
              {selectedNode.sound ? 'Sound' : 'Refuted / Unsound'}
            </span>
          </div>
          <h3>{selectedNode.label}</h3>
          <dl class="kv">
            <dt>Merkle ID</dt>
            <dd class="mono">{selectedNode.shortId}…</dd>
            {#if selectedNode.implTag}
              <dt>Implementation</dt>
              <dd class="mono">{selectedNode.implTag}</dd>
            {/if}
            {#if selectedNode.blobFormat}
              <dt>Blob</dt>
              <dd class="mono">
                .{selectedNode.blobFormat}{selectedNode.gzipped ? '.gz' : ''}
                {#if selectedNode.byteLen} ({selectedNode.byteLen.toLocaleString()} B){/if}
              </dd>
            {/if}
            {#if selectedNode.logicalAnchors.length > 0}
              <dt>Logical Anchors</dt>
              <dd>{selectedNode.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
            {/if}
            {#if selectedNode.executionAnchors.length > 0}
              <dt>Execution Anchors</dt>
              <dd>{selectedNode.executionAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
            {/if}
          </dl>

          <h4>Connected Edges</h4>
          <ul class="edge-list">
            {#each allEdges.filter(e => e.src === selectedNode.id || e.dst === selectedNode.id) as ce}
              {@const isOut = ce.src === selectedNode.id}
              {@const other = nodeById.get(isOut ? ce.dst : ce.src)}
              <li>
                <button type="button" class="edge-btn" onclick={() => selectEdge(ce.id)}>
                  <span class="dot" style={`background:${statusColor(ce.statusTag)}`}></span>
                  <span class="mono">{isOut ? '→' : '←'} {ce.kind}</span>
                  <span class="peer">{other?.label ?? 'unknown'}</span>
                </button>
              </li>
            {/each}
          </ul>
        {:else if selectedEdge}
          <div class="insp-head">
            <span class="tag">{selectedEdge.kind}</span>
            <span class="badge" style={`color:${statusColor(selectedEdge.statusTag)}`}>
              {statusLabel(selectedEdge.statusTag)}
            </span>
          </div>
          <h3 class="edge-title">
            {nodeById.get(selectedEdge.src)?.label ?? selectedEdge.src.slice(0, 8)}
            →
            {nodeById.get(selectedEdge.dst)?.label ?? selectedEdge.dst.slice(0, 8)}
          </h3>
          <dl class="kv">
            <dt>Edge ID</dt>
            <dd class="mono">{selectedEdge.id.slice(0, 12)}…</dd>
            <dt>Status</dt>
            <dd>{statusLabel(selectedEdge.statusTag)} ({selectedEdge.sound ? 'valid under audit' : 'blocked by audit'})</dd>
            {#if 'certName' in selectedEdge.statusDetail && selectedEdge.statusDetail.certName}
              <dt>Certificate</dt>
              <dd class="mono">{selectedEdge.statusDetail.certName}</dd>
            {/if}
            {#if 'testsPassed' in selectedEdge.statusDetail}
              <dt>Tests Passed</dt>
              <dd class="mono">{selectedEdge.statusDetail.testsPassed}</dd>
            {/if}
            {#if 'note' in selectedEdge.statusDetail && selectedEdge.statusDetail.note}
              <dt>Note</dt>
              <dd>{selectedEdge.statusDetail.note}</dd>
            {/if}
            {#if selectedEdge.metrics}
              <dt>Metrics</dt>
              <dd class="mono">
                {Object.entries(selectedEdge.metrics).map(([k, v]) => `${k}=${v}`).join(', ')}
              </dd>
            {/if}
            {#if selectedEdge.logicalAnchors.length > 0}
              <dt>Logical Anchors</dt>
              <dd>{selectedEdge.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
            {/if}
            {#if selectedEdge.executionAnchors.length > 0}
              <dt>Execution Anchors</dt>
              <dd>{selectedEdge.executionAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
            {/if}
          </dl>
        {:else}
          <div class="insp-empty">
            <h3>Inspector</h3>
            <p>Select any node or edge in the graph to inspect its Merkle hash, proof certificate, counterexample, or minimal anchor cut.</p>
            <dl class="kv">
              <dt>Kernel Lock</dt>
              <dd class="mono">{data.kernelHash}</dd>
              <dt>Logical Anchors</dt>
              <dd>{data.audit.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
              <dt>Execution Anchors</dt>
              <dd>{data.audit.executionAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ')}</dd>
            </dl>
          </div>
        {/if}
      </aside>
    </div>
  </section>

  <!-- Benchmarks -->
  <section class="section">
    <h2>Benchmarks</h2>
    <div class="bench-grid">
      <div class="bench-card">
        <h3>Unison Module &amp; Kernel Hydration</h3>
        <p class="sub">Cold compilation vs. hydrating content-addressed <code>.tern</code> / <code>.dag.gz</code> snapshots into a fresh session (ms, log scale).</p>

        <div class="bar-row">
          <div class="bar-head">
            <span>Raw stdlib (4 modules)</span>
            <span class="mono">{data.benchmarks.unisonRawStdlib.coldMs} ms → {data.benchmarks.unisonRawStdlib.hydrateMs} ms <strong class="ok">{data.benchmarks.unisonRawStdlib.speedup}×</strong></span>
          </div>
          <div class="track"><div class="fill cold" style={`width:${logBar(data.benchmarks.unisonRawStdlib.coldMs, data.benchmarks.unisonCheckedNat.coldMs)}%`}></div></div>
          <div class="track"><div class="fill fast" style={`width:${logBar(data.benchmarks.unisonRawStdlib.hydrateMs, data.benchmarks.unisonCheckedNat.coldMs)}%`}></div></div>
        </div>

        <div class="bar-row">
          <div class="bar-head">
            <span>Checked lib/nat.disp (.dag.gz)</span>
            <span class="mono">{data.benchmarks.unisonCheckedNat.coldMs} ms → {data.benchmarks.unisonCheckedNat.hydrateMs} ms <strong class="ok">{data.benchmarks.unisonCheckedNat.speedup}×</strong></span>
          </div>
          <div class="track"><div class="fill cold" style="width:100%"></div></div>
          <div class="track"><div class="fill fast" style={`width:${logBar(data.benchmarks.unisonCheckedNat.hydrateMs, data.benchmarks.unisonCheckedNat.coldMs)}%`}></div></div>
        </div>

        <div class="bar-row">
          <div class="bar-head">
            <span>core/kernel.disp (check_module_eff)</span>
            <span class="mono">{data.benchmarks.kernelHydration.compileMs} ms → {data.benchmarks.kernelHydration.hydrateBlobMs} ms <strong class="ok">{data.benchmarks.kernelHydration.speedup}×</strong></span>
          </div>
          <div class="track"><div class="fill cold" style={`width:${logBar(data.benchmarks.kernelHydration.compileMs, data.benchmarks.unisonCheckedNat.coldMs)}%`}></div></div>
          <div class="track"><div class="fill fast" style={`width:${logBar(data.benchmarks.kernelHydration.hydrateBlobMs, data.benchmarks.unisonCheckedNat.coldMs)}%`}></div></div>
        </div>
      </div>

      <div class="bench-card">
        <h3>Evaluator Throughput</h3>
        <p class="sub">Nat.add(200, 200) · Nat.mul(25, 25) · reverse(40) across 4 live backends (ms, log scale).</p>

        {#each data.benchmarks.evaluators as ev}
          <div class="bar-row">
            <div class="bar-head">
              <span><strong>{ev.backend}</strong></span>
              <span class="mono">{ev.add200Ms} / {ev.mul25Ms} / {ev.rev40Ms} ms</span>
            </div>
            <div class="track">
              <div
                class="fill"
                class:fast={ev.backend.startsWith('rust-eager')}
                class:cold={ev.backend === 'eager-ts'}
                class:warn={ev.backend === 'naive-ts'}
                class:err={ev.backend === 'spacetime'}
                style={`width:${logBar(ev.mul25Ms, maxEvalMs)}%`}
              ></div>
            </div>
            <div class="ev-note">{ev.note}</div>
          </div>
        {/each}
      </div>
    </div>
  </section>

  <!-- Practical Readiness -->
  <section class="section">
    <h2>Practical Readiness</h2>
    <div class="ready-list">
      {#each READINESS as item}
        <div class="ready-row">
          <div class="ready-head">
            <strong>{item.area}</strong>
            <span class="state-pill" data-tone={item.tone}>{item.state}</span>
          </div>
          <p>{item.detail}</p>
        </div>
      {/each}
    </div>
  </section>
</div>

<style>
  .page { padding-block: 3rem 4rem; }
  .head { margin-bottom: 1.8rem; }
  h2 { margin-top: 0; margin-bottom: 0.35rem; }
  .sub { margin: 0 0 1rem; font-size: 0.9rem; color: var(--fg-muted); }
  .section { margin-top: 2.6rem; }
  .mono { font-family: var(--font-mono); font-size: 0.82rem; }
  .ok { color: var(--ok); }
  .err { color: var(--err); }

  /* KPI row */
  .kpis {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(13.5rem, 1fr));
    gap: 0.9rem;
  }
  .kpi {
    display: flex;
    flex-direction: column;
    gap: 0.25rem;
    padding: 0.95rem 1.1rem;
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
  }
  .kpi-label { font-size: 0.76rem; text-transform: uppercase; letter-spacing: 0.04em; color: var(--fg-faint); }
  .kpi-val { font-size: 1.1rem; font-weight: 600; color: var(--fg); }
  .kpi-sub { font-size: 0.8rem; color: var(--fg-muted); }

  /* Filter toolbar */
  .section-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: flex-end;
    gap: 0.8rem 1.2rem;
    margin-bottom: 1rem;
  }
  .filters { display: flex; flex-wrap: wrap; gap: 0.6rem; }
  .pill-group {
    display: inline-flex;
    flex-wrap: wrap;
    gap: 0.25rem;
    padding: 0.2rem;
    border: 1px solid var(--border);
    border-radius: 999px;
    background: var(--bg-panel);
  }
  .pill {
    border: none;
    background: transparent;
    color: var(--fg-muted);
    font: inherit;
    font-size: 0.78rem;
    padding: 0.28rem 0.65rem;
    border-radius: 999px;
    cursor: pointer;
    transition: background 0.14s ease, color 0.14s ease;
  }
  .pill:hover { color: var(--fg); background: var(--bg-panel-hover); }
  .pill.active { background: var(--bg-elev); color: var(--fg); font-weight: 600; box-shadow: 0 1px 2px rgba(0, 0, 0, 0.08); }

  /* Graph explorer */
  .explorer {
    display: grid;
    grid-template-columns: minmax(0, 1fr) 19rem;
    gap: 1rem;
    align-items: start;
  }
  @media (max-width: 900px) {
    .explorer { grid-template-columns: 1fr; }
  }
  .canvas-wrap {
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    padding: 0.9rem;
    overflow-x: auto;
  }
  .graph-svg { display: block; width: 100%; height: auto; min-width: 680px; }
  .lane-title {
    fill: var(--fg-faint);
    font-size: 11px;
    font-weight: 600;
    letter-spacing: 0.05em;
    text-transform: uppercase;
  }
  .lane-guide { stroke: var(--border); stroke-width: 1; stroke-dasharray: 3 5; }

  .edge-g { transition: opacity 0.15s ease; }
  .edge-g.dimmed { opacity: 0.16; }
  .edge-hit { cursor: pointer; }
  .edge-line { pointer-events: none; transition: stroke-width 0.15s ease; }

  .node-g { cursor: pointer; transition: opacity 0.15s ease; }
  .node-g.dimmed { opacity: 0.28; }
  .node-rect {
    fill: var(--bg-code);
    stroke: var(--border-strong);
    stroke-width: 1.2;
    transition: stroke 0.14s ease, fill 0.14s ease;
  }
  .node-g:hover .node-rect,
  .node-g.selected .node-rect {
    stroke: var(--accent);
    stroke-width: 2;
    fill: var(--bg-elev);
  }
  .node-g.unsound .node-rect { stroke: var(--err); }
  .node-label {
    fill: var(--fg);
    font-family: var(--font-mono);
    font-size: 11.5px;
    pointer-events: none;
  }

  .legend {
    display: flex;
    flex-wrap: wrap;
    gap: 0.9rem;
    margin-top: 0.7rem;
    padding-top: 0.65rem;
    border-top: 1px solid var(--border);
    font-size: 0.78rem;
    color: var(--fg-muted);
  }
  .swatch {
    display: inline-block;
    width: 10px;
    height: 10px;
    border-radius: 3px;
    vertical-align: -1px;
    margin-right: 4px;
  }

  /* Inspector */
  .inspector {
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    padding: 1rem 1.1rem;
  }
  .insp-head { display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.5rem; }
  .tag {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    padding: 0.15rem 0.5rem;
    border-radius: 999px;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    color: var(--fg-muted);
  }
  .badge { font-size: 0.78rem; font-weight: 600; }
  .inspector h3 { margin: 0.15rem 0 0.7rem; font-size: 1.02rem; word-break: break-word; }
  .inspector h4 { margin: 1rem 0 0.45rem; font-size: 0.78rem; text-transform: uppercase; letter-spacing: 0.04em; color: var(--fg-faint); }
  .insp-empty p { margin: 0 0 0.8rem; font-size: 0.86rem; color: var(--fg-muted); }

  .kv { display: grid; grid-template-columns: auto 1fr; gap: 0.35rem 0.75rem; margin: 0; font-size: 0.83rem; }
  .kv dt { color: var(--fg-faint); white-space: nowrap; }
  .kv dd { margin: 0; color: var(--fg); word-break: break-word; }

  .edge-list { list-style: none; padding: 0; margin: 0; display: flex; flex-direction: column; gap: 0.3rem; }
  .edge-btn {
    width: 100%;
    display: flex;
    align-items: center;
    gap: 0.45rem;
    padding: 0.35rem 0.55rem;
    border: 1px solid var(--border);
    border-radius: 7px;
    background: var(--bg-panel);
    color: var(--fg);
    font: inherit;
    font-size: 0.8rem;
    cursor: pointer;
    text-align: left;
  }
  .edge-btn:hover { border-color: var(--accent); background: var(--bg-panel-hover); }
  .edge-btn .mono { white-space: nowrap; flex-shrink: 0; }
  .dot { width: 8px; height: 8px; border-radius: 50%; flex-shrink: 0; }
  .peer { color: var(--fg-muted); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }

  /* Benchmarks */
  .bench-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(21rem, 1fr)); gap: 1rem; }
  .bench-card {
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    padding: 1.1rem 1.2rem;
  }
  .bench-card h3 { margin: 0 0 0.25rem; font-size: 1.02rem; }
  .bar-row { margin-top: 0.9rem; }
  .bar-head { display: flex; justify-content: space-between; gap: 0.6rem; font-size: 0.84rem; margin-bottom: 0.3rem; }
  .track {
    height: 9px;
    border-radius: 999px;
    background: var(--bg-panel);
    overflow: hidden;
    margin-bottom: 4px;
  }
  .fill { height: 100%; border-radius: 999px; }
  .fill.cold { background: var(--accent-2); }
  .fill.fast { background: var(--ok); }
  .fill.warn { background: var(--warn); }
  .fill.err { background: var(--err); }
  .ev-note { font-size: 0.76rem; color: var(--fg-faint); }

  /* Readiness */
  .ready-list {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(19rem, 1fr));
    gap: 0.85rem;
  }
  .ready-row {
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    padding: 0.95rem 1.05rem;
  }
  .ready-head { display: flex; justify-content: space-between; align-items: center; gap: 0.5rem; margin-bottom: 0.35rem; }
  .ready-row p { margin: 0; font-size: 0.86rem; color: var(--fg-muted); }
  .state-pill {
    font-size: 0.72rem;
    font-weight: 600;
    padding: 0.14rem 0.55rem;
    border-radius: 999px;
    border: 1px solid var(--border);
    background: var(--bg-panel);
  }
  .state-pill[data-tone='ok'] { color: var(--ok); border-color: color-mix(in oklab, var(--ok) 40%, var(--border)); }
  .state-pill[data-tone='warn'] { color: var(--warn); border-color: color-mix(in oklab, var(--warn) 40%, var(--border)); }
  .state-pill[data-tone='muted'] { color: var(--fg-faint); }
</style>
