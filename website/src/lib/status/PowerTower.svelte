<script lang="ts">
  import { browser } from '$app/environment'
  import { tick } from 'svelte'
  import {
    POWER_STRATA,
    HALTING_PROBES,
    type BoundMetric,
    type PowerStratum,
  } from './power-bounds'
  import {
    BOUNDS_AS_OF,
    credenceQuantile,
    densityCells,
    fmtCompact,
    getCredenceColumns,
    tierCdf,
  } from './credence'

  interface CheckerNodeLike {
    id: string
    shortId: string
    label: string
    sound: boolean
    logicalAnchors: string[]
    implTag?: string
    strength?: string
    powerTier?: string
    modelInterface?: string
    citation?: string
    summary?: string
  }

  let {
    checkerNodes,
    nodeById,
    selectedCheckerId = $bindable<string | null>(null),
    kernelHash = '',
    acyclic = true,
  }: {
    checkerNodes: CheckerNodeLike[]
    nodeById: Map<string, CheckerNodeLike>
    selectedCheckerId: string | null
    kernelHash?: string
    acyclic?: boolean
  } = $props()

  let activeMetric = $state<BoundMetric>('bb')
  let density = $state<'full' | 'compact'>('full')
  let showEquiv = $state(true)
  let showCone = $state(false)
  let activeProbeId = $state<string | null>(null)
  let edgesOn = $state({ encoded: true, relative: true, implication: true })

  // Map live GraphStore checkers by label for real hashes, citations, and anchor cuts
  const liveByLabel = $derived(new Map(checkerNodes.map(n => [n.label, n])))
  const rejectedCheckers = $derived(checkerNodes.filter(n => !n.sound))

  // Resolve current selection from parent `selectedCheckerId` (defaulting to H_FULL)
  type Selection =
    | { kind: 'disp'; id: string }
    | { kind: 'anchor'; prover: 'lean' | 'rocq'; rank: number; label: string }

  const selected = $derived.by<Selection>(() => {
    const live = selectedCheckerId ? nodeById.get(selectedCheckerId) : null
    if (live) {
      if (live.label === 'Lean 4') return { kind: 'anchor', prover: 'lean', rank: 8.5, label: 'Lean 4' }
      if (live.label === 'Rocq 9') return { kind: 'anchor', prover: 'rocq', rank: 8.5, label: 'Rocq 9' }
      if (live.label.startsWith('Lean 4 + ')) {
        const ax = live.label.slice('Lean 4 + '.length)
        const s = POWER_STRATA.find(x => x.ax === ax)
        if (s) return { kind: 'anchor', prover: 'lean', rank: s.rank, label: live.label }
      }
      if (live.label.startsWith('Rocq 9 + ')) {
        const ax = live.label.slice('Rocq 9 + '.length)
        const s = POWER_STRATA.find(x => x.ax === ax)
        if (s) return { kind: 'anchor', prover: 'rocq', rank: s.rank, label: live.label }
      }
      if (POWER_STRATA.some(x => x.id === live.label)) {
        return { kind: 'disp', id: live.label }
      }
    }
    return { kind: 'disp', id: 'H_FULL' }
  })

  function selectByLabel(label: string) {
    const found = liveByLabel.get(label)
    if (found) selectedCheckerId = found.id
  }

  const activeProbe = $derived(activeProbeId ? HALTING_PROBES.find(p => p.id === activeProbeId) ?? null : null)
  const activeProbeStratum = $derived(
    activeProbe ? POWER_STRATA.find(s => s.rank === activeProbe.unlocksAt) ?? null : null,
  )

  const metricHead = $derived(
    activeMetric === 'bb'
      ? 'BB(n) Bounds'
      : activeMetric === 'bblam'
        ? 'BB_λ(n) Bounds'
        : 'Busy Tree BT(n) Bounds',
  )

  function inTrustCone(s: PowerStratum): boolean {
    if (!showCone) return true
    if (selected.kind === 'disp') {
      const cur = POWER_STRATA.find(x => x.id === selected.id)
      if (!cur || cur.band === 'ceiling') return true
      if (cur.band === 'core' || cur.band === 'comp') return s.rank <= cur.rank || s.band === 'ceiling'
      return s.rank <= cur.rank
    }
    return s.rank <= selected.rank
  }

  function clickProbe(id: string) {
    activeProbeId = activeProbeId === id ? null : id
    if (activeProbeId) {
      const p = HALTING_PROBES.find(x => x.id === activeProbeId)
      const t = p ? POWER_STRATA.find(x => x.rank === p.unlocksAt) : null
      if (t) selectByLabel(t.id)
    }
  }

  // Dynamic SVG edge computation between rendered DOM nodes
  let stageEl: HTMLDivElement | undefined = $state()
  let svgViewBox = $state('0 0 1 1')
  interface EdgePath {
    d: string
    kind: 'encoded' | 'relative' | 'implication'
    opacity: number
    width: number
  }
  let svgPaths = $state<EdgePath[]>([])

  function recomputeEdges() {
    if (!browser || !stageEl) return
    const sRect = stageEl.getBoundingClientRect()
    if (sRect.width === 0 || sRect.height === 0) return

    const box = new Map<
      string,
      { cx: number; cy: number; top: number; bottom: number; left: number; right: number }
    >()
    stageEl.querySelectorAll<HTMLElement>('[data-nid]').forEach(el => {
      const r = el.getBoundingClientRect()
      box.set(el.dataset.nid!, {
        cx: r.left - sRect.left + r.width / 2,
        cy: r.top - sRect.top + r.height / 2,
        top: r.top - sRect.top,
        bottom: r.bottom - sRect.top,
        left: r.left - sRect.left,
        right: r.right - sRect.left,
      })
    })

    const next: EdgePath[] = []

    if (edgesOn.encoded) {
      for (let r = 1; r < 14; r++) {
        const a = box.get(`disp-${r}`)
        const b = box.get(`disp-${r + 1}`)
        if (a && b) {
          next.push({
            d: `M ${a.cx.toFixed(1)} ${a.top.toFixed(1)} L ${b.cx.toFixed(1)} ${(b.bottom + 2).toFixed(1)}`,
            kind: 'encoded',
            opacity: 0.75,
            width: 1.5,
          })
        }
      }
      const imp = box.get('disp-8')
      const lB = box.get('lean-bare')
      const rB = box.get('rocq-bare')
      if (imp && lB) {
        const x1 = imp.left + 20
        const y1 = imp.top
        const x2 = lB.cx
        const y2 = lB.bottom + 2
        const cy = (y1 + y2) / 2
        next.push({
          d: `M ${x1.toFixed(1)} ${y1.toFixed(1)} C ${x1.toFixed(1)} ${cy.toFixed(1)}, ${x2.toFixed(1)} ${cy.toFixed(1)}, ${x2.toFixed(1)} ${y2.toFixed(1)}`,
          kind: 'encoded',
          opacity: 0.9,
          width: 1.8,
        })
      }
      if (imp && rB) {
        const x1 = imp.right - 20
        const y1 = imp.top
        const x2 = rB.cx
        const y2 = rB.bottom + 2
        const cy = (y1 + y2) / 2
        next.push({
          d: `M ${x1.toFixed(1)} ${y1.toFixed(1)} C ${x1.toFixed(1)} ${cy.toFixed(1)}, ${x2.toFixed(1)} ${cy.toFixed(1)}, ${x2.toFixed(1)} ${y2.toFixed(1)}`,
          kind: 'encoded',
          opacity: 0.9,
          width: 1.8,
        })
      }
      const full = box.get('disp-4')
      if (full && lB) {
        const x1 = full.left
        const y1 = full.cy
        const x2 = lB.cx - 12
        const y2 = lB.bottom + 2
        next.push({
          d: `M ${x1.toFixed(1)} ${y1.toFixed(1)} C ${(x2 - 22).toFixed(1)} ${y1.toFixed(1)}, ${(x2 - 18).toFixed(1)} ${(y2 + 60).toFixed(1)}, ${x2.toFixed(1)} ${y2.toFixed(1)}`,
          kind: 'encoded',
          opacity: 0.48,
          width: 1.3,
        })
      }
      if (full && rB) {
        const x1 = full.right
        const y1 = full.cy
        const x2 = rB.cx + 12
        const y2 = rB.bottom + 2
        next.push({
          d: `M ${x1.toFixed(1)} ${y1.toFixed(1)} C ${(x2 + 22).toFixed(1)} ${y1.toFixed(1)}, ${(x2 + 18).toFixed(1)} ${(y2 + 60).toFixed(1)}, ${x2.toFixed(1)} ${y2.toFixed(1)}`,
          kind: 'encoded',
          opacity: 0.48,
          width: 1.3,
        })
      }
    }

    if (edgesOn.relative) {
      for (let r = 9; r <= 14; r++) {
        const d = box.get(`disp-${r}`)
        const l = box.get(`lean-${r}`)
        const q = box.get(`rocq-${r}`)
        if (d && l) {
          next.push({
            d: `M ${d.left.toFixed(1)} ${d.cy.toFixed(1)} L ${(l.right + 2).toFixed(1)} ${l.cy.toFixed(1)}`,
            kind: 'relative',
            opacity: 0.9,
            width: 1.5,
          })
        }
        if (d && q) {
          next.push({
            d: `M ${d.right.toFixed(1)} ${d.cy.toFixed(1)} L ${(q.left - 2).toFixed(1)} ${q.cy.toFixed(1)}`,
            kind: 'relative',
            opacity: 0.9,
            width: 1.5,
          })
        }
      }
    }

    if (edgesOn.implication) {
      const seq: (string | number)[] = ['bare', 9, 10, 11, 12, 13, 14]
      for (const side of ['lean', 'rocq']) {
        for (let i = 0; i < seq.length - 1; i++) {
          const a = box.get(`${side}-${seq[i]}`)
          const b = box.get(`${side}-${seq[i + 1]}`)
          if (a && b) {
            next.push({
              d: `M ${a.cx.toFixed(1)} ${a.top.toFixed(1)} L ${b.cx.toFixed(1)} ${(b.bottom + 2).toFixed(1)}`,
              kind: 'implication',
              opacity: 0.85,
              width: 1.5,
            })
          }
        }
      }
    }

    svgViewBox = `0 0 ${sRect.width.toFixed(1)} ${sRect.height.toFixed(1)}`
    svgPaths = next
  }

  $effect(() => {
    void density
    void showEquiv
    void activeMetric
    void activeProbeId
    void edgesOn.encoded
    void edgesOn.relative
    void edgesOn.implication
    if (!browser) return
    let raf = 0
    tick().then(() => {
      raf = requestAnimationFrame(recomputeEdges)
    })
    return () => cancelAnimationFrame(raf)
  })

  $effect(() => {
    if (!browser || !stageEl) return
    const ro = new ResizeObserver(() => requestAnimationFrame(recomputeEdges))
    ro.observe(stageEl)
    return () => ro.disconnect()
  })

  // Inspector data for selected node
  const inspStratum = $derived.by(() => {
    if (selected.kind === 'anchor') {
      return selected.rank === 8.5
        ? POWER_STRATA.find(x => x.band === 'ceiling')!
        : POWER_STRATA.find(x => x.rank === selected.rank)!
    }
    return POWER_STRATA.find(x => x.id === selected.id) ?? POWER_STRATA.find(x => x.id === 'H_FULL')!
  })

  const inspLive = $derived(
    selected.kind === 'anchor' ? liveByLabel.get(selected.label) ?? null : liveByLabel.get(selected.id) ?? null,
  )

  const liveAnchorCut = $derived.by(() => {
    if (!inspLive || inspLive.logicalAnchors.length === 0) return inspStratum.cut
    return '[' + inspLive.logicalAnchors.map(id => nodeById.get(id)?.label ?? id.slice(0, 8)).join(', ') + ']'
  })

  // Compact two-hump credence density preview for the selected tier & active metric
  const inspCredence = $derived.by(() => {
    const modelKey = activeMetric === 'bb' ? 'tm' : activeMetric === 'bt' ? 'bt' : 'blc'
    const col = getCredenceColumns('native').find(c => c.key === modelKey)
    if (!col) return null
    const sp = col.spec(inspStratum.spineRank)
    if (!sp) return null
    const c = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp.records, w: 0.5, k: 0 })
    const eOnly = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp.records, w: 1, k: 0 })
    const gOnly = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp.records, w: 0, k: 0 })
    const cells = densityCells(c, col.L, c.Ustar, 24)
    const cap = Math.max(1e-9, ...cells)
    return {
      L: col.L,
      Ustar: c.Ustar,
      earlyMed: credenceQuantile(eOnly, 0.5),
      golfMed: credenceQuantile(gOnly, 0.5),
      opacities: cells.map(v => (0.08 + 0.88 * Math.sqrt(v / cap)).toFixed(3)),
    }
  })
</script>

<!-- 4-column hairline scorecard matching /status View 01 -->
<section class="pt-kpis" aria-label="Trust Poset summary">
  <div class="pt-kpi">
    <div class="pt-kicker">Verified Power Ladder</div>
    <div class="pt-kpi-v">14 tiers</div>
    <div class="pt-kpi-sub">4 core · 4 comp. · 6 relative</div>
  </div>
  <div class="pt-kpi">
    <div class="pt-kicker">Pinned Core (H_FULL)</div>
    <div class="pt-kpi-v ok">14,584 DAG</div>
    <div class="pt-kpi-sub">M3_FULL: 73.2k BT · native ZF: 3,312 BT</div>
  </div>
  <div class="pt-kpi">
    <div class="pt-kicker">Gödel Ceiling</div>
    <div class="pt-kpi-v warn">H_IMPRED | κ_ω</div>
    <div class="pt-kpi-sub">Native Z₂: 3,368 BT · ZF: 3,162 BLC</div>
  </div>
  <div class="pt-kpi">
    <div class="pt-kicker">TM Horizon ({BOUNDS_AS_OF})</div>
    <div class="pt-kpi-v">BB ≤ 171 (ZF)</div>
    <div class="pt-kpi-sub">
      NF ≤ 159 · ZFC+I3 ≤ 276
      {#if kernelHash}· <span class="mono">{kernelHash.slice(0, 8)}</span>{/if}
      · <span class={acyclic ? 'ok' : 'err'}>{acyclic ? 'ACYCLIC' : 'CYCLE'}</span>
    </div>
  </div>
</section>

<!-- Unified editorial HUD -->
<section class="pt-hud" aria-label="Power Tower controls">
  <div class="pt-hud-row">
    <div class="pt-hud-group">
      <span class="pt-kicker">Bounds</span>
      <div class="pt-seg" role="tablist" aria-label="Busy horizon model">
        <button type="button" class="pt-seg-b" class:active={activeMetric === 'bb'} onclick={() => (activeMetric = 'bb')}>
          <span class="mono">BB(n)</span> <span class="pt-seg-sub">Turing</span>
        </button>
        <button type="button" class="pt-seg-b" class:active={activeMetric === 'bt'} onclick={() => (activeMetric = 'bt')}>
          <span class="mono">BT(n)</span> <span class="pt-seg-sub">Busy Tree</span>
        </button>
        <button type="button" class="pt-seg-b" class:active={activeMetric === 'bblam'} onclick={() => (activeMetric = 'bblam')}>
          <span class="mono">BB_λ(n)</span> <span class="pt-seg-sub">Lambda</span>
        </button>
      </div>

      <div class="pt-seg">
        <button type="button" class="pt-seg-b" class:active={density === 'full'} onclick={() => (density = 'full')}>Expanded</button>
        <button type="button" class="pt-seg-b" class:active={density === 'compact'} onclick={() => (density = 'compact')}>Compact</button>
      </div>
    </div>

    <div class="pt-hud-group">
      <button type="button" class="pt-pill" class:on={edgesOn.encoded} onclick={() => (edgesOn.encoded = !edgesOn.encoded)}>
        <i class="pt-sw ok-sw"></i>Encoded
      </button>
      <button type="button" class="pt-pill" class:on={edgesOn.relative} onclick={() => (edgesOn.relative = !edgesOn.relative)}>
        <i class="pt-sw rel-sw"></i>Relative
      </button>
      <button type="button" class="pt-pill" class:on={edgesOn.implication} onclick={() => (edgesOn.implication = !edgesOn.implication)}>
        <i class="pt-sw imp-sw"></i>Implication
      </button>
      <button type="button" class="pt-pill" class:on={showEquiv} onclick={() => (showEquiv = !showEquiv)}>
        Equiv. peers (≃)
      </button>
      <button type="button" class="pt-pill" class:on={showCone} onclick={() => (showCone = !showCone)}>
        Trust cone
      </button>
    </div>
  </div>

  <div class="pt-hud-row">
    <div style="width:100%">
      <div class="pt-probe-hd">
        <span class="pt-kicker">Test a Terminating Program — snaps a halting-threshold line across the poset</span>
        {#if activeProbe}
          <button type="button" class="pt-clear" onclick={() => (activeProbeId = null)}>Clear cut</button>
        {/if}
      </div>
      <div class="pt-probe-chips">
        {#each HALTING_PROBES as p (p.id)}
          <button
            type="button"
            class="pt-probe-b"
            class:active={activeProbeId === p.id}
            onclick={() => clickProbe(p.id)}
          >
            {p.label}
          </button>
        {/each}
      </div>
      {#if activeProbe && activeProbeStratum}
        <div class="pt-probe-explain">
          <strong>{activeProbe.label}</strong> first becomes provably halting at
          <span class="mono bold">{activeProbeStratum.id}</span> ({activeProbeStratum.cut}).
          <span class="muted">{activeProbe.why}</span>
        </div>
      {/if}
    </div>
  </div>

  <div class="pt-geom-strip">
    <strong>Proof geometry vs. BB shadow:</strong> Each tier adds a clean structural law (W-types, universe reflection,
    embeddings) whose relative soundness proof is a short compositional translation — not a chaotic Busy Beaver oracle.
    The <span class="mono">BB(n)</span> / <span class="mono">BT(n)</span> numbers are <strong>best-known upper bounds</strong>
    on each tier's smallest undecided bug-hunter (code-golfing shrinks the integer, e.g. ZF
    <span class="mono">7,910 → 171</span> and disp <span class="mono">BT</span> <span class="mono">223×–566×</span>, without changing proof power).
  </div>
</section>

<!-- Main 2-column Poset + Sticky Inspector -->
<section class="pt-workspace">
  <div class="pt-poset-pane">
    <div class="pt-lane-heads">
      <div class="pt-lh">
        <span class="pt-kicker">Lean 4 Lane</span>
        <span class="pt-lh-sub">Independent prover</span>
      </div>
      <div class="pt-lh c">
        <span class="pt-kicker">Disp Kernel Stack · Equiconsistency Bands (≃) · {metricHead}</span>
        <span class="pt-lh-sub">↑ Stronger proof power · Horizontal band = equivalent strength (incomparable software trust)</span>
      </div>
      <div class="pt-lh r">
        <span class="pt-kicker">Rocq 9 Lane</span>
        <span class="pt-lh-sub">Independent prover</span>
      </div>
    </div>

    <div class="pt-stage" bind:this={stageEl}>
      <svg class="pt-svg" viewBox={svgViewBox} aria-hidden="true">
        <defs>
          <marker id="pt-e-ok" viewBox="0 0 8 8" refX="6.5" refY="4" markerWidth="5" markerHeight="5" orient="auto-start-reverse">
            <path d="M1 1.5 L6.5 4 L1 6.5 Z" fill="var(--ok)" />
          </marker>
          <marker id="pt-e-rel" viewBox="0 0 8 8" refX="6.5" refY="4" markerWidth="5" markerHeight="5" orient="auto-start-reverse">
            <path d="M1 1.5 L6.5 4 L1 6.5 Z" fill="#0ea5e9" />
          </marker>
          <marker id="pt-e-imp" viewBox="0 0 8 8" refX="6.5" refY="4" markerWidth="5" markerHeight="5" orient="auto-start-reverse">
            <path d="M1 1.5 L6.5 4 L1 6.5 Z" fill="var(--warn)" />
          </marker>
        </defs>
        {#each svgPaths as ep}
          <path
            d={ep.d}
            fill="none"
            stroke={ep.kind === 'encoded' ? 'var(--ok)' : ep.kind === 'relative' ? '#0ea5e9' : 'var(--warn)'}
            stroke-width={ep.width}
            stroke-opacity={ep.opacity}
            stroke-dasharray={ep.kind === 'relative' ? '4 3' : ep.kind === 'implication' ? '2 3' : undefined}
            marker-end={ep.kind === 'encoded' ? 'url(#pt-e-ok)' : ep.kind === 'relative' ? 'url(#pt-e-rel)' : 'url(#pt-e-imp)'}
          />
        {/each}
      </svg>

      <div class="pt-strata" class:compact={density === 'compact'}>
        {#each POWER_STRATA as s (s.id)}
          {#if s.band === 'ceiling'}
            {@const selL = selected.kind === 'anchor' && selected.prover === 'lean' && selected.rank === 8.5}
            {@const selR = selected.kind === 'anchor' && selected.prover === 'rocq' && selected.rank === 8.5}
            <div class="pt-stratum ceiling-row" class:dim={!inTrustCone(s)}>
              <div class="pt-slot">
                <button
                  type="button"
                  class="pt-anc bare"
                  class:sel={selL}
                  data-nid="lean-bare"
                  onclick={() => selectByLabel('Lean 4')}
                >
                  <span class="pt-anc-t">Lean 4</span>
                  <span class="pt-anc-s">Bare · 0 axioms</span>
                </button>
              </div>
              <div class="pt-ceil-mid">
                <div class="pt-ceil-t">━━ GÖDEL CEILING OF BARE PROVERS ━━</div>
                <div class="pt-ceil-d">
                  <span class="mono">Lean 4 ∥ Rocq 9</span> sit at equivalent strength (<span class="mono">≃ ZFC + &#123;Iₙ&#125;</span>),
                  independent in trust. Below: 0 extra axioms · Above: Gödel 2 requires <span class="mono">+ ax</span>.
                </div>
              </div>
              <div class="pt-slot">
                <button
                  type="button"
                  class="pt-anc bare"
                  class:sel={selR}
                  data-nid="rocq-bare"
                  onclick={() => selectByLabel('Rocq 9')}
                >
                  <span class="pt-anc-t">Rocq 9</span>
                  <span class="pt-anc-s">Bare · 0 axioms</span>
                </button>
              </div>
            </div>
          {:else}
            {@const m = s[activeMetric]}
            {@const selD = selected.kind === 'disp' && selected.id === s.id}
            {@const selL = selected.kind === 'anchor' && selected.prover === 'lean' && selected.rank === s.rank}
            {@const selR = selected.kind === 'anchor' && selected.prover === 'rocq' && selected.rank === s.rank}
            {@const isBlind = activeProbe !== null && s.rank < activeProbe.unlocksAt}
            {@const isUnlock = activeProbe !== null && s.rank === activeProbe.unlocksAt}
            {@const isPass = activeProbe !== null && s.rank > activeProbe.unlocksAt}

            <div class="pt-stratum" class:dim={isBlind || !inTrustCone(s)} class:unlock-hit={isUnlock}>
              <div class="pt-slot">
                {#if s.band === 'rel' && s.ax}
                  <button
                    type="button"
                    class="pt-anc"
                    class:sel={selL}
                    data-nid={`lean-${s.rank}`}
                    onclick={() => selectByLabel(`Lean 4 + ${s.ax}`)}
                  >
                    <span class="pt-anc-t">Lean 4 + {s.ax}</span>
                    {#if density === 'full'}<span class="pt-anc-s">Relative model</span>{/if}
                  </button>
                {:else if s.rank === 8}
                  <span class="pt-side-lbl">↗ reduces<br />0 axioms</span>
                {:else if s.rank === 4}
                  <span class="pt-side-lbl">↗ core proof<br />check_eff_sound</span>
                {/if}
              </div>

              <div class="pt-slot">
                <button
                  type="button"
                  class={`pt-dnode ${s.band}`}
                  class:sel={selD}
                  data-nid={`disp-${s.rank}`}
                  onclick={() => selectByLabel(s.id)}
                >
                  <div class="pt-dn-r1">
                    <span class="pt-dn-l">
                      <span class="pt-rnk">#{s.rank}</span>
                      <span class="pt-did">{s.id}</span>
                      {#if s.workhorse}<span class="pt-tag-wh">Workhorse</span>{/if}
                      {#if isUnlock}
                        <span class="pt-pbadge u">UNLOCKS ✓</span>
                      {:else if isPass}
                        <span class="pt-pbadge p">PROVES ✓</span>
                      {:else if isBlind}
                        <span class="pt-pbadge f">BLIND</span>
                      {/if}
                    </span>
                    <span class="pt-bpill">{m.short}</span>
                  </div>
                  {#if density === 'full'}
                    <div class="pt-dn-r2">
                      <span>{s.unlockShort}</span>
                      <span class="mono" style="font-size:0.68rem">{s.handler}</span>
                    </div>
                  {/if}
                  {#if showEquiv && density === 'full' && s.equiv.length > 0}
                    <div class="pt-eq-row">
                      <span class="pt-eq-sym">≃</span>
                      {#each s.equiv as eq}
                        <span class="pt-eq-p">{eq}</span>
                      {/each}
                    </div>
                  {/if}
                </button>
              </div>

              <div class="pt-slot">
                {#if s.band === 'rel' && s.ax}
                  <button
                    type="button"
                    class="pt-anc"
                    class:sel={selR}
                    data-nid={`rocq-${s.rank}`}
                    onclick={() => selectByLabel(`Rocq 9 + ${s.ax}`)}
                  >
                    <span class="pt-anc-t">Rocq 9 + {s.ax}</span>
                    {#if density === 'full'}<span class="pt-anc-s">Relative model</span>{/if}
                  </button>
                {:else if s.rank === 8}
                  <span class="pt-side-lbl">↖ reduces<br />0 axioms</span>
                {:else if s.rank === 4}
                  <span class="pt-side-lbl">↖ core proof<br />check_eff_sound</span>
                {/if}
              </div>
            </div>

            {#if activeProbe && s.rank === activeProbe.unlocksAt}
              <div class="pt-threshold-cut" role="separator">
                <span>▲ PROVES {activeProbe.label} HALTS (above)</span>
                <span>▼ BLIND TO {activeProbe.label} (below)</span>
              </div>
            {/if}
          {/if}
        {/each}
      </div>
    </div>

    <div class="pt-legend">
      <span class="pt-leg-i"><i class="pt-sw ok-sw"></i>Encoded in bare Lean 4 / Rocq 9 (0 axioms)</span>
      <span class="pt-leg-i"><i class="pt-sw rel-sw"></i>Relative soundness (model interface)</span>
      <span class="pt-leg-i"><i class="pt-sw imp-sw"></i>Literature axiom strengthening</span>
      <span class="pt-leg-i"><i class="pt-leg-band"></i>Horizontal band = equivalent proof power (≃)</span>
    </div>
  </div>

  <!-- Sticky Inspector Pane -->
  <aside class="pt-insp" aria-label="Selected node inspector">
    {#if selected.kind === 'anchor'}
      {@const other = selected.prover === 'lean' ? 'Rocq 9' : 'Lean 4'}
      {@const isBare = selected.rank === 8.5}
      <div class="pt-insp-hd">
        <div>
          <h3 class="pt-insp-h">{selected.label}</h3>
          <div class="pt-insp-sub">
            {isBare ? 'Root trust anchor · 0 extra axioms' : `Explicit model hypothesis: ${inspStratum.axFull}`}
          </div>
        </div>
        <span class="pt-insp-badge anc">Prover Anchor</span>
      </div>
      <div class="pt-insp-sec">
        <span class="pt-kicker">Why this is a Poset (not a 1D chain)</span>
        <p class="pt-insp-p">
          <strong>{selected.label}</strong> and <strong>{isBare ? other : `${other} + ${inspStratum.ax}`}</strong> sit in
          the same horizontal equiconsistency stratum (≃), yet are <strong>incomparable software trust roots</strong>.
          Every Disp tier at or below this band is independently verified by both.
        </p>
      </div>
      <div class="pt-insp-sec">
        <span class="pt-kicker">Equiconsistency band (≃)</span>
        <div class="pt-eq-row flat">
          <span class="pt-eq-sym">≃</span>
          {#each inspStratum.equiv as eq}
            <span class="pt-eq-p">{eq}</span>
          {/each}
        </div>
      </div>
      <div class="pt-insp-sec">
        <span class="pt-kicker">Busy Horizon Bounds at this Stratum</span>
        <div class="pt-bb-grid">
          <div class="pt-bbc" class:on={activeMetric === 'bb'}>
            <div class="pt-bbk">BB(n) · Turing</div>
            <div class="pt-bbv">{inspStratum.bb.val}</div>
            <div class="pt-bbn">{inspStratum.bb.note}</div>
          </div>
          <div class="pt-bbc" class:on={activeMetric === 'bt'}>
            <div class="pt-bbk">BT(n) · Busy Tree</div>
            <div class="pt-bbv">{inspStratum.bt.val}</div>
            <div class="pt-bbn">{inspStratum.bt.note}</div>
          </div>
          <div class="pt-bbc" class:on={activeMetric === 'bblam'}>
            <div class="pt-bbk">BB_λ(n) · Lambda</div>
            <div class="pt-bbv">{inspStratum.bblam.val}</div>
            <div class="pt-bbn">{inspStratum.bblam.note}</div>
          </div>
        </div>
        {#if inspCredence}
          <div class="pt-cred-wrap" title="Two-hump log-axis credence density (w = 0.5, k = 0) between frontier L and verified bound U*">
            <div class="pt-cred-strip" aria-hidden="true">
              {#each inspCredence.opacities as op}
                <span class="pt-cred-cell" style={`opacity:${op}`}></span>
              {/each}
            </div>
            <div class="pt-cred-cap mono">
              <span>[{inspCredence.L} .. {fmtCompact(inspCredence.Ustar)}]</span>
              <span>early ≈{fmtCompact(inspCredence.earlyMed)} · golf ≈{fmtCompact(inspCredence.golfMed)}</span>
            </div>
          </div>
        {/if}
      </div>
      <div class="pt-insp-sec">
        <span class="pt-kicker">Minimal Logical Anchor Cut</span>
        <div class="pt-cut-box">
          <div class="pt-cut-row"><span class="muted">Anchor</span><strong>{selected.label}</strong></div>
          {#if inspLive}
            <div class="pt-cut-row"><span class="muted">Graph node</span><span>{inspLive.shortId}…</span></div>
          {/if}
          <div class="pt-cut-row">
            <span class="muted">Certifies</span>
            <span>{isBare ? 'H_PURE .. H_IMPRED (0 axioms)' : `${inspStratum.id} (mod ${inspStratum.model})`}</span>
          </div>
        </div>
      </div>
    {:else}
      <div class="pt-insp-hd">
        <div>
          <h3 class="pt-insp-h">{inspStratum.id}</h3>
          <div class="pt-insp-sub">
            Tier {inspStratum.rank}/14 · {inspStratum.nick}
            {#if inspLive}· <span class="mono">{inspLive.shortId}…</span>{/if}
          </div>
        </div>
        <span class={`pt-insp-badge ${inspStratum.band}`}>{inspStratum.bandLabel}</span>
      </div>

      <div class="pt-insp-sec">
        <span class="pt-kicker">Proof Geometry (structured law, not a BB dump)</span>
        <p class="pt-insp-p">{inspStratum.geometry}</p>
      </div>

      <div class="pt-insp-sec">
        <span class="pt-kicker">Equivalent-power systems at this stratum (≃)</span>
        <div class="pt-eq-row flat">
          <span class="pt-eq-sym">≃</span>
          {#each inspStratum.equiv as eq}
            <span class="pt-eq-p">{eq}</span>
          {/each}
          {#if inspStratum.band === 'rel' && inspStratum.ax}
            <span class="pt-eq-p">Lean 4 + {inspStratum.ax}</span>
            <span class="pt-eq-p">Rocq 9 + {inspStratum.ax}</span>
          {/if}
        </div>
      </div>

      <div class="pt-two-box">
        <div class="pt-mbox okb">
          <div class="pt-kicker ok">Unlocks</div>
          <div class="pt-mv">{inspStratum.unlockShort}</div>
          <div class="pt-md">{inspStratum.unlockDesc}</div>
        </div>
        <div class="pt-mbox errb">
          <div class="pt-kicker err">Still blind to</div>
          <div class="pt-mv">{inspStratum.blindShort}</div>
          <div class="pt-md">{inspStratum.blindDesc}</div>
        </div>
      </div>

      <div class="pt-insp-sec">
        <span class="pt-kicker">Best-known Busy Horizon bounds (upper bounds)</span>
        <div class="pt-bb-grid">
          <div class="pt-bbc" class:on={activeMetric === 'bb'}>
            <div class="pt-bbk">BB(n) · Turing</div>
            <div class="pt-bbv">{inspStratum.bb.val}</div>
            <div class="pt-bbn">{inspStratum.bb.note}</div>
          </div>
          <div class="pt-bbc" class:on={activeMetric === 'bt'}>
            <div class="pt-bbk">BT(n) · Busy Tree</div>
            <div class="pt-bbv">{inspStratum.bt.val}</div>
            <div class="pt-bbn">{inspStratum.bt.note}</div>
          </div>
          <div class="pt-bbc" class:on={activeMetric === 'bblam'}>
            <div class="pt-bbk">BB_λ(n) · Lambda</div>
            <div class="pt-bbv">{inspStratum.bblam.val}</div>
            <div class="pt-bbn">{inspStratum.bblam.note}</div>
          </div>
        </div>
        {#if inspCredence}
          <div class="pt-cred-wrap" title="Two-hump log-axis credence density (w = 0.5, k = 0) between frontier L and verified bound U*">
            <div class="pt-cred-strip" aria-hidden="true">
              {#each inspCredence.opacities as op}
                <span class="pt-cred-cell" style={`opacity:${op}`}></span>
              {/each}
            </div>
            <div class="pt-cred-cap mono">
              <span>[{inspCredence.L} .. {fmtCompact(inspCredence.Ustar)}]</span>
              <span>early ≈{fmtCompact(inspCredence.earlyMed)} · golf ≈{fmtCompact(inspCredence.golfMed)}</span>
            </div>
          </div>
        {/if}
      </div>

      <div class="pt-insp-sec">
        <span class="pt-kicker">Minimal Logical Anchor Cut &amp; Handler</span>
        <div class="pt-cut-box">
          <div class="pt-cut-row"><span class="muted">Handler</span><strong>{inspStratum.handler}</strong></div>
          <div class="pt-cut-row"><span class="muted">Anchor cut</span><strong>{liveAnchorCut}</strong></div>
          <div class="pt-cut-row">
            <span class="muted">Proof</span>
            <span>{inspLive?.modelInterface ? `${inspLive.modelInterface} (${inspStratum.model})` : inspStratum.model}</span>
          </div>
        </div>
        <div class="muted" style="font-size:0.74rem;margin-top:2px">{inspStratum.status}</div>
        {#if inspLive?.citation}
          <div class="muted" style="font-size:0.71rem">Ref: {inspLive.citation}</div>
        {/if}
      </div>
    {/if}
  </aside>
</section>

{#if rejectedCheckers.length > 0}
  <section class="pt-refuted-panel" aria-label="Refuted counterexample checkers">
    <div class="pt-ref-hd">
      <span class="pt-kicker err">Refuted / Counterexample Checkers ({rejectedCheckers.length} caught · excluded from sound poset)</span>
    </div>
    <div class="pt-ref-grid">
      {#each rejectedCheckers as rc (rc.id)}
        <button
          type="button"
          class="pt-ref-chip"
          onclick={() => (selectedCheckerId = rc.id)}
        >
          <span class="mono err bold">{rc.label}</span>
          <span class="mono muted">{rc.shortId}… · refuted</span>
        </button>
      {/each}
    </div>
  </section>
{/if}

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .bold { font-weight: 600; }
  .ok { color: var(--ok); }
  .warn { color: var(--warn); }
  .err { color: var(--err); }
  .pt-kicker {
    font-family: var(--font-mono);
    font-size: 0.65rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }
  button { font: inherit; color: inherit; background: none; border: none; padding: 0; cursor: pointer; }

  /* 4-column editorial KPI strip */
  .pt-kpis {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    border-top: 1px solid var(--border-strong);
    border-bottom: 1px solid var(--border-strong);
    margin-bottom: 0.85rem;
  }
  .pt-kpi { padding: 0.6rem 0.85rem; border-right: 1px solid var(--border); }
  .pt-kpi:last-child { border-right: none; }
  .pt-kpi-v {
    font-family: var(--font-mono);
    font-size: 1.18rem;
    font-weight: 650;
    letter-spacing: -0.03em;
    margin: 0.12rem 0;
  }
  .pt-kpi-sub { font-size: 0.72rem; color: var(--fg-muted); }

  /* Unified HUD */
  .pt-hud {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    border-radius: 6px;
    margin-bottom: 0.85rem;
  }
  .pt-hud-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem 0.85rem;
    padding: 0.55rem 0.8rem;
    border-bottom: 1px solid var(--border);
  }
  .pt-hud-group { display: flex; flex-wrap: wrap; align-items: center; gap: 0.4rem; }
  .pt-seg {
    display: inline-flex;
    border: 1px solid var(--border-strong);
    border-radius: 5px;
    overflow: hidden;
    background: var(--bg-panel);
  }
  .pt-seg-b {
    padding: 0.22rem 0.6rem;
    font-size: 0.75rem;
    font-weight: 500;
    color: var(--fg-muted);
    border-right: 1px solid var(--border);
    display: inline-flex;
    align-items: center;
    gap: 0.28rem;
  }
  .pt-seg-b:last-child { border-right: none; }
  .pt-seg-b.active { background: var(--bg-elev); color: var(--fg); font-weight: 650; }
  .pt-seg-sub { font-size: 0.66rem; opacity: 0.7; font-weight: 400; }

  .pt-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    font-size: 0.72rem;
    padding: 0.2rem 0.55rem;
    border-radius: 4px;
    border: 1px solid var(--border);
    color: var(--fg-muted);
  }
  .pt-pill:hover { color: var(--fg); border-color: var(--accent); }
  .pt-pill.on {
    background: color-mix(in srgb, var(--accent) 13%, transparent);
    border-color: color-mix(in srgb, var(--accent) 55%, transparent);
    color: var(--fg);
    font-weight: 600;
  }
  .pt-sw { width: 13px; height: 0; border-top: 2px solid var(--ok); display: inline-block; }
  .pt-sw.rel-sw { border-top-style: dashed; border-top-color: #0ea5e9; }
  .pt-sw.imp-sw { border-top-style: dotted; border-top-color: var(--warn); }

  .pt-probe-hd { display: flex; align-items: center; justify-content: space-between; gap: 0.5rem; margin-bottom: 0.35rem; }
  .pt-clear { font-size: 0.72rem; color: var(--fg-muted); text-decoration: underline; }
  .pt-probe-chips { display: flex; flex-wrap: wrap; gap: 0.35rem; }
  .pt-probe-b {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    padding: 0.2rem 0.55rem;
    border-radius: 4px;
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg);
  }
  .pt-probe-b:hover { border-color: var(--accent); }
  .pt-probe-b.active { background: var(--accent); border-color: var(--accent); color: #fff; font-weight: 650; }
  .pt-probe-explain {
    margin-top: 0.45rem;
    padding: 0.45rem 0.65rem;
    border-left: 3px solid var(--ok);
    background: color-mix(in srgb, var(--ok) 9%, transparent);
    font-size: 0.76rem;
  }
  .pt-geom-strip {
    padding: 0.45rem 0.8rem;
    background: var(--bg-panel);
    font-size: 0.74rem;
    color: var(--fg-muted);
    line-height: 1.44;
  }
  .pt-geom-strip strong { color: var(--fg); }

  /* Workspace 2-column grid */
  .pt-workspace {
    display: grid;
    grid-template-columns: minmax(0, 1.52fr) minmax(300px, 0.86fr);
    gap: 0.85rem;
    align-items: start;
    margin-bottom: 0.9rem;
  }
  .pt-poset-pane, .pt-insp {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    border-radius: 6px;
    padding: 0.75rem 0.85rem;
  }
  .pt-insp { position: sticky; top: 3.4rem; display: flex; flex-direction: column; gap: 0.7rem; }

  .pt-lane-heads {
    display: grid;
    grid-template-columns: 108px minmax(0, 1fr) 108px;
    gap: 18px;
    padding: 0 4px 0.45rem;
    border-bottom: 1px solid var(--border);
    margin-bottom: 0.5rem;
    align-items: end;
  }
  .pt-lh { display: flex; flex-direction: column; gap: 1px; }
  .pt-lh.c { text-align: center; }
  .pt-lh.r { text-align: right; }
  .pt-lh-sub { font-size: 0.66rem; color: var(--fg-faint); }

  .pt-stage { position: relative; }
  .pt-svg { position: absolute; inset: 0; width: 100%; height: 100%; pointer-events: none; z-index: 1; overflow: visible; }
  .pt-strata { position: relative; z-index: 2; display: flex; flex-direction: column; gap: 5px; }
  .pt-strata.compact { gap: 3px; }

  .pt-stratum {
    display: grid;
    grid-template-columns: 108px minmax(0, 1fr) 108px;
    gap: 18px;
    align-items: center;
    padding: 4px 6px;
    border-radius: 6px;
    border: 1px solid transparent;
    background: var(--bg-panel);
    transition: opacity 0.14s, border-color 0.14s, background 0.14s;
  }
  .pt-stratum.ceiling-row {
    border: 1.5px dashed var(--warn);
    background: color-mix(in srgb, var(--warn) 11%, var(--bg-elev));
    padding: 7px 8px;
    margin: 4px 0;
  }
  .pt-stratum.dim { opacity: 0.35; }
  .pt-stratum.unlock-hit {
    border-color: var(--ok);
    background: color-mix(in srgb, var(--ok) 12%, var(--bg-elev));
  }

  .pt-threshold-cut {
    margin: 3px 0;
    padding: 4px 10px;
    border-radius: 5px;
    border: 1.5px solid var(--ok);
    background: color-mix(in srgb, var(--ok) 13%, var(--bg-elev));
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    gap: 6px;
    font-family: var(--font-mono);
    font-size: 0.68rem;
    font-weight: 700;
    color: var(--ok);
  }

  .pt-slot { display: flex; align-items: center; justify-content: center; min-width: 0; }
  .pt-anc {
    width: 100%;
    padding: 5px 6px;
    border-radius: 5px;
    border: 1px dashed color-mix(in srgb, #8b5cf6 62%, transparent);
    background: var(--bg-elev);
    text-align: center;
    display: flex;
    flex-direction: column;
    align-items: center;
    gap: 1px;
  }
  .pt-anc.bare {
    border: 1.5px solid var(--ok);
    background: color-mix(in srgb, var(--ok) 11%, var(--bg-elev));
    padding: 6px 6px;
  }
  .pt-anc:hover { border-color: var(--accent); }
  .pt-anc.sel { border-style: solid; border-color: var(--accent); box-shadow: 0 0 0 2px color-mix(in srgb, var(--accent) 24%, transparent); }
  .pt-anc-t { font-family: var(--font-mono); font-size: 0.7rem; font-weight: 700; line-height: 1.15; }
  .pt-anc-s { font-size: 0.62rem; color: var(--fg-muted); line-height: 1.15; }

  .pt-dnode {
    width: 100%;
    text-align: left;
    padding: 6px 9px;
    border-radius: 5px;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    display: flex;
    flex-direction: column;
    gap: 2.5px;
  }
  .pt-strata.compact .pt-dnode { padding: 4px 8px; gap: 1px; }
  .pt-dnode.core { border-left: 3px solid var(--ok); }
  .pt-dnode.comp { border-left: 3px solid #0ea5e9; }
  .pt-dnode.rel { border-left: 3px dashed var(--warn); }
  .pt-dnode:hover { border-color: var(--accent); }
  .pt-dnode.sel {
    border-color: var(--accent);
    background: color-mix(in srgb, var(--accent) 9%, var(--bg-elev));
    box-shadow: 0 0 0 2px color-mix(in srgb, var(--accent) 22%, transparent);
  }
  .pt-dn-r1 { display: flex; align-items: center; justify-content: space-between; gap: 6px; flex-wrap: wrap; }
  .pt-dn-l { display: inline-flex; align-items: center; gap: 5px; flex-wrap: wrap; }
  .pt-rnk { font-family: var(--font-mono); font-size: 0.66rem; font-weight: 700; color: var(--fg-faint); }
  .pt-did { font-family: var(--font-mono); font-size: 0.78rem; font-weight: 700; }
  .pt-tag-wh {
    font-family: var(--font-mono);
    font-size: 0.58rem;
    font-weight: 700;
    text-transform: uppercase;
    padding: 1px 4.5px;
    border-radius: 3px;
    background: var(--accent);
    color: #fff;
  }
  .pt-pbadge { font-family: var(--font-mono); font-size: 0.58rem; font-weight: 700; padding: 1px 4.5px; border-radius: 3px; }
  .pt-pbadge.u { background: var(--ok); color: #fff; }
  .pt-pbadge.p { background: color-mix(in srgb, var(--ok) 18%, transparent); color: var(--ok); }
  .pt-pbadge.f { background: color-mix(in srgb, var(--err) 14%, transparent); color: var(--err); }

  .pt-bpill {
    font-family: var(--font-mono);
    font-size: 0.67rem;
    font-weight: 600;
    padding: 1px 5.5px;
    border-radius: 4px;
    background: var(--bg-code);
    border: 1px solid var(--border);
    white-space: nowrap;
  }
  .pt-dn-r2 { display: flex; align-items: baseline; justify-content: space-between; gap: 8px; flex-wrap: wrap; font-size: 0.73rem; color: var(--fg-muted); }
  .pt-eq-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 4px;
    margin-top: 2px;
    padding-top: 3.5px;
    border-top: 1px dotted var(--border);
  }
  .pt-eq-row.flat { border-top: none; padding-top: 0; margin-top: 0; }
  .pt-eq-sym { font-family: var(--font-mono); font-size: 0.68rem; font-weight: 700; color: var(--accent); }
  .pt-eq-p { font-family: var(--font-mono); font-size: 0.64rem; padding: 0.5px 4.5px; border-radius: 3px; background: var(--bg-panel); color: var(--fg-muted); }
  .pt-side-lbl { font-family: var(--font-mono); font-size: 0.61rem; color: var(--fg-faint); text-align: center; line-height: 1.25; }
  .pt-ceil-mid { text-align: center; }
  .pt-ceil-t { font-family: var(--font-mono); font-size: 0.71rem; font-weight: 700; letter-spacing: 0.05em; color: var(--warn); }
  .pt-ceil-d { font-size: 0.73rem; margin-top: 2px; }

  .pt-legend {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px 14px;
    margin-top: 0.65rem;
    padding-top: 0.55rem;
    border-top: 1px solid var(--border);
    font-size: 0.7rem;
    color: var(--fg-muted);
  }
  .pt-leg-i { display: inline-flex; align-items: center; gap: 5px; }
  .pt-leg-band { width: 13px; height: 9px; border-radius: 2px; background: var(--bg-panel); border: 1px solid var(--border-strong); display: inline-block; }

  /* Inspector */
  .pt-insp-hd { display: flex; align-items: flex-start; justify-content: space-between; gap: 8px; padding-bottom: 0.55rem; border-bottom: 1px solid var(--border); }
  .pt-insp-h { margin: 0; font-family: var(--font-mono); font-size: 1rem; font-weight: 700; }
  .pt-insp-sub { font-size: 0.76rem; color: var(--fg-muted); margin-top: 2px; }
  .pt-insp-badge { font-family: var(--font-mono); font-size: 0.62rem; font-weight: 700; padding: 2px 6px; border-radius: 4px; text-transform: uppercase; white-space: nowrap; }
  .pt-insp-badge.core { background: color-mix(in srgb, var(--ok) 15%, transparent); color: var(--ok); }
  .pt-insp-badge.comp { background: color-mix(in srgb, #0ea5e9 15%, transparent); color: #0ea5e9; }
  .pt-insp-badge.rel { background: color-mix(in srgb, var(--warn) 16%, transparent); color: var(--warn); }
  .pt-insp-badge.anc { background: color-mix(in srgb, #8b5cf6 15%, transparent); color: #8b5cf6; }
  .pt-insp-sec { display: flex; flex-direction: column; gap: 4px; }
  .pt-insp-p { margin: 0; font-size: 0.78rem; line-height: 1.5; }

  .pt-two-box { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 7px; }
  .pt-mbox { padding: 7px 8px; border-radius: 5px; background: var(--bg-panel); border: 1px solid var(--border); }
  .pt-mbox.okb { border-left: 2.5px solid var(--ok); }
  .pt-mbox.errb { border-left: 2.5px solid var(--err); }
  .pt-mv { font-size: 0.76rem; font-weight: 600; margin-top: 2px; }
  .pt-md { font-size: 0.7rem; color: var(--fg-muted); margin-top: 2px; }

  .pt-bb-grid { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 6px; }
  .pt-bbc { padding: 6px 7px; border-radius: 5px; border: 1px solid var(--border); background: var(--bg-code); }
  .pt-bbc.on { border-color: var(--accent); background: color-mix(in srgb, var(--accent) 10%, var(--bg-code)); }
  .pt-bbk { font-family: var(--font-mono); font-size: 0.63rem; font-weight: 700; color: var(--accent); }
  .pt-bbv { font-family: var(--font-mono); font-size: 0.7rem; font-weight: 700; margin-top: 2px; }
  .pt-bbn { font-size: 0.66rem; color: var(--fg-muted); margin-top: 2px; line-height: 1.32; }
  .pt-cred-wrap { margin-top: 6px; padding: 5px 7px; border-radius: 5px; border: 1px solid var(--border); background: var(--bg-panel); }
  .pt-cred-strip { display: grid; grid-template-columns: repeat(24, 1fr); height: 8px; border-radius: 2px; overflow: hidden; background: var(--bg-code); }
  .pt-cred-cell { background: var(--accent); display: block; height: 100%; }
  .pt-cred-cap { display: flex; justify-content: space-between; font-size: 0.65rem; color: var(--fg-muted); margin-top: 4px; }

  .pt-cut-box {
    padding: 7px 8px;
    border-radius: 5px;
    background: var(--bg-code);
    border: 1px solid var(--border);
    font-family: var(--font-mono);
    font-size: 0.7rem;
    display: flex;
    flex-direction: column;
    gap: 3px;
  }
  .pt-cut-row { display: flex; justify-content: space-between; gap: 8px; flex-wrap: wrap; }

  /* Refuted counterexample panel */
  .pt-refuted-panel {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    border-radius: 6px;
    padding: 0.65rem 0.85rem;
    margin-bottom: 0.9rem;
  }
  .pt-ref-hd { margin-bottom: 0.45rem; }
  .pt-ref-grid { display: flex; flex-wrap: wrap; gap: 0.45rem; }
  .pt-ref-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.45rem;
    padding: 0.3rem 0.6rem;
    border-radius: 4px;
    border: 1px dashed color-mix(in srgb, var(--err) 55%, transparent);
    background: color-mix(in srgb, var(--err) 7%, transparent);
    font-size: 0.72rem;
  }
  .pt-ref-chip:hover { border-color: var(--err); }

  @media (max-width: 960px) {
    .pt-workspace { grid-template-columns: minmax(0, 1fr); }
    .pt-insp { position: static; }
  }
  @media (max-width: 760px) {
    .pt-kpis { grid-template-columns: repeat(2, minmax(0, 1fr)); }
    .pt-kpi:nth-child(2n) { border-right: none; }
    .pt-kpi:nth-child(-n+2) { border-bottom: 1px solid var(--border); }
  }
  @media (max-width: 620px) {
    .pt-lane-heads, .pt-stratum { grid-template-columns: 74px minmax(0, 1fr) 74px; gap: 8px; }
    .pt-anc-t { font-size: 0.6rem; }
    .pt-anc-s { display: none; }
    .pt-two-box, .pt-bb-grid { grid-template-columns: minmax(0, 1fr); }
  }
</style>
