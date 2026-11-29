<script lang="ts">
  // One interactive animation tile backed by the real Store + Trace + TreeCanvas.
  // Used both in the Multi-View grid and expanded in Single-View focus mode.
  import { untrack } from 'svelte'
  import TreeCanvas, { type CanvasApi, type ScrubState, type TreeLook } from './TreeCanvas.svelte'
  import { buildCaseTrace, type AnimCase } from './anim-cases.ts'
  import { Store, R_LEAF, R_STEM, R_K, R_S, R_F, R_BIND, RULE_GLYPH, type Id } from './store.ts'
  import { Trace } from './trace.ts'
  import { layoutScene, keyPath, K_POD, K_APP, K_LAM, type Scene, type VNode } from './layout.ts'
  import { stepGuide, stepDuration, firingFrame, firedPaths } from './guides.ts'
  import { reachOf } from './motion.ts'

  export type GlobalSignal =
    | { seq: number; kind: 'cmd'; cmd: 'next' | 'prev' | 'reset' | 'pingpong-fwd' | 'pingpong-rev' }
    | { seq: number; kind: 'scrub'; t: number }
    | { seq: number; kind: 'release-scrub' }

  interface Props {
    animCase: AnimCase
    look: TreeLook
    sk: boolean
    labels: boolean
    hideBuild: boolean
    speed: number
    globalSignal?: GlobalSignal | null
    compact?: boolean
    onInspect?: () => void
  }

  let {
    animCase,
    look,
    sk,
    labels,
    hideBuild,
    speed,
    globalSignal = null,
    compact = false,
    onInspect,
  }: Props = $props()

  const VAR_COLORS = ['#1971c2', '#e03131', '#9c36b5', '#2b8a3e', '#c2255c', '#0b7285', '#b35c00', '#5f3dc4']
  const RULE_NAME: Record<number, string> = {
    0: 'none',
    [R_LEAF]: 'R_LEAF',
    [R_STEM]: 'R_STEM',
    [R_K]: 'R_K',
    [R_S]: 'R_S',
    [R_F]: 'R_F',
    [R_BIND]: 'R_BIND',
  }

  let store = new Store()
  let trace = $state.raw<Trace | null>(null)
  let frame = $state(0)
  let version = $state(0)
  let open = new Set<Id>()
  let closed = new Set<Id>()
  let lastPods = new Set<Id>()
  let drawnFrame = -1
  let reach: Scene['reach'] = undefined

  let scene = $state.raw<Scene | null>(null)
  let animMs = $state(0)
  let animReverse = $state(false)
  let scrub = $state.raw<ScrubState | null>(null)
  let localScrubT = $state(0)
  let scrubBase = $state(0)
  let scrubTarget = $state(0)
  let hoverText = $state('')
  let lastAction = $state('')
  let canvas: CanvasApi | undefined

  const varIndex = new Map<string, number>()
  function varColor(name: string): string {
    let i = varIndex.get(name)
    if (i === undefined) {
      i = varIndex.size
      varIndex.set(name, i)
    }
    return VAR_COLORS[i % VAR_COLORS.length]
  }

  const effectiveHideBuild = $derived(animCase.defaultHideBuild === false ? false : hideBuild)
  const effectiveLabels = $derived(animCase.defaultLabels === false ? false : labels)

  function absorbForward(t: Trace, f: number): number {
    if (!effectiveHideBuild) return f
    while (f < t.last && t.folds(f)) f++
    return f
  }
  function absorbBackward(t: Trace, f: number): number {
    if (!effectiveHideBuild) return f
    while (f > 0 && t.folds(f)) f--
    return f
  }

  function readsSkFor(t: Trace, f: number): boolean {
    if (!sk) return false
    if (store.isBinder(t.frames[0])) return true
    if (t.end !== 'normal' || f !== t.last) return true
    return t.last === 0
  }

  function buildSceneFor(t: Trace, f: number, opts?: { wasPod?: Set<Id>; reach?: Scene['reach'] }): Scene {
    const root = t.frames[f]
    const foldRootData = f > 0 && f === t.last && t.end === 'normal'
    const sc = layoutScene(
      store,
      [root],
      { open, closed },
      {
        nextPath: t.nextPath(root),
        alsoNext: t.mode === 'parallel' ? t.readyPaths(root) : undefined,
        labels: effectiveLabels,
        sk: readsSkFor(t, f),
        foldData: effectiveLabels ? 40 : undefined,
        reads: t.readsFrom(f, 6),
        wasPod: opts?.wasPod,
        foldRootData,
      }
    )
    sc.reach = opts?.reach
    return sc
  }

  function computeReach(t: Trace): Scene['reach'] {
    const scenes: Scene[] = []
    for (let k = 0; k <= t.last; k++) scenes.push(buildSceneFor(t, k))
    return reachOf(scenes)
  }

  let scrubPairKey = ''
  let scrubBefore: Scene | null = null
  let scrubAfter: Scene | null = null

  function syncScrubEndpoints(from: number) {
    if (!trace) return
    if (from < trace.last) {
      scrubBase = from
      scrubTarget = absorbForward(trace, from + 1)
      localScrubT = 0
    } else if (from > 0) {
      scrubBase = absorbBackward(trace, from - 1)
      scrubTarget = from
      localScrubT = 1
    } else {
      scrubBase = 0
      scrubTarget = 0
      localScrubT = 0
    }
  }

  function loadCase(c: AnimCase) {
    const built = buildCaseTrace(c)
    store = built.store
    trace = built.trace
    open = new Set()
    closed = new Set()
    lastPods = new Set()
    varIndex.clear()
    frame = 0
    drawnFrame = -1
    scrub = null
    scrubPairKey = ''
    localScrubT = 0
    version++
    reach = computeReach(built.trace)
    drawFrame(0, 0)
    syncScrubEndpoints(0)
    lastAction = ''
  }

  function drawFrame(targetFrame: number, rawMs: number) {
    if (!trace) return
    const was = drawnFrame
    drawnFrame = targetFrame
    frame = targetFrame
    scrub = null
    const delta = was >= 0 ? targetFrame - was : 0
    const stepNearby = was >= 0 && delta !== 0 && Math.abs(delta) <= 4
    const sc = buildSceneFor(trace, targetFrame, {
      wasPod: stepNearby ? lastPods : undefined,
      reach,
    })
    lastPods = new Set(sc.nodes.filter((n) => n.kind === K_POD).map((n) => n.id))
    animReverse = false
    if (rawMs > 0 && stepNearby) {
      const gf = firingFrame(trace, was, targetFrame)
      sc.guide = stepGuide(store, trace, gf)
      animReverse = delta < 0
    }
    animMs = rawMs > 0 ? Math.round(rawMs / speed) : 0
    scene = sc
  }

  function stepForward(source = 'Next') {
    if (!trace || frame >= trace.last) return false
    const from = frame
    const to = absorbForward(trace, from + 1)
    const ms = stepDuration(store, trace, from, to, false)
    drawFrame(to, ms)
    scrubBase = from
    scrubTarget = to
    localScrubT = 1
    const gf = firingFrame(trace, from, to)
    lastAction = `${source}: ${from}→${to} · ${RULE_NAME[trace.rules[gf + 1]] ?? ''} · ${Math.round(ms / speed)}ms`
    return true
  }

  function stepBack(source = 'Prev') {
    if (!trace || frame <= 0) return false
    const from = frame
    const to = absorbBackward(trace, from - 1)
    const ms = stepDuration(store, trace, from, to, false)
    drawFrame(to, ms)
    scrubBase = to
    scrubTarget = from
    localScrubT = 0
    const gf = firingFrame(trace, from, to)
    lastAction = `${source} (rev): ${from}→${to} · ${RULE_NAME[trace.rules[gf + 1]] ?? ''} · ${Math.round(ms / speed)}ms`
    return true
  }

  function ensureScrubPair(): boolean {
    if (!trace || scrubTarget <= scrubBase) return false
    const key = `${animCase.id}:${version}:${scrubBase}:${scrubTarget}:${sk}:${effectiveLabels}:${open.size}:${closed.size}`
    if (key !== scrubPairKey || !scrubBefore || !scrubAfter) {
      scrubPairKey = key
      const b = buildSceneFor(trace, scrubBase, { reach })
      const bPods = new Set(b.nodes.filter((n) => n.kind === K_POD).map((n) => n.id))
      const a = buildSceneFor(trace, scrubTarget, { wasPod: bPods, reach })
      const gf = firingFrame(trace, scrubBase, scrubTarget)
      a.guide = stepGuide(store, trace, gf)
      scrubBefore = b
      scrubAfter = a
    }
    return true
  }

  function applyScrubT(t: number) {
    if (!trace) return
    if (scrubTarget <= scrubBase) syncScrubEndpoints(frame)
    if (!ensureScrubPair() || !scrubBefore || !scrubAfter) return
    localScrubT = t
    const ms = stepDuration(store, trace, scrubBase, scrubTarget, false)
    scrub = { before: scrubBefore, after: scrubAfter, t, ms }
    frame = t >= 0.5 ? scrubTarget : scrubBase
    drawnFrame = frame
  }

  function handleClick(n: VNode, onTag = false) {
    if (!trace) return
    if (scrub) {
      const landed = scrub.t >= 0.5 ? scrubTarget : scrubBase
      drawFrame(landed, 0)
    }
    if (onTag) {
      closed.add(n.id)
      open.delete(n.id)
      scrubPairKey = ''
      reach = computeReach(trace)
      drawFrame(frame, 260)
      lastAction = `Folded "${n.tag}"`
      return
    }
    if (n.kind === K_POD) {
      closed.delete(n.id)
      open.add(n.id)
      scrubPairKey = ''
      reach = computeReach(trace)
      drawFrame(frame, 260)
      lastAction = `Opened "${n.text}"`
      return
    }
    if (n.kind === K_APP || n.kind === K_LAM) {
      if (n.held) return
      const from = frame
      const path = keyPath(n.key)
      const def = trace.mode !== 'parallel' ? trace.nextPath(trace.frames[from]) : null
      if (def && def.length === path.length && def.every((v, i) => v === path[i])) {
        stepForward(`Click ${n.key}`)
        return
      }
      const end = trace.fireAt(from, path)
      if (end === from) return
      for (let i = 0; i < 64 && trace.step(); i++) {}
      version++
      scrubPairKey = ''
      reach = computeReach(trace)
      const to = end - from <= 1 ? absorbForward(trace, end) : from + 1
      const ms = stepDuration(store, trace, from, to, false)
      drawFrame(to, ms)
      scrubBase = from
      scrubTarget = to
      localScrubT = 1
      const gf = firingFrame(trace, from, to)
      lastAction = `Click ${n.key}: ${from}→${to} · ${RULE_NAME[trace.rules[gf + 1]] ?? ''} · ${Math.round(ms / speed)}ms`
    }
  }

  function handleHover(n: VNode | null, onTag = false) {
    if (!n) {
      hoverText = ''
      return
    }
    if (onTag) {
      hoverText = `${n.tag} · click to fold`
      return
    }
    const parts: string[] = [n.key]
    if (n.comb) parts.push(n.comb)
    if (n.kind === K_POD) parts.push(`"${n.text}" (${n.shape ?? '?'}) · click to open`)
    else if (n.rule) parts.push(`${RULE_GLYPH[n.rule] || n.rule} · click to fire`)
    else if (n.kind === K_LAM) parts.push(`{${n.text}}`)
    hoverText = parts.join(' · ')
  }

  // Load when case changes
  let loadedId = ''
  $effect(() => {
    const c = animCase
    if (c.id !== loadedId) {
      loadedId = c.id
      untrack(() => loadCase(c))
    }
  })

  // Refresh layout when view toggles change
  let prevSk: boolean | undefined
  let prevLabels: boolean | undefined
  let prevHide: boolean | undefined
  $effect(() => {
    const curSk = sk
    const curLabels = effectiveLabels
    const curHide = effectiveHideBuild
    if (prevSk !== undefined && (curSk !== prevSk || curLabels !== prevLabels || curHide !== prevHide)) {
      untrack(() => {
        if (!trace) return
        scrubPairKey = ''
        reach = computeReach(trace)
        if (scrub) applyScrubT(localScrubT)
        else {
          drawFrame(frame, 0)
          syncScrubEndpoints(frame)
        }
      })
    }
    prevSk = curSk
    prevLabels = curLabels
    prevHide = curHide
  })

  // Single serialized handler for global transport commands & global scrub (zero racing effects)
  let lastSigSeq = -1
  $effect(() => {
    const sig = globalSignal
    if (!sig || sig.seq === lastSigSeq) return
    lastSigSeq = sig.seq
    untrack(() => {
      if (!trace) return
      if (sig.kind === 'scrub') {
        applyScrubT(sig.t)
        return
      }
      if (sig.kind === 'release-scrub') {
        if (scrub && scrubTarget > scrubBase) {
          const toEnd = scrub.t >= 0.5
          const ms = stepDuration(store, trace, scrubBase, scrubTarget, false)
          drawnFrame = toEnd ? scrubBase : scrubTarget
          drawFrame(toEnd ? scrubTarget : scrubBase, ms)
          localScrubT = toEnd ? 1 : 0
        }
        return
      }
      const cmd = sig.cmd
      if (cmd === 'reset') {
        if (frame === 1 || (scrub && scrubBase === 0)) {
          const ms = stepDuration(store, trace, scrubTarget || 1, 0, false)
          drawnFrame = scrubTarget || frame
          drawFrame(0, ms)
          localScrubT = 0
        } else if (frame > 0) {
          drawFrame(0, 220)
          syncScrubEndpoints(0)
        }
      } else if (cmd === 'next') {
        if (scrub && scrubTarget > scrubBase) {
          // Seamlessly finish from current scrub position to scrubTarget
          const ms = stepDuration(store, trace, scrubBase, scrubTarget, false)
          drawnFrame = scrubBase
          drawFrame(scrubTarget, ms)
          localScrubT = 1
        } else if (frame < trace.last) stepForward('Next All')
      } else if (cmd === 'prev') {
        if (scrub && scrubTarget > scrubBase) {
          // Seamlessly reverse from current scrub position back to scrubBase
          const ms = stepDuration(store, trace, scrubTarget, scrubBase, false)
          drawnFrame = scrubTarget
          drawFrame(scrubBase, ms)
          localScrubT = 0
        } else if (frame > 0) stepBack('Prev All')
      } else if (cmd === 'pingpong-fwd') {
        if (trace.last === 0) return
        const lo = scrubTarget > scrubBase ? scrubBase : 0
        const hi = scrubTarget > scrubBase ? scrubTarget : absorbForward(trace, lo + 1)
        if (frame === hi && !scrub) return
        const ms = stepDuration(store, trace, lo, hi, false)
        drawnFrame = lo
        drawFrame(hi, ms)
        scrubBase = lo
        scrubTarget = hi
        localScrubT = 1
      } else if (cmd === 'pingpong-rev') {
        if (trace.last === 0) return
        const lo = scrubTarget > scrubBase ? scrubBase : 0
        const hi = scrubTarget > scrubBase ? scrubTarget : absorbForward(trace, lo + 1)
        if (frame === lo && !scrub) return
        const ms = stepDuration(store, trace, hi, lo, false)
        drawnFrame = hi
        drawFrame(lo, ms)
        scrubBase = lo
        scrubTarget = hi
        localScrubT = 0
      }
    })
  })

  const diag = $derived.by(() => {
    void version
    if (!trace || trace.last === 0) return null
    const lo = scrubTarget > scrubBase ? scrubBase : Math.min(frame, Math.max(0, trace.last - 1))
    const hi = scrubTarget > scrubBase ? scrubTarget : Math.min(trace.last, absorbForward(trace, lo + 1))
    if (hi <= lo) return null
    const gf = firingFrame(trace, lo, hi)
    const r = trace.rules[gf + 1]
    const ms = stepDuration(store, trace, lo, hi, false)
    const paths = firedPaths(trace, gf)
    const g = stepGuide(store, trace, gf)
    return {
      lo,
      hi,
      rule: RULE_NAME[r] ?? String(r),
      ms,
      paths: paths.map((p) => 'r0' + p.join('')).join(', ') || '—',
      moves: g?.moves ? [...g.moves.entries()].map(([to, from]) => `${from}→${to}`).join(', ') : '—',
      sinks: g?.sinks.map(([k, dst]) => `${k}:${dst}`).join(', ') || '—',
      knock: g?.knock?.map(([a, b]) => `${a}⚡${b}`).join(', ') || '—',
    }
  })
</script>

<article class="tile" class:compact>
  <header class="thead">
    <div class="tmeta">
      <span class="badge">{animCase.badge}</span>
      <span class="ttitle" title={animCase.note}>{animCase.title}</span>
      <span class="fnum">{frame}/{trace?.last ?? 0}</span>
    </div>
    <div class="tbtns">
      <button onclick={() => stepBack()} disabled={!trace || frame <= 0} title="Step back (reverse)">◀</button>
      <button class="go" onclick={() => stepForward()} disabled={!trace || frame >= trace.last} title="Step forward">▶</button>
      {#if compact && onInspect}
        <button onclick={onInspect} title="Open in single focus view">⤢</button>
      {:else}
        <button onclick={() => { drawFrame(0, 0); syncScrubEndpoints(0) }} title="Reset to frame 0">⏮</button>
        <button onclick={() => canvas?.fit()} title="Fit view">Fit</button>
      {/if}
    </div>
  </header>

  {#if !compact}
    <p class="tnote">{animCase.note}</p>
  {/if}

  <div class="tstage">
    <TreeCanvas
      {scene}
      {animMs}
      {animReverse}
      {scrub}
      {varColor}
      {look}
      falling={true}
      onHover={handleHover}
      onClick={(n, _, onTag) => handleClick(n, onTag)}
      api={(a) => (canvas = a)}
    />
    {#if hoverText}
      <div class="hpill">{hoverText}</div>
    {:else if !compact && lastAction}
      <div class="apill">{lastAction}</div>
    {/if}
  </div>

  {#if !compact}
    <footer class="tfoot">
      <div class="localscrub">
        <span class="sl">Scrub <code>t</code> ({scrubBase}→{scrubTarget})</span>
        <input
          type="range"
          min="0"
          max="1"
          step="0.005"
          value={localScrubT}
          disabled={!trace || trace.last === 0}
          oninput={(e) => applyScrubT(Number((e.target as HTMLInputElement).value))}
        />
        <code class="tv">{localScrubT.toFixed(2)}</code>
      </div>
      {#if diag}
        <div class="diag">
          <span><b>rule</b> {diag.rule}</span>
          <span><b>dur</b> {diag.ms}ms ({Math.round(diag.ms / speed)}ms)</span>
          <span><b>fired</b> <code>{diag.paths}</code></span>
          <span><b>moves</b> <code>{diag.moves}</code></span>
          <span><b>sinks</b> <code>{diag.sinks}</code></span>
          {#if diag.knock !== '—'}<span><b>knock</b> <code>{diag.knock}</code></span>{/if}
        </div>
      {:else}
        <div class="diag"><span>Static hover showcase (0 reduction steps).</span></div>
      {/if}
    </footer>
  {/if}
</article>

<style>
  .tile {
    display: flex;
    flex-direction: column;
    border: 1px solid var(--border);
    border-radius: 10px;
    background: var(--bg-code);
    overflow: hidden;
    min-height: 0;
  }
  .tile.compact {
    height: 310px;
  }
  .tile:not(.compact) {
    height: 100%;
    border: 0;
    border-radius: 0;
  }
  .thead {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.4rem;
    padding: 0.42rem 0.6rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg-code);
  }
  .tmeta {
    display: flex;
    align-items: center;
    gap: 0.42rem;
    min-width: 0;
  }
  .badge {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    min-width: 2rem;
    padding: 0.08rem 0.28rem;
    border-radius: 4px;
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.68rem;
    background: var(--bg);
    border: 1px solid var(--border);
    color: var(--accent);
    flex-shrink: 0;
  }
  .ttitle {
    font-size: 0.8rem;
    font-weight: 600;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .fnum {
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.68rem;
    color: var(--fg-muted);
    flex-shrink: 0;
  }
  .tbtns {
    display: inline-flex;
    gap: 0.25rem;
    flex-shrink: 0;
  }
  .tbtns button {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg);
    border-radius: 5px;
    padding: 0.14rem 0.42rem;
    font-size: 0.72rem;
    cursor: pointer;
  }
  .tbtns button:disabled {
    opacity: 0.35;
    cursor: default;
  }
  .tbtns button.go:not(:disabled) {
    border-color: color-mix(in oklab, var(--accent) 55%, var(--border));
    color: var(--accent);
  }
  .tnote {
    margin: 0;
    padding: 0.4rem 0.75rem;
    font-size: 0.78rem;
    color: var(--fg-muted);
    border-bottom: 1px solid var(--border);
  }
  .tstage {
    position: relative;
    flex: 1;
    min-height: 0;
    background: var(--bg);
  }
  .hpill,
  .apill {
    position: absolute;
    left: 0.5rem;
    bottom: 0.45rem;
    padding: 0.16rem 0.5rem;
    border-radius: 999px;
    font-size: 0.7rem;
    font-family: 'JetBrains Mono Variable', monospace;
    background: color-mix(in oklab, var(--bg-code) 92%, transparent);
    border: 1px solid var(--border);
    color: var(--fg);
    pointer-events: none;
    max-width: calc(100% - 1rem);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .apill {
    color: var(--fg-muted);
  }
  .tfoot {
    border-top: 1px solid var(--border);
    padding: 0.55rem 0.85rem;
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
    background: var(--bg-code);
  }
  .localscrub {
    display: flex;
    align-items: center;
    gap: 0.55rem;
  }
  .localscrub input {
    flex: 1;
    accent-color: var(--accent);
  }
  .sl {
    font-size: 0.74rem;
    color: var(--fg-muted);
  }
  .tv {
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.76rem;
    min-width: 2.4rem;
    text-align: right;
  }
  .diag {
    display: flex;
    flex-wrap: wrap;
    gap: 0.3rem 0.9rem;
    font-size: 0.73rem;
    color: var(--fg-muted);
  }
  .diag code {
    font-family: 'JetBrains Mono Variable', monospace;
    color: var(--fg);
  }
</style>
