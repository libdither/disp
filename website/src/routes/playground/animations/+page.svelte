<script lang="ts">
  // Interactive animation & hover dev workbench: inspect every reduction,
  // binder rewrite, hover preview, click-to-fire parity, reverse playback,
  // and continuous t in [0, 1] scrubbing on the real TreeCanvas.
  import { onDestroy, untrack } from 'svelte'
  import TreeCanvas, { type CanvasApi, type ScrubState, type TreeLook } from '$lib/playground/TreeCanvas.svelte'
  import { ANIM_CASES, buildCaseTrace, type AnimCase, type CaseGroup } from '$lib/playground/anim-cases.ts'
  import { Store, R_LEAF, R_STEM, R_K, R_S, R_F, R_BIND, RULE_GLYPH, type Id } from '$lib/playground/store.ts'
  import { Trace } from '$lib/playground/trace.ts'
  import { layoutScene, keyPath, K_POD, K_APP, K_LAM, type Scene, type VNode } from '$lib/playground/layout.ts'
  import { stepGuide, stepDuration, firingFrame, firedPaths } from '$lib/playground/guides.ts'
  import { reachOf } from '$lib/playground/motion.ts'

  const LOOKS: TreeLook[] = ['tree', 'bold', 'moss', 'garden', 'quiet', 'ink']
  const SPEEDS = [0.15, 0.35, 0.5, 1, 2]
  const GROUPS: CaseGroup[] = ['Tree rules', 'Triage (F)', 'Binders', 'Multi-step & modes']
  const VAR_COLORS = ['#1971c2', '#e03131', '#9c36b5', '#2b8a3e', '#c2255c', '#0b7285', '#b35c00', '#5f3dc4']
  const RULE_NAME: Record<number, string> = {
    0: 'none',
    [R_LEAF]: 'R_LEAF (build stem)',
    [R_STEM]: 'R_STEM (build fork)',
    [R_K]: 'R_K (drop right)',
    [R_S]: 'R_S (distribute)',
    [R_F]: 'R_F (triage)',
    [R_BIND]: 'R_BIND (binder)',
  }

  let caseId = $state(ANIM_CASES[8].id) // default to f-leaf (triage)
  let look = $state<TreeLook>('tree')
  let sk = $state(true)
  let labels = $state(true)
  let hideBuild = $state(true)
  let speed = $state(1)

  let store = new Store()
  let trace = $state.raw<Trace | null>(null)
  let frame = $state(0)
  let version = $state(0)
  let open = new Set<Id>()
  let closed = new Set<Id>()
  let lastPods = new Set<Id>()
  let drawnFrame = -1

  let scene = $state.raw<Scene | null>(null)
  let animMs = $state(0)
  let animReverse = $state(false)
  let scrub = $state.raw<ScrubState | null>(null)
  let scrubT = $state(0)
  let scrubBase = $state(0) // starting frame of the scrubbed transition [scrubBase -> scrubTarget]
  let scrubTarget = $state(0)

  let pingPong = $state(false)
  let playingAll = $state(false)
  let hoverText = $state('')
  let lastAction = $state('Ready — hover any node, click a redex, use Prev/Next, or drag the t slider')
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

  const currentCase = $derived(ANIM_CASES.find((c) => c.id === caseId) ?? ANIM_CASES[0])

  function absorbForward(t: Trace, f: number): number {
    if (!hideBuild) return f
    while (f < t.last && t.folds(f)) f++
    return f
  }
  function absorbBackward(t: Trace, f: number): number {
    if (!hideBuild) return f
    while (f > 0 && t.folds(f)) f--
    return f
  }

  function readsSkFor(t: Trace, f: number): boolean {
    if (!sk) return false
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
        labels,
        sk: readsSkFor(t, f),
        foldData: labels ? 40 : undefined,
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
    for (let k = 0; k <= t.last; k++) {
      scenes.push(buildSceneFor(t, k))
    }
    return reachOf(scenes)
  }

  let reach: Scene['reach'] = undefined

  function loadCase(c: AnimCase) {
    stopLoops()
    const built = buildCaseTrace(c)
    store = built.store
    trace = built.trace
    open = new Set()
    closed = new Set()
    lastPods = new Set()
    varIndex.clear()
    hideBuild = c.defaultHideBuild ?? true
    labels = c.defaultLabels ?? true
    frame = 0
    drawnFrame = -1
    scrub = null
    scrubT = 0
    version++
    reach = computeReach(built.trace)
    drawFrame(0, 0)
    syncScrubEndpoints(0)
    lastAction = `Loaded "${c.title}" (${built.trace.last} raw step${built.trace.last === 1 ? '' : 's'})`
  }

  function syncScrubEndpoints(from: number) {
    if (!trace) return
    if (from < trace.last) {
      scrubBase = from
      scrubTarget = absorbForward(trace, from + 1)
      scrubT = 0
    } else if (from > 0) {
      scrubBase = absorbBackward(trace, from - 1)
      scrubTarget = from
      scrubT = 1
    } else {
      scrubBase = 0
      scrubTarget = 0
      scrubT = 0
    }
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

  function stepForward(source = 'Next button') {
    if (!trace || frame >= trace.last) return false
    const from = frame
    const to = absorbForward(trace, from + 1)
    const ms = stepDuration(store, trace, from, to, false)
    drawFrame(to, ms)
    scrubBase = from
    scrubTarget = to
    scrubT = 1
    const gf = firingFrame(trace, from, to)
    lastAction = `${source}: frame ${from} → ${to} · ${RULE_NAME[trace.rules[gf + 1]] ?? trace.rules[gf + 1]} · ${Math.round(ms / speed)}ms`
    return true
  }

  function stepBack(source = 'Prev button') {
    if (!trace || frame <= 0) return false
    const from = frame
    const to = absorbBackward(trace, from - 1)
    const ms = stepDuration(store, trace, from, to, false)
    drawFrame(to, ms)
    scrubBase = to
    scrubTarget = from
    scrubT = 0
    const gf = firingFrame(trace, from, to)
    lastAction = `${source} (reverse): frame ${from} → ${to} · ${RULE_NAME[trace.rules[gf + 1]] ?? trace.rules[gf + 1]} · ${Math.round(ms / speed)}ms`
    return true
  }

  function resetToStart() {
    if (!trace) return
    stopLoops()
    drawFrame(0, 0)
    syncScrubEndpoints(0)
    lastAction = 'Reset to frame 0'
  }

  // Click handler mirrors Inspector.svelte's unified path 1:1
  function handleClick(n: VNode, onTag = false) {
    if (!trace) return
    stopLoops()
    if (scrub) {
      // Settle scrub onto whichever endpoint we are resting on before interacting
      const landed = scrub.t >= 0.5 ? scrubTarget : scrubBase
      drawFrame(landed, 0)
    }
    if (onTag) {
      closed.add(n.id)
      open.delete(n.id)
      reach = computeReach(trace)
      drawFrame(frame, 260)
      lastAction = `Folded "${n.tag}"`
      return
    }
    if (n.kind === K_POD) {
      closed.delete(n.id)
      open.add(n.id)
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
        stepForward(`Clicked next redex (${n.key})`)
        return
      }
      const end = trace.fireAt(from, path)
      if (end === from) return
      for (let i = 0; i < 64 && trace.step(); i++) {}
      version++
      reach = computeReach(trace)
      const to = end - from <= 1 ? absorbForward(trace, end) : from + 1
      const ms = stepDuration(store, trace, from, to, false)
      drawFrame(to, ms)
      scrubBase = from
      scrubTarget = to
      scrubT = 1
      const gf = firingFrame(trace, from, to)
      lastAction = `Clicked out-of-order redex (${n.key}): frame ${from} → ${to} · ${RULE_NAME[trace.rules[gf + 1]] ?? ''} · ${Math.round(ms / speed)}ms`
    }
  }

  function handleHover(n: VNode | null, onTag = false) {
    if (!n) {
      hoverText = ''
      return
    }
    if (onTag) {
      hoverText = `${n.tag} · click tag to fold`
      return
    }
    const parts: string[] = [n.key]
    if (n.comb) parts.push(`comb=${n.comb}`)
    if (n.kind === K_POD) parts.push(`pod "${n.text}" (${n.shape ?? '?'}) · click to open`)
    else if (n.rule) parts.push(`rule=${RULE_GLYPH[n.rule] || n.rule} · click to fire`)
    else if (n.kind === K_APP) parts.push('app (waiting)')
    else if (n.kind === K_LAM) parts.push(`binder {${n.text}}`)
    hoverText = parts.join(' · ')
  }

  // ---- continuous scrub -----------------------------------------------------
  let scrubPairKey = ''
  let scrubBefore: Scene | null = null
  let scrubAfter: Scene | null = null

  function ensureScrubPair(): boolean {
    if (!trace || scrubTarget <= scrubBase) return false
    const key = `${caseId}:${version}:${scrubBase}:${scrubTarget}:${sk}:${labels}:${open.size}:${closed.size}`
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

  function onScrubInput(t: number) {
    stopLoops()
    if (!trace) return
    if (scrubTarget <= scrubBase) syncScrubEndpoints(frame)
    if (!ensureScrubPair() || !scrubBefore || !scrubAfter) return
    scrubT = t
    const ms = stepDuration(store, trace, scrubBase, scrubTarget, false)
    scrub = { before: scrubBefore, after: scrubAfter, t, ms }
    frame = t >= 0.5 ? scrubTarget : scrubBase
    drawnFrame = frame
    lastAction = `Scrubbing frame ${scrubBase} → ${scrubTarget} at t = ${t.toFixed(2)}`
  }

  // ---- ping-pong & play-all loops ------------------------------------------
  let loopTimer: ReturnType<typeof setTimeout> | undefined
  function stopLoops() {
    clearTimeout(loopTimer)
    pingPong = false
    playingAll = false
  }
  onDestroy(() => clearTimeout(loopTimer))

  function togglePingPong() {
    if (!trace || trace.last === 0) return
    if (pingPong) {
      stopLoops()
      return
    }
    stopLoops()
    pingPong = true
    if (scrub) drawFrame(scrubBase, 0)
    const lo = scrubTarget > scrubBase ? scrubBase : frame < trace.last ? frame : Math.max(0, frame - 1)
    const hi = scrubTarget > scrubBase ? scrubTarget : absorbForward(trace, lo + 1)
    const tickLoop = () => {
      if (!pingPong || !trace) return
      const goingFwd = frame <= lo
      const to = goingFwd ? hi : lo
      const ms = stepDuration(store, trace, frame, to, false)
      drawFrame(to, ms)
      scrubBase = lo
      scrubTarget = hi
      scrubT = goingFwd ? 1 : 0
      lastAction = `Ping-pong ${goingFwd ? 'forward' : 'reverse'}: ${lo} ${goingFwd ? '→' : '←'} ${hi} (${Math.round(ms / speed)}ms)`
      loopTimer = setTimeout(tickLoop, Math.round(ms / speed) + 420)
    }
    tickLoop()
  }

  function togglePlayAll() {
    if (!trace || trace.last === 0) return
    if (playingAll) {
      stopLoops()
      return
    }
    stopLoops()
    playingAll = true
    if (frame >= trace.last) drawFrame(0, 0)
    const tickAll = () => {
      if (!playingAll || !trace) return
      if (frame >= trace.last) {
        playingAll = false
        return
      }
      const from = frame
      const to = absorbForward(trace, from + 1)
      const ms = stepDuration(store, trace, from, to, false)
      drawFrame(to, ms)
      scrubBase = from
      scrubTarget = to
      scrubT = 1
      loopTimer = setTimeout(tickAll, Math.round(ms / speed) + 280)
    }
    tickAll()
  }

  // Refresh scene when toggles change
  function refreshView() {
    if (!trace) return
    stopLoops()
    scrubPairKey = ''
    reach = computeReach(trace)
    if (scrub) {
      onScrubInput(scrubT)
    } else {
      drawFrame(frame, 0)
      syncScrubEndpoints(frame)
    }
  }

  // Diagnostics for the active transition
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
      gf,
      rule: RULE_NAME[r] ?? String(r),
      ms,
      paths: paths.map((p) => 'r0' + p.join('')).join(', ') || '—',
      moves: g?.moves ? [...g.moves.entries()].map(([to, from]) => `${from}→${to}`).join(', ') : '—',
      sinks: g?.sinks.map(([k, dst]) => `${k}:${dst}`).join(', ') || '—',
      knock: g?.knock?.map(([a, b]) => `${a}⚡${b}`).join(', ') || '—',
    }
  })

  function onKey(e: KeyboardEvent) {
    if ((e.target as HTMLElement)?.tagName === 'INPUT') return
    if (e.key === 'ArrowRight') {
      e.preventDefault()
      stopLoops()
      stepForward('ArrowRight')
    } else if (e.key === 'ArrowLeft') {
      e.preventDefault()
      stopLoops()
      stepBack('ArrowLeft')
    } else if (e.key === ' ') {
      e.preventDefault()
      togglePingPong()
    } else if (e.key === '[' || e.key === ']') {
      e.preventDefault()
      const idx = ANIM_CASES.findIndex((c) => c.id === caseId)
      const next = ANIM_CASES[(idx + (e.key === ']' ? 1 : ANIM_CASES.length - 1)) % ANIM_CASES.length]
      caseId = next.id
    }
  }

  $effect(() => {
    const c = currentCase
    untrack(() => loadCase(c))
  })
</script>

<svelte:window onkeydown={onKey} />

<svelte:head>
  <title>Playground Animation Dev Workbench · disp</title>
</svelte:head>

<div class="shell">
  <aside class="sidebar">
    <header class="sidehead">
      <div>
        <h1>Animation Dev</h1>
        <p class="sub">Hover, click redexes, scrub <code>t</code>, reverse</p>
      </div>
      <a class="back" href="/playground/">← Playground</a>
    </header>

    <div class="list">
      {#each GROUPS as group (group)}
        <div class="grp">
          <div class="grptitle">{group}</div>
          {#each ANIM_CASES.filter((c) => c.group === group) as c (c.id)}
            <button class="item" class:on={c.id === caseId} onclick={() => (caseId = c.id)}>
              <span class="badge">{c.badge}</span>
              <span class="ititle">{c.title}</span>
            </button>
          {/each}
        </div>
      {/each}
    </div>
  </aside>

  <main class="main">
    <header class="topbar">
      <div class="titleblock">
        <h2>{currentCase.title}</h2>
        <p>{currentCase.note}</p>
      </div>
      <div class="viewopts">
        <div class="seg" role="group" aria-label="Tree look">
          {#each LOOKS as l (l)}
            <button class:on={look === l} onclick={() => (look = l)}>{l}</button>
          {/each}
        </div>
        <label class="chk"><input type="checkbox" bind:checked={sk} onchange={refreshView} /> SK</label>
        <label class="chk"><input type="checkbox" bind:checked={labels} onchange={refreshView} /> Labels</label>
        <label class="chk"><input type="checkbox" bind:checked={hideBuild} onchange={refreshView} /> Hide build</label>
        <button class="mini" onclick={() => canvas?.fit()}>Fit</button>
      </div>
    </header>

    <div class="stage">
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
      <div class="actionpill">{lastAction}</div>
      {#if hoverText}
        <div class="hoverpill">{hoverText}</div>
      {/if}
    </div>

    <section class="deck">
      <div class="transport">
        <div class="btns">
          <button onclick={resetToStart} title="Reset to frame 0">⏮</button>
          <button onclick={() => { stopLoops(); stepBack() }} disabled={!trace || frame <= 0} title="Previous step (reverse animation)">◀ Prev</button>
          <button class="primary" onclick={() => { stopLoops(); stepForward() }} disabled={!trace || frame >= trace.last} title="Next step (forward animation)">Next ▶</button>
          <button class:on={pingPong} onclick={togglePingPong} disabled={!trace || trace.last === 0} title="Loop current transition forward & back (Space)">⇄ Ping-Pong</button>
          <button class:on={playingAll} onclick={togglePlayAll} disabled={!trace || trace.last === 0} title="Play all frames of this case">▶ Run All</button>
        </div>

        <div class="scrubwrap">
          <span class="slabel">Scrub <code>t</code> ({scrubBase} → {scrubTarget})</span>
          <input
            type="range"
            min="0"
            max="1"
            step="0.005"
            value={scrubT}
            disabled={!trace || trace.last === 0}
            oninput={(e) => onScrubInput(Number((e.target as HTMLInputElement).value))}
          />
          <code class="tval">{scrubT.toFixed(2)}</code>
        </div>

        <div class="speedwrap">
          <span class="slabel">Speed</span>
          <div class="seg">
            {#each SPEEDS as sp (sp)}
              <button class:on={speed === sp} onclick={() => (speed = sp)}>{sp}×</button>
            {/each}
          </div>
          <span class="fcount">frame <b>{frame}</b>/{trace?.last ?? 0}</span>
        </div>
      </div>

      {#if diag}
        <div class="diag">
          <span><b>rule</b> {diag.rule}</span>
          <span><b>dur</b> {diag.ms}ms ({Math.round(diag.ms / speed)}ms @ {speed}×)</span>
          <span><b>fired</b> <code>{diag.paths}</code></span>
          <span><b>moves</b> <code>{diag.moves}</code></span>
          <span><b>sinks</b> <code>{diag.sinks}</code></span>
          {#if diag.knock !== '—'}<span><b>knock</b> <code>{diag.knock}</code></span>{/if}
        </div>
      {:else}
        <div class="diag"><span>Static showcase (0 reduction steps) — hover nodes &amp; click collapse tags to inspect.</span></div>
      {/if}
    </section>
  </main>
</div>

<style>
  .shell {
    display: grid;
    grid-template-columns: 270px 1fr;
    height: calc(100vh - 54px);
    min-height: 560px;
    background: var(--bg);
    color: var(--fg);
  }
  .sidebar {
    display: flex;
    flex-direction: column;
    border-right: 1px solid var(--border);
    background: var(--bg-code);
    min-height: 0;
  }
  .sidehead {
    display: flex;
    align-items: flex-start;
    justify-content: space-between;
    gap: 0.5rem;
    padding: 0.85rem 0.9rem 0.7rem;
    border-bottom: 1px solid var(--border);
  }
  .sidehead h1 {
    font-size: 0.96rem;
    margin: 0;
  }
  .sub {
    margin: 0.2rem 0 0;
    font-size: 0.74rem;
    color: var(--fg-muted);
  }
  .back {
    font-size: 0.76rem;
    color: var(--accent);
    text-decoration: none;
    white-space: nowrap;
  }
  .back:hover {
    text-decoration: underline;
  }
  .list {
    overflow-y: auto;
    padding: 0.55rem 0.5rem 1rem;
    display: flex;
    flex-direction: column;
    gap: 0.75rem;
  }
  .grptitle {
    font-size: 0.68rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-muted);
    padding: 0 0.45rem 0.25rem;
    font-weight: 600;
  }
  .item {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    width: 100%;
    text-align: left;
    padding: 0.38rem 0.45rem;
    border-radius: 6px;
    border: 1px solid transparent;
    background: transparent;
    color: var(--fg);
    cursor: pointer;
    font-size: 0.8rem;
  }
  .item:hover {
    background: color-mix(in oklab, var(--accent) 10%, transparent);
  }
  .item.on {
    background: color-mix(in oklab, var(--accent) 16%, transparent);
    border-color: color-mix(in oklab, var(--accent) 45%, transparent);
    font-weight: 600;
  }
  .badge {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    min-width: 2.3rem;
    padding: 0.1rem 0.3rem;
    border-radius: 4px;
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.7rem;
    background: var(--bg);
    border: 1px solid var(--border);
    color: var(--fg-muted);
  }
  .item.on .badge {
    border-color: var(--accent);
    color: var(--accent);
  }
  .ititle {
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }

  .main {
    display: flex;
    flex-direction: column;
    min-width: 0;
    min-height: 0;
  }
  .topbar {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.6rem 1rem;
    padding: 0.65rem 1rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg-code);
  }
  .titleblock h2 {
    margin: 0;
    font-size: 0.98rem;
  }
  .titleblock p {
    margin: 0.15rem 0 0;
    font-size: 0.78rem;
    color: var(--fg-muted);
  }
  .viewopts {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem;
    font-size: 0.78rem;
  }
  .seg {
    display: inline-flex;
    border: 1px solid var(--border);
    border-radius: 6px;
    overflow: hidden;
    background: var(--bg);
  }
  .seg button {
    border: 0;
    background: transparent;
    color: var(--fg-muted);
    padding: 0.22rem 0.5rem;
    font-size: 0.74rem;
    cursor: pointer;
  }
  .seg button + button {
    border-left: 1px solid var(--border);
  }
  .seg button.on {
    background: var(--accent);
    color: #fff;
    font-weight: 600;
  }
  .chk {
    display: inline-flex;
    align-items: center;
    gap: 0.25rem;
    color: var(--fg-muted);
    cursor: pointer;
    user-select: none;
  }
  .mini {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg);
    border-radius: 6px;
    padding: 0.22rem 0.55rem;
    font-size: 0.74rem;
    cursor: pointer;
  }

  .stage {
    position: relative;
    flex: 1;
    min-height: 0;
    background: var(--bg);
  }
  .actionpill,
  .hoverpill {
    position: absolute;
    left: 0.75rem;
    padding: 0.25rem 0.6rem;
    border-radius: 999px;
    font-size: 0.74rem;
    font-family: 'JetBrains Mono Variable', monospace;
    background: color-mix(in oklab, var(--bg-code) 90%, transparent);
    border: 1px solid var(--border);
    color: var(--fg-muted);
    pointer-events: none;
    max-width: calc(100% - 1.5rem);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .actionpill {
    top: 0.65rem;
  }
  .hoverpill {
    bottom: 0.65rem;
    color: var(--fg);
    border-color: color-mix(in oklab, var(--accent) 50%, var(--border));
  }

  .deck {
    border-top: 1px solid var(--border);
    background: var(--bg-code);
    padding: 0.65rem 1rem;
    display: flex;
    flex-direction: column;
    gap: 0.55rem;
  }
  .transport {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.75rem 1.1rem;
  }
  .btns {
    display: inline-flex;
    gap: 0.35rem;
  }
  .btns button {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg);
    border-radius: 6px;
    padding: 0.34rem 0.65rem;
    font-size: 0.8rem;
    cursor: pointer;
  }
  .btns button:disabled {
    opacity: 0.42;
    cursor: default;
  }
  .btns button.primary {
    background: var(--accent);
    border-color: var(--accent);
    color: #fff;
    font-weight: 600;
  }
  .btns button.on {
    border-color: var(--accent);
    background: color-mix(in oklab, var(--accent) 18%, var(--bg));
    color: var(--accent);
    font-weight: 600;
  }
  .scrubwrap {
    flex: 1;
    min-width: 220px;
    display: flex;
    align-items: center;
    gap: 0.55rem;
  }
  .scrubwrap input[type='range'] {
    flex: 1;
    accent-color: var(--accent);
  }
  .slabel {
    font-size: 0.75rem;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  .tval {
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.78rem;
    min-width: 2.5rem;
    text-align: right;
  }
  .speedwrap {
    display: inline-flex;
    align-items: center;
    gap: 0.5rem;
  }
  .fcount {
    font-size: 0.75rem;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  .diag {
    display: flex;
    flex-wrap: wrap;
    gap: 0.35rem 1rem;
    font-size: 0.74rem;
    color: var(--fg-muted);
    padding-top: 0.4rem;
    border-top: 1px dashed var(--border);
  }
  .diag code {
    font-family: 'JetBrains Mono Variable', monospace;
    color: var(--fg);
  }
</style>
