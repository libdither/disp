<script lang="ts">
  // Interactive animation & hover dev workbench — Multi-View Grid by default,
  // with synchronized global Prev/Next/Ping-Pong/t-scrubbing across every reduction,
  // plus 1-click Single-View focus mode with full guide diagnostics.
  import { onDestroy } from 'svelte'
  import { base } from '$app/paths'
  import AnimTile, { type GlobalSignal } from '$lib/playground/AnimTile.svelte'
  import type { TreeLook } from '$lib/playground/TreeCanvas.svelte'
  import { ANIM_CASES, type CaseGroup } from '$lib/playground/anim-cases.ts'

  const LOOKS: TreeLook[] = ['tree', 'bold', 'moss', 'garden', 'quiet', 'ink']
  const SPEEDS = [0.25, 0.5, 1, 1.5, 2]
  const GROUPS: CaseGroup[] = ['Tree rules', 'Triage (F)', 'Binders', 'Multi-step & modes']

  let viewMode = $state<'grid' | 'single'>('grid')
  let groupFilter = $state<CaseGroup | 'All'>('All')
  let caseId = $state(ANIM_CASES[8].id)

  let look = $state<TreeLook>('tree')
  let sk = $state(true)
  let labels = $state(true)
  let hideBuild = $state(true)
  let speed = $state(1)

  let sigSeq = 0
  let globalSignal = $state.raw<GlobalSignal | null>(null)
  let scrubbing = $state(false)
  let sliderVal = $state(0)
  let pingPong = $state(false)
  let pingDir: 'fwd' | 'rev' = 'fwd'
  let loopTimer: ReturnType<typeof setTimeout> | undefined

  const visibleCases = $derived(groupFilter === 'All' ? ANIM_CASES : ANIM_CASES.filter((c) => c.group === groupFilter))
  const activeCase = $derived(ANIM_CASES.find((c) => c.id === caseId) ?? ANIM_CASES[0])

  function stopPingPong() {
    clearTimeout(loopTimer)
    pingPong = false
  }
  onDestroy(() => clearTimeout(loopTimer))

  function fireGlobal(cmd: 'next' | 'prev' | 'reset' | 'pingpong-fwd' | 'pingpong-rev') {
    scrubbing = false
    globalSignal = { seq: ++sigSeq, kind: 'cmd', cmd }
    if (cmd === 'next' || cmd === 'pingpong-fwd') sliderVal = 1
    else if (cmd === 'prev' || cmd === 'reset' || cmd === 'pingpong-rev') sliderVal = 0
  }

  function togglePingPong() {
    if (pingPong) {
      stopPingPong()
      return
    }
    pingPong = true
    pingDir = 'fwd'
    const tick = () => {
      if (!pingPong) return
      fireGlobal(pingDir === 'fwd' ? 'pingpong-fwd' : 'pingpong-rev')
      pingDir = pingDir === 'fwd' ? 'rev' : 'fwd'
      loopTimer = setTimeout(tick, Math.round(420 / speed) + 260)
    }
    tick()
  }

  function onGlobalScrub(val: number) {
    stopPingPong()
    scrubbing = true
    sliderVal = val
    globalSignal = { seq: ++sigSeq, kind: 'scrub', t: val }
  }

  function releaseScrub() {
    scrubbing = false
    globalSignal = { seq: ++sigSeq, kind: 'release-scrub' }
  }

  function onKey(e: KeyboardEvent) {
    if ((e.target as HTMLElement)?.tagName === 'INPUT') return
    if (e.key === 'ArrowRight') {
      e.preventDefault()
      stopPingPong()
      fireGlobal('next')
    } else if (e.key === 'ArrowLeft') {
      e.preventDefault()
      stopPingPong()
      fireGlobal('prev')
    } else if (e.key === ' ') {
      e.preventDefault()
      togglePingPong()
    } else if (e.key === 'g') {
      viewMode = viewMode === 'grid' ? 'single' : 'grid'
    } else if (viewMode === 'single' && (e.key === '[' || e.key === ']')) {
      e.preventDefault()
      const idx = ANIM_CASES.findIndex((c) => c.id === caseId)
      caseId = ANIM_CASES[(idx + (e.key === ']' ? 1 : ANIM_CASES.length - 1)) % ANIM_CASES.length].id
    }
  }
</script>

<svelte:window onkeydown={onKey} />

<svelte:head>
  <title>Playground Animation Dev · disp</title>
</svelte:head>

<div class="page">
  <header class="bar">
    <div class="bar-row">
      <div class="brand">
        <h1>Animation Dev</h1>
        <a class="back" href="{base}/playground/">← Playground</a>
        <div class="seg" role="group" aria-label="View mode">
          <button class:on={viewMode === 'grid'} onclick={() => (viewMode = 'grid')}>⊞ Multi-view ({visibleCases.length})</button>
          <button class:on={viewMode === 'single'} onclick={() => (viewMode = 'single')}>▢ Single</button>
        </div>
      </div>

      <div class="transport">
        <button onclick={() => { stopPingPong(); fireGlobal('reset') }} title="Reset all to frame 0">⏮</button>
        <button onclick={() => { stopPingPong(); fireGlobal('prev') }} title="Reverse step all (←)">◀ Prev</button>
        <button class="primary" onclick={() => { stopPingPong(); fireGlobal('next') }} title="Forward step all (→)">Next ▶</button>
        <button class:on={pingPong} onclick={togglePingPong} title="Loop forward & reverse in lockstep (Space)">⇄ Ping-Pong</button>
      </div>

      <div class="scrub">
        <span class="lbl">Scrub <code>t</code></span>
        <input
          type="range"
          min="0"
          max="1"
          step="0.005"
          value={sliderVal}
          oninput={(e) => onGlobalScrub(Number((e.target as HTMLInputElement).value))}
        />
        <code class="tnum">{sliderVal.toFixed(2)}</code>
        {#if scrubbing}
          <button class="mini" onclick={releaseScrub} title="Release scrub lock">Done</button>
        {/if}
      </div>
    </div>

    <div class="bar-row subrow">
      {#if viewMode === 'grid'}
        <div class="chips" role="group" aria-label="Filter group">
          <button class:on={groupFilter === 'All'} onclick={() => (groupFilter = 'All')}>All ({ANIM_CASES.length})</button>
          {#each GROUPS as g (g)}
            <button class:on={groupFilter === g} onclick={() => (groupFilter = g)}>{g}</button>
          {/each}
        </div>
      {:else}
        <span class="hint">Keys: <code>←</code>/<code>→</code> step · <code>Space</code> ping-pong · <code>[</code>/<code>]</code> switch case · <code>g</code> toggle grid</span>
      {/if}

      <div class="opts">
        <div class="seg" role="group" aria-label="Speed">
          {#each SPEEDS as sp (sp)}
            <button class:on={speed === sp} onclick={() => (speed = sp)}>{sp}×</button>
          {/each}
        </div>
        <div class="seg" role="group" aria-label="Tree look">
          {#each LOOKS as l (l)}
            <button class:on={look === l} onclick={() => (look = l)}>{l}</button>
          {/each}
        </div>
        <label class="chk"><input type="checkbox" bind:checked={sk} /> SK</label>
        <label class="chk"><input type="checkbox" bind:checked={labels} /> Labels</label>
        <label class="chk"><input type="checkbox" bind:checked={hideBuild} /> Hide build</label>
      </div>
    </div>
  </header>

  {#if viewMode === 'grid'}
    <main class="grid">
      {#each visibleCases as c (c.id)}
        <AnimTile
          animCase={c}
          {look}
          {sk}
          {labels}
          {hideBuild}
          {speed}
          {globalSignal}
          compact={true}
          onInspect={() => {
            caseId = c.id
            viewMode = 'single'
          }}
        />
      {/each}
    </main>
  {:else}
    <div class="single">
      <aside class="sidebar">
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
      </aside>
      <main class="focus">
        <AnimTile
          animCase={activeCase}
          {look}
          {sk}
          {labels}
          {hideBuild}
          {speed}
          {globalSignal}
          compact={false}
        />
      </main>
    </div>
  {/if}
</div>

<style>
  .page {
    display: flex;
    flex-direction: column;
    min-height: calc(100vh - 54px);
    background: var(--bg);
    color: var(--fg);
  }
  .bar {
    position: sticky;
    top: 0;
    z-index: 20;
    display: flex;
    flex-direction: column;
    gap: 0.45rem;
    padding: 0.6rem 1rem;
    border-bottom: 1px solid var(--border);
    background: color-mix(in oklab, var(--bg-code) 95%, transparent);
    backdrop-filter: blur(8px);
  }
  .bar-row {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    justify-content: space-between;
    gap: 0.55rem 0.9rem;
  }
  .subrow {
    padding-top: 0.35rem;
    border-top: 1px dashed var(--border);
  }
  .brand {
    display: flex;
    align-items: center;
    gap: 0.65rem;
  }
  .brand h1 {
    margin: 0;
    font-size: 0.96rem;
  }
  .back {
    font-size: 0.76rem;
    color: var(--accent);
    text-decoration: none;
  }
  .back:hover {
    text-decoration: underline;
  }
  .transport {
    display: inline-flex;
    gap: 0.32rem;
  }
  .transport button,
  .mini {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg);
    border-radius: 6px;
    padding: 0.28rem 0.62rem;
    font-size: 0.78rem;
    cursor: pointer;
  }
  .transport button.primary {
    background: var(--accent);
    border-color: var(--accent);
    color: #fff;
    font-weight: 600;
  }
  .transport button.on {
    border-color: var(--accent);
    background: color-mix(in oklab, var(--accent) 18%, var(--bg));
    color: var(--accent);
    font-weight: 600;
  }
  .scrub {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    flex: 1;
    min-width: 210px;
    max-width: 380px;
  }
  .scrub input {
    flex: 1;
    accent-color: var(--accent);
  }
  .lbl {
    font-size: 0.74rem;
    color: var(--fg-muted);
    white-space: nowrap;
  }
  .tnum {
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.76rem;
    min-width: 2.4rem;
    text-align: right;
  }
  .chips {
    display: flex;
    flex-wrap: wrap;
    gap: 0.3rem;
  }
  .chips button {
    border: 1px solid var(--border);
    background: var(--bg);
    color: var(--fg-muted);
    border-radius: 999px;
    padding: 0.18rem 0.6rem;
    font-size: 0.74rem;
    cursor: pointer;
  }
  .chips button.on {
    border-color: var(--accent);
    color: var(--accent);
    background: color-mix(in oklab, var(--accent) 14%, var(--bg));
    font-weight: 600;
  }
  .hint {
    font-size: 0.74rem;
    color: var(--fg-muted);
  }
  .opts {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.5rem;
    font-size: 0.76rem;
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
    padding: 0.2rem 0.48rem;
    font-size: 0.73rem;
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

  .grid {
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(330px, 1fr));
    gap: 0.85rem;
    padding: 0.9rem 1rem 1.5rem;
  }

  .single {
    display: grid;
    grid-template-columns: 260px 1fr;
    height: calc(100vh - 140px);
    min-height: 500px;
  }
  .sidebar {
    overflow-y: auto;
    border-right: 1px solid var(--border);
    background: var(--bg-code);
    padding: 0.6rem 0.5rem 1rem;
    display: flex;
    flex-direction: column;
    gap: 0.7rem;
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
    gap: 0.45rem;
    width: 100%;
    text-align: left;
    padding: 0.34rem 0.42rem;
    border-radius: 6px;
    border: 1px solid transparent;
    background: transparent;
    color: var(--fg);
    cursor: pointer;
    font-size: 0.78rem;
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
    min-width: 2.2rem;
    padding: 0.08rem 0.26rem;
    border-radius: 4px;
    font-family: 'JetBrains Mono Variable', monospace;
    font-size: 0.68rem;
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
  .focus {
    min-width: 0;
    min-height: 0;
  }
</style>
