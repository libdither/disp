<script lang="ts">
  /// Interactive modal inspecting a clicked scatter-plot dot: shows its exact
  /// score makeup (component bars + weights + physical values) and source code.
  import { onMount } from 'svelte'
  import ReadOnlySyntaxPicker from '$lib/components/ReadOnlySyntaxPicker.svelte'
  import type { SyntaxViewId } from '$lib/editor/syntax-options'
  import LangLogo from '$lib/status/LangLogo.svelte'
  import { fetchRawText, loadBenchmarkSource, peekBenchmarkSource, type LoadedSource, type RepoFile } from '$lib/status/bench-source-loader'
  import { highlightCode } from '$lib/status/code-highlight'
  import type { HvLangRow } from '$lib/status/benchmarks'

  export interface ScoreComponent {
    label: string
    weight?: number
    score: number
    contribution?: number
    rawText: string
    color?: string
  }

  export interface AxisBreakdown {
    title: string
    totalText?: string
    totalScore?: number | null
    components: ScoreComponent[]
  }

  export interface DotCodeItem {
    id: string
    label: string
    sublabel?: string
    metrics?: string
    score?: number | null
    scoreLabel?: string
    assurance?: number
    track?: string
    sourceFile?: string
    codeUrl?: string
  }

  export interface DotInspectorDot {
    dotIdx: number
    dotTotal: number
    chipLabel: string
    xLabel: string
    xText: string
    yLabel: string
    yText: string
    badge?: string
    formulaNote?: string
    totalLabel?: string
    totalScore?: number | null
    components: ScoreComponent[]
    axisBreakdowns?: AxisBreakdown[]
    secondaryStats?: { label: string; value: string }[]
    assuranceBreakdown?: {
      total: number
      lo: number
      hi: number
      cls: string
      langTotal?: number
      isDotSpecific?: boolean
      dotEvidenceSummary?: string
      lang: number
      compiler: number
      verification: number
      aiAudit: number | null
    }
    codeItems: DotCodeItem[]
    emptyCodeNote?: string
  }

  export interface DotInspectorState {
    lang: HvLangRow
    plotTitle: string
    dots: DotInspectorDot[]
    activeDotIdx: number
    loading?: boolean
    loadError?: string | null
  }

  interface Props {
    state: DotInspectorState | null
    onSelectDotIdx: (idx: number) => void
    onRetryLoad?: () => void
    onClose: () => void
  }

  let { state: modal, onSelectDotIdx, onRetryLoad, onClose }: Props = $props()

  let dialogEl = $state<HTMLDialogElement | null>(null)
  let previousFocus: HTMLElement | null = null
  let selectedCodeId = $state<string>('')
  let loadingCode = $state(false)
  let loaded = $state<LoadedSource | null>(null)
  let activeRepoPath = $state<string>('')
  let failedRepoFile = $state<RepoFile | null>(null)
  let copied = $state(false)
  let projection = $state<string | null>(null)
  let projectionSyntax = $state<SyntaxViewId | null>(null)
  let codeRetryNonce = $state(0)
  let loadSeq = 0

  onMount(() => {
    previousFocus = document.activeElement instanceof HTMLElement ? document.activeElement : null
    if (dialogEl && !dialogEl.open) {
      dialogEl.showModal()
    }
    return () => {
      if (dialogEl?.open) dialogEl.close()
      if (previousFocus && previousFocus.isConnected) {
        previousFocus.focus({ preventScroll: true })
      }
    }
  })

  function closeModal() {
    if (dialogEl?.open) dialogEl.close()
    else onClose()
  }

  const activeDot = $derived<DotInspectorDot | null>(
    modal ? (modal.dots[modal.activeDotIdx] ?? modal.dots[0] ?? null) : null,
  )

  const activeCodeItem = $derived<DotCodeItem | null>(
    activeDot && activeDot.codeItems.length > 0
      ? (activeDot.codeItems.find(it => it.id === selectedCodeId) ?? activeDot.codeItems[0]!)
      : null,
  )

  const displayedCode = $derived(projection ?? loaded?.code ?? '')
  const highlightedCode = $derived(
    displayedCode && loaded ? highlightCode(displayedCode, loaded.filename, projection != null ? projectionSyntax : null) : '',
  )
  const lineCount = $derived(displayedCode ? displayedCode.replace(/\n$/, '').split('\n').length : 0)

  const breakdownSections = $derived.by<AxisBreakdown[]>(() => {
    if (!activeDot) return []
    if (activeDot.axisBreakdowns && activeDot.axisBreakdowns.length > 0) return activeDot.axisBreakdowns
    if (activeDot.components.length > 0) return [{ title: '', components: activeDot.components }]
    return []
  })

  // Keep the same task selected when stepping across dots on one language's curve
  $effect(() => {
    const dot = activeDot
    if (!dot || dot.codeItems.length === 0) {
      selectedCodeId = ''
      return
    }
    if (!dot.codeItems.some(it => it.id === selectedCodeId)) {
      selectedCodeId = dot.codeItems[0]!.id
    }
  })

  $effect(() => {
    const m = modal
    const item = activeCodeItem
    void codeRetryNonce
    if (!m || !item) {
      loadSeq++
      loaded = null
      activeRepoPath = ''
      failedRepoFile = null
      loadingCode = false
      projection = null
      projectionSyntax = null
      return
    }
    const seq = ++loadSeq
    copied = false
    projection = null
    projectionSyntax = null
    failedRepoFile = null
    const sourceReq = {
      langId: m.lang.id,
      variant: item.sublabel ?? item.label,
      sourceFile: item.sourceFile,
      codeUrl: item.codeUrl,
    }
    const cached = peekBenchmarkSource(sourceReq)
    if (cached) {
      loaded = cached
      activeRepoPath = cached.files?.[0]?.path ?? cached.filename
      loadingCode = false
      return
    }
    loaded = null
    activeRepoPath = ''
    loadingCode = true
    void loadBenchmarkSource(sourceReq).then(res => {
      if (seq !== loadSeq) return
      loaded = res
      activeRepoPath = res.files?.[0]?.path ?? res.filename
      loadingCode = false
    })
  })

  async function selectRepoFile(f: RepoFile) {
    const snapshot = loaded
    if (!snapshot) return
    const seq = ++loadSeq
    projection = null
    projectionSyntax = null
    activeRepoPath = f.path
    failedRepoFile = null
    loadingCode = true
    copied = false
    try {
      const code = await fetchRawText(f.downloadUrl)
      if (seq !== loadSeq) return
      loaded = { ...snapshot, filename: f.name, code, error: undefined, retryable: undefined }
    } catch (err) {
      if (seq !== loadSeq) return
      const msg = err instanceof Error ? err.message : String(err)
      failedRepoFile = f
      loaded = { ...snapshot, code: '', error: `Couldn’t load ${f.name} (${msg}).`, retryable: true }
    } finally {
      if (seq === loadSeq) loadingCode = false
    }
  }

  function retrySourceLoad() {
    if (failedRepoFile) void selectRepoFile(failedRepoFile)
    else codeRetryNonce++
  }

  async function copyCode() {
    if (loadingCode || !loaded?.code) return
    try {
      await navigator.clipboard.writeText(displayedCode)
      copied = true
      setTimeout(() => (copied = false), 1400)
    } catch {
      /* ignore clipboard error */
    }
  }

  function onDialogKeydown(ev: KeyboardEvent) {
    if (!modal || modal.dots.length <= 1) return
    if (ev.metaKey || ev.ctrlKey || ev.altKey || ev.shiftKey) return
    const target = ev.target instanceof HTMLElement ? ev.target : null
    if (target && (target.matches('input, select, textarea, [contenteditable="true"]') || target.closest('[role="listbox"]'))) {
      return
    }
    if (ev.key === 'ArrowLeft' && modal.activeDotIdx > 0) {
      ev.preventDefault()
      onSelectDotIdx(modal.activeDotIdx - 1)
    } else if (ev.key === 'ArrowRight' && modal.activeDotIdx < modal.dots.length - 1) {
      ev.preventDefault()
      onSelectDotIdx(modal.activeDotIdx + 1)
    }
  }

  function onDialogClick(ev: MouseEvent) {
    if (ev.target === dialogEl) closeModal()
  }

  const SLICE_COLORS = ['#10b981', '#3b82f6', '#06b6d4', '#f59e0b', '#8b5cf6', '#ec4899']
  const compColor = (c: ScoreComponent, i: number) => c.color ?? SLICE_COLORS[i % SLICE_COLORS.length]!
</script>

{#if modal && activeDot}
  <dialog
    bind:this={dialogEl}
    class="dot-dialog"
    aria-label={`${modal.lang.label} dot score makeup and implementation code`}
    closedby="any"
    onclose={onClose}
    onkeydown={onDialogKeydown}
    onclick={onDialogClick}
  >
    <div class="dot-card">
      <header class="dot-head">
        <div class="head-left">
          <LangLogo id={modal.lang.id} size={22} />
          <div class="head-meta">
            <div class="head-title mono">
              <strong class:ok={modal.lang.isDisp}>{modal.lang.label}</strong>
              <span
                class="amark"
                class:hi={modal.lang.assurance >= 85}
                class:mid={modal.lang.assurance >= 60 && modal.lang.assurance < 85}
                title={`Continuous assurance ${modal.lang.assurance.toFixed(1)} [${modal.lang.assuranceLo.toFixed(1)}–${modal.lang.assuranceHi.toFixed(1)}]`}
              >{modal.lang.assurance.toFixed(1)}</span>
              {#if activeDot.badge}
                <span class="dot-badge">{activeDot.badge}</span>
              {/if}
            </div>
            <div class="head-sub mono muted">
              {modal.plotTitle} · {activeDot.yLabel} <strong>{activeDot.yText}</strong> · {activeDot.xLabel} <strong>{activeDot.xText}</strong>
            </div>
          </div>
        </div>
        <button type="button" class="close-btn" aria-label="Close dot inspector" onclick={closeModal}>✕</button>
      </header>

      {#if modal.dots.length > 1}
        <div class="dot-stepper mono" role="tablist" aria-label="Dots along this curve">
          <span class="kicker">CURVE DOTS</span>
          <div class="step-pills">
            {#each modal.dots as d, i}
              <button
                type="button"
                role="tab"
                aria-selected={i === modal.activeDotIdx}
                class="step-btn"
                class:active={i === modal.activeDotIdx}
                onclick={() => onSelectDotIdx(i)}
              >
                <span class="step-num">#{i + 1}</span>
                <span>{d.chipLabel}</span>
              </button>
            {/each}
          </div>
        </div>
      {/if}

      <div class="dot-grid">
        <!-- Left column: Score makeup + task/implementation picker -->
        <div class="makeup-col">
          <section class="panel-sec">
            <div class="sec-bar">
              <span class="kicker">SCORE MAKEUP</span>
              {#if activeDot.totalScore != null}
                <span class="total-pill mono">
                  {activeDot.totalLabel ?? 'Score'} <strong>{activeDot.totalScore.toFixed(1)}</strong><span class="muted">/100</span>
                </span>
              {/if}
            </div>

            {#if activeDot.formulaNote}
              <p class="formula-note">{activeDot.formulaNote}</p>
            {/if}

            {#if modal.loading}
              <div class="inline-state mono muted">Loading dot breakdown…</div>
            {:else if modal.loadError}
              <div class="inline-state error-state mono">
                <span>Couldn’t load dot details ({modal.loadError}).</span>
                {#if onRetryLoad}
                  <button type="button" class="act-btn" onclick={onRetryLoad}>Retry</button>
                {/if}
              </div>
            {:else if breakdownSections.length > 0}
              {#each breakdownSections as sec}
                {@const secWeighted = sec.components.filter(c => c.weight != null && c.contribution != null)}
                <div class="axis-sec" class:grouped={breakdownSections.length > 1}>
                  {#if sec.title}
                    <div class="axis-sec-head mono">
                      <span class="kicker">{sec.title}</span>
                      {#if sec.totalText}
                        <strong>{sec.totalText}</strong>
                      {/if}
                    </div>
                  {/if}
                  {#if secWeighted.length > 1}
                    <div class="stacked-bar" aria-label="Weighted contribution breakdown">
                      {#each secWeighted as wc, i}
                        <span
                          class="stack-seg"
                          style={`width:${Math.max(0, Math.min(100, wc.contribution ?? 0))}%;background:${compColor(wc, i)}`}
                          title={`${wc.label} (${Math.round((wc.weight ?? 0) * 100)}%): ${wc.score.toFixed(1)}/100 → +${(wc.contribution ?? 0).toFixed(1)} pts`}
                        ></span>
                      {/each}
                    </div>
                  {/if}

                  <div class="comp-list">
                    {#each sec.components as comp, i}
                      {@const col = compColor(comp, i)}
                      <div class="comp-row">
                        <div class="comp-top mono">
                          <span class="comp-name">
                            <span class="comp-swatch" style={`background:${col}`}></span>
                            <strong>{comp.label}</strong>
                            {#if comp.weight != null}
                              <span class="muted">({Math.round(comp.weight * 100)}%)</span>
                            {/if}
                          </span>
                          <span class="comp-vals">
                            <span class="muted">{comp.rawText}</span>
                            <strong>{comp.score.toFixed(1)}</strong>
                            {#if comp.contribution != null}
                              <span class="contrib">+{comp.contribution.toFixed(1)}</span>
                            {/if}
                          </span>
                        </div>
                        <div class="comp-track">
                          <span class="comp-fill" style={`width:${Math.max(0, Math.min(100, comp.score))}%;background:${col}`}></span>
                        </div>
                      </div>
                    {/each}
                  </div>
                </div>
              {/each}
            {/if}

            {#if activeDot.secondaryStats && activeDot.secondaryStats.length > 0}
              <div class="stat-chips mono">
                {#each activeDot.secondaryStats as st}
                  <div class="stat-chip">
                    <span class="muted">{st.label}</span>
                    <strong>{st.value}</strong>
                  </div>
                {/each}
              </div>
            {/if}

            {#if activeDot.assuranceBreakdown}
              {@const ab = activeDot.assuranceBreakdown}
              <div class="assur-box mono">
                <div class="assur-head">
                  <span class="kicker">
                    {ab.isDotSpecific ? 'DOT ASSURANCE' : `LANGUAGE ASSURANCE (${ab.cls})`}
                  </span>
                  <strong>{ab.total.toFixed(1)} <span class="muted">[{ab.lo.toFixed(1)}–{ab.hi.toFixed(1)}]</span></strong>
                </div>
                {#if ab.isDotSpecific && ab.dotEvidenceSummary}
                  <div class="assur-sub muted">Selected cells: {ab.dotEvidenceSummary}</div>
                {/if}
                {#if ab.isDotSpecific}
                  <div class="assur-baseline-head">
                    <span class="kicker">Language-wide baseline ({ab.cls})</span>
                    {#if ab.langTotal != null}
                      <span class="muted">{ab.langTotal.toFixed(1)}</span>
                    {/if}
                  </div>
                {/if}
                <div class="assur-grid">
                  <span>Lang <strong>{ab.lang.toFixed(0)}</strong></span>
                  <span>Compiler <strong>{ab.compiler.toFixed(0)}</strong></span>
                  <span>Verif <strong>{ab.verification.toFixed(0)}</strong></span>
                  {#if ab.aiAudit != null}
                    <span>AI audit <strong>{ab.aiAudit.toFixed(0)}</strong></span>
                  {/if}
                </div>
              </div>
            {/if}
          </section>

          {#if activeDot.codeItems.length > 0}
            <section class="panel-sec tasks-sec">
              <div class="sec-bar">
                <span class="kicker">
                  {activeDot.codeItems.length > 1
                    ? `IMPLEMENTATIONS IN THIS DOT (${activeDot.codeItems.length})`
                    : 'IMPLEMENTATION'}
                </span>
                {#if activeDot.codeItems.length > 1}
                  <span class="mono muted tiny">click to view code</span>
                {/if}
              </div>
              <div class="task-list">
                {#each activeDot.codeItems as item (item.id)}
                  {@const isSel = activeCodeItem?.id === item.id}
                  <button
                    type="button"
                    class="task-row"
                    class:active={isSel}
                    onclick={() => (selectedCodeId = item.id)}
                  >
                    <div class="task-main">
                      <span class="task-name mono">
                        <strong>{item.label}</strong>
                        {#if item.track}
                          <span class="track-tag">{item.track}</span>
                        {/if}
                      </span>
                      {#if item.sublabel}
                        <span class="task-sub muted">{item.sublabel}</span>
                      {/if}
                      {#if item.metrics}
                        <span class="task-metrics mono muted">{item.metrics}</span>
                      {/if}
                    </div>
                    {#if item.score != null}
                      <span class="task-score mono">
                        <strong>{item.score.toFixed(1)}</strong>
                        {#if item.scoreLabel}
                          <span class="muted tiny">{item.scoreLabel}</span>
                        {/if}
                      </span>
                    {/if}
                  </button>
                {/each}
              </div>
            </section>
          {/if}
        </div>

        <!-- Right column: Live source code viewer -->
        <div class="code-col">
          <div class="code-head mono">
            <div class="code-file-info">
              {#if activeCodeItem}
                <strong>{activeCodeItem.label}</strong>
                {#if loaded?.filename}
                  <span class="muted code-path" title={loaded.filename}>{loaded.filename}</span>
                {:else if activeCodeItem.sourceFile}
                  <span class="muted code-path" title={activeCodeItem.sourceFile}>{activeCodeItem.sourceFile}</span>
                {/if}
              {:else}
                <span class="muted">Implementation source</span>
              {/if}
            </div>
            <div class="code-actions">
              {#if !loadingCode && loaded?.code}
                <button type="button" class="act-btn" onclick={copyCode}>
                  {copied ? 'Copied ✓' : projection === null ? 'Copy' : 'Copy view'}
                </button>
              {/if}
              {#if activeCodeItem?.codeUrl}
                <a class="act-btn" href={activeCodeItem.codeUrl} target="_blank" rel="noreferrer">
                  Open source
                </a>
              {/if}
            </div>
          </div>

          {#if loaded?.files && loaded.files.length > 1}
            <div class="file-tabs mono">
              {#each loaded.files.slice(0, 12) as f (f.path)}
                <button
                  type="button"
                  class="file-tab"
                  class:active={activeRepoPath === f.path}
                  onclick={() => void selectRepoFile(f)}
                >{f.name}</button>
              {/each}
            </div>
          {/if}

          <div class="code-body">
            {#if modal.loading || loadingCode}
              <div class="state-box mono muted">Loading implementation source…</div>
            {:else if modal.loadError}
              <div class="state-box mono muted">
                <p>Couldn’t load dot details ({modal.loadError}).</p>
                {#if onRetryLoad}
                  <button type="button" class="act-btn" onclick={onRetryLoad}>Retry</button>
                {/if}
              </div>
            {:else if !activeCodeItem}
              <div class="state-box mono muted">
                <p>{activeDot.emptyCodeNote ?? 'No source implementation is attached to this projected point.'}</p>
              </div>
            {:else if loaded?.error}
              <div class="state-box mono muted">
                <p>{loaded.error}</p>
                <div class="code-actions">
                  {#if loaded.retryable !== false}
                    <button type="button" class="act-btn" onclick={retrySourceLoad}>Retry</button>
                  {/if}
                  {#if activeCodeItem.codeUrl}
                    <a class="act-btn" href={activeCodeItem.codeUrl} target="_blank" rel="noreferrer">
                      Open original source
                    </a>
                  {/if}
                </div>
              </div>
            {:else if loaded?.code}
              <div class="code-meta mono muted">
                <span>{lineCount.toLocaleString()} lines · {displayedCode.length.toLocaleString()} chars</span>
                {#if loaded.filename.endsWith('.disp')}
                  {#key loaded.filename}
                    <ReadOnlySyntaxPicker source={loaded.code} onChange={(text, syntaxId) => {
                      copied = false
                      projection = text
                      projectionSyntax = text != null ? (syntaxId ?? null) : null
                    }} />
                  {/key}
                {/if}
              </div>
              <pre class="code-pre"><code>{@html highlightedCode}</code></pre>
            {/if}
          </div>
        </div>
      </div>
    </div>
  </dialog>
{/if}

<style>
  .mono { font-family: var(--font-mono); font-variant-numeric: tabular-nums; }
  .muted { color: var(--fg-muted); }
  .ok { color: var(--ok); }
  .tiny { font-size: 0.64rem; }
  .kicker {
    font-family: var(--font-mono);
    font-size: 0.64rem;
    text-transform: uppercase;
    letter-spacing: 0.06em;
    color: var(--fg-faint);
  }

  .dot-dialog {
    width: min(1100px, calc(100vw - 2rem));
    height: min(86vh, 820px);
    max-width: none;
    max-height: none;
    margin: auto;
    padding: 0;
    border: none;
    background: transparent;
    color: var(--fg);
    overflow: visible;
  }
  .dot-dialog::backdrop {
    background: rgba(15, 23, 42, 0.56);
  }
  .dot-card {
    width: 100%;
    height: 100%;
    display: flex;
    flex-direction: column;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    box-shadow: 0 24px 64px rgba(0, 0, 0, 0.3);
    overflow: hidden;
  }
  .axis-sec.grouped {
    padding-top: 0.45rem;
    border-top: 1px dashed var(--border);
  }
  .axis-sec.grouped:first-of-type {
    padding-top: 0;
    border-top: none;
  }
  .axis-sec-head {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    margin-bottom: 0.35rem;
    font-size: 0.72rem;
  }
  .error-state {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.5rem;
    color: var(--danger, var(--fg));
  }
  .assur-sub {
    font-size: 0.68rem;
    margin-top: 0.25rem;
  }
  .assur-baseline-head {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    margin-top: 0.45rem;
    padding-top: 0.35rem;
    border-top: 1px dashed var(--border);
    font-size: 0.68rem;
  }

  .dot-head {
    display: flex;
    justify-content: space-between;
    align-items: center;
    gap: 0.6rem;
    padding: 0.68rem 0.9rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
    flex-shrink: 0;
  }
  .head-left {
    display: flex;
    align-items: center;
    gap: 0.6rem;
    min-width: 0;
  }
  .head-meta { min-width: 0; }
  .head-title {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem;
    font-size: 0.88rem;
    color: var(--fg);
  }
  .head-sub {
    font-size: 0.71rem;
    margin-top: 0.12rem;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .head-sub strong { color: var(--fg); }
  .dot-badge {
    font-size: 0.65rem;
    padding: 0.06rem 0.36rem;
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    color: var(--fg-muted);
    border-radius: 3px;
  }
  .close-btn {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    width: 28px;
    height: 28px;
    font-size: 0.8rem;
    cursor: pointer;
    flex-shrink: 0;
  }
  .close-btn:hover { color: var(--fg); border-color: var(--border-strong); }

  .dot-stepper {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    padding: 0.4rem 0.9rem;
    border-bottom: 1px solid var(--border);
    background: color-mix(in oklab, var(--bg-panel) 55%, var(--bg));
    overflow-x: auto;
    flex-shrink: 0;
  }
  .step-pills {
    display: flex;
    align-items: center;
    gap: 0.3rem;
    flex-wrap: nowrap;
  }
  .step-btn {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    padding: 0.16rem 0.46rem;
    font-size: 0.68rem;
    white-space: nowrap;
    cursor: pointer;
  }
  .step-btn:hover { color: var(--fg); border-color: var(--border-strong); }
  .step-btn.active {
    border-color: var(--accent);
    background: color-mix(in oklab, var(--accent) 12%, var(--bg-elev));
    color: var(--fg);
    font-weight: 600;
  }
  .step-num { color: var(--fg-faint); }
  .step-btn.active .step-num { color: var(--accent); }

  .dot-grid {
    flex: 1 1 auto;
    min-height: 0;
    display: grid;
    grid-template-columns: minmax(320px, 390px) minmax(0, 1fr);
    overflow: hidden;
  }
  .makeup-col {
    border-right: 1px solid var(--border);
    overflow-y: auto;
    display: flex;
    flex-direction: column;
    background: var(--bg);
  }
  .panel-sec {
    padding: 0.68rem 0.85rem;
    border-bottom: 1px solid var(--border);
  }
  .panel-sec:last-child { border-bottom: none; }
  .sec-bar {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.5rem;
    margin-bottom: 0.45rem;
  }
  .total-pill { font-size: 0.75rem; color: var(--fg); }
  .formula-note {
    margin: 0 0 0.55rem;
    font-size: 0.72rem;
    line-height: 1.4;
    color: var(--fg-muted);
  }

  .stacked-bar {
    display: flex;
    height: 9px;
    width: 100%;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    overflow: hidden;
    margin-bottom: 0.6rem;
    border-radius: 2px;
  }
  .stack-seg { display: block; height: 100%; opacity: 0.88; }

  .comp-list { display: flex; flex-direction: column; gap: 0.45rem; }
  .comp-row { display: flex; flex-direction: column; gap: 0.2rem; }
  .comp-top {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    gap: 0.4rem;
    font-size: 0.7rem;
  }
  .comp-name {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    min-width: 0;
  }
  .comp-swatch {
    width: 7px;
    height: 7px;
    border-radius: 2px;
    flex-shrink: 0;
  }
  .comp-vals {
    display: inline-flex;
    align-items: baseline;
    gap: 0.35rem;
    white-space: nowrap;
  }
  .contrib {
    font-size: 0.64rem;
    color: var(--ok);
    font-weight: 600;
  }
  .comp-track {
    height: 5px;
    background: var(--bg-panel);
    border-radius: 2px;
    overflow: hidden;
  }
  .comp-fill { display: block; height: 100%; opacity: 0.82; border-radius: 2px; }

  .stat-chips {
    display: grid;
    grid-template-columns: repeat(2, minmax(0, 1fr));
    gap: 0.35rem;
    margin-top: 0.6rem;
  }
  .stat-chip {
    display: flex;
    flex-direction: column;
    gap: 0.1rem;
    padding: 0.3rem 0.48rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-size: 0.68rem;
  }

  .assur-box {
    margin-top: 0.55rem;
    padding: 0.42rem 0.52rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    font-size: 0.68rem;
  }
  .assur-head {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    margin-bottom: 0.25rem;
  }
  .assur-grid {
    display: flex;
    flex-wrap: wrap;
    gap: 0.25rem 0.65rem;
    color: var(--fg-muted);
  }
  .assur-grid strong { color: var(--fg); }

  .tasks-sec { flex: 1 1 auto; }
  .task-list {
    display: flex;
    flex-direction: column;
    gap: 0.25rem;
  }
  .task-row {
    display: flex;
    justify-content: space-between;
    align-items: flex-start;
    gap: 0.45rem;
    width: 100%;
    text-align: left;
    padding: 0.38rem 0.48rem;
    border: 1px solid var(--border);
    background: var(--bg-elev);
    cursor: pointer;
    color: inherit;
    font: inherit;
  }
  .task-row:hover { border-color: var(--border-strong); background: var(--bg-panel); }
  .task-row.active {
    border-color: var(--accent);
    background: color-mix(in oklab, var(--accent) 9%, var(--bg-elev));
    box-shadow: inset 2.5px 0 0 var(--accent);
  }
  .task-main {
    display: flex;
    flex-direction: column;
    gap: 0.08rem;
    min-width: 0;
  }
  .task-name {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.28rem;
    font-size: 0.72rem;
    color: var(--fg);
  }
  .track-tag {
    font-size: 0.6rem;
    padding: 0 0.26rem;
    border: 1px solid var(--border);
    color: var(--fg-muted);
    border-radius: 2px;
  }
  .task-sub { font-size: 0.67rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .task-metrics { font-size: 0.65rem; }
  .task-score {
    display: flex;
    flex-direction: column;
    align-items: flex-end;
    font-size: 0.74rem;
    white-space: nowrap;
  }

  .code-col {
    min-width: 0;
    min-height: 0;
    display: flex;
    flex-direction: column;
    background: var(--bg-elev);
  }
  .code-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.45rem;
    padding: 0.5rem 0.8rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
    font-size: 0.72rem;
    flex-shrink: 0;
  }
  .code-file-info {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.45rem;
    min-width: 0;
  }
  .code-path {
    font-size: 0.66rem;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
    max-width: 62ch;
  }
  .code-actions {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
  }
  .act-btn {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg);
    padding: 0.2rem 0.52rem;
    font-size: 0.69rem;
    text-decoration: none;
    cursor: pointer;
  }
  .act-btn:hover { border-color: var(--accent); color: var(--accent); }
  .file-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 0.25rem;
    padding: 0.35rem 0.8rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
    flex-shrink: 0;
  }
  .file-tab {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    padding: 0.14rem 0.44rem;
    font-size: 0.67rem;
    cursor: pointer;
  }
  .file-tab.active { border-color: var(--accent); color: var(--accent); font-weight: 600; }

  .code-body {
    flex: 1 1 auto;
    min-height: 0;
    display: flex;
    flex-direction: column;
    overflow: hidden;
  }
  .code-meta {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.45rem;
    padding: 0.32rem 0.8rem;
    font-size: 0.66rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
    flex-shrink: 0;
  }
  .code-pre {
    flex: 1 1 auto;
    margin: 0;
    padding: 0.78rem 0.9rem;
    overflow: auto;
    font-family: var(--font-mono);
    font-size: 0.73rem;
    line-height: 1.5;
    color: var(--fg);
    background: var(--bg-elev);
    white-space: pre;
    tab-size: 4;
  }
  .state-box, .inline-state {
    padding: 1.75rem 1.1rem;
    text-align: center;
    font-size: 0.75rem;
  }
  .state-box p { margin: 0 0 0.7rem; }

  .amark {
    display: inline-block;
    font-family: var(--font-mono);
    font-size: 0.62rem;
    padding: 0.02rem 0.28rem;
    border: 1px solid var(--border);
    border-radius: 3px;
    color: var(--fg-faint);
  }
  .amark.mid { color: var(--fg-muted); border-color: var(--border-strong); }
  .amark.hi {
    border-color: color-mix(in oklab, var(--ok) 45%, var(--border));
    color: var(--ok);
    font-weight: 600;
  }

  @media (max-width: 840px) {
    .dot-dialog { width: calc(100vw - 0.9rem); height: min(92vh, 860px); }
    .dot-grid {
      grid-template-columns: minmax(0, 1fr);
      grid-template-rows: minmax(0, 48%) minmax(0, 52%);
    }
    .makeup-col {
      border-right: none;
      border-bottom: 1px solid var(--border-strong);
    }
  }
</style>
