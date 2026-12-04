<script lang="ts">
  import {
    SCREENSHOT_STYLES,
    canvasToPngBlob,
    renderScreenshotCanvas,
    type ScreenshotStyleId
  } from '$lib/playground/screenshot'

  interface Props {
    open: boolean
    code: string
    title: string
    defaultShowInlays?: boolean
    onClose: () => void
    onCopyLink: () => Promise<void> | void
    onToast?: (msg: string, tone?: 'info' | 'warn') => void
  }

  let {
    open,
    code,
    title,
    defaultShowInlays = true,
    onClose,
    onCopyLink,
    onToast
  }: Props = $props()

  const LS_SHOT_PREFS = 'disp-playground-shot-prefs'

  let styleId = $state<ScreenshotStyleId>('grove-dusk')
  let showInlays = $state(true)
  let showLineNumbers = $state(false)
  let showHeader = $state(false)
  let showFooter = $state(false)
  let scale = $state<2 | 3>(2)

  let previewUrl = $state<string | null>(null)
  let dims = $state<{ w: number; h: number }>({ w: 0, h: 0 })
  let inlayCount = $state(0)
  let busy = $state(false)
  let copiedKind = $state<'png' | 'link' | null>(null)
  let lastCanvas: HTMLCanvasElement | null = null
  let renderSeq = 0
  let prefsLoaded = false

  function loadPrefs() {
    if (prefsLoaded) return
    prefsLoaded = true
    try {
      const raw = JSON.parse(localStorage.getItem(LS_SHOT_PREFS) ?? '{}') as Record<string, unknown>
      if (typeof raw.styleId === 'string' && SCREENSHOT_STYLES.some((s) => s.id === raw.styleId)) {
        styleId = raw.styleId as ScreenshotStyleId
      }
      if (typeof raw.showLineNumbers === 'boolean') showLineNumbers = raw.showLineNumbers
      if (typeof raw.showHeader === 'boolean') showHeader = raw.showHeader
      if (typeof raw.showFooter === 'boolean') showFooter = raw.showFooter
      if (raw.scale === 2 || raw.scale === 3) scale = raw.scale
    } catch {}
  }

  function savePrefs() {
    try {
      localStorage.setItem(
        LS_SHOT_PREFS,
        JSON.stringify({ styleId, showLineNumbers, showHeader, showFooter, scale })
      )
    } catch {}
  }

  // Sync default inlay toggle from editor each time the modal opens
  $effect(() => {
    if (open) {
      loadPrefs()
      showInlays = defaultShowInlays
      copiedKind = null
    }
  })

  // Re-render preview whenever open + options/code change
  $effect(() => {
    if (!open) return
    const opts = {
      styleId,
      showInlays,
      showLineNumbers,
      showHeader,
      showFooter,
      scale,
      title
    }
    const src = code
    const seq = ++renderSeq
    busy = true
    void renderScreenshotCanvas(src, opts)
      .then((res) => {
        if (seq !== renderSeq) return
        lastCanvas = res.canvas
        dims = { w: res.width * opts.scale, h: res.height * opts.scale }
        inlayCount = res.inlayCount
        previewUrl = res.canvas.toDataURL('image/png')
      })
      .finally(() => {
        if (seq === renderSeq) busy = false
      })
  })

  function pickStyle(id: ScreenshotStyleId) {
    styleId = id
    savePrefs()
  }

  function toggleOpt(which: 'inlays' | 'lines' | 'header' | 'footer') {
    if (which === 'inlays') showInlays = !showInlays
    else if (which === 'lines') showLineNumbers = !showLineNumbers
    else if (which === 'header') showHeader = !showHeader
    else showFooter = !showFooter
    savePrefs()
  }

  function setScale(s: 2 | 3) {
    scale = s
    savePrefs()
  }

  function fileSlug(): string {
    const base = (title || 'playground').replace(/\.disp$/i, '').replace(/[^a-z0-9._-]+/gi, '-')
    return `${base || 'playground'}-${styleId}.png`
  }

  async function copyPng() {
    if (!lastCanvas) return
    try {
      const blob = await canvasToPngBlob(lastCanvas)
      if (typeof ClipboardItem === 'undefined' || !navigator.clipboard?.write) {
        downloadPng()
        onToast?.('Clipboard image copy is unavailable here — downloaded PNG instead.', 'warn')
        return
      }
      await navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })])
      copiedKind = 'png'
      onToast?.('Screenshot PNG copied to clipboard.')
      setTimeout(() => {
        if (copiedKind === 'png') copiedKind = null
      }, 1800)
    } catch {
      downloadPng()
      onToast?.('Clipboard blocked image write — downloaded PNG instead.', 'warn')
    }
  }

  function downloadPng() {
    if (!lastCanvas) return
    const url = lastCanvas.toDataURL('image/png')
    const a = document.createElement('a')
    a.href = url
    a.download = fileSlug()
    document.body.appendChild(a)
    a.click()
    a.remove()
    onToast?.(`Saved ${fileSlug()}`)
  }

  async function copyLink() {
    await onCopyLink()
    copiedKind = 'link'
    setTimeout(() => {
      if (copiedKind === 'link') copiedKind = null
    }, 1800)
  }

  function onKey(e: KeyboardEvent) {
    if (!open) return
    if (e.key === 'Escape') {
      e.preventDefault()
      onClose()
    }
  }
</script>

<svelte:window onkeydown={onKey} />

{#if open}
  <div class="shot-back" role="presentation" onclick={(e) => e.target === e.currentTarget && onClose()}>
    <div class="shot-modal" role="dialog" aria-modal="true" aria-label="Export code screenshot">
      <div class="shot-head">
        <div class="shot-title-row">
          <h2>Export screenshot</h2>
          {#if dims.w > 0}
            <span class="shot-meta">
              {dims.w}×{dims.h}px
              {#if showInlays}
                · {inlayCount} {inlayCount === 1 ? 'type hint' : 'type hints'}
              {/if}
            </span>
          {/if}
        </div>
        <button class="shot-close" onclick={onClose} aria-label="Close">×</button>
      </div>

      <div class="shot-controls">
        <div class="style-strip" role="radiogroup" aria-label="Screenshot style">
          {#each SCREENSHOT_STYLES as st}
            <button
              type="button"
              role="radio"
              aria-checked={styleId === st.id}
              class="style-chip"
              class:on={styleId === st.id}
              onclick={() => pickStyle(st.id)}
              title={st.tagline}
            >
              <span class="swatch" style="background:{st.swatch[0]}">
                <span class="swatch-card" style="background:{st.swatch[1]}">
                  <span class="swatch-bar" style="background:{st.swatch[2]}"></span>
                </span>
              </span>
              <span class="style-name">{st.label}</span>
            </button>
          {/each}
        </div>

        <div class="opts-row">
          <button type="button" class="opt-pill" class:on={showInlays} aria-pressed={showInlays} onclick={() => toggleOpt('inlays')}>
            <i class="dot" class:on={showInlays}></i>Type hints
          </button>
          <button type="button" class="opt-pill" class:on={showLineNumbers} aria-pressed={showLineNumbers} onclick={() => toggleOpt('lines')}>
            <i class="dot" class:on={showLineNumbers}></i>Line numbers
          </button>
          <button type="button" class="opt-pill" class:on={showHeader} aria-pressed={showHeader} onclick={() => toggleOpt('header')}>
            <i class="dot" class:on={showHeader}></i>Title bar
          </button>
          <button type="button" class="opt-pill" class:on={showFooter} aria-pressed={showFooter} onclick={() => toggleOpt('footer')}>
            <i class="dot" class:on={showFooter}></i>disp-lang.net
          </button>
          <span class="opts-grow"></span>
          <div class="scale-seg" role="group" aria-label="Export resolution">
            <button type="button" class:on={scale === 2} onclick={() => setScale(2)}>2×</button>
            <button type="button" class:on={scale === 3} onclick={() => setScale(3)}>3×</button>
          </div>
        </div>
      </div>

      <div class="shot-preview">
        {#if previewUrl}
          <img
            src={previewUrl}
            alt="Rendered Disp code screenshot preview"
            class="preview-img"
            class:dimmed={busy}
          />
        {:else}
          <div class="preview-loading">Rendering…</div>
        {/if}
      </div>

      <div class="shot-foot">
        <button type="button" class="btn-sec" onclick={() => void copyLink()}>
          {copiedKind === 'link' ? '✓ Link copied' : 'Copy playground link'}
        </button>
        <span class="opts-grow"></span>
        <button type="button" class="btn-sec" onclick={downloadPng} disabled={!previewUrl}>
          Download PNG
        </button>
        <button type="button" class="btn-pri" onclick={() => void copyPng()} disabled={!previewUrl}>
          {copiedKind === 'png' ? '✓ Copied PNG' : 'Copy PNG'}
        </button>
      </div>
    </div>
  </div>
{/if}

<style>
  .shot-back {
    position: fixed;
    inset: 0;
    z-index: 300;
    display: flex;
    align-items: center;
    justify-content: center;
    padding: 1.5rem;
    background: color-mix(in oklab, var(--bg) 52%, rgba(0, 0, 0, 0.56));
    backdrop-filter: blur(4px);
  }
  .shot-modal {
    width: min(940px, 95vw);
    max-height: 92vh;
    display: flex;
    flex-direction: column;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    border-radius: 14px;
    box-shadow: var(--shadow-lift);
    overflow: hidden;
  }
  .shot-head {
    display: flex;
    align-items: center;
    justify-content: space-between;
    padding: 0.72rem 1rem;
    border-bottom: 1px solid var(--border);
  }
  .shot-title-row {
    display: flex;
    align-items: baseline;
    gap: 0.7rem;
    flex-wrap: wrap;
  }
  .shot-head h2 {
    margin: 0;
    font-family: var(--font-display);
    font-size: 1rem;
    font-weight: 500;
    color: var(--fg);
  }
  .shot-meta {
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-faint);
  }
  .shot-close {
    width: 1.75rem;
    height: 1.75rem;
    display: grid;
    place-items: center;
    border: none;
    border-radius: 6px;
    background: none;
    color: var(--fg-muted);
    font-size: 1.15rem;
    cursor: pointer;
  }
  .shot-close:hover {
    background: var(--bg-panel-hover);
    color: var(--fg);
  }

  .shot-controls {
    display: flex;
    flex-direction: column;
    gap: 0.55rem;
    padding: 0.72rem 1rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg-panel);
  }
  .style-strip {
    display: flex;
    flex-wrap: wrap;
    gap: 0.42rem;
  }
  .style-chip {
    display: inline-flex;
    align-items: center;
    gap: 0.48rem;
    padding: 0.34rem 0.62rem 0.34rem 0.4rem;
    border: 1px solid var(--border);
    border-radius: 8px;
    background: var(--bg-elev);
    color: var(--fg-muted);
    font-size: 0.78rem;
    cursor: pointer;
    transition: border-color 0.12s, color 0.12s, background 0.12s;
  }
  .style-chip:hover {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .style-chip.on {
    border-color: var(--accent);
    background: color-mix(in oklab, var(--accent) 12%, var(--bg-elev));
    color: var(--fg);
    font-weight: 500;
  }
  .swatch {
    width: 24px;
    height: 18px;
    border-radius: 4px;
    padding: 3px;
    display: flex;
    align-items: center;
    justify-content: center;
    border: 1px solid rgba(128, 128, 128, 0.25);
    flex: none;
  }
  .swatch-card {
    width: 100%;
    height: 100%;
    border-radius: 2px;
    overflow: hidden;
    display: flex;
    flex-direction: column;
  }
  .swatch-bar {
    height: 2px;
    width: 100%;
  }

  .opts-row {
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 0.4rem;
  }
  .opt-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
    padding: 0.26rem 0.58rem;
    border: 1px solid var(--border);
    border-radius: 999px;
    background: var(--bg-elev);
    color: var(--fg-muted);
    font-size: 0.75rem;
    cursor: pointer;
  }
  .opt-pill:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .opt-pill.on {
    color: var(--fg);
    border-color: color-mix(in oklab, var(--accent) 52%, var(--border));
    background: color-mix(in oklab, var(--accent) 10%, var(--bg-elev));
  }
  .dot {
    width: 6px;
    height: 6px;
    border-radius: 50%;
    background: var(--fg-faint);
    opacity: 0.45;
  }
  .dot.on {
    background: var(--accent);
    opacity: 1;
  }
  .opts-grow {
    flex: 1;
  }
  .scale-seg {
    display: inline-flex;
    border: 1px solid var(--border);
    border-radius: 7px;
    overflow: hidden;
    background: var(--bg-elev);
  }
  .scale-seg button {
    padding: 0.22rem 0.5rem;
    border: none;
    background: none;
    font-family: var(--font-mono);
    font-size: 0.72rem;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .scale-seg button.on {
    background: color-mix(in oklab, var(--accent) 18%, transparent);
    color: var(--fg);
    font-weight: 600;
  }

  .shot-preview {
    flex: 1;
    min-height: 180px;
    overflow: auto;
    display: flex;
    align-items: center;
    justify-content: center;
    padding: 1.15rem;
    background:
      radial-gradient(circle at 1px 1px, color-mix(in oklab, var(--fg-faint) 18%, transparent) 1px, transparent 0)
        0 0 / 16px 16px,
      var(--bg-code);
  }
  .preview-img {
    display: block;
    max-width: 100%;
    max-height: 54vh;
    width: auto;
    height: auto;
    border-radius: 10px;
    box-shadow: 0 14px 36px -10px rgba(0, 0, 0, 0.35);
    transition: opacity 0.12s;
  }
  .preview-img.dimmed {
    opacity: 0.72;
  }
  .preview-loading {
    font-size: 0.84rem;
    color: var(--fg-faint);
  }

  .shot-foot {
    display: flex;
    align-items: center;
    gap: 0.5rem;
    padding: 0.72rem 1rem;
    border-top: 1px solid var(--border);
    background: var(--bg-elev);
  }
  .btn-sec {
    padding: 0.42rem 0.78rem;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    background: var(--bg-panel);
    color: var(--fg);
    font-size: 0.8rem;
    font-weight: 500;
    cursor: pointer;
  }
  .btn-sec:hover:not(:disabled) {
    background: var(--bg-panel-hover);
  }
  .btn-pri {
    padding: 0.42rem 0.92rem;
    border: 1px solid color-mix(in oklab, var(--accent) 70%, transparent);
    border-radius: 8px;
    background: var(--accent);
    color: #fff;
    font-size: 0.8rem;
    font-weight: 600;
    cursor: pointer;
  }
  .btn-pri:hover:not(:disabled) {
    filter: brightness(1.06);
  }
  .btn-sec:disabled,
  .btn-pri:disabled {
    opacity: 0.5;
    cursor: default;
  }
</style>
