<script lang="ts">
  /// Universal implementation code popup modal for any benchmark variant (Disp, CLBG, PLB, TechEmpower).
  import { fade, scale } from 'svelte/transition'
  import ReadOnlySyntaxPicker from '$lib/components/ReadOnlySyntaxPicker.svelte'
  import LangLogo from '$lib/status/LangLogo.svelte'

  export interface CodeModalTarget {
    title: string
    langId: string
    langLabel: string
    assurance?: number
    assuranceClass?: string
    variant: string
    metrics?: string
    sourceFile?: string
    codeUrl?: string
  }

  interface Props {
    target: CodeModalTarget | null
    onClose: () => void
  }

  let { target, onClose }: Props = $props()

  interface RepoFile {
    name: string
    path: string
    downloadUrl: string
  }

  interface LoadedSource {
    filename: string
    code: string
    files?: RepoFile[]
    error?: string
  }

  // Session cache so re-opening any variant is instant
  const cache = new Map<string, LoadedSource>()
  const rawFileCache = new Map<string, string>()

  let loading = $state(false)
  let loaded = $state<LoadedSource | null>(null)
  let activeFilePath = $state<string>('')
  let copied = $state(false)
  let projection = $state<string | null>(null)
  const displayed = $derived(projection ?? loaded?.code ?? '')

  const CODE_EXT_RE = /\.(rs|c|cc|cpp|cxx|h|hpp|go|zig|nim|py|js|mjs|ts|java|kt|cs|fs|hs|ml|rb|ex|exs|erl|cr|dart|swift|jl|php|pl|lua|d|adb|ads|chpl|lisp|rkt|disp)$/i
  const ENTRY_NAME_RE = /(main|server|app|index|program|handler|benchmark|http|web)/i

  async function fetchRaw(url: string): Promise<string> {
    if (rawFileCache.has(url)) return rawFileCache.get(url)!
    const res = await fetch(url)
    if (!res.ok) throw new Error(`HTTP ${res.status}`)
    const txt = await res.text()
    rawFileCache.set(url, txt)
    return txt
  }

  async function listGitHubFiles(apiUrl: string, depth = 0): Promise<RepoFile[]> {
    const res = await fetch(apiUrl, { headers: { Accept: 'application/vnd.github.v3+json' } })
    if (!res.ok) throw new Error(`GitHub API ${res.status}`)
    const items = (await res.json()) as { type: string; name: string; path: string; url: string; download_url?: string }[]
    if (!Array.isArray(items)) return []

    const files: RepoFile[] = []
    const subdirs: { name: string; url: string }[] = []
    for (const it of items) {
      if (it.type === 'file' && it.download_url && CODE_EXT_RE.test(it.name)) {
        files.push({ name: it.name, path: it.path, downloadUrl: it.download_url })
      } else if (it.type === 'dir' && depth < 1 && /^(src|app|lib|cmd|source|handlers|Controllers|Sources)$/i.test(it.name)) {
        subdirs.push({ name: it.name, url: it.url })
      }
    }
    if (files.length < 3 && subdirs.length > 0) {
      for (const sd of subdirs.slice(0, 2)) {
        try {
          const nested = await listGitHubFiles(sd.url, depth + 1)
          files.push(...nested)
        } catch {}
      }
    }
    return files.sort((a, b) => {
      const ae = ENTRY_NAME_RE.test(a.name) ? 0 : 1
      const be = ENTRY_NAME_RE.test(b.name) ? 0 : 1
      return ae - be || a.name.localeCompare(b.name)
    })
  }

  async function loadTarget(t: CodeModalTarget) {
    copied = false
    projection = null
    const key = t.sourceFile || t.codeUrl || `${t.langId}:${t.variant}`
    if (cache.has(key)) {
      const hit = cache.get(key)!
      loaded = hit
      activeFilePath = hit.files?.[0]?.path ?? hit.filename
      loading = false
      return
    }

    loading = true
    loaded = null

    try {
      // 1. Local Disp `.disp` source (lazy Vite raw import)
      if (t.sourceFile) {
        const mod = await import('$lib/status/disp-bench-sources')
        const code = mod.DISP_BENCH_SOURCES[t.sourceFile]
        if (code != null) {
          const res: LoadedSource = { filename: t.sourceFile, code }
          cache.set(key, res)
          loaded = res
          activeFilePath = res.filename
          return
        }
      }

      const url = t.codeUrl ?? ''
      if (!url) {
        loaded = { filename: t.variant, code: '', error: 'No public source URL available for this entry.' }
        return
      }

      // 2. Debian Benchmarks Game HTML page (sends Access-Control-Allow-Origin: *)
      if (url.includes('benchmarksgame-team.pages.debian.net')) {
        const html = await fetchRaw(url)
        const doc = new DOMParser().parseFromString(html, 'text/html')
        const pre = doc.querySelector('pre')
        const code = (pre?.textContent ?? '').replace(/^\uFEFF?\s*\n/, '')
        if (!code.trim()) throw new Error('Could not find source block in CLBG page')
        const res: LoadedSource = { filename: url.split('/').pop() ?? t.variant, code }
        cache.set(key, res)
        loaded = res
        activeFilePath = res.filename
        return
      }

      // 3. Direct GitHub blob -> raw.githubusercontent.com (PLB & Disp GitHub)
      const blobMatch = url.match(/^https:\/\/github\.com\/([^/]+)\/([^/]+)\/blob\/([^/]+)\/(.+)$/)
      if (blobMatch) {
        const rawUrl = `https://raw.githubusercontent.com/${blobMatch[1]}/${blobMatch[2]}/${blobMatch[3]}/${blobMatch[4]}`
        const code = await fetchRaw(rawUrl)
        const res: LoadedSource = { filename: blobMatch[4]!, code }
        cache.set(key, res)
        loaded = res
        activeFilePath = res.filename
        return
      }

      // 4. GitHub directory tree (TechEmpower FrameworkBenchmarks)
      const treeMatch = url.match(/^https:\/\/github\.com\/([^/]+)\/([^/]+)\/tree\/([^/]+)\/(.+)$/)
      if (treeMatch) {
        const apiUrl = `https://api.github.com/repos/${treeMatch[1]}/${treeMatch[2]}/contents/${treeMatch[4]}?ref=${treeMatch[3]}`
        const files = await listGitHubFiles(apiUrl)
        if (files.length === 0) {
          loaded = { filename: t.variant, code: '', error: 'Framework directory contains nested sources — open on GitHub to browse.' }
          return
        }
        const first = files[0]!
        const code = await fetchRaw(first.downloadUrl)
        const res: LoadedSource = { filename: first.name, code, files }
        cache.set(key, res)
        loaded = res
        activeFilePath = first.path
        return
      }

      loaded = { filename: t.variant, code: '', error: 'External reference (PDF / non-source URL) — open directly below.' }
    } catch (err) {
      const msg = err instanceof Error ? err.message : String(err)
      loaded = {
        filename: t.variant,
        code: '',
        error: `Couldn’t fetch source inline (${msg}). Open the original source page instead.`,
      }
    } finally {
      loading = false
    }
  }

  async function selectRepoFile(f: RepoFile) {
    if (!loaded) return
    projection = null
    activeFilePath = f.path
    loading = true
    copied = false
    try {
      const code = await fetchRaw(f.downloadUrl)
      loaded = { ...loaded, filename: f.name, code, error: undefined }
    } catch (err) {
      const msg = err instanceof Error ? err.message : String(err)
      loaded = { ...loaded, error: `Couldn’t load ${f.name} (${msg}).` }
    } finally {
      loading = false
    }
  }

  async function copyCode() {
    if (!loaded?.code) return
    try {
      await navigator.clipboard.writeText(displayed)
      copied = true
      setTimeout(() => (copied = false), 1400)
    } catch {}
  }

  $effect(() => {
    if (target) {
      void loadTarget(target)
    } else {
      loaded = null
      loading = false
    }
  })

  function onKeydown(ev: KeyboardEvent) {
    if (target && ev.key === 'Escape') {
      ev.preventDefault()
      onClose()
    }
  }

  const lineCount = $derived(displayed ? displayed.replace(/\n$/, '').split('\n').length : 0)
</script>

<svelte:window onkeydown={onKeydown} />

{#if target}
  <!-- svelte-ignore a11y_no_static_element_interactions -->
  <!-- svelte-ignore a11y_click_events_have_key_events -->
  <div
    class="modal-backdrop"
    transition:fade={{ duration: 140 }}
    onclick={onClose}
  >
    <!-- svelte-ignore a11y_click_events_have_key_events -->
    <div
      class="modal-card"
      role="dialog"
      aria-modal="true"
      tabindex="-1"
      aria-label={`${target.langLabel} ${target.variant} implementation code`}
      transition:scale={{ duration: 160, start: 0.97 }}
      onclick={ev => ev.stopPropagation()}
    >
      <div class="modal-head">
        <div class="modal-title-group">
          <LangLogo id={target.langId} size={20} />
          <div>
            <div class="modal-title mono">
              <strong>{target.langLabel}</strong>
              {#if target.assurance != null}
                <span class="amark" class:hi={target.assurance >= 85} class:mid={target.assurance >= 60 && target.assurance < 85} title={`Continuous assurance ${target.assurance.toFixed(1)}/100${target.assuranceClass ? ` (${target.assuranceClass})` : ''}`}>{target.assurance.toFixed(1)}</span>
              {/if}
              <span class="muted">· {target.variant}</span>
            </div>
            <div class="modal-sub mono muted">
              {target.title}{#if target.metrics} · {target.metrics}{/if}
            </div>
          </div>
        </div>
        <div class="modal-actions mono">
          {#if loaded?.code}
            <button type="button" class="act-btn" onclick={copyCode}>
              {copied ? 'Copied ✓' : projection === null ? 'Copy' : 'Copy view'}
            </button>
          {/if}
          {#if target.codeUrl}
            <a class="act-btn" href={target.codeUrl} target="_blank" rel="noreferrer">
              Open original
            </a>
          {/if}
          <button type="button" class="close-btn" aria-label="Close code viewer" onclick={onClose}>✕</button>
        </div>
      </div>

      {#if loaded?.files && loaded.files.length > 1}
        <div class="file-tabs mono">
          {#each loaded.files.slice(0, 12) as f (f.path)}
            <button
              type="button"
              class="file-tab"
              class:active={activeFilePath === f.path}
              onclick={() => void selectRepoFile(f)}
            >{f.name}</button>
          {/each}
        </div>
      {/if}

      <div class="modal-body">
        {#if loading && !loaded?.code}
          <div class="state-box mono muted">Fetching implementation source…</div>
        {:else if loaded?.error}
          <div class="state-box mono muted">
            <p>{loaded.error}</p>
            {#if target.codeUrl}
              <a class="act-btn" href={target.codeUrl} target="_blank" rel="noreferrer">
                Open source in new tab
              </a>
            {/if}
          </div>
        {:else if loaded?.code}
          <div class="code-meta mono muted">
            <span>{loaded.filename}</span>
            {#if loaded.filename.endsWith('.disp')}
              {#key loaded.filename}
                <ReadOnlySyntaxPicker source={loaded.code} onChange={text => {
                  copied = false
                  projection = text
                }} />
              {/key}
            {/if}
            <span>{lineCount.toLocaleString()} lines · {displayed.length.toLocaleString()} chars</span>
          </div>
          <pre class="modal-pre"><code>{displayed}</code></pre>
        {/if}
      </div>
    </div>
  </div>
{/if}

<style>
  .modal-backdrop {
    position: fixed;
    inset: 0;
    z-index: 9000;
    background: rgba(15, 23, 42, 0.48);
    backdrop-filter: blur(2px);
    display: flex;
    align-items: center;
    justify-content: center;
    padding: 1.25rem;
  }
  .modal-card {
    width: min(920px, 100%);
    max-height: min(82vh, 780px);
    display: flex;
    flex-direction: column;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    box-shadow: 0 22px 60px rgba(0, 0, 0, 0.28);
    overflow: hidden;
  }
  .modal-head {
    display: flex;
    flex-wrap: wrap;
    justify-content: space-between;
    align-items: center;
    gap: 0.6rem;
    padding: 0.7rem 0.9rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
  }
  .modal-title-group {
    display: flex;
    align-items: center;
    gap: 0.55rem;
    min-width: 0;
  }
  .modal-title {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem;
    font-size: 0.85rem;
    color: var(--fg);
  }
  .modal-sub {
    font-size: 0.7rem;
    margin-top: 0.1rem;
  }
  .modal-actions {
    display: inline-flex;
    align-items: center;
    gap: 0.35rem;
  }
  .act-btn {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg);
    padding: 0.22rem 0.55rem;
    font-size: 0.71rem;
    text-decoration: none;
    cursor: pointer;
  }
  .act-btn:hover {
    border-color: var(--accent);
    color: var(--accent);
  }
  .close-btn {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    width: 26px;
    height: 26px;
    font-size: 0.78rem;
    cursor: pointer;
  }
  .close-btn:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .file-tabs {
    display: flex;
    flex-wrap: wrap;
    gap: 0.25rem;
    padding: 0.4rem 0.9rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
  }
  .file-tab {
    border: 1px solid var(--border);
    background: var(--bg-elev);
    color: var(--fg-muted);
    padding: 0.15rem 0.45rem;
    font-size: 0.68rem;
    cursor: pointer;
  }
  .file-tab.active {
    border-color: var(--accent);
    color: var(--accent);
    font-weight: 600;
  }
  .modal-body {
    flex: 1 1 auto;
    min-height: 0;
    display: flex;
    flex-direction: column;
    overflow: hidden;
  }
  .code-meta {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    overflow-wrap: anywhere;
    justify-content: space-between;
    gap: 0.5rem;
    padding: 0.35rem 0.9rem;
    font-size: 0.68rem;
    border-bottom: 1px solid var(--border);
    background: var(--bg);
  }
  .modal-pre {
    flex: 1 1 auto;
    margin: 0;
    padding: 0.85rem 0.95rem;
    overflow: auto;
    font-family: var(--font-mono);
    font-size: 0.74rem;
    line-height: 1.5;
    color: var(--fg);
    background: var(--bg-elev);
    white-space: pre;
    tab-size: 4;
  }
  .state-box {
    padding: 2rem 1.25rem;
    text-align: center;
    font-size: 0.78rem;
  }
  .state-box p {
    margin: 0 0 0.75rem;
  }
  .amark {
    display: inline-block;
    font-family: var(--font-mono);
    font-size: 0.62rem;
    padding: 0.02rem 0.28rem;
    border: 1px solid var(--border);
    border-radius: 3px;
    color: var(--fg-faint);
  }
  .amark.mid {
    color: var(--fg-muted);
    border-color: var(--border-strong);
  }
  .amark.hi {
    border-color: color-mix(in oklab, var(--ok) 45%, var(--border));
    color: var(--ok);
    font-weight: 600;
  }
  .mono { font-family: var(--font-mono); }
  .muted { color: var(--fg-muted); }
</style>
