<script lang="ts">
  // The dev sidebar: Workspace + Library files, this buffer's Outline (values, verdicts, costs),
  // and Presets (starters, examples, carved #syntax frontends, and user-saved snapshots).
  import type { PlaygroundPreset } from '$lib/playground/presets'

  export type SidebarTab = 'files' | 'outline' | 'presets'

  export interface OutlineRow {
    line: number
    endLine: number
    kind: 'def' | 'let' | 'test'
    name: string
    value?: string
    pass?: boolean
    cost: number
    costFrac: number
    params?: string[]
  }

  export interface WorkspaceFileRow {
    id: string
    title: string
    path: string
    dirty: boolean
    active: boolean
    open: boolean
    canDelete: boolean
  }

  type DirNode = { name: string; path: string; dirs: DirNode[]; files: { path: string; name: string }[] }

  interface Props {
    tab: SidebarTab
    rows: OutlineRow[]
    activeLine: number | null
    workspaceFiles: WorkspaceFileRow[]
    filePaths: string[] | null
    openPaths: Set<string>
    activePath: string
    presets: PlaygroundPreset[]
    activePresetId: string
    defaultPresetId: string
    onTab: (t: SidebarTab) => void
    onGoto: (line: number) => void
    onSelectWorkspaceFile: (row: WorkspaceFileRow) => void
    onOpenFile: (path: string, permanent?: boolean) => void
    onNewFile: (name: string) => void
    onDeleteFile: (path: string) => void
    onApplyPreset: (preset: PlaygroundPreset) => void
    onSavePreset: (name: string) => void
    onDeletePreset: (id: string) => void
    onSetDefaultPreset: (id: string) => void
  }

  let {
    tab,
    rows,
    activeLine,
    workspaceFiles,
    filePaths,
    openPaths,
    activePath,
    presets,
    activePresetId,
    defaultPresetId,
    onTab,
    onGoto,
    onSelectWorkspaceFile,
    onOpenFile,
    onNewFile,
    onDeleteFile,
    onApplyPreset,
    onSavePreset,
    onDeletePreset,
    onSetDefaultPreset
  }: Props = $props()

  let filter = $state('')
  let onlyFailing = $state(false)
  const failing = $derived(rows.filter((r) => r.pass === false).length)
  const shown = $derived.by(() => {
    const q = filter.trim().toLowerCase()
    return rows.filter((r) => (!onlyFailing || r.pass === false) && (!q || r.name.toLowerCase().includes(q)))
  })
  const fmt = (n: number) => (n >= 1e6 ? (n / 1e6).toFixed(1) + 'M' : n >= 1e3 ? (n / 1e3).toFixed(1) + 'k' : String(n))

  const workspacePathSet = $derived(new Set(workspaceFiles.map((w) => w.path)))

  const tree = $derived.by(() => {
    const root: DirNode = { name: 'lib', path: 'lib', dirs: [], files: [] }
    const byPath = new Map<string, DirNode>([['lib', root]])
    for (const p of filePaths ?? []) {
      if (workspacePathSet.has(p)) continue
      const segs = p.replace(/^\/(lib\/)?/, '').split('/').filter(Boolean)
      if (segs.length === 0) continue
      let node = root
      for (let i = 0; i < segs.length - 1; i++) {
        const dpath = `${node.path}/${segs[i]}`
        let child = byPath.get(dpath)
        if (!child) {
          child = { name: segs[i], path: dpath, dirs: [], files: [] }
          byPath.set(dpath, child)
          node.dirs.push(child)
        }
        node = child
      }
      node.files.push({ path: p, name: segs[segs.length - 1] })
    }
    const sortDir = (n: DirNode) => {
      n.dirs.sort((a, b) => Number(a.name === 'archive') - Number(b.name === 'archive') || a.name.localeCompare(b.name))
      for (const d of n.dirs) sortDir(d)
    }
    sortDir(root)
    return root
  })

  let libraryOpen = $state(true)
  let collapsed = $state(new Set(['lib/tests', 'lib/archive']))
  function toggleDir(path: string) {
    const next = new Set(collapsed)
    if (next.has(path)) next.delete(path)
    else next.add(path)
    collapsed = next
  }

  let newOpen = $state(false)
  let newName = $state('')

  let savePresetOpen = $state(false)
  let savePresetName = $state('')
  let presetFilter = $state('')

  const filteredPresets = $derived.by(() => {
    const q = presetFilter.trim().toLowerCase()
    if (!q) return presets
    return presets.filter(
      (p) => p.name.toLowerCase().includes(q) || (p.detail?.toLowerCase().includes(q) ?? false)
    )
  })
  const customPresets = $derived(filteredPresets.filter((p) => p.group === 'custom'))
  const starterPresets = $derived(filteredPresets.filter((p) => p.group === 'starter'))
  const examplePresets = $derived(filteredPresets.filter((p) => p.group === 'example'))
  const syntaxPresets = $derived(filteredPresets.filter((p) => p.group === 'syntax'))
</script>

{#snippet dirNode(node: DirNode, depth: number)}
  {#each node.dirs as d (d.path)}
    <button class="dir" style="padding-left:{0.4 + depth * 0.7}rem" onclick={() => toggleDir(d.path)} aria-expanded={!collapsed.has(d.path)}>
      <span class="chev" class:shut={collapsed.has(d.path)}>▾</span>{d.name}
    </button>
    {#if !collapsed.has(d.path)}{@render dirNode(d, depth + 1)}{/if}
  {/each}
  {#each node.files as f (f.path)}
    <div class="file" class:open={openPaths.has(f.path)} class:cur={f.path === activePath} style="padding-left:{0.95 + depth * 0.7}rem">
      <button onclick={() => onOpenFile(f.path)} ondblclick={() => onOpenFile(f.path, true)} title="{f.path} (library · read-only)">{f.name}</button>
    </div>
  {/each}
{/snippet}

{#snippet presetRow(p: PlaygroundPreset, allowDefault: boolean, allowDelete: boolean)}
  <div class="prow" class:cur={p.id === activePresetId}>
    <button class="pbtn" onclick={() => onApplyPreset(p)} title={p.detail ?? p.name}>
      <span class="pname">{p.name}</span>
      {#if p.detail}<span class="pdet">{p.detail}</span>{/if}
    </button>
    {#if allowDefault}
      <button
        class="picon"
        class:star={p.id === defaultPresetId}
        onclick={() => onSetDefaultPreset(p.id)}
        title={p.id === defaultPresetId ? 'Default for new tabs' : 'Set as default for new tabs'}
        aria-label="set {p.name} as default"
      >
        {p.id === defaultPresetId ? '★' : '☆'}
      </button>
    {/if}
    {#if allowDelete}
      <button class="picon del" onclick={() => onDeletePreset(p.id)} title="Delete saved preset" aria-label="delete {p.name}">×</button>
    {/if}
  </div>
{/snippet}

<aside class="side">
  <div class="tabs" role="tablist">
    <button role="tab" class:on={tab === 'files'} aria-selected={tab === 'files'} onclick={() => onTab('files')}>Files</button>
    <button role="tab" class:on={tab === 'outline'} aria-selected={tab === 'outline'} onclick={() => onTab('outline')}>Outline</button>
    <button role="tab" class:on={tab === 'presets'} aria-selected={tab === 'presets'} onclick={() => onTab('presets')}>Presets</button>
  </div>

  {#if tab === 'files'}
    <div class="scroll">
      <div class="sec-hd">
        <span>Workspace</span>
        <button class="sec-act" onclick={() => (newOpen = !newOpen)} title="Create a new workspace file (import with use &quot;./name.disp&quot;)">+ New</button>
      </div>
      {#if newOpen}
        <form
          class="inline-form"
          onsubmit={(e) => {
            e.preventDefault()
            onNewFile(newName)
            newName = ''
            newOpen = false
          }}
        >
          <!-- svelte-ignore a11y_autofocus -->
          <input autofocus bind:value={newName} placeholder="helper.disp" spellcheck="false" autocomplete="off" onkeydown={(e) => e.key === 'Escape' && (newOpen = false)} />
        </form>
      {/if}
      {#each workspaceFiles as wf (wf.path)}
        <div class="file ws" class:open={wf.open} class:cur={wf.active}>
          <button onclick={() => onSelectWorkspaceFile(wf)} title={wf.path}>
            <span>{wf.title}</span>
            {#if wf.dirty}<span class="ws-dirty" title="Unsaved edits">●</span>{/if}
          </button>
          {#if wf.canDelete}
            <button class="del" onclick={() => onDeleteFile(wf.path)} title="Delete workspace file" aria-label="delete {wf.title}">×</button>
          {/if}
        </div>
      {:else}
        <p class="none">No workspace files yet.</p>
      {/each}

      <button class="sec-hd toggle" onclick={() => (libraryOpen = !libraryOpen)} aria-expanded={libraryOpen}>
        <span><span class="chev" class:shut={!libraryOpen}>▾</span>Library</span>
        <span class="sec-tag">read-only</span>
      </button>
      {#if libraryOpen}
        {#if filePaths == null}
          <p class="none">Listing…</p>
        {:else}
          {@render dirNode(tree, 0)}
        {/if}
      {/if}
    </div>
  {:else if tab === 'outline'}
    <div class="filter">
      <input bind:value={filter} placeholder="Filter names" spellcheck="false" autocomplete="off" aria-label="filter names" />
      {#if failing > 0}
        <button class="failchip" class:on={onlyFailing} onclick={() => (onlyFailing = !onlyFailing)} title="Show only failing tests">✗ {failing}</button>
      {/if}
    </div>
    <div class="scroll">
      {#each shown as r (`${r.kind}${r.line}`)}
        <button class="row" class:cur={activeLine != null && activeLine >= r.line && activeLine <= r.endLine} onclick={() => onGoto(r.line)} title="line {r.line}{r.cost ? ` · ${fmt(r.cost)} steps` : ''}">
          {#if r.kind === 'test'}
            <span class="v {r.pass === false ? 'bad' : r.pass ? 'good' : ''}">{r.pass === false ? '✗' : r.pass ? '✓' : '·'}</span>
          {:else}
            <span class="dot" class:priv={r.kind === 'let'}></span>
          {/if}
          <span class="nm" class:isTest={r.kind === 'test'}>{r.name}</span>
          {#if r.value}<span class="val">{r.value}</span>{/if}
          {#if r.cost > 0}<span class="cost" style="width:{Math.max(3, r.costFrac * 26)}px"></span>{/if}
        </button>
      {:else}
        <p class="none">{rows.length ? 'Nothing matches.' : 'No definitions yet. Type name := value.'}</p>
      {/each}
    </div>
  {:else}
    <div class="filter col">
      {#if savePresetOpen}
        <form
          class="save-row"
          onsubmit={(e) => {
            e.preventDefault()
            if (savePresetName.trim()) {
              onSavePreset(savePresetName.trim())
              savePresetName = ''
              savePresetOpen = false
            }
          }}
        >
          <!-- svelte-ignore a11y_autofocus -->
          <input autofocus bind:value={savePresetName} placeholder="Preset name…" spellcheck="false" autocomplete="off" onkeydown={(e) => e.key === 'Escape' && (savePresetOpen = false)} />
          <button type="submit" class="save-ok">Save</button>
        </form>
      {:else}
        <button class="newf" onclick={() => (savePresetOpen = true)} title="Save current workspace files and settings as a reusable preset">
          + Save current as preset
        </button>
      {/if}
      <input bind:value={presetFilter} placeholder="Filter presets…" spellcheck="false" autocomplete="off" aria-label="filter presets" />
    </div>
    <div class="scroll">
      {#if customPresets.length > 0}
        <div class="sec-hd"><span>Saved</span></div>
        {#each customPresets as p (p.id)}
          {@render presetRow(p, true, true)}
        {/each}
      {/if}

      {#if starterPresets.length > 0}
        <div class="sec-hd"><span>Starters</span></div>
        {#each starterPresets as p (p.id)}
          {@render presetRow(p, true, false)}
        {/each}
      {/if}

      {#if examplePresets.length > 0}
        <div class="sec-hd"><span>Examples</span></div>
        {#each examplePresets as p (p.id)}
          {@render presetRow(p, false, false)}
        {/each}
      {/if}

      {#if syntaxPresets.length > 0}
        <div class="sec-hd"><span>Carved #syntax files</span></div>
        {#each syntaxPresets as p (p.id)}
          {@render presetRow(p, false, false)}
        {/each}
      {/if}

      {#if filteredPresets.length === 0}
        <p class="none">No presets match.</p>
      {/if}
    </div>
  {/if}
</aside>

<style>
  .side {
    height: 100%;
    display: flex;
    flex-direction: column;
    min-height: 0;
    background: var(--bg-elev);
    font-size: 0.8rem;
  }
  .tabs {
    display: flex;
    gap: 0.1rem;
    padding: 0.3rem 0.35rem 0;
    border-bottom: 1px solid var(--border);
    flex: none;
  }
  .tabs button {
    flex: 1;
    background: none;
    border: none;
    border-bottom: 2px solid transparent;
    padding: 0.25rem 0.1rem;
    font: inherit;
    font-size: 0.75rem;
    color: var(--fg-faint);
    cursor: pointer;
  }
  .tabs button.on {
    color: var(--fg);
    border-bottom-color: var(--accent);
  }
  .filter {
    flex: none;
    display: flex;
    gap: 0.3rem;
    padding: 0.35rem 0.4rem;
  }
  .filter.col {
    flex-direction: column;
  }
  .filter input,
  .inline-form input {
    flex: 1;
    width: 100%;
    min-width: 0;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    border-radius: 6px;
    padding: 0.18rem 0.45rem;
    font-size: 0.76rem;
    color: var(--fg);
    outline: none;
  }
  .filter input:focus,
  .inline-form input:focus {
    border-color: var(--accent);
  }
  .inline-form {
    padding: 0.15rem 0.25rem 0.3rem;
  }
  .save-row {
    display: flex;
    gap: 0.25rem;
  }
  .save-ok {
    flex: none;
    background: var(--accent);
    color: var(--bg);
    border: none;
    border-radius: 6px;
    padding: 0.16rem 0.5rem;
    font-size: 0.73rem;
    font-weight: 600;
    cursor: pointer;
  }
  .failchip {
    flex: none;
    background: none;
    border: 1px solid color-mix(in oklab, var(--err) 45%, transparent);
    border-radius: 6px;
    color: var(--err);
    font-size: 0.72rem;
    padding: 0 0.4rem;
    cursor: pointer;
  }
  .failchip.on {
    background: color-mix(in oklab, var(--err) 18%, transparent);
  }
  .newf {
    width: 100%;
    background: none;
    border: 1px dashed var(--border-strong);
    border-radius: 6px;
    padding: 0.2rem;
    font-size: 0.75rem;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .newf:hover {
    color: var(--fg);
    border-color: var(--accent);
  }
  .scroll {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 0.2rem 0.25rem 0.6rem;
    scrollbar-width: thin;
  }
  .sec-hd {
    display: flex;
    align-items: center;
    justify-content: space-between;
    padding: 0.42rem 0.35rem 0.18rem;
    font-size: 0.67rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: var(--fg-faint);
  }
  .sec-hd.toggle {
    width: 100%;
    background: none;
    border: none;
    border-top: 1px solid var(--border);
    margin-top: 0.45rem;
    padding-top: 0.5rem;
    cursor: pointer;
    text-align: left;
  }
  .sec-hd.toggle:hover {
    color: var(--fg-muted);
  }
  .sec-tag {
    font-weight: 500;
    text-transform: none;
    letter-spacing: 0;
    font-size: 0.66rem;
    opacity: 0.75;
  }
  .sec-act {
    background: none;
    border: none;
    color: var(--accent);
    font-size: 0.7rem;
    font-weight: 600;
    text-transform: none;
    letter-spacing: 0;
    cursor: pointer;
    padding: 0.05rem 0.25rem;
    border-radius: 4px;
  }
  .sec-act:hover {
    background: var(--bg-panel-hover);
  }
  .row {
    display: flex;
    align-items: center;
    gap: 0.35rem;
    width: 100%;
    padding: 0.1rem 0.35rem;
    background: none;
    border: none;
    border-radius: 5px;
    text-align: left;
    font-family: var(--font-mono);
    font-size: 0.73rem;
    color: var(--fg);
    cursor: pointer;
    white-space: nowrap;
  }
  .row:hover {
    background: var(--bg-panel-hover);
  }
  .row.cur {
    background: color-mix(in oklab, var(--accent) 16%, transparent);
  }
  .dot {
    flex: none;
    width: 0.42rem;
    height: 0.42rem;
    margin: 0 0.12rem;
    border-radius: 50%;
    background: var(--hl-fn);
  }
  .dot.priv {
    background: none;
    border: 1.2px solid var(--fg-faint);
  }
  .v {
    flex: none;
    width: 0.7rem;
    text-align: center;
    color: var(--fg-faint);
  }
  .v.good {
    color: var(--ok);
  }
  .v.bad {
    color: var(--err);
  }
  .nm {
    flex: 0 1 auto;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .nm.isTest {
    color: var(--fg-muted);
  }
  .val {
    flex: 1 1 0;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    color: var(--fg-faint);
    font-size: 0.68rem;
  }
  .cost {
    flex: none;
    height: 3px;
    margin-left: auto;
    border-radius: 2px;
    background: var(--warn);
    opacity: 0.8;
  }
  .none {
    margin: 0;
    padding: 0.45rem 0.5rem;
    color: var(--fg-faint);
    font-size: 0.75rem;
  }
  .dir {
    display: block;
    width: 100%;
    background: none;
    border: none;
    text-align: left;
    color: var(--fg-muted);
    font-size: 0.74rem;
    font-weight: 600;
    padding-top: 0.12rem;
    padding-bottom: 0.1rem;
    cursor: pointer;
    border-radius: 5px;
  }
  .dir:hover {
    background: var(--bg-panel-hover);
  }
  .chev {
    display: inline-block;
    width: 0.85em;
    font-size: 0.62rem;
    color: var(--fg-faint);
    transition: transform 0.12s ease;
  }
  .chev.shut {
    transform: rotate(-90deg);
  }
  .file {
    display: flex;
    align-items: center;
    border-radius: 5px;
  }
  .file.ws {
    padding-left: 0.35rem;
  }
  .file:hover {
    background: var(--bg-panel-hover);
  }
  .file > button:first-child {
    flex: 1;
    min-width: 0;
    display: flex;
    align-items: center;
    gap: 0.3rem;
    background: none;
    border: none;
    padding: 0.14rem 0.25rem;
    text-align: left;
    font-family: var(--font-mono);
    font-size: 0.73rem;
    color: var(--fg-muted);
    cursor: pointer;
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .file.open > button:first-child {
    color: var(--fg);
  }
  .file.cur {
    background: color-mix(in oklab, var(--accent) 16%, transparent);
  }
  .ws-dirty {
    color: var(--warn);
    font-size: 0.52rem;
    flex: none;
  }
  .del {
    flex: none;
    background: none;
    border: none;
    color: var(--fg-faint);
    cursor: pointer;
    padding: 0 0.25rem;
  }
  .del:hover {
    color: var(--err);
  }
  .prow {
    display: flex;
    align-items: center;
    gap: 0.1rem;
    border-radius: 6px;
    margin-top: 0.08rem;
  }
  .prow:hover {
    background: var(--bg-panel-hover);
  }
  .prow.cur {
    background: color-mix(in oklab, var(--accent) 16%, transparent);
  }
  .pbtn {
    flex: 1;
    min-width: 0;
    display: flex;
    flex-direction: column;
    gap: 0.06rem;
    padding: 0.26rem 0.4rem;
    background: none;
    border: none;
    text-align: left;
    cursor: pointer;
  }
  .pname {
    font-size: 0.76rem;
    color: var(--fg);
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .pdet {
    font-size: 0.67rem;
    color: var(--fg-faint);
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .picon {
    flex: none;
    background: none;
    border: none;
    color: var(--fg-faint);
    font-size: 0.78rem;
    padding: 0.15rem 0.28rem;
    cursor: pointer;
    border-radius: 4px;
  }
  .picon:hover {
    color: var(--fg);
  }
  .picon.star {
    color: var(--warn);
  }
</style>
