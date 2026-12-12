<script lang="ts">
  import { onMount } from 'svelte'
  import LangLogo from './LangLogo.svelte'
  import type { HvLangRow } from './benchmarks'

  interface Props {
    languages: HvLangRow[]
    selected?: string
    readout: (lang: HvLangRow) => string
    onPick: (id: string) => void
    onDismiss: () => void
  }

  let { languages, selected, readout, onPick, onDismiss }: Props = $props()
  let dialog: HTMLDialogElement
  onMount(() => dialog.showModal())
</script>

<dialog bind:this={dialog} aria-labelledby="nearby-title" onclose={onDismiss} closedby="any">
  <header>
    <strong id="nearby-title">Nearby languages ({languages.length})</strong>
    <button type="button" aria-label="Close" onclick={() => dialog.close()}>×</button>
  </header>
  {#each languages as lang (lang.id)}
    <button type="button" class="choice" aria-pressed={lang.id === selected}
      onclick={() => { dialog.close(); onPick(lang.id) }}>
      <LangLogo id={lang.id} size={18} />
      <span class="values"><strong>{lang.label}</strong><small>{readout(lang)}</small></span>
      {#if lang.id === selected}<span aria-hidden="true">✓</span>{/if}
    </button>
  {/each}
</dialog>

<style>
  dialog {
    position: fixed;
    width: min(100%, 30rem);
    max-width: none;
    max-height: 55dvh;
    margin: auto auto 0;
    padding: 0 0 max(0.5rem, env(safe-area-inset-bottom));
    color: var(--fg);
    border: 1px solid var(--border-strong);
    border-radius: 14px 14px 0 0;
    background: var(--bg-elev);
    overscroll-behavior: contain;
    font-size: 0.9rem;
  }
  dialog::backdrop { background: rgb(10 25 20 / 30%); }
  button { background: none; color: inherit; font: inherit; cursor: pointer; border: none; }
  header, .choice { display: flex; align-items: center; gap: 0.7rem; padding-inline: 1rem; }
  header {
    position: sticky;
    top: 0;
    justify-content: space-between;
    background: var(--bg-elev);
    border-bottom: 1px solid var(--border-strong);
  }
  header button { width: 44px; height: 48px; margin-right: -0.7rem; font-size: 1.35rem; }
  .choice { text-align: left; width: 100%; padding-block: 0.6rem; }
  .choice + .choice { border-top: 1px solid var(--border); }
  .choice:hover, .choice[aria-pressed="true"] { background: var(--bg-panel); }
  .values { flex: 1; }
  .choice span[aria-hidden] { margin-left: auto; color: var(--ok); }
  small { display: block; margin-top: 0.18rem; color: var(--fg-muted); line-height: 1.45; }
</style>
