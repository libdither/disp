<script lang="ts">
  import { base } from "$app/paths";

  const REPO = "https://github.com/libdither/disp/blob/main";
  const DIR_NOTES: Record<string, { label: string; href: string }> = {
    "research/linear-effect-wiring": {
      label: "LINEAR_EFFECT_WIRING.md",
      href: `${REPO}/research/LINEAR_EFFECT_WIRING.md`,
    },
    "research/signal-fabric": {
      label: "SIGNAL_FABRIC.md",
      href: `${REPO}/research/SIGNAL_FABRIC.md`,
    },
  };

  let { data } = $props();
  // by the directory each page sits in
  const groups = $derived.by(() => {
    const by = new Map<string, typeof data.pages>();
    for (const p of data.pages) {
      const dir = p.path.split("/").slice(0, -1).join("/") || "(top level)";
      by.set(dir, [...(by.get(dir) ?? []), p]);
    }
    return [...by];
  });
</script>

<svelte:head><title>Pages · disp</title></svelte:head>

<section class="container" style="padding:3rem 0">
  <h1>Pages &amp; PDFs</h1>
  <p>Rendered Typst documents and curated interactive HTML pages from the repository.</p>

  {#if data.docs.length}
    <h2>Rendered PDFs</h2>
    <ul>
      {#each data.docs as d}
        <li>
          <a href="{base}/docs/{d.path}" data-sveltekit-reload target="_blank" rel="noopener">{d.title}</a>
          <code style="opacity:0.6">{d.path}</code>
          (<a href="{REPO}/{d.source}" target="_blank" rel="noopener">source</a>)
        </li>
      {/each}
    </ul>
  {/if}

  {#each groups as [dir, pages]}
    <h2>
      <code>{dir}</code>
      {#if DIR_NOTES[dir]}
        <span style="font-size:0.85rem;font-weight:400;margin-left:0.5rem">
          — <a href={DIR_NOTES[dir].href} target="_blank" rel="noopener">{DIR_NOTES[dir].label}</a>
        </span>
      {/if}
    </h2>
    <ul>
      {#each pages as p}
        <li>
          <a href="{base}/repo/{p.path}" data-sveltekit-reload>{p.title}</a>
          <code style="opacity:0.6">{p.path.split("/").pop()}</code>
        </li>
      {/each}
    </ul>
  {/each}
</section>
