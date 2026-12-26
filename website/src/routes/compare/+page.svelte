<script lang="ts">
  import { base } from "$app/paths";
  import Compare from "$lib/langs/Compare.svelte";
  import langs from "virtual:awesome-langs";
</script>

<svelte:head>
  <title>Compare · disp</title>
  <meta
    name="description"
    content="Every language and system that aims near disp's goal, scored on the same five axes as a share of what disp needs, with disp's own row beside them."
  />
</svelte:head>

<div class="container page">
  <div class="page-head">
    <h1>Progress &amp; <span class="grad-text">Comparisons</span></h1>
    <p class="lede-brief">
      Working map scored on disp's five goals (G1–G5); start with <em>disp today</em>, or open
      <a href="{base}/status/">Status</a> for live benchmarks.
    </p>
    <details class="lede-details">
      <summary>Methodology &amp; the five axes (G1–G5)</summary>
      <div class="lede">
        {@html langs.introHtml}
      </div>
    </details>
  </div>
  <Compare data={langs} />
</div>

<style>
  .page {
    padding-block: 1rem 3rem;
  }
  .page-head {
    margin-bottom: 0.75rem;
  }
  h1 {
    font-size: clamp(1.6rem, 3.4vw, 2.25rem);
    margin: 0 0 0.25rem;
    line-height: 1.12;
  }
  .lede-brief {
    margin: 0 0 0.25rem;
    color: var(--fg-muted);
    font-size: 0.88rem;
    line-height: 1.42;
  }
  .lede-brief em {
    color: var(--fg);
  }
  .lede-brief a {
    color: var(--accent);
    text-decoration: none;
    font-weight: 500;
  }
  .lede-brief a:hover {
    text-decoration: underline;
  }
  .lede-details summary {
    cursor: pointer;
    font-size: 0.8rem;
    font-weight: 500;
    color: var(--accent);
    user-select: none;
    list-style: none;
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
  }
  .lede-details summary::-webkit-details-marker {
    display: none;
  }
  .lede-details summary::before {
    content: '▸';
    font-size: 0.72em;
    transition: transform 0.14s ease;
  }
  .lede-details[open] > summary::before {
    transform: rotate(90deg);
  }
  .lede-details summary:hover {
    text-decoration: underline;
  }
  .lede {
    color: var(--fg-muted);
    max-width: 66rem;
    font-size: 0.86rem;
    line-height: 1.48;
    margin: 0.45rem 0 0;
    padding: 0.65rem 0.85rem;
    border: 1px solid var(--border);
    border-radius: 8px;
    background: var(--bg-elev);
  }
  .lede :global(p) {
    margin: 0 0 0.45rem;
  }
  .lede :global(p:last-child) {
    margin-bottom: 0;
  }
  .lede :global(strong),
  .lede :global(em) {
    color: var(--fg);
  }
  @media (max-width: 680px) {
    .page {
      padding-block: 0.65rem 2.5rem;
    }
    .page-head {
      margin-bottom: 0.55rem;
    }
  }
</style>
