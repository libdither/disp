<script lang="ts">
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
  <h1>Progress &amp; <span class="grad-text">Comparisons</span></h1>
  <div class="lede">
    {@html langs.introHtml}
  </div>
  <Compare data={langs} />
</div>

<style>
  .page {
    padding-block: 1.5rem 3rem;
  }
  h1 {
    font-size: clamp(2rem, 4.2vw, 2.7rem);
    margin: 0 0 0.45rem;
  }
  .lede {
    color: var(--fg-muted);
    max-width: 66rem;
    font-size: 0.92rem;
    line-height: 1.48;
    margin: 0 0 1rem;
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
</style>
