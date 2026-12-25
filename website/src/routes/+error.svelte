<script lang="ts">
  import { base } from "$app/paths";
  import { page } from "$app/state";
</script>

<svelte:head>
  <title>{page.status} · disp</title>
</svelte:head>

<section class="container err-page">
  <p class="err-code">{page.status}</p>
  <h1>{page.status === 404 ? "Page not found" : "Something went wrong"}</h1>
  <p class="err-msg">
    {#if page.status === 404}
      That path doesn't exist on this site.
    {:else}
      {page.error?.message ?? "An unexpected error occurred."}
    {/if}
  </p>
  <div class="err-actions">
    <a class="btn primary" href="{base}/">Home</a>
    <a class="btn" href="{base}/learn/">Learn</a>
    <a class="btn" href="{base}/playground/">Playground</a>
  </div>
</section>

<style>
  .err-page {
    padding-block: clamp(3rem, 10vh, 6rem);
    max-width: 640px;
  }
  .err-code {
    margin: 0 0 0.4rem;
    font-family: var(--font-mono);
    font-size: 0.9rem;
    color: var(--fg-faint);
  }
  h1 {
    margin: 0 0 0.7rem;
    font-size: clamp(1.9rem, 4vw, 2.6rem);
  }
  .err-msg {
    margin: 0 0 1.6rem;
    color: var(--fg-muted);
  }
  .err-actions {
    display: flex;
    flex-wrap: wrap;
    gap: 0.65rem;
  }
</style>
