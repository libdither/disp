<script lang="ts">
  /// Shared 3-stage progression bar linking the three reversible two-way evaluator demos.
  import { base } from '$app/paths'

  type StageId = 'counter' | 'inet' | 'compiled'

  interface Props {
    active: StageId
  }
  let { active }: Props = $props()

  const STAGES: { id: StageId; num: string; label: string; note: string; href: string }[] = [
    {
      id: 'counter',
      num: '1/3',
      label: 'Counter machine',
      note: 'Tree of dots with a step count; fastest rounds',
      href: `${base}/evaluators/two-way/`,
    },
    {
      id: 'inet',
      num: '2/3',
      label: 'Walker net',
      note: 'Pure interaction net; walker moves through unchanged program',
      href: `${base}/evaluators/two-way-inet/`,
    },
    {
      id: 'compiled',
      num: '3/3',
      label: 'Compiled net',
      note: 'Program compiled into gate agents; no walker (WIP)',
      href: `${base}/evaluators/two-way-compiled/`,
    },
  ]

  const current = $derived(STAGES.find((s) => s.id === active) ?? STAGES[0])
</script>

<nav class="tw-series" aria-label="Two-way evaluator series">
  <a class="tw-back" href="{base}/evaluators/">← Evaluators</a>
  <div class="tw-steps" role="list">
    {#each STAGES as s, i (s.id)}
      {#if i > 0}<span class="tw-arrow" aria-hidden="true">→</span>{/if}
      <a
        class="tw-step"
        class:active={s.id === active}
        aria-current={s.id === active ? 'page' : undefined}
        href={s.href}
        title={s.note}
      >
        <span class="tw-num">{s.num}</span>
        <span>{s.label}</span>
      </a>
    {/each}
  </div>
  <span class="tw-note">{current.note}</span>
</nav>

<style>
  .tw-series {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.45rem 0.85rem;
    padding: 0.55rem 0.75rem;
    margin: 0.75rem 0 0.9rem;
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    font-size: 0.8rem;
  }
  .tw-back {
    color: var(--accent);
    text-decoration: none;
    font-weight: 500;
    white-space: nowrap;
  }
  .tw-back:hover {
    text-decoration: underline;
  }
  .tw-steps {
    display: inline-flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 0.35rem;
  }
  .tw-arrow {
    color: var(--fg-faint);
    font-size: 0.75rem;
  }
  .tw-step {
    display: inline-flex;
    align-items: center;
    gap: 0.3rem;
    padding: 0.16rem 0.52rem;
    border-radius: 999px;
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg-muted);
    text-decoration: none;
    white-space: nowrap;
    transition: border-color 0.12s, color 0.12s;
  }
  .tw-step:hover {
    color: var(--fg);
    border-color: var(--border-strong);
  }
  .tw-step.active {
    color: var(--accent);
    border-color: color-mix(in oklab, var(--accent) 50%, transparent);
    background: color-mix(in oklab, var(--accent) 12%, transparent);
    font-weight: 600;
  }
  .tw-num {
    font-family: var(--font-mono);
    font-size: 0.7rem;
    opacity: 0.75;
  }
  .tw-note {
    margin-left: auto;
    color: var(--fg-faint);
    font-size: 0.76rem;
  }
  @media (max-width: 720px) {
    .tw-note {
      margin-left: 0;
      width: 100%;
    }
  }
</style>
