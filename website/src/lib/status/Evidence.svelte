<script lang="ts">
  let { kind, label }: { label?: string, kind: 'Direct' | 'Calibrated' | 'Projected' | 'Mixed' } = $props()
  const explanations = {
    Direct: 'Observed on the original workload.',
    Calibrated: 'Estimated for the Benchmarks Game using the local Disp to C ratio.',
    Mixed: 'Combines direct measurements with calibrated numeric results.',
    Projected: 'An unmeasured goal, excluded from rankings.',
  }
</script>

<span class="evidence" data-kind={kind} title={explanations[kind]}>{label ?? kind}</span>

<style>
  .evidence {
    display: inline-block;
    padding: 0.05rem 0.32rem;
    border-radius: 3px;
    font: 500 0.66rem/1.4 var(--font-mono);
    letter-spacing: normal;
    text-transform: none;
    color: var(--ok);
    background: color-mix(in oklab, currentColor 9%, transparent);
    white-space: nowrap;
  }
  [data-kind='Calibrated'] { color: var(--accent-2); }
  [data-kind='Mixed'] { color: var(--fg-muted); }
  [data-kind='Projected'] { color: var(--fg-muted); border: 1px dashed currentColor; background: none; }
</style>
