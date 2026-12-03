<script module lang="ts">
  // Shared botanical/grove color tokens for the five disp goals (G1–G5),
  // pulled from app.css's canopy/seasons palette so matrix headers, radar
  // spokes, and the history scrubber share one visual language.
  import type { AxisId } from './types'

  export const AXIS_COLOR: Record<AxisId, string> = {
    G1: 'var(--g3)', // teal moss — tree substrate
    G2: 'var(--g1)', // spring leaf — specification & proofs
    G3: 'var(--warn)', // honey gold — trusted core
    G4: 'var(--ax-g4)', // autumn terracotta — fast execution
    G5: 'var(--err)' // blossom rose — search flywheel
  }
</script>

<script lang="ts">
  // Compact 14×14 stroke icons for G1–G5, sized with `size` and inheriting
  // color from AXIS_COLOR[id] unless overridden.
  interface Props {
    id: AxisId
    size?: number
    color?: string
  }
  let { id, size = 12, color = AXIS_COLOR[id] }: Props = $props()
</script>

<svg
  class="ax-ico"
  width={size}
  height={size}
  viewBox="0 0 16 16"
  fill="none"
  stroke={color}
  stroke-width="1.65"
  stroke-linecap="round"
  stroke-linejoin="round"
  aria-hidden="true"
>
  {#if id === 'G1'}
    <!-- Substrate: binary tree fork (root -> two leaves) -->
    <circle cx="8" cy="3.2" r="1.7" fill={color} stroke="none" />
    <circle cx="3.8" cy="12.4" r="1.7" fill={color} stroke="none" />
    <circle cx="12.2" cy="12.4" r="1.7" fill={color} stroke="none" />
    <path d="M8 4.8V8M8 8L4.4 11M8 8L11.6 11" />
  {:else if id === 'G2'}
    <!-- Specification: theorem diamond / check -->
    <path d="M8 1.8L14 8L8 14.2L2 8Z" />
    <path d="M5.6 8.1L7.3 9.8L10.6 6.4" />
  {:else if id === 'G3'}
    <!-- Trust: small shield -->
    <path d="M8 1.8L13.2 4V8.1C13.2 11.1 10.9 13.3 8 14.3C5.1 13.3 2.8 11.1 2.8 8.1V4Z" />
    <circle cx="8" cy="7.8" r="1.4" fill={color} stroke="none" />
  {:else if id === 'G4'}
    <!-- Execution: fast bolt -->
    <path d="M9.3 1.7L3.8 8.7H8L6.7 14.3L12.2 7.3H8Z" />
  {:else}
    <!-- Search: self-improving flywheel loop -->
    <path d="M12.7 6.2A5 5 0 0 0 4.1 4.4" />
    <path d="M3.6 2.6V4.9H5.9" />
    <path d="M3.3 9.8A5 5 0 0 0 11.9 11.6" />
    <path d="M12.4 13.4V11.1H10.1" />
  {/if}
</svg>

<style>
  .ax-ico {
    display: inline-block;
    flex: none;
    vertical-align: -0.14em;
  }
</style>
