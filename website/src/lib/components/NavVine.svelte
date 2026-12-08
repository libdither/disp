<script lang="ts">
  // The vine between two tabs (lib/vine.ts). The stem draws itself from the old tab's sprout to
  // the new tab's seed, unfurling a leaf at each crest as it passes; once `leaving` it draws in
  // after itself, tail first, and each leaf has folded by the time the tail reaches it. `onend`
  // fires when the stem gets there, and again when it is gone.
  import type { Vine } from "$lib/vine";

  let { vine, ms, leaving, onend }: { vine: Vine; ms: number; leaving: boolean; onend: () => void } = $props();
</script>

<svg class="vine" class:leaving style="--grow: {ms}ms" aria-hidden="true">
  <path class="stem" d={vine.d} pathLength="1" onanimationend={onend} />
  {#each vine.leaves as leaf, i}
    <g transform="translate({leaf.x} {leaf.y}) rotate({leaf.turn})">
      <!-- when the tip passes on the way out, and the tail on the way in: the stem's easings, inverted -->
      <path
        class="leaf"
        class:alt={i % 2 === 1}
        style="--size: {leaf.size}; --out: {(1 - Math.sqrt(1 - leaf.at)).toFixed(3)}; --in: {Math.sqrt(leaf.at).toFixed(3)}"
        d="M0 0 C1.2 -2.3 4 -2.9 6.2 -0.6 C4.6 1.5 1.8 1.5 0 0 Z"
      />
    </g>
  {/each}
</svg>

<style>
  .vine {
    position: absolute;
    inset: 0;
    width: 100%;
    height: 100%;
    overflow: visible;
    pointer-events: none;
    contain: layout style;
    will-change: transform;
    --draw-in: calc(var(--grow) * 0.75);
  }
  .stem {
    fill: none;
    stroke: var(--g2);
    stroke-width: 1.3;
    stroke-linecap: round;
    stroke-dasharray: 1;
    /* these two curves are exactly t(2 - t) and t squared, which is what the leaves' delays invert */
    animation: grow var(--grow) cubic-bezier(0.3333, 0.6667, 0.6667, 1) both;
  }
  .leaving .stem {
    animation: draw-in var(--draw-in) cubic-bezier(0.3333, 0, 0.6667, 0.3333) both;
  }
  .leaf {
    fill: var(--g1);
    transform: scale(var(--size));
    animation: unfurl 0.26s cubic-bezier(0.34, 1.56, 0.64, 1) calc(var(--grow) * var(--out)) both;
  }
  .leaf.alt {
    fill: var(--g2);
  }
  .leaving .leaf {
    animation: fold 0.12s ease-in calc(var(--draw-in) * var(--in) - 0.12s) both;
  }
  @keyframes grow {
    from {
      stroke-dashoffset: 1;
    }
    to {
      stroke-dashoffset: 0;
    }
  }
  @keyframes draw-in {
    from {
      stroke-dashoffset: 0;
    }
    to {
      stroke-dashoffset: -1;
    }
  }
  @keyframes unfurl {
    from {
      transform: scale(0);
    }
  }
  @keyframes fold {
    to {
      transform: scale(0);
    }
  }
</style>
