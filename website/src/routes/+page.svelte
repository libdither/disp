<script lang="ts">
  import { onDestroy } from "svelte";
  import { base } from "$app/paths";
  import TreeRules from "$lib/components/TreeRules.svelte";
  import SyntaxCarousel from "$lib/components/SyntaxCarousel.svelte";
  import SyntaxWheelChip, {
    type WheelChipItem,
  } from "$lib/playground/SyntaxWheelChip.svelte";
  import {
    HOMEPAGE_PRESETS,
    HOMEPAGE_SYNTAX_ORDER,
    type HomepagePresetId,
    type PerfAnnotMode,
  } from "$lib/disp/homepage-presets";
  import { encodeShared } from "$lib/disp/share";
  import { tokenizeViewLine, type SyntaxViewId } from "$lib/editor/syntax-view";
  import {
    createContinuousMorphOverlay,
    measureProjectedViewOffscreen,
    playDomViewMorph,
    type ContinuousMorphOverlay,
    type ViewMorphSnapshot,
  } from "$lib/editor/view-morph";

  const REPO = "https://github.com/libdither/disp";
  const CLONE_CMD = `git clone ${REPO} && cd disp && npm i && npm test`;

  type HomeSyntax = (typeof HOMEPAGE_SYNTAX_ORDER)[number];

  let activePresetId = $state<HomepagePresetId>("types-effects");
  let activeSyntax = $state<HomeSyntax>("disp");
  let perfMode = $state<PerfAnnotMode>("off");
  let morphing = $state(false);

  const presetItems: readonly WheelChipItem<HomepagePresetId>[] =
    HOMEPAGE_PRESETS.map((p) => ({
      id: p.id,
      label: p.label,
      summary: p.summary,
    }));

  const activePreset = $derived(
    HOMEPAGE_PRESETS.find((p) => p.id === activePresetId) ?? HOMEPAGE_PRESETS[0],
  );
  const activeText = $derived(activePreset.views[activeSyntax]);
  const activeLines = $derived(activeText.split("\n"));
  const activePerf = $derived(
    perfMode === "off" ? {} : activePreset.perf[perfMode],
  );

  let playgroundHref = $state(`${base}/playground/?example=showcase`);
  $effect(() => {
    const preset = activePreset;
    if (preset.exampleId) {
      playgroundHref = `${base}/playground/?example=${preset.exampleId}`;
      return;
    }
    let cancelled = false;
    playgroundHref = `${base}/playground/`;
    void encodeShared(preset.views.disp).then((hash) => {
      if (!cancelled) playgroundHref = `${base}/playground/#${hash}`;
    });
    return () => {
      cancelled = true;
    };
  });

  // ---- Real Playground `view-morph.ts` wiring for 60fps continuous scrubbing ----
  let codeStageEl: HTMLDivElement | undefined = $state();
  let codeLinesEl: HTMLDivElement | undefined = $state();

  let scrubOverlay: ContinuousMorphOverlay | null = null;
  let scrubSnaps: ViewMorphSnapshot[] = [];
  let cancelMorph: (() => void) | null = null;

  function stopMorph() {
    cancelMorph?.();
    cancelMorph = null;
    scrubOverlay?.destroy();
    scrubOverlay = null;
    scrubSnaps = [];
    morphing = false;
  }

  function handleSyntaxScrubStart(): boolean {
    if (!codeStageEl || !codeLinesEl) return false;
    stopMorph();
    const snaps: ViewMorphSnapshot[] = [];
    for (const syn of HOMEPAGE_SYNTAX_ORDER) {
      snaps.push(
        measureProjectedViewOffscreen(
          codeLinesEl,
          syn,
          activePreset.views[syn],
        ),
      );
    }
    scrubSnaps = snaps;
    scrubOverlay = createContinuousMorphOverlay(codeLinesEl, codeStageEl);
    morphing = true;
    return true;
  }

  function handleSyntaxScrub(g: number) {
    if (!scrubOverlay || scrubSnaps.length === 0) return;
    const last = scrubSnaps.length - 1;
    let over = 0;
    let clamped = g;
    if (g < 0) {
      over = g;
      clamped = 0;
    } else if (g > last) {
      over = g - last;
      clamped = last;
    }
    const lo = Math.max(0, Math.min(last, Math.floor(clamped)));
    const hi = Math.max(0, Math.min(last, Math.ceil(clamped)));
    const frac = lo === hi ? 0 : clamped - lo;
    scrubOverlay.renderPair(scrubSnaps[lo], scrubSnaps[hi], frac, over);
  }

  function handleSyntaxScrubEnd(target: SyntaxViewId) {
    activeSyntax = target as HomeSyntax;
    scrubOverlay?.destroy();
    scrubOverlay = null;
    scrubSnaps = [];
    morphing = false;
  }

  function handleSyntaxSelect(target: SyntaxViewId) {
    const next = target as HomeSyntax;
    if (next === activeSyntax) return;
    if (!codeStageEl || !codeLinesEl) {
      activeSyntax = next;
      return;
    }
    stopMorph();
    const before = measureProjectedViewOffscreen(
      codeLinesEl,
      activeSyntax,
      activePreset.views[activeSyntax],
    );
    const after = measureProjectedViewOffscreen(
      codeLinesEl,
      next,
      activePreset.views[next],
    );
    activeSyntax = next;
    morphing = true;
    const cancel = playDomViewMorph(codeLinesEl, codeStageEl, before, after, 420);
    cancelMorph = () => {
      cancel();
      morphing = false;
    };
    setTimeout(() => {
      if (cancelMorph) morphing = false;
    }, 430);
  }

  function handlePresetSelect(id: HomepagePresetId) {
    stopMorph();
    activePresetId = id;
  }

  function handlePresetScrub(g: number) {
    const idx = Math.max(
      0,
      Math.min(HOMEPAGE_PRESETS.length - 1, Math.round(g)),
    );
    const id = HOMEPAGE_PRESETS[idx]?.id;
    if (id && id !== activePresetId) {
      stopMorph();
      activePresetId = id;
    }
  }

  const PERF_MODES: readonly { id: PerfAnnotMode; label: string }[] = [
    { id: "off", label: "Off" },
    { id: "naive", label: "Naive" },
    { id: "opt", label: "Opt" },
  ];

  let copied = $state(false);
  let copiedTimer: ReturnType<typeof setTimeout> | undefined;
  async function copyClone() {
    try {
      await navigator.clipboard.writeText(CLONE_CMD);
      copied = true;
      clearTimeout(copiedTimer);
      copiedTimer = setTimeout(() => (copied = false), 1600);
    } catch {}
  }

  onDestroy(() => {
    stopMorph();
    clearTimeout(copiedTimer);
  });
</script>

<svelte:head>
  <title>disp</title>
</svelte:head>

<!-- pinned behind body so rubber-banding past y = 0 reveals the top wash -->
<div class="aurora-cap" aria-hidden="true"></div>
<section class="hero">
  <div class="aurora" aria-hidden="true"></div>
  <div class="container">
    <div class="hero-lead-row">
      <div class="hero-title-group">
        <h1><span class="grad-text">disp</span></h1>
        <p class="hero-lead">
          A programming language toolkit for writing <strong>verifiable</strong>,
          <strong>extensible</strong>, and <strong>self-optimizing</strong> programs.
        </p>
      </div>
      <div class="hero-ctas">
        <a class="cta-btn primary" href="{base}/learn/">Read the Docs</a>
        <a class="cta-btn" href="{base}/playground/">Playground</a>
      </div>
    </div>

    <hr class="keyline" />

    <div class="hero-grid">
      <div>
        <div class="pillars">
          <section class="pillar">
            <h2>Built on the tree calculus</h2>
            <TreeRules />
          </section>

          <section class="pillar">
            <h2>Choose your own type theory</h2>
            <p>
              Types are just functions. Pick the class of types you need to
              validate the properties you care about, or define your own and
              verify their soundness and consistency against the core kernel.
            </p>
          </section>

          <section class="pillar">
            <h2>Specification-driven development</h2>
            <p>
              You don't need to write implementations—write a specification
              encoded using types, and disp searches for a formally verified
              implementation and lowers it to fast native code better than any
              agent can code.
            </p>
          </section>
        </div>

        <div class="clone-bar">
          <span class="clone-dollar" aria-hidden="true">$</span>
          <code>{CLONE_CMD}</code>
          <button
            type="button"
            class="copybtn"
            class:copied
            onclick={copyClone}
            aria-label="Copy the clone command"
          >
            {#if copied}
              <svg viewBox="0 0 16 16" aria-hidden="true">
                <path
                  d="M3 8.5 L6.5 12 L13 4.5"
                  fill="none"
                  stroke="currentColor"
                  stroke-width="2"
                  stroke-linecap="round"
                  stroke-linejoin="round"
                />
              </svg>
            {:else}
              <svg viewBox="0 0 16 16" aria-hidden="true">
                <rect
                  x="5.5"
                  y="5.5"
                  width="8"
                  height="8"
                  rx="1.5"
                  fill="none"
                  stroke="currentColor"
                  stroke-width="1.5"
                />
                <path
                  d="M10.5 3.5 H4 A1.5 1.5 0 0 0 2.5 5 v6.5"
                  fill="none"
                  stroke="currentColor"
                  stroke-width="1.5"
                  stroke-linecap="round"
                />
              </svg>
            {/if}
          </button>
        </div>
      </div>

      <!-- Borderless code directly on the page background -->
      <div class="code-naked">
        <div class="carousel-row">
          <SyntaxCarousel
            value={activeSyntax}
            views={HOMEPAGE_SYNTAX_ORDER}
            autoplay={true}
            onScrubStart={handleSyntaxScrubStart}
            onScrub={handleSyntaxScrub}
            onScrubEnd={handleSyntaxScrubEnd}
            onSelect={handleSyntaxSelect}
          />
        </div>

        <div class="code-stage-wrap">
          <div class="code-controls-overlay">
            <SyntaxWheelChip
              value={activePresetId}
              items={presetItems}
              defaultId="types-effects"
              accentWhenNonDefault={false}
              ariaLabel="Showcase preset"
              chipTitle="Switch showcase preset (click to expand · drag or scroll)"
              onScrub={handlePresetScrub}
              onScrubEnd={handlePresetSelect}
              onSelect={handlePresetSelect}
            />

            <div
              class="perf-seg"
              role="radiogroup"
              aria-label="Line performance annotations"
              title="Line performance annotations: Off · Naive (tree) · Opt (U64+JIT)"
            >
              <span class="perf-seg-lbl" aria-hidden="true">Perf</span>
              {#each PERF_MODES as m (m.id)}
                <button
                  type="button"
                  role="radio"
                  aria-checked={perfMode === m.id}
                  class="perf-seg-btn {m.id}"
                  class:active={perfMode === m.id}
                  onclick={() => (perfMode = m.id)}
                >
                  {m.label}
                </button>
              {/each}
            </div>

            <a
              class="play-link"
              href={playgroundHref}
              title="Open this preset in Playground"
            >
              ↗
            </a>
          </div>

          <div class="code-stage" bind:this={codeStageEl}>
            <div class="code-lines" bind:this={codeLinesEl}>
              {#each activeLines as line, idx (idx)}
                {@const toks = tokenizeViewLine(line, activeSyntax)}
                {@const perf = activePerf[idx]}
                <div class="cline">
                  <span class="cline-src"
                    >{#if line.length === 0}&nbsp;{:else}{#each toks as tk, j (j)}{#if tk.role === "var"}{tk.text}{:else}<span
                            class="svp-tok-{tk.role}">{tk.text}</span
                          >{/if}{/each}{/if}</span
                  >{#if perf && !morphing}<span class="cline-perf {perfMode}"
                      ><span class="cline-bigo">{perf.bigo}</span><span
                        class="cline-range">{perf.range}</span
                      ></span
                    >{/if}
                </div>
              {/each}
            </div>
          </div>
        </div>
      </div>
    </div>
  </div>
</section>

<style>
  .aurora-cap {
    position: fixed;
    inset: 0 0 auto 0;
    height: 45vh;
    z-index: -1;
    opacity: calc(var(--flair) * 0.62);
    background: radial-gradient(
        44.2% 10000px at 11.6% 0%,
        color-mix(in oklab, var(--g1) 15.1%, transparent),
        color-mix(in oklab, var(--g1) 13%, transparent) 18%,
        color-mix(in oklab, var(--g1) 8.9%, transparent) 36%,
        color-mix(in oklab, var(--g1) 4.3%, transparent) 54%,
        transparent 70%
      ),
      radial-gradient(
        50.1% 10000px at 83.6% 0%,
        color-mix(in oklab, var(--g4) 14.3%, transparent),
        color-mix(in oklab, var(--g4) 11.6%, transparent) 18%,
        color-mix(in oklab, var(--g4) 7.6%, transparent) 36%,
        color-mix(in oklab, var(--g4) 3.6%, transparent) 54%,
        transparent 70%
      );
    pointer-events: none;
  }
  :global(:root.vt-nav) .aurora-cap {
    display: none;
  }

  .hero {
    position: relative;
    overflow: clip;
    margin-top: calc(-1 * var(--nav-h));
    padding: calc(clamp(2.25rem, 6vh, 4rem) + var(--nav-h)) 0 3.25rem;
  }
  .aurora {
    position: absolute;
    inset: -20% -10%;
    opacity: calc(var(--flair) * 0.6);
    background: radial-gradient(
        38% 45% at 18% 22%,
        color-mix(in oklab, var(--g1) 20%, transparent),
        transparent 70%
      ),
      radial-gradient(
        42% 50% at 78% 18%,
        color-mix(in oklab, var(--g4) 16%, transparent),
        transparent 70%
      ),
      radial-gradient(
        50% 55% at 60% 85%,
        color-mix(in oklab, var(--blossom) 12%, transparent),
        transparent 70%
      );
    pointer-events: none;
  }
  .hero > .container {
    position: relative;
  }

  .hero-lead-row {
    display: flex;
    align-items: flex-end;
    justify-content: space-between;
    gap: 24px;
    flex-wrap: wrap;
    margin-bottom: 22px;
  }
  .hero-title-group {
    max-width: 680px;
  }
  h1 {
    font-family: var(--font-display);
    font-size: clamp(2.6rem, 5vw, 3.4rem);
    font-weight: 600;
    letter-spacing: -0.03em;
    line-height: 1.02;
    margin: 0 0 10px;
  }
  h1 .grad-text {
    background: linear-gradient(
      118deg,
      color-mix(in oklab, var(--g1) 62%, var(--fg)) 0%,
      color-mix(in oklab, var(--g2) 66%, var(--fg)) 42%,
      color-mix(in oklab, var(--g3) 64%, var(--fg)) 74%,
      color-mix(in oklab, var(--g4) 50%, var(--fg)) 100%
    );
    -webkit-background-clip: text;
    background-clip: text;
    color: transparent;
  }
  .hero-lead {
    margin: 0;
    font-size: 1.05rem;
    line-height: 1.5;
    color: var(--fg-muted);
  }
  .hero-lead strong {
    color: var(--fg);
    font-weight: 600;
  }

  .hero-ctas {
    display: flex;
    gap: 8px;
    flex-wrap: wrap;
  }
  .cta-btn {
    display: inline-flex;
    align-items: center;
    gap: 7px;
    padding: 8px 15px;
    border-radius: 6px;
    font-size: 0.875rem;
    font-weight: 500;
    border: 1px solid var(--border-strong);
    background: var(--bg-elev);
    color: var(--fg);
    text-decoration: none;
    transition: background 0.14s ease, border-color 0.14s ease;
  }
  .cta-btn:hover {
    background: var(--bg-panel-hover);
    text-decoration: none;
  }
  .cta-btn.primary {
    background: var(--fg);
    color: var(--bg);
    border-color: var(--fg);
  }
  .cta-btn.primary:hover {
    opacity: 0.9;
    background: var(--fg);
  }

  .keyline {
    height: 1px;
    border: 0;
    margin: 0 0 28px;
    background: linear-gradient(
      90deg,
      var(--g1),
      var(--g3) 50%,
      var(--border) 100%
    );
    opacity: 0.36;
  }

  .hero-grid {
    display: grid;
    grid-template-columns: minmax(0, 0.96fr) minmax(0, 1.04fr);
    gap: 36px;
    align-items: start;
  }
  @media (max-width: 860px) {
    .hero-grid {
      grid-template-columns: 1fr;
      gap: 28px;
    }
  }

  .pillars {
    display: flex;
    flex-direction: column;
    gap: 24px;
  }
  .pillar h2 {
    font-family: var(--font-display);
    font-size: 1.18rem;
    font-weight: 600;
    letter-spacing: -0.015em;
    margin: 0 0 8px;
    color: var(--fg);
  }
  .pillar p {
    margin: 0;
    font-size: 0.92rem;
    line-height: 1.62;
    color: var(--fg-muted);
  }

  .clone-bar {
    margin-top: 24px;
    display: flex;
    align-items: center;
    gap: 6px;
    padding: 6px 6px 6px 10px;
    border-radius: 7px;
    background: var(--bg-panel);
    border: 1px solid var(--border);
    font-family: var(--font-mono);
    font-size: 0.65rem;
    color: var(--fg-muted);
    max-width: 100%;
  }
  .clone-dollar {
    color: var(--g1);
    user-select: none;
    flex-shrink: 0;
  }
  .clone-bar code {
    overflow-x: auto;
    white-space: nowrap;
    color: var(--fg);
    flex: 1 1 auto;
    min-width: 0;
    background: none;
    padding: 0;
  }
  .copybtn {
    flex-shrink: 0;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 26px;
    height: 26px;
    border-radius: 5px;
    border: 1px solid transparent;
    background: transparent;
    color: var(--fg-muted);
    cursor: pointer;
    transition: background 0.14s ease, color 0.14s ease, border-color 0.14s ease;
  }
  .copybtn:hover {
    background: var(--bg-panel-hover);
    color: var(--fg);
    border-color: var(--border);
  }
  .copybtn.copied {
    color: var(--ok);
  }
  .copybtn svg {
    width: 14px;
    height: 14px;
  }

  /* ---- Borderless right column: code directly on background ---- */
  .code-naked {
    display: flex;
    flex-direction: column;
    min-width: 0;
    container-type: inline-size;
  }

  .carousel-row {
    padding-bottom: 6px;
    margin-bottom: 10px;
    border-bottom: 1px solid color-mix(in oklab, var(--border) 65%, transparent);
  }

  .code-stage-wrap {
    position: relative;
  }

  .code-controls-overlay {
    position: absolute;
    top: 0;
    right: 0;
    z-index: 30;
    display: flex;
    align-items: center;
    justify-content: flex-end;
    gap: 5px;
    flex-wrap: nowrap;
  }

  @container (max-width: 509px) {
    .code-controls-overlay {
      position: static;
      flex-wrap: wrap;
      margin-bottom: 8px;
    }
  }

  .perf-seg {
    display: inline-flex;
    align-items: center;
    height: 24px;
    padding: 2px;
    gap: 1px;
    border-radius: 6px;
    border: 1px solid var(--border);
    background: var(--bg-panel);
    font-family: var(--font-mono);
  }
  .perf-seg-lbl {
    font-size: 0.65rem;
    font-weight: 500;
    color: var(--fg-faint);
    padding: 0 4px 0 5px;
    user-select: none;
  }
  .perf-seg-btn {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    height: 18px;
    padding: 0 6px;
    border-radius: 4px;
    border: 0;
    background: transparent;
    color: var(--fg-muted);
    font-family: inherit;
    font-size: 0.68rem;
    font-weight: 500;
    cursor: pointer;
    transition:
      background-color 0.14s ease,
      color 0.14s ease;
  }
  .perf-seg-btn:hover:not(.active) {
    color: var(--fg);
  }
  .perf-seg-btn.active {
    background: var(--bg-elev);
    color: var(--fg);
    font-weight: 600;
    box-shadow: 0 1px 2px rgba(0, 0, 0, 0.06);
  }
  .perf-seg-btn.naive.active {
    background: color-mix(in oklab, var(--warn) 16%, var(--bg-elev));
    color: var(--warn);
  }
  .perf-seg-btn.opt.active {
    background: color-mix(in oklab, var(--accent) 16%, var(--bg-elev));
    color: var(--accent);
  }
  .perf-seg-btn:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: -1px;
  }

  .play-link {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    height: 24px;
    padding: 0 4px;
    font-family: var(--font-mono);
    font-size: 0.75rem;
    color: var(--fg-faint);
    text-decoration: none;
  }
  .play-link:hover {
    color: var(--accent);
    text-decoration: none;
  }

  .code-stage {
    position: relative;
    padding: 3px 0 4px;
    min-height: 410px;
    overflow-x: auto;
  }
  .code-lines {
    font-family: var(--font-mono);
    font-size: 0.76rem;
    line-height: 1.58;
    color: var(--hl-var);
    white-space: pre;
    tab-size: 2;
  }
  .cline {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 10px;
    min-height: 1.58em;
  }
  .cline-src {
    flex: 1 0 auto;
  }
  .cline-perf {
    flex: 0 0 auto;
    display: inline-flex;
    align-items: baseline;
    gap: 5px;
    font-size: 0.66rem;
    font-variant-numeric: tabular-nums;
    opacity: 0.9;
  }
  .cline-perf.naive .cline-bigo {
    color: var(--warn);
    font-weight: 600;
  }
  .cline-perf.opt .cline-bigo {
    color: var(--ok);
    font-weight: 600;
  }
  .cline-range {
    color: var(--fg-faint);
  }

  /* Token roles matching `SyntaxViewPane.svelte` and `view-morph.ts` */
  .svp-tok-kw {
    color: var(--hl-kw);
    font-weight: 600;
  }
  .svp-tok-def {
    color: var(--hl-fn);
    font-weight: 600;
  }
  .svp-tok-type {
    color: var(--hl-type);
  }
  .svp-tok-num {
    color: var(--hl-number);
  }
  .svp-tok-str {
    color: var(--hl-string);
  }
  .svp-tok-op {
    color: var(--hl-op);
  }
  .svp-tok-punct {
    color: var(--hl-punct);
  }
  .svp-tok-cmt {
    color: var(--hl-comment);
    font-style: italic;
  }
</style>
