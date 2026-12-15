<script lang="ts">
  import { onDestroy, onMount } from "svelte";
  import type { PageProps } from "./$types";
  import { base } from "$app/paths";
  import TreeRules from "$lib/components/TreeRules.svelte";
  import SyntaxCarousel from "$lib/components/SyntaxCarousel.svelte";
  import WheelPicker, {
    type WheelChipItem,
  } from "$lib/components/WheelPicker.svelte";
  import type { HomepagePresetId, PerfAnnotMode } from "$lib/disp/homepage-presets";
  import { disp } from "$lib/disp/client.svelte";
  import type { RunOutcome } from "$lib/disp/protocol";
  import Elapsed from "$lib/components/Elapsed.svelte";
  import { SYNTAX_VIEW_ORDER, tokenizeViewLine, type SyntaxViewId } from "$lib/editor/syntax-view";
  import {
    createContinuousMorphOverlay,
    measureProjectedViewOffscreen,
    playDomViewMorph,
    type ContinuousMorphOverlay,
    type ViewMorphSnapshot,
  } from "$lib/editor/view-morph";

  const REPO = "https://github.com/libdither/disp";
  const CLONE_CMD = [
    `git clone ${REPO}`,
    "cd disp",
    "bin/disp test --profile core/kernel.test.disp",
    "bin/disp run examples/hello.disp",
  ].join("\n");

  let { data }: PageProps = $props();
  let activePresetId = $state<HomepagePresetId>("first-program");
  let broken = $state(false);
  let activeSyntax = $state<SyntaxViewId>("disp");
  let perfMode = $state<PerfAnnotMode>("opt");

  const presetItems: readonly WheelChipItem<HomepagePresetId>[] = $derived(
    data.presets.map((p) => ({
      id: p.id,
      label: p.label,
      summary: p.summary,
    })),
  );

  const activePreset = $derived(
    broken ? data.broken : data.presets.find((p) => p.id === activePresetId) ?? data.presets[0],
  );
  const activeText = $derived(activePreset.views[activeSyntax]);
  const activeLines = $derived(activeText.split("\n"));
  const presetMaxLines = $derived(
    Math.max(
      ...SYNTAX_VIEW_ORDER.map((s) => activePreset.views[s].split("\n").length),
    ),
  );
  const activePerfEntries = $derived(
    perfMode === "off"
      ? []
      : Object.entries(activePreset.perf[perfMode]).map(
          ([k, v]) => [activePreset.lineNumbers[activeSyntax][Number(k) + 1] - 1, v] as const,
        ),
  );

  const shareHash = $derived(`#${activePreset.hash}`);
  const playgroundHref = $derived(
    `${base}/playground/?syntax=${activeSyntax}&verify=1` +
    (activePreset.exampleId ? `&example=${activePreset.exampleId}` : shareHash)
  );

  let ready = $state(false);
  let running = $state(false);
  let result = $state.raw<RunOutcome | null>(null);
  let examplePassed = $state(false);
  let failure = $state("");
  let runId = 0;
  const caught = $derived(broken && examplePassed && result?.typeErrors?.some((e) => e.name === "sneaky"));
  onMount(() => { ready = true; });

  function clearRun() {
    runId++;
    if (running) disp.interrupt();
    running = false;
    result = null;
    examplePassed = false;
    failure = "";
  }

  async function run() {
    if (running) return;
    clearRun();
    const id = runId;
    const source = activePreset.views.disp;
    running = true;
    try {
      // A rejected module has no test results. Run the counterexample's test first.
      if (broken) {
        const unit = await disp.run(source, { verifyTypes: false });
        if (id !== runId) return;
        if (!unit.ok || !unit.tests.length) {
          failure = unit.error ?? "The example test did not pass.";
          return;
        }
        examplePassed = true;
      }
      const out = await disp.run(source, { verifyTypes: true });
      if (id === runId) result = out;
    } catch (e) {
      if (id === runId) failure = e instanceof Error ? e.message : String(e);
    } finally {
      if (id === runId) running = false;
    }
  }

  function toggleBroken() {
    stopMorph();
    broken = !broken;
    void run();
  }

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
  }

  function handleSyntaxScrubStart(): boolean {
    if (!codeStageEl || !codeLinesEl) return false;
    stopMorph();
    const snaps: ViewMorphSnapshot[] = [];
    for (const syn of SYNTAX_VIEW_ORDER) {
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
    activeSyntax = target;
    scrubOverlay?.destroy();
    scrubOverlay = null;
    scrubSnaps = [];
  }

  function handleSyntaxSelect(target: SyntaxViewId) {
    const next = target;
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
    cancelMorph = playDomViewMorph(codeLinesEl, codeStageEl, before, after, 420);
  }

  function handlePresetSelect(id: HomepagePresetId) {
    if (id === activePresetId) return;
    clearRun();
    stopMorph();
    broken = false;
    activePresetId = id;
  }

  function handlePresetScrub(g: number) {
    const idx = Math.max(
      0,
      Math.min(data.presets.length - 1, Math.round(g)),
    );
    const id = data.presets[idx]?.id;
    if (id) handlePresetSelect(id);
  }

  function cyclePerfMode() {
    const order: PerfAnnotMode[] = ["off", "naive", "opt"];
    perfMode = order[(order.indexOf(perfMode) + 1) % order.length];
  }

  const perfButtonTitle = $derived(
    perfMode === "off"
      ? "Perf annotations: Off (click for Naive tree steps)"
      : perfMode === "naive"
        ? "Perf annotations: Recorded wasm-eval steps (click for x86 sim)"
        : "Perf annotations: x86-64 OOO sim cycles on zen3_prior (click to hide)",
  );

  let copied = $state(false);
  let copyFailed = $state(false);
  let copiedTimer: ReturnType<typeof setTimeout> | undefined;
  async function copyClone() {
    copyFailed = false;
    try {
      await navigator.clipboard.writeText(CLONE_CMD);
      copied = true;
      clearTimeout(copiedTimer);
      copiedTimer = setTimeout(() => (copied = false), 1600);
    } catch {
      copyFailed = true;
    }
  }

  onDestroy(() => {
    if (running) clearRun();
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
        <a class="cta-btn primary" href={playgroundHref}>Playground</a>
        <a class="cta-btn" href="{base}/learn/">Read the Docs</a>
        <a class="start-link" href="#get-started">Get started ↓</a>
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
      </div>

      <!-- Borderless code directly on the page background -->
      <div class="code-naked">
        <div class="carousel-row">
          <SyntaxCarousel
            value={activeSyntax}
            autoplay={true}
            openHref={playgroundHref}
            openTitle="Open this preset in Playground"
            onScrubStart={handleSyntaxScrubStart}
            onScrub={handleSyntaxScrub}
            onScrubEnd={handleSyntaxScrubEnd}
            onSelect={handleSyntaxSelect}
          />
        </div>

        <div class="program-bar">
          <div class="run-actions">
            {#if running}
              <button class="run stop" onclick={clearRun}>■ Stop</button>
            {:else}
              <button class="run" disabled={!ready} onclick={run}>▶ Run &amp; check</button>
            {/if}
            {#if activePresetId === "first-program"}
              <button class="break" disabled={!ready || running} onclick={toggleBroken}>
                {broken ? "Restore" : "Break it"}
              </button>
            {/if}
          </div>
          <div class="program-options">
            <WheelPicker
              value={activePresetId}
              items={presetItems}
              compact
              stayOpen
              ariaLabel="Showcase preset"
              chipTitle="Switch showcase preset (click to expand · drag or scroll)"
              onScrub={handlePresetScrub}
              onScrubEnd={handlePresetSelect}
              onSelect={handlePresetSelect}
            />

            {#if activePresetId !== "first-program"}
            <button
              type="button"
              class="perf-icon-btn {perfMode}"
              data-perf={perfMode}
              onclick={cyclePerfMode}
              aria-label={perfButtonTitle}
              title={perfButtonTitle}
            >
              {#if perfMode === "off"}
                <svg viewBox="0 0 16 16" width="14" height="14" aria-hidden="true">
                  <path
                    d="M3 11.5 A5.5 5.5 0 1 1 13 11.5"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.35"
                    stroke-linecap="round"
                    opacity="0.55"
                  />
                  <line
                    x1="8"
                    y1="10.5"
                    x2="8"
                    y2="6.2"
                    stroke="currentColor"
                    stroke-width="1.35"
                    stroke-linecap="round"
                    opacity="0.55"
                  />
                  <circle cx="8" cy="10.5" r="1.15" fill="currentColor" opacity="0.55" />
                  <line
                    x1="3.2"
                    y1="13"
                    x2="12.8"
                    y2="3.4"
                    stroke="currentColor"
                    stroke-width="1.3"
                    stroke-linecap="round"
                  />
                </svg>
              {:else if perfMode === "naive"}
                <svg viewBox="0 0 16 16" width="14" height="14" aria-hidden="true">
                  <path
                    d="M3 11.5 A5.5 5.5 0 1 1 13 11.5"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.35"
                    stroke-linecap="round"
                    opacity="0.45"
                  />
                  <path
                    d="M3 11.5 A5.5 5.5 0 0 1 5.2 6.2"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.55"
                    stroke-linecap="round"
                  />
                  <line
                    x1="8"
                    y1="10.5"
                    x2="5.1"
                    y2="7.6"
                    stroke="currentColor"
                    stroke-width="1.5"
                    stroke-linecap="round"
                  />
                  <circle cx="8" cy="10.5" r="1.25" fill="currentColor" />
                </svg>
              {:else}
                <svg viewBox="0 0 16 16" width="14" height="14" aria-hidden="true">
                  <path
                    d="M3 11.5 A5.5 5.5 0 1 1 13 11.5"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.55"
                    stroke-linecap="round"
                  />
                  <line
                    x1="8"
                    y1="10.5"
                    x2="11.4"
                    y2="7.2"
                    stroke="currentColor"
                    stroke-width="1.55"
                    stroke-linecap="round"
                  />
                  <circle cx="8" cy="10.5" r="1.3" fill="currentColor" />
                </svg>
              {/if}
            </button>
            {/if}
          </div>
        </div>

        <div class="code-stage-wrap">
          <div
            class="code-stage"
            class:annotated={activePerfEntries.length > 0}
            bind:this={codeStageEl}
            style="min-height: calc({presetMaxLines} * var(--line-h) + 10px);"
          >
            <div class="code-lines" bind:this={codeLinesEl}>
              {#each activeLines as line, idx (idx)}
                {@const toks = tokenizeViewLine(line, activeSyntax)}
                <div class="cline">
                  <span class="cline-src"
                    >{#if line.length === 0}&nbsp;{:else}{#each toks as tk, j (j)}{#if tk.role === "var"}{tk.text}{:else}<span
                            class="svp-tok-{tk.role}">{tk.text}</span
                          >{/if}{/each}{/if}</span
                  >
                </div>
              {/each}
            </div>

            {#if activePerfEntries.length > 0}
              <div class="perf-layer" aria-hidden="true">
                {#each activePerfEntries as [lineIdx, perf] (lineIdx)}
                  <div
                    class="perf-row {perfMode}"
                    style="top: calc({lineIdx} * var(--line-h));"
                  >
                    <span class="cline-bigo">{perf.bigo}</span><span
                      class="cline-range">{perf.range}</span
                    >
                  </div>
                {/each}
              </div>
            {/if}
          </div>
        </div>
        <div class="check-result" role="status" class:success={result?.ok} class:caught class:error={failure || (result && !result.ok && !caught)}>
          {#if running}
            {disp.status !== "running" ? "Starting the compiler" : examplePassed ? "Test passed · checking types" : "Checking the program"} · <Elapsed />
          {:else if failure}
            {failure}
          {:else if caught}
            <strong>Test passed · Type check failed</strong>
            <p>The test only calls <code>sneaky(true)</code>. The checker also considers <code>false</code>. The function returns it unchanged, which breaks the promise to return a natural number.</p>
          {:else if result?.ok}
            <strong>✓ {result.tests.length}/{result.tests.length} tests passed{result.typeChecked ? " · Types verified" : ""}</strong>
            {#if activePresetId === "first-program"}<p>Try “Break it” to see a test pass even when the type is wrong.</p>{/if}
          {:else if result}
            {result.error ?? "A test failed. Open the program in Playground for details."}
          {:else if broken}
            Run the broken version to check its type, or restore the working program.
          {:else if activePresetId === "first-program"}
            <strong>What can a test miss?</strong>
            <p>Run the tests, then try “Break it”. The checker considers both possible inputs, even when the test covers only one.</p>
          {:else}
            {activePreset.summary}
          {/if}
        </div>
        {#if activeText.includes("@disp")}
          <p class="syntax-note">Blocks marked <code>@disp</code> keep their original Disp syntax in this view.</p>
        {/if}
      </div>
    </div>
  </div>
</section>

<section class="container getting-started" id="get-started" aria-labelledby="start-title">
  <h2 id="start-title">Get started</h2>
  <div class="hero-grid">
    <div class="pillar">
      <h3>In your browser</h3>
      <p>
        <a href={playgroundHref}>Open this program in Playground</a> to edit and run it
        without installing anything. For a guided walkthrough,
        <a href="{base}/learn/#first-program">start with the first lesson</a>.
      </p>
    </div>
    <div class="pillar">
      <h3>On Linux x86-64</h3>
      <p>
        Install Git, Bash, Cargo, Rust, GNU coreutils, findutils and <code>flock</code>.
        The first run builds the compiler and can take a few minutes. Later runs reuse it.
      </p>
      <div class="clone-bar">
        <code>{CLONE_CMD}</code>
        <button type="button" class:copied onclick={copyClone} aria-label="Copy setup commands">
          {copied ? "Copied" : "Copy"}
        </button>
      </div>
      {#if copyFailed}<p role="status">Select the commands above to copy them manually.</p>{/if}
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
    min-height: 100svh;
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
    max-width: 660px;
    flex: 1 1 32rem;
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

  .start-link {
    align-self: center;
    font-size: 0.9rem;
    padding-inline: 0.5rem;
  }
  .hero-ctas {
    align-items: center;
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
      grid-template-columns: minmax(0, 1fr);
      gap: 28px;
    }
  }

  .pillars {
    display: flex;
    flex-direction: column;
    gap: 24px;
  }
  .pillar h2,
  .pillar h3 {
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

  .getting-started {
    border-top: 1px solid var(--border);
    padding-block: 2.5rem;
    scroll-margin-top: var(--nav-h);
  }
  .getting-started h2 {
    font: 600 2rem/1.2 var(--font-display);
    margin: 0 0 1.5rem;
  }
  .clone-bar {
    margin-top: 1rem;
    display: flex;
    align-items: flex-start;
    gap: 0.5rem;
    padding: 0.9rem;
    border-radius: 7px;
    background: var(--bg-panel);
    border: 1px solid var(--border);
  }
  .clone-bar code {
    white-space: pre-wrap;
    overflow-wrap: anywhere;
    flex: 1;
    min-width: 0;
    background: none;
    border: none;
    padding: 0;
    font: 0.8rem/1.8 var(--font-mono);
  }
  .program-bar, .run-actions, .program-options {
    display: flex;
    align-items: center;
    gap: 0.5rem;
  }
  .program-bar {
    justify-content: space-between;
    flex-wrap: wrap;
    margin-bottom: 0.85rem;
    z-index: 30;
  }
  .run-actions button, .clone-bar button {
    font: 550 0.83rem/1.35 var(--font-body);
    padding: 0.45rem 0.75rem;
    border-radius: 6px;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    color: var(--fg);
    cursor: pointer;
  }
  .run-actions button:hover, .clone-bar button:hover { border-color: var(--accent); }
  .run-actions .run {
    color: var(--bg);
    background: var(--fg);
    border-color: var(--fg);
  }
  .run-actions .stop { background: var(--err); border-color: var(--err); }
  .run-actions button:disabled { opacity: 0.65; cursor: default; }
  .clone-bar .copied { color: var(--ok); }
  .check-result {
    border-left: 2px solid var(--border-strong);
    margin-top: 0.9rem;
    padding-left: 0.9rem;
    color: var(--fg);
    font-size: 0.93rem;
    line-height: 1.5;
  }
  .check-result p, .syntax-note {
    margin: 0.25rem 0 0;
    font-size: 0.88rem;
    color: var(--fg-muted);
  }
  .syntax-note { margin-top: 0.8rem; }
  .check-result.success { border-color: var(--ok); }
  .check-result.caught { border-color: var(--warn); }
  .check-result.error { border-color: var(--err); }
  @media (max-width: 860px) {
    .code-naked { grid-row: 1; }
    .hero { padding-top: calc(var(--nav-h) + 1.5rem); }
    .run-actions button, .clone-bar button { min-height: 40px; }
    .carousel-row { order: -3; }
    .program-bar { order: -2; }
    .code-naked .check-result { order: -1; margin: 0 0 1rem; }
  }
  @media (max-width: 520px) {
    .program-bar, .run-actions { gap: 0.3rem; }
    .run-actions button { padding-inline: 0.45rem; font-size: 0.8rem; }
    .program-options { max-width: 44%; }
    .hero-ctas { gap: 0.5rem; }
    .hero-ctas a { font-size: 0.81rem; padding-inline: 0.5rem; }
    .start-link { padding-block: 0.55rem; }
    .clone-bar { flex-direction: column; }
    .clone-bar code { max-width: 100%; }
    .clone-bar button { align-self: flex-end; }
  }

  /* ---- Borderless right column: code directly on background ---- */
  .code-naked {
    display: flex;
    flex-direction: column;
    min-width: 0;
    overflow-x: clip;
    container-type: inline-size;
  }

  .carousel-row {
    padding-bottom: 6px;
    margin-bottom: 10px;
    border-bottom: 1px solid color-mix(in oklab, var(--border) 65%, transparent);
  }

  .code-stage-wrap {
    position: relative;
    overflow-x: auto;
  }

  .perf-icon-btn {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 24px;
    height: 24px;
    padding: 0;
    border-radius: 6px;
    border: 1px solid var(--border);
    background: var(--bg-panel);
    color: var(--fg-muted);
    cursor: pointer;
    transition:
      background-color 0.14s ease,
      border-color 0.14s ease,
      color 0.14s ease;
  }
  .perf-icon-btn:hover {
    border-color: var(--border-strong);
    color: var(--fg);
  }
  .perf-icon-btn.naive {
    background: color-mix(in oklab, var(--warn) 14%, var(--bg-panel));
    border-color: color-mix(in oklab, var(--warn) 46%, transparent);
    color: var(--warn);
  }
  .perf-icon-btn.opt {
    background: color-mix(in oklab, var(--accent) 14%, var(--bg-panel));
    border-color: color-mix(in oklab, var(--accent) 44%, transparent);
    color: var(--accent);
  }
  .perf-icon-btn:focus-visible {
    outline: 1.5px solid var(--accent);
    outline-offset: 2px;
  }

  .code-stage.annotated { padding-right: 9rem; }
  .code-stage:not(.annotated) { width: 100%; }
  .code-stage:not(.annotated) .code-lines { white-space: pre-wrap; overflow-wrap: anywhere; }
  .code-stage:not(.annotated) .cline { height: auto; }
  .code-stage {
    width: max-content;
    min-width: 100%;
    --line-h: calc(0.76rem * 1.58);
    position: relative;
    padding-block: 3px 4px;
    overflow: visible;
    font-family: var(--font-mono);
    font-size: 0.76rem;
    line-height: var(--line-h);
  }
  .code-lines {
    font-family: inherit;
    font-size: inherit;
    line-height: var(--line-h);
    color: var(--hl-var);
    white-space: pre;
    tab-size: 2;
  }
  .cline {
    height: var(--line-h);
    line-height: var(--line-h);
  }
  .perf-layer {
    position: absolute;
    inset: 3px 0 0 0;
    pointer-events: none;
    z-index: 26;
    font-family: inherit;
  }
  .perf-row {
    position: absolute;
    right: 0;
    height: var(--line-h);
    display: inline-flex;
    align-items: baseline;
    gap: 5px;
    font-size: 0.66rem;
    line-height: var(--line-h);
    font-variant-numeric: tabular-nums;
    opacity: 0.92;
    white-space: nowrap;
  }
  .perf-row.naive .cline-bigo {
    color: var(--warn);
    font-weight: 600;
  }
  .perf-row.opt .cline-bigo {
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
