<script lang="ts">
  import { base } from "$app/paths";
  import TreeRules from "$lib/components/TreeRules.svelte";
  import { examples } from "$lib/disp/examples";
  import { highlightDisp } from "$lib/editor/highlight";

  const REPO = "https://github.com/libdither/disp";
  const CLONE_CMD = `git clone ${REPO} && cd disp && npm i && npm test`;

  const showcase = examples.find((e) => e.id === "showcase");
  const showcaseHtml = highlightDisp((showcase?.source ?? "").trim());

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

      <div class="code-card">
        <div class="code-head">
          <span class="code-filename">showcase.disp</span>
          <a
            class="code-head-link"
            href="{base}/playground/?example=showcase"
          >
            Open in Playground ↗
          </a>
        </div>
        <pre class="code-body"><code>{@html showcaseHtml}</code></pre>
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
    background: linear-gradient(90deg, var(--g1), var(--g3) 50%, var(--border) 100%);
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
    background: var(--bg-code);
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

  .code-card {
    background: var(--bg-elev);
    border: 1px solid var(--border);
    border-radius: 10px;
    overflow: hidden;
    box-shadow: var(--shadow-soft);
  }
  .code-head {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 10px;
    padding: 8px 14px;
    border-bottom: 1px solid var(--border);
    background: var(--bg-panel);
    font-family: var(--font-mono);
    font-size: 0.75rem;
  }
  .code-filename {
    color: var(--fg);
    font-weight: 500;
  }
  .code-head-link {
    font-family: var(--font-body);
    font-size: 0.78rem;
    color: var(--fg-muted);
    text-decoration: none;
  }
  .code-head-link:hover {
    color: var(--accent);
    text-decoration: underline;
  }

  .code-body {
    margin: 0;
    padding: 14px 16px;
    background: var(--bg-code);
    font-family: var(--font-mono);
    font-size: 0.77rem;
    line-height: 1.56;
    overflow-x: auto;
    color: var(--hl-var);
    tab-size: 2;
  }
  .code-body code {
    background: none;
    padding: 0;
    font-size: inherit;
    font-family: inherit;
  }
</style>
