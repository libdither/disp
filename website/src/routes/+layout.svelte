<script lang="ts">
  import "@fontsource-variable/fraunces";
  import "@fontsource-variable/inter";
  import "@fontsource-variable/jetbrains-mono";
  import "katex/dist/katex.min.css";
  import "../app.css";
  import "../transitions.css";
  import { onMount, tick } from "svelte";
  import { MediaQuery } from "svelte/reactivity";
  import { onNavigate } from "$app/navigation";
  import { base } from "$app/paths";
  import { page } from "$app/state";
  import { theme, type ThemePref } from "$lib/theme.svelte";
  import NavVine from "$lib/components/NavVine.svelte";
  import { growMs, vine, type Vine } from "$lib/vine";
  import { playgroundChrome } from "$lib/playground/chrome.svelte";

  let { children } = $props();

  const canonicalUrl = $derived(
    `https://disp-lang.net${base && page.url.pathname.startsWith(base) ? page.url.pathname.slice(base.length) || "/" : page.url.pathname}`,
  );

  // adopt the stored preference once hydrated, then follow OS changes
  $effect(() => theme.sync());

  let navlinksEl: HTMLDivElement | undefined = $state();
  /// the vine from one tab to the next, the logo being home's: planned when a navigation starts
  /// (the old tab keeps its sprout and the new one waits as a seed), `started` once it is drawn,
  /// `arrived` when its tip reaches the seed: then the seed sprouts and the vine draws in after itself
  let growing = $state<{ id: number; from: string; to: string; vine: Vine; ms: number; started: boolean; arrived: boolean } | null>(null);
  let vines = 0;

  /// how far down the logo its stem ends
  const STEM_FOOT = 26 / 32;

  /// where a vine meets a tab, within `box`: the foot of the tab's sprout (scaled to nothing, the
  /// sprout's own box is that point), or of the logo's stem
  function foot(route: string, box: DOMRect) {
    const plant = navEl?.querySelector(`[data-tab="${route}"] :is(.sprout, .glyph)`);
    if (!plant?.getClientRects().length) return null; // not a tab, or the simple style hides it
    const at = plant.getBoundingClientRect();
    const y = plant.matches(".glyph") ? at.top + at.height * STEM_FOOT : at.bottom;
    return { x: (at.left + at.right) / 2 - box.left, y: y - box.top };
  }
  function planVine(from?: string | null, to?: string | null) {
    growing = null;
    if (!navlinksEl || !from || !to || from === to) return 0;
    if (compactNav.current) return 0;
    const box = navlinksEl.getBoundingClientRect();
    const a = foot(from, box);
    const b = foot(to, box);
    if (!a || !b) return 0;
    const stem = vine(a.x, a.y, b.x, b.y);
    growing = { id: ++vines, from, to, vine: stem, ms: growMs(stem.length), started: false, arrived: false };
    return growing.id;
  }
  const startVine = (id: number) => {
    if (growing?.id === id) growing.started = true;
  };
  function vineEnd() {
    if (!growing) return;
    if (growing.arrived) growing = null;
    else growing.arrived = true;
  }
  /// is this tab the end of a vine that has yet to arrive?
  const vineAt = (end: "from" | "to", route?: string) => !!growing && !growing.arrived && growing[end] === route;

  /// an in-page navigation animates (transitions.css) and a vine carries the tab's sprout across;
  /// a browser without view transitions swaps the page and still grows the vine
  let swapping: ViewTransition | null = null;
  /// where a click fell that reached no element: a browser gives the page no clicks from the moment
  /// it pictures the old page until the new one is built
  let missed: { x: number; y: number } | null = null;
  function onMissedClick(e: MouseEvent) {
    const plain = e.isTrusted && !e.button && !e.metaKey && !e.ctrlKey && !e.shiftKey && !e.altKey;
    if (swapping && plain && e.target === document.documentElement) missed = { x: e.clientX, y: e.clientY };
  }
  /// The bar can move as the page changes.
  const barPlace = () => {
    const bar = navEl?.getBoundingClientRect();
    return bar ? `${bar.top} ${bar.bottom}` : null;
  };
  /// px of the page's body that lie above the bar's lower edge, under a bar shown over a scrolled page
  const underBar = () =>
    Math.max(0, navEl?.getBoundingClientRect().bottom ?? 0) - (mainEl?.getBoundingClientRect().top ?? 0);
  let footerEl: HTMLElement | undefined = $state();
  const VT_PANELS: readonly [string, string][] = [
    [".learn > .sidebar", "learn-toc"],
    [".compare aside.right", "compare-radar"],
    [".wiki-page aside.toc-col", "wiki-toc"],
    [".wiki-page aside.infobox-col", "wiki-info"],
    [".sidepane", "play-side"],
  ];
  let vtTouched: HTMLElement[] = [];
  let vtCutOldSet = false;
  let vtCutNewSet = false;
  function setVtName(el: HTMLElement | null | undefined, name: string) {
    if (!el) return;
    el.style.viewTransitionName = name;
    if (!vtTouched.includes(el)) vtTouched.push(el);
  }
  function markVtRegions(phase: "old" | "in") {
    setVtName(navEl, "none");
    setVtName(mainEl, phase === "old" ? "page-old" : "page");
    setVtName(footerEl, phase === "old" ? "foot-old" : "foot");
    if (mainEl && window.innerWidth >= 981) {
      for (const [sel, name] of VT_PANELS) {
        setVtName(mainEl.querySelector<HTMLElement>(sel), name);
      }
    }
  }
  function clearVtRegions() {
    for (const el of vtTouched) el.style.viewTransitionName = "";
    vtTouched = [];
  }

  onNavigate((navigation) => {
    closeMenu();
    if (navigation.from?.url.pathname === navigation.to?.url.pathname) return;
    if (matchMedia("(prefers-reduced-motion: reduce)").matches) return;
    const vineId = planVine(navigation.from?.route.id, navigation.to?.route.id);
    if (!document.startViewTransition) return startVine(vineId);
    const root = document.documentElement;
    // the bar is live under the pictures of the two pages: neither may show what lay under the bar
    const cutOld = (px: number) => {
      if (px > 0) {
        root.style.setProperty("--vt-cut-old", `${px}px`);
        vtCutOldSet = true;
      } else if (vtCutOldSet) {
        root.style.removeProperty("--vt-cut-old");
        vtCutOldSet = false;
      }
    };
    const cutNew = (px: number) => {
      if (px > 0) {
        root.style.setProperty("--vt-cut-new", `${px}px`);
        vtCutNewSet = true;
      } else if (vtCutNewSet) {
        root.style.removeProperty("--vt-cut-new");
        vtCutNewSet = false;
      }
    };
    const barWas = barPlace();
    const underWas = underBar();
    missed = null;
    return new Promise((resolve) => {
      clearVtRegions();
      root.classList.remove("vt-in");
      root.classList.add("vt-nav");
      markVtRegions("old");
      const transition = (swapping = document.startViewTransition(async () => {
        resolve();
        await navigation.complete;
        // the new page is in place: put the bar where it will rest before measuring it
        const barBefore = bar;
        onScroll();
        if (bar !== barBefore) await tick();
        root.classList.add("vt-in");
        markVtRegions("in");
        cutOld(underWas);
        cutNew(underBar());
      }));
      // the vine waits for the first frame of the transition, so none of its growth is lost to the swap
      const live = () => {
        startVine(vineId);
        // a click the bar missed goes to what was under it, if the bar still looks as it did then
        const at = swapping === transition && barWas && barWas === barPlace() ? missed : null;
        missed = null;
        const hit = at && document.elementFromPoint(at.x, at.y)?.closest<HTMLElement>("a, button");
        if (hit && navEl?.contains(hit)) hit.click();
      };
      const done = () => {
        // a click on the bar while this page was arriving started the next: the marks are its to clear
        if (swapping !== transition) return;
        swapping = null;
        clearVtRegions();
        root.classList.remove("vt-nav", "vt-in");
        cutOld(0);
        cutNew(0);
      };
      transition.ready.then(live, live);
      transition.finished.then(done, done);
    });
  });

  const THEME_LABEL = {
    system: "Theme: follows your system",
    light: "Theme: light",
    dark: "Theme: dark",
  };
  const themeLabel = (p: ThemePref) =>
    typeof p === "number" ? `Theme: ${Math.round(p * 100)}% of the way to dark` : THEME_LABEL[p];
  const THEME_OPTIONS: { value: ThemePref; label: string }[] = [
    { value: "system", label: "System" },
    { value: "light", label: "Light" },
    { value: "dark", label: "Dark" },
  ];
  // the appearance menu: a thin column of icons that appears under the theme
  // button on hover (or keyboard focus, CSS-driven). Clicking the button
  // cycles the theme in menu order; the simple style is only ever picked by
  // hand, from its own icon in the menu.
  const cycleTheme = () => theme.cycle();
  // the theme icons are a tape (the visualizer's cassette, sideways): a thumb
  // rides to the chosen icon with a bounce, and pressing anywhere on the
  // column jumps it there, then scrubs. The top cell (system) snaps; between
  // the sun and the moon the thumb is continuous and the page blends live
  // under the drag, and the thumb squares off to say so.
  // Geometry, in px from the tape's top: each icon is 30px with a 2px gap,
  // and a 64px track sits between the sun and the moon so the blend has room.
  const SUN_Y = 32;
  const MOON_Y = 130;
  const thumbY = $derived(theme.pref === "system" ? 0 : SUN_Y + (MOON_Y - SUN_Y) * theme.mix);
  const continuous = $derived(typeof theme.pref === "number");
  let scrubbing = $state(false);
  // squished while pressed on the track, a little squat while an intermediate holds
  const thumbTransform = $derived(
    `translateY(${thumbY}px) scale(${scrubbing && continuous ? "1.2, 0.72" : continuous ? "1.08, 0.86" : "1, 1"})`,
  );
  let themesEl: HTMLDivElement | undefined = $state();
  let hot = $state<number | null>(null); // the icon under the pointer
  const tapeY = (clientY: number) => clientY - (themesEl?.getBoundingClientRect().top ?? clientY);
  // the system cell snaps; from the sun's centre (0) to the moon's (1) the
  // thumb is continuous, and the last few percent snap to the words
  const prefAt = (clientY: number): ThemePref => {
    if (!themesEl) return theme.pref;
    const u = tapeY(clientY);
    if (u < SUN_Y - 1) return "system";
    const m = Math.max(0, Math.min(1, (u - (SUN_Y + 15)) / (MOON_Y - SUN_Y)));
    return m < 0.03 ? "light" : m > 0.97 ? "dark" : m;
  };
  const cellAt = (clientY: number) => {
    if (!themesEl) return null;
    const u = tapeY(clientY);
    return u < SUN_Y ? 0 : u < SUN_Y + 32 ? 1 : u >= MOON_Y - 2 ? 2 : null;
  };
  // a snap to one of the words eases the page like a click would; only the
  // continuous stretch follows the pointer instantly
  function scrubTo(clientY: number) {
    const p = prefAt(clientY);
    theme.setScrubbing(typeof p === "number");
    theme.set(p);
  }
  function themesDown(e: PointerEvent) {
    if (e.button !== 0) return;
    scrubbing = true;
    themesEl?.setPointerCapture(e.pointerId);
    scrubTo(e.clientY);
  }
  function themesMove(e: PointerEvent) {
    hot = cellAt(e.clientY);
    if (scrubbing) scrubTo(e.clientY);
  }
  // the inks cross polarity around the middle of the track and contrast
  // dips there; a release inside that stretch settles just outside it
  const DIP = 0.08;
  function themesUp() {
    if (!scrubbing) return;
    scrubbing = false;
    theme.setScrubbing(false);
    const p = theme.pref;
    if (typeof p === "number" && Math.abs(p - 0.5) < DIP) theme.set(p < 0.5 ? 0.5 - DIP : 0.5 + DIP);
  }

  const REPO = "https://github.com/libdither/disp";

  const links = [
    { label: "Learn", href: `${base}/learn/`, route: "/learn" },
    { label: "Playground", href: `${base}/playground/`, route: "/playground" },
    { label: "Status", href: `${base}/status/`, route: "/status" },
    { label: "Evaluators", href: `${base}/evaluators/`, route: "/evaluators" },
    { label: "Compare", href: `${base}/compare/`, route: "/compare" },
    { label: "Git", href: REPO, external: true },
    { label: "Funding", href: `${base}/funding/`, route: "/funding" },
  ];

  // by route id, not by path: while prerendering `base` is a relative path, so a path never matches
  const isActive = (route?: string) =>
    !!route && (page.route.id === route || (route !== "/" && !!page.route.id?.startsWith(route + "/")));

  // the playground is an APP surface: it owns the whole viewport below the
  // nav — no footer, no page scroll; fullscreen hides the site nav too
  const isApp = $derived(!!page.route.id?.startsWith("/playground"));
  const hideChrome = $derived(isApp && playgroundChrome.fullscreen);
  // the nav is gone, and with it the vine that would have said when it arrived
  $effect(() => {
    if (hideChrome) growing = null;
  });

  // The site bar. At the top of a page there is none: the row of links rests
  // on the page and scrolls off with it. Further down, scrolling up slides a
  // slim bar in from the top edge and scrolling down sends it away again.
  // The playground and the simple style keep a plain row that never hides.
  const hides = $derived(!isApp && theme.style !== "simple");
  let bar = $state<"rest" | "away" | "shown">("rest");
  // only shown <-> away slides: leaving the resting row happens off screen
  let sliding = $state(false);
  let navEl: HTMLElement | undefined = $state();
  let mainEl: HTMLElement | undefined = $state();
  const TRAVEL = 10; // px scrolled one way before the bar reacts
  let lastY = 0;
  let turnY = 0; // where the scroll last changed direction
  let dir = 0;
  function onScroll() {
    // clamped to the page: a rubber-band bounce off the bottom is not a scroll up.
    // Skip reading scrollHeight when already at scroll top to avoid forcing layout
    // during page transitions.
    const rawY = window.scrollY;
    const y = rawY <= 0 ? 0 : Math.min(rawY, Math.max(0, document.documentElement.scrollHeight - window.innerHeight));
    if (y !== lastY) {
      const d = y > lastY ? 1 : -1;
      if (d !== dir) {
        dir = d;
        turnY = lastY;
      }
      lastY = y;
    }
    let next = bar;
    if (y < 1) next = "rest";
    else if (bar === "rest") {
      if (y > (navEl?.offsetHeight ?? 0)) next = "away";
    } else if (Math.abs(y - turnY) > TRAVEL) next = dir < 0 ? "shown" : "away";
    if (next === bar) return;
    if (next === "away") closeMenu();
    sliding = bar !== "rest" && next !== "rest";
    bar = next;
    // a click leaves focus on the theme button, which holds its menu open:
    // let go, or the menu comes back open with the bar
    const held = document.activeElement;
    if (next === "away" && held instanceof HTMLElement && navEl?.contains(held) && !held.matches(":focus-visible"))
      held.blur();
  }
  // a reload half way down a page starts with the bar away
  onMount(() => {
    lastY = turnY = window.scrollY;
    onScroll();
  });

  const compactNav = new MediaQuery("(max-width: 760px)");
  let menu: HTMLDetailsElement | undefined = $state();
  function closeMenu(event?: Event) {
    if (!menu?.open || (event?.target instanceof Node && menu.contains(event.target))) return;
    menu.open = false;
  }
  function menuKey(e: KeyboardEvent) {
    if (e.key === "Escape" && menu?.open) {
      closeMenu();
      menu.querySelector("summary")?.focus();
    }
  }
</script>

<svelte:window onscroll={onScroll} onclickcapture={onMissedClick}
  onpointerdown={closeMenu} onfocusin={closeMenu} onkeydown={menuKey} />

<!-- the appearance glyphs: sun, moon, half-and-half for "follow the system", plain lines for the simple style -->
{#snippet sun()}
  <svg class="tglyph" viewBox="0 0 24 24" aria-hidden="true">
    <circle cx="12" cy="12" r="4.4" />
    <g class="rays">
      <path d="M12 1.8v2.6M12 19.6v2.6M1.8 12h2.6M19.6 12h2.6" />
      <path d="M4.8 4.8l1.9 1.9M17.3 17.3l1.9 1.9M19.2 4.8l-1.9 1.9M6.7 17.3l-1.9 1.9" />
    </g>
  </svg>
{/snippet}
{#snippet moon()}
  <svg class="tglyph" viewBox="0 0 24 24" aria-hidden="true">
    <path d="M20.5 14.6A8.6 8.6 0 0 1 9.4 3.5a8.6 8.6 0 1 0 11.1 11.1Z" />
  </svg>
{/snippet}
{#snippet auto()}
  <svg class="tglyph" viewBox="0 0 24 24" aria-hidden="true">
    <circle cx="12" cy="12" r="8.2" fill="none" stroke="currentColor" stroke-width="1.9" />
    <path d="M12 3.8a8.2 8.2 0 0 1 0 16.4Z" />
  </svg>
{/snippet}
{#snippet themeItem(o: { value: ThemePref; label: string }, i: number)}
  <button
    class="amenu-item"
    class:hot={hot === i}
    role="menuitemradio"
    aria-checked={theme.pref === o.value}
    title={o.label}
    aria-label={o.label}
    onclick={() => theme.set(o.value)}
  >
    {#if o.value === "system"}{@render auto()}{:else if o.value === "light"}{@render sun()}{:else}{@render moon()}{/if}
  </button>
{/snippet}
{#snippet plain()}
  <svg class="tglyph" viewBox="0 0 24 24" aria-hidden="true">
    <g class="rays"><path d="M4 6h16M4 12h11M4 18h14" /></g>
  </svg>
{/snippet}
{#snippet seed()}
  <svg class="seed" viewBox="0 0 8 10" aria-hidden="true">
    <path d="M4 0.7 C6.6 2.7 7.3 5.6 6.2 7.7 C5.3 9.4 2.7 9.4 1.8 7.7 C0.7 5.6 1.4 2.7 4 0.7 Z" />
  </svg>
{/snippet}

<svelte:head>
  <link rel="canonical" href={canonicalUrl} />
  <meta property="og:site_name" content="disp" />
  <meta property="og:type" content="website" />
  <meta property="og:url" content={canonicalUrl} />
  <meta property="og:title" content="disp — self-verifying tree calculus language" />
  <meta property="og:description" content="A self-verifying dependently-typed language built on tree calculus. Types are programs; the checker checks itself." />
  <meta name="twitter:card" content="summary" />
</svelte:head>

<div class="shell" class:app={isApp} class:fullscreen={hideChrome}>
  {#if !hideChrome}
  <header
    class="nav"
    class:bare={hides && bar === "rest"}
    class:away={hides && bar === "away"}
    class:sliding={hides && sliding}
    bind:this={navEl}
  >
    <nav class="container navbar">
      <!-- the logo is home's tab and its sprout: a vine leaves from the foot of its stem, and one
           coming home finds a seed there -->
      <a
        class="brand"
        class:active={isActive("/")}
        class:seeded={vineAt("to", "/")}
        class:fed={!!growing?.arrived && growing.to === "/"}
        data-tab="/"
        href="{base}/"
        aria-label="disp home"
      >
        <span class="glyph" style="--foot: {STEM_FOOT * 100}%">
          <svg class="logo" viewBox="0 0 32 32" aria-hidden="true">
            <defs>
              <linearGradient id="bg1" x1="0" y1="0" x2="1" y2="1">
                <stop offset="0" stop-color="var(--g1)" />
                <stop offset="0.55" stop-color="var(--g2)" />
                <stop offset="1" stop-color="var(--g3)" />
              </linearGradient>
            </defs>
            <g
              stroke="var(--bark)"
              stroke-width="2.2"
              stroke-linecap="round"
              fill="none"
            >
              <path
                d="M16 25 L16 15 M16 17 C16 13 11 12 9 9 M16 19 C16 15 21 14 23 11"
              />
            </g>
            <circle cx="9" cy="9" r="3.2" fill="url(#bg1)" />
            <circle cx="23" cy="11" r="3.2" fill="url(#bg1)" />
            <circle cx="16" cy="13" r="2.6" fill="url(#bg1)" />
          </svg>
          {@render seed()}
        </span>
        <span class="wordmark">disp</span>
      </a>
      <div class="navlinks" bind:this={navlinksEl}>
        <div class="linkstrip">
          {#each links as l}
            {#if l.external}
              <a class="navlink" href={l.href} target="_blank" rel="noopener">
                {l.label}
              </a>
            {:else}
              <a
                class="navlink"
                class:active={isActive(l.route)}
                class:seeded={vineAt("to", l.route)}
                class:rooted={vineAt("from", l.route)}
                data-tab={l.route}
                href={l.href}
              >
                {l.label}
                {@render seed()}
                <svg class="sprout" viewBox="0 0 24 12" aria-hidden="true">
                  <path class="stem" d="M12 12 C12 8 12 7 12 5" />
                  <path
                    class="leaf l1"
                    d="M12 7 C9.5 6.5 8 4.5 7.6 2.4 C10 2.8 11.7 4.4 12 7 Z"
                  />
                  <path
                    class="leaf l2"
                    d="M12 6 C14.3 5.4 15.7 3.8 16.2 1.6 C13.9 2 12.3 3.6 12 6 Z"
                  />
                </svg>
              </a>
            {/if}
          {/each}
        </div>
        <details class="nav-menu" bind:this={menu}>
          <summary aria-label="More destinations" class:active={links.slice(2).some((l) => isActive(l.route))}>
            <svg width="20" height="20" viewBox="0 0 20 20" aria-hidden="true">
              <path d="M3 5h14 M3 10h14 M3 15h14" stroke="currentColor" stroke-width="1.7" stroke-linecap="round" />
            </svg>
          </summary>
          <div class="destinations">
            {#each links.slice(2) as l}
              <a href={l.href} aria-current={isActive(l.route) ? "page" : undefined}
                target={l.external ? "_blank" : undefined} rel={l.external ? "noopener" : undefined}
                onclick={() => closeMenu()}>{l.label}</a>
            {/each}
          </div>
        </details>
        {#if growing?.started}
          {#key growing.id}
            <NavVine vine={growing.vine} ms={growing.ms} leaving={growing.arrived} onend={vineEnd} />
          {/key}
        {/if}

        <div class="appearance">
          <button
            class="themetoggle"
            class:auto={theme.pref === "system"}
            title="{themeLabel(theme.pref)} — click cycles, hover for more"
            aria-label="Appearance — {themeLabel(theme.pref)}. Click to cycle the theme."
            onclick={cycleTheme}
          >
            {#if theme.resolved === "dark"}{@render moon()}{:else}{@render sun()}{/if}
          </button>
          <div class="amenu" role="menu" aria-label="appearance">
              <!-- svelte-ignore a11y_no_static_element_interactions -->
              <div
                class="amenu-tape"
                class:scrubbing={scrubbing && continuous}
                bind:this={themesEl}
                onpointerdown={themesDown}
                onpointermove={themesMove}
                onpointerup={themesUp}
                onpointercancel={themesUp}
                onpointerleave={() => (hot = null)}
              >
                <span
                  class="athumb"
                  class:cont={continuous}
                  class:pressed={scrubbing && continuous}
                  style="transform: {thumbTransform}"
                  aria-hidden="true"
                ></span>
                {@render themeItem(THEME_OPTIONS[0], 0)}
                {@render themeItem(THEME_OPTIONS[1], 1)}
                <!-- the track between the sun and the moon: a wedge shaded from
                     the light page to the dark one, the room there is to blend -->
                <svg class="atrack" viewBox="0 0 10 64" aria-hidden="true">
                  <defs>
                    <linearGradient id="atrack-shade" x1="0" y1="0" x2="0" y2="1">
                      <stop offset="0" style="stop-color: var(--l-bg)" />
                      <stop offset="1" style="stop-color: var(--d-bg)" />
                    </linearGradient>
                  </defs>
                  <path d="M3.5 0.5 H6.5 L9.5 63.5 H0.5 Z" fill="url(#atrack-shade)" stroke="var(--border-strong)" stroke-width="1" stroke-linejoin="round" />
                  <!-- the crossover: where the inks swap sides -->
                  <path d="M1.5 32 H8.5" stroke="var(--border-strong)" stroke-width="1" stroke-dasharray="1 1" />
                </svg>
                {@render themeItem(THEME_OPTIONS[2], 2)}
              </div>
              <span class="amenu-sep"></span>
              <button
                class="amenu-item"
                role="menuitemcheckbox"
                aria-checked={theme.style === "simple"}
                title="Simple style"
                aria-label="Simple style"
                onclick={() => theme.setStyle(theme.style === "simple" ? "original" : "simple")}
              >
                {@render plain()}
              </button>
            </div>
        </div>
      </div>
    </nav>
  </header>
  {/if}

  <main class="content" bind:this={mainEl}>
    {#if isApp}
      <noscript>
        <p class="nojs-note">
          The playground runs the disp compiler in your browser, so it needs JavaScript.
          <a href="{base}/learn/">Learn</a> and <a href="{base}/compare/">Compare</a> read fine without it.
        </p>
      </noscript>
    {/if}
    {@render children()}
  </main>

  {#if !isApp}
  <footer class="footer" bind:this={footerEl}>
    <svg
      class="treeline"
      viewBox="0 0 1200 46"
      preserveAspectRatio="none"
      aria-hidden="true"
    >
      <path
        d="M0,46 L0,34 Q20,30 32,20 Q44,30 60,32 L70,26 Q84,32 100,33 Q114,12 128,10 Q142,12 152,32 L170,34 Q186,28 198,16 Q210,28 228,32 L250,33 Q268,24 278,8 Q290,22 306,30 L330,33 Q348,29 360,22 Q374,30 392,32 L410,30 Q424,14 436,12 Q450,16 462,31 L484,33 Q500,26 512,18 Q526,28 544,32 L566,33 Q580,24 592,10 Q606,22 620,30 L644,32 Q660,28 672,20 Q686,29 702,32 L724,33 Q740,16 752,13 Q766,17 776,31 L798,33 Q814,27 826,18 Q838,28 856,32 L878,33 Q894,25 904,9 Q918,21 934,30 L958,32 Q974,28 986,21 Q1000,29 1018,32 L1038,30 Q1052,14 1064,12 Q1078,16 1090,31 L1112,33 Q1128,26 1140,18 Q1154,28 1172,32 L1200,34 L1200,46 Z"
        fill="color-mix(in oklab, var(--g2) calc(16% * var(--flair)), var(--bg-elev))"
      />
    </svg>
    <div class="container footgrid">
      <div>
        <span class="wordmark grad-text" style="font-size:1.3rem">disp</span>
        <p class="foot-tag">
          An aspiring universal language built on tree calculus.<br />
          Public domain, under the
          <a href="{REPO}/blob/main/LICENSE">Unlicense</a>.
        </p>
      </div>
      <div class="footcol">
        <p class="foot-h">Explore</p>
        <a href="{base}/learn/">Learn</a>
        <a href="{base}/playground/">Playground</a>
        <a href="{base}/status/">Status</a>
        <a href="{base}/evaluators/">Evaluators</a>
        <a href="{base}/compare/">Compare</a>
      </div>
      <div class="footcol">
        <p class="foot-h">Project</p>
        <a href={REPO} target="_blank" rel="noopener">Source</a>
        <a href="{REPO}/blob/main/FOUNDATIONS.md" target="_blank" rel="noopener"
          >Foundations</a
        >
        <a href="{REPO}/blob/main/GOALS.md" target="_blank" rel="noopener"
          >Goals</a
        >
        <a href="{base}/funding/">Funding</a>
        <a href="{base}/pages/">Pages</a>
      </div>
    </div>
  </footer>
  {/if}
</div>

<style>
  .shell {
    min-height: 100dvh;
    display: flex;
    flex-direction: column;
  }

  .nav {
    position: sticky;
    top: 0;
    z-index: 100;
    /* own view-transition layer: page morphs (theatre mode) must never
       animate OVER the nav — see the group z-index below */
    view-transition-name: site-nav;
  }
  :global(::view-transition-group(site-nav)) {
    z-index: 100;
  }
  /* the bar's surface is a layer of its own, so it can fade out without its
     colours lagging a theme change. Solid, no backdrop-filter: blur on a
     sticky bar makes Chrome's rasterizer crawl (screenshots time out,
     scrolling pays for it too) */
  .nav::before {
    content: "";
    position: absolute;
    inset: 0;
    z-index: -1;
    background: var(--bg);
    border-bottom: 1px solid var(--border);
    transition: opacity 0.2s ease;
  }
  /* at the top of a page: no bar, a row of links that scrolls off with it */
  .nav.bare {
    position: relative;
  }
  .nav.bare::before {
    opacity: 0;
  }
  /* further down: the bar waits above the top edge until you scroll up,
     and takes its menu along. Keyboard focus inside holds it in view. */
  .nav.away:not(:has(:global(:focus-visible))) {
    transform: translateY(-100%);
  }
  .nav.away:not(:has(:global(:focus-visible))) .amenu {
    opacity: 0;
    visibility: hidden;
    transition: none;
  }
  .nav.sliding {
    transition: transform 0.2s ease;
  }
  .navbar {
    height: var(--nav-h);
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 0.75rem;
  }
  .brand {
    /* above the vine, whose end tucks in behind the logo's seed */
    position: relative;
    z-index: 1;
    display: inline-flex;
    flex: none;
    align-items: center;
    gap: 0.4rem;
    text-decoration: none !important;
  }
  /* it swells while it takes a vine in, and settles once the vine is gone */
  .glyph {
    position: relative;
    display: flex;
    width: 21px;
    height: 21px;
    transform-origin: 50% var(--foot);
    transition: transform 0.35s cubic-bezier(0.34, 1.56, 0.64, 1);
  }
  .brand.fed .glyph {
    transform: scale(1.15);
    transition-duration: 0.12s;
  }
  .logo {
    width: 100%;
    height: 100%;
  }
  .wordmark {
    font-family: var(--font-display);
    font-variation-settings:
      "SOFT" 70,
      "WONK" 1;
    font-weight: 620;
    font-size: 1.14rem;
    color: var(--fg);
    letter-spacing: -0.01em;
  }
  .navlinks {
    position: relative; /* the vine is laid over the row of tabs */
    display: flex;
    align-items: center;
    gap: clamp(0rem, 0.7vw, 0.4rem);
  }
  .nav-menu { display: none; }
  .linkstrip {
    display: contents;
  }
  .navlink {
    position: relative;
    color: var(--fg-muted);
    font-size: 0.87rem;
    font-weight: 500;
    padding: 0.24rem 0.55rem;
    border-radius: 8px;
    text-decoration: none !important;
    transition:
      color 0.15s ease,
      background 0.15s ease;
    white-space: nowrap;
  }
  .navlink:hover {
    color: var(--fg);
    background: var(--bg-panel-hover);
  }
  .navlink.active {
    color: var(--fg);
  }

  /* sun/moon toggle; the dot marks "following your system" */
  .appearance {
    position: relative;
    display: inline-flex;
  }
  .amenu {
    position: absolute;
    top: calc(100% + 6px);
    right: 0;
    z-index: 40;
    display: flex;
    flex-direction: column;
    align-items: center;
    gap: 2px;
    padding: 3px;
    background: var(--bg-elev);
    border: 1px solid var(--border-strong);
    border-radius: 999px;
    box-shadow: var(--shadow-lift);
    opacity: 0;
    visibility: hidden;
    transform: translateY(-4px);
    /* the close waits a beat, so crossing the gap below the button keeps it */
    transition:
      opacity 0.15s ease 0.12s,
      transform 0.15s ease 0.12s,
      visibility 0s linear 0.27s;
  }
  .amenu::before {
    content: "";
    position: absolute;
    left: 0;
    right: 0;
    top: -8px;
    height: 8px;
  }
  .appearance:hover .amenu,
  .appearance:focus-within .amenu {
    opacity: 1;
    visibility: visible;
    transform: none;
    transition-delay: 0s;
  }
  .amenu-tape {
    position: relative;
    display: flex;
    flex-direction: column;
    gap: 2px;
    cursor: pointer;
    touch-action: none; /* a drag on touch scrubs, never scrolls */
    user-select: none;
    -webkit-user-select: none;
  }
  /* the tape takes the pointer; the icons stay keyboard-operable */
  .amenu-tape .amenu-item {
    position: relative;
    z-index: 1;
    pointer-events: none;
  }
  .athumb {
    position: absolute;
    left: 0;
    top: 0;
    width: 30px;
    height: 30px;
    box-sizing: border-box;
    border-radius: 50%;
    border: 1.5px solid var(--g2);
    background: color-mix(in oklab, var(--g1) 16%, transparent);
    box-shadow: 0 1px 6px -2px color-mix(in oklab, var(--g2) 70%, transparent);
    pointer-events: none;
    z-index: 1;
    /* sticky + bouncy, the cassette's ride; squares off on an intermediate */
    transition:
      transform 0.24s cubic-bezier(0.34, 1.7, 0.5, 1),
      border-radius 0.3s ease;
  }
  .athumb.cont {
    border-radius: 35%;
  }
  .athumb.pressed {
    border-radius: 40%;
  }
  .atrack {
    display: block;
    flex: none;
    width: 10px;
    height: 64px;
    align-self: center;
  }
  /* under a scrub the thumb sits exactly where the pointer is */
  .amenu-tape.scrubbing .athumb {
    transition: border-radius 0.3s ease;
  }
  .amenu-item {
    width: 30px;
    height: 30px;
    display: grid;
    place-items: center;
    padding: 0;
    border: none;
    border-radius: 50%;
    background: none;
    color: var(--fg-muted);
    cursor: pointer;
  }
  .amenu-item:hover,
  .amenu-item:focus-visible,
  .amenu-item.hot {
    background: var(--bg-panel-hover);
    color: var(--fg);
    outline: none;
  }
  .amenu-item[aria-checked="true"] {
    color: var(--accent);
  }
  .amenu-sep {
    width: 16px;
    height: 1px;
    margin: 2px 0;
    background: var(--border);
  }

  .themetoggle {
    position: relative;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    flex-shrink: 0;
    width: 28px;
    height: 28px;
    margin-left: 0.1rem;
    padding: 0;
    border: 1px solid transparent;
    border-radius: 8px;
    background: none;
    color: var(--fg-muted);
    cursor: pointer;
    transition:
      color 0.15s ease,
      background 0.15s ease,
      border-color 0.15s ease;
  }
  .themetoggle:hover,
  .appearance:hover .themetoggle,
  .appearance:focus-within .themetoggle {
    color: var(--fg);
    background: var(--bg-panel-hover);
    border-color: var(--border);
  }
  .themetoggle.auto::after {
    content: "";
    position: absolute;
    right: 3px;
    bottom: 3px;
    width: 4px;
    height: 4px;
    border-radius: 50%;
    background: var(--accent);
  }
  .tglyph {
    width: 17px;
    height: 17px;
    fill: currentColor;
  }
  .tglyph .rays {
    fill: none;
    stroke: currentColor;
    stroke-width: 1.9;
    stroke-linecap: round;
  }

  /* the active tab grows a little sprout */
  .sprout {
    position: absolute;
    left: 50%;
    bottom: -6px;
    width: 18px;
    height: 9px;
    transform: translateX(-50%) scale(0);
    transform-origin: 50% 100%;
    transition: transform 0.35s cubic-bezier(0.34, 1.56, 0.64, 1);
    pointer-events: none;
  }
  .sprout .stem {
    stroke: var(--g2);
    stroke-width: 1.6;
    fill: none;
    stroke-linecap: round;
  }
  .sprout .leaf {
    fill: var(--g1);
  }
  .sprout .l2 {
    fill: var(--g2);
  }
  /* while a vine is on its way the tab it left keeps its sprout, and the one it heads for waits as a seed */
  .navlink.active:not(.seeded) .sprout,
  .navlink.rooted .sprout {
    transform: translateX(-50%) scale(1);
  }

  /* a tab under the pointer (or the keyboard's focus) gets a seed: what would grow there */
  .seed {
    position: absolute;
    left: 50%;
    bottom: -7px;
    width: 6px;
    height: 7.5px;
    fill: var(--bark);
    opacity: 0;
    transform: translate(-50%, -7px) rotate(-30deg) scale(0.4);
    transform-origin: 50% 100%;
    transition:
      transform 0.3s cubic-bezier(0.34, 1.56, 0.64, 1),
      opacity 0.12s ease;
    pointer-events: none;
  }
  /* the logo's lies at the foot of its stem */
  .glyph .seed {
    top: calc(var(--foot) - 1.5px);
    bottom: auto;
  }
  :is(.navlink, .brand):not(.active):hover .seed,
  :is(.navlink, .brand):not(.active):focus-visible .seed,
  :is(.navlink, .brand).seeded .seed {
    opacity: 1;
    transform: translate(-50%, 0) rotate(14deg);
  }

  .content {
    flex: 1;
    display: flex;
    flex-direction: column;
  }
  .nojs-note {
    margin: 0;
    padding: 0.6rem 1rem;
    text-align: center;
    background: color-mix(in oklab, var(--warn) 12%, var(--bg-elev));
    border-bottom: 1px solid var(--border);
  }

  /* app pages (playground): the shell IS the viewport — content flexes to
     the space under the nav, nothing scrolls at the page level */
  .shell.app {
    /* --kb-inset: on-screen keyboard overlap where the browser doesn't resize the layout (iOS) */
    height: calc(100dvh - var(--kb-inset, 0px));
    overflow: hidden;
  }
  .shell.app .content {
    min-height: 0;
  }
  /* phones: the PAGE scrolls instead, so the site header scrolls away and the
     browser's own toolbars (Firefox's dynamic toolbar) can hide */
  @media (max-width: 720px) {
    .shell.app {
      height: auto;
      min-height: 100dvh;
      overflow: visible;
    }
    .shell.app.fullscreen {
      height: calc(100dvh - var(--kb-inset, 0px));
      overflow: hidden;
    }
    .shell.app .nav {
      position: relative;
    }
  }

  .footer {
    position: relative;
    border-top: 1px solid var(--border);
    padding: 2.6rem 0 3rem;
    margin-top: 4rem;
    background: radial-gradient(
        60% 120% at 15% 100%,
        color-mix(in oklab, var(--g1) calc(9% * var(--flair)), transparent),
        transparent 70%
      ),
      color-mix(in oklab, var(--g2) calc(5% * var(--flair)), var(--bg-elev));
  }
  .treeline {
    position: absolute;
    left: 0;
    right: 0;
    top: -45px;
    width: 100%;
    height: 46px;
    pointer-events: none;
  }
  .footgrid {
    display: grid;
    grid-template-columns: 2fr 1fr 1fr;
    gap: 2rem;
  }
  .foot-tag {
    color: var(--fg-muted);
    font-size: 0.88rem;
    margin: 0.6rem 0 0;
  }
  .footcol {
    display: flex;
    flex-direction: column;
    gap: 0.35rem;
  }
  .footcol .foot-h {
    margin: 0 0 0.4rem;
    font-family: var(--font-body);
    font-size: 0.78rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.09em;
    color: var(--fg-faint);
  }
  .footcol a {
    color: var(--fg-muted);
    font-size: 0.92rem;
  }
  .footcol a:hover {
    color: var(--fg);
  }

  @media (max-width: 720px) {
    .footgrid {
      grid-template-columns: 1fr;
    }
  }
  @media (max-width: 760px) {
    .navbar { gap: 0.25rem; }
    .navlinks { gap: 0; }
    .linkstrip {
      display: flex;
      align-items: center;
    }
    .linkstrip .navlink:nth-child(n + 3) { display: none; }
    .navlink {
      padding: 0.45rem clamp(0.25rem, 1.8vw, 0.7rem);
      font-size: 0.86rem;
    }
    .nav-menu { display: block; position: relative; }
    .nav-menu summary {
      display: grid;
      place-items: center;
      width: 40px;
      height: 40px;
      cursor: pointer;
      color: var(--fg-muted);
      border-radius: 8px;
      list-style: none;
    }
    .nav-menu summary::-webkit-details-marker { display: none; }
    .nav-menu[open] summary, .nav-menu summary.active {
      background: var(--bg-panel);
      color: var(--fg);
    }
    .destinations {
      position: absolute;
      top: calc(100% + 4px);
      right: 0;
      min-width: 12rem;
      padding: 0.35rem;
      border: 1px solid var(--border-strong);
      background: var(--bg-elev);
      box-shadow: var(--shadow-lift);
      border-radius: 12px;
      max-height: calc(100dvh - var(--nav-h) - 1rem);
      overflow: auto;
    }
    .destinations a {
      display: block;
      padding: 0.65rem 0.85rem;
      color: var(--fg);
      border-radius: 8px;
    }
    .destinations a:is(:hover, :focus-visible, [aria-current]) {
      background: var(--bg-panel-hover);
    }
    .sprout {
      bottom: -5px;
    }
    .seed {
      bottom: -6px;
    }
    .wordmark {
      font-size: 1.08rem;
    }
  }
  @media (max-width: 360px) {
    .navlink { padding-inline: 0.25rem; font-size: 0.8rem; }
    .nav-menu summary { width: 34px; }
  }
</style>
