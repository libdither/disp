<script lang="ts">
  import { base } from '$app/paths'

  const REPO = 'https://github.com/libdither/disp/tree/main'
  const REPO_BLOB = 'https://github.com/libdither/disp/blob/main'
  const PREVIOUS = 'https://github.com/libdither/disp/tree/1bbdb10a26ccbe8139cf775ac71e9de96da1590f'
  const repoPage = (path: string) => `${base}/repo/${path}`
  const shot = (name: string) => `${base}/evaluators/${name}.png`

  interface Card {
    name: string
    kicker: string
    blurb: string
    href?: string
    image?: string
    alt?: string
    reload?: boolean
  }

  const WATCH: Card[] = [
    {
      name: 'Strand lattice',
      kicker: 'Physical wires, no addresses',
      blurb: 'Runs the net on a chip-like grid where wires take up room. Finishes all 160 test terms, and beats the address-based mesh by up to 4.2×.',
      image: shot('strands-3d'),
      alt: 'The fib 2 net drawn in 3D across the lattice layers',
      href: repoPage('archive/evaluators/rust-ic-strands/player/index.html'),
      reload: true
    },
    {
      name: 'Running backward',
      kicker: 'Undoing a net',
      blurb: 'The same net rules, with every rewrite an event you can take back, until each agent is where it started.',
      image: shot('strands-backward'),
      alt: 'The net as a tree of agents, with a history bar under it',
      href: repoPage('archive/evaluators/rust-ic-strands/player/rev.html'),
      reload: true
    },
    {
      name: 'Reversible blocks',
      kicker: 'Erasing without deleting',
      blurb: 'A 1D toy where every update is a permutation, so erasing turns bits into heat and a 512-tick run comes back exactly.',
      image: shot('reversible-ca'),
      alt: 'A strip of cells with heat bits, beside a ledger of ticks and events',
      href: repoPage('archive/research/interaction-combinator/reversible-ca.html'),
      reload: true
    },
    {
      name: 'Linear tree calculus',
      kicker: 'One rule drops, one copies',
      blurb: 'Tree calculus in nine rules, where only K drops and only W copies. Binders come off one step at a time, then the tree runs.',
      image: shot('linear'),
      alt: 'A tree with combinator bands and a reel of coloured steps under it',
      href: `${base}/evaluators/linear/`
    },
    {
      name: 'Reflective nets',
      kicker: 'Programs that read code',
      blurb: 'A λ-calculus as a net where a function body stays frozen until it is called. Click any pair to fire it, follow copies in their own colours, and see each rule as a picture.',
      image: shot('reflective-nets'),
      alt: 'A net of agents hanging from its root with copiers in colour, a history bar, and a rule drawn before and after',
      href: repoPage('archive/research/linear-ic-net/player/index.html'),
      reload: true
    },
    {
      name: 'Reflective nets with tables',
      kicker: 'A function is one agent',
      blurb: 'The same nets with every function a single agent and one kind of reader: a table that picks a slot by what it reads. Reading code takes about 11 rewrites here, where the earlier design took about 2,070.',
      image: shot('reflective-tables'),
      alt: 'A table with six coloured slot pins being read, functions labelled by definition, a rule drawn before and after, and the list of definitions',
      href: repoPage('archive/research/linear-ic-net/table-player/index.html'),
      reload: true
    },
    {
      name: 'Two-way programs',
      kicker: 'Two-way 1/3 · Counter machine',
      blurb: 'Programs are trees built from five moves. Flip a run at any point, and firing runs it back — tracked by a sequence count per dot.',
      image: shot('two-way'),
      alt: 'A program tree with leaves, a run marker and a transport bar',
      href: `${base}/evaluators/two-way/`
    },
    {
      name: 'Two-way, as a net',
      kicker: 'Two-way 2/3 · Walker net',
      blurb: 'The same programs as a pure interaction net with no counter: a walker agent moves through the program and leaves it unchanged.',
      image: shot('two-way-inet'),
      alt: 'A net of program agents with a walker at the top, and a legend',
      href: `${base}/evaluators/two-way-inet/`
    },
    {
      name: 'Two-way, compiled',
      kicker: 'Two-way 3/3 · Compiled net (WIP)',
      blurb: 'Each part of the program compiles into its own gate agent, so moves fire where the value meets its gate (~300× fewer meetings than the walker net on addw; eval not yet compiled).',
      image: shot('two-way-compiled'),
      alt: 'Program nodes joined by lines to the runs going through them',
      href: `${base}/evaluators/two-way-compiled/`
    },
    {
      name: 'Spacetime wiring',
      kicker: '1 2D lattice · 5 chip targets',
      blurb: 'A programmable 2D cell-lattice simulator where Fabric, ASIC, FPGA, SIMT GPU (predicated), and a 1-ALU stored-program CPU all run the same wire programs from bottom-cell physics — with async/thermal regimes, zoomable seals, fault routing, physical † reversal, and disp tree lowering.',
      image: shot('spacetime-wiring'),
      alt: 'Spacetime wiring 2D cell-lattice simulator showing wired gates, thermal regimes, and target architecture controls',
      href: repoPage('archive/research/spacetime-wiring/index.html'),
      reload: true
    },
    {
      name: 'Wire-Tree Studio',
      kicker: 'Programs on wires · 25 presets',
      blurb: 'Interactive editor and evaluator for boxed linear effect circuits where the same graph describes a program, runs it live, and travels on a wire as data.',
      image: shot('wire-tree-studio'),
      alt: 'Wire-Tree Studio interactive circuit editor showing boxed linear wires, live signals, and preset controls',
      href: repoPage('research/linear-effect-wiring/index.html'),
      reload: true
    }
  ]

  const BEHIND: Card[] = [
    {
      name: 'Native Disp & boot WASM',
      kicker: 'Default compiler, runtime & playground reducer',
      blurb: 'A Rust seed builds the first Linux x86-64 executable and compiles to WebAssembly for the browser playground. From there, Disp checks programs, builds itself and measures proposed improvements.',
      href: `${REPO}/boot/disp-boot`
    },
    {
      name: 'wasm-eval',
      kicker: 'Former local backend',
      blurb: 'This Rust evaluator paired a tree reducer with a Wasm VM, a Cranelift JIT, a V8 emitter and an egg e-graph.',
      href: `${PREVIOUS}/evaluators/wasm-eval`
    },
    {
      name: 'rust-eager & native',
      kicker: 'Former playground reducer',
      blurb: 'Archived Rust hash-consed reducer that originally powered the browser playground as WebAssembly; its arena now lives in boot/disp-boot.',
      href: `${REPO}/archive/evaluators/rust-eager`
    },
    {
      name: 'eager, naive & spacetime',
      kicker: 'Former reference evaluators',
      blurb: 'The TypeScript host used eager and naive evaluation to cross-check results. The spacetime simulator tracked wires and heat without memoization.',
      href: `${PREVIOUS}/src/eval`
    },
    {
      name: 'lambada peers',
      kicker: 'Outside check',
      blurb: "11 reducers someone else wrote, used for benchmarks and to compare answers. They don't share our bugs.",
      href: `${REPO}/archive/evaluators/lambada`
    },
    {
      name: 'rust-ic-net',
      kicker: 'For the optimizer',
      blurb: 'A real interaction net in memory. Gives up hash-consing to run in parallel and track which candidate did what.',
      href: `${REPO}/archive/evaluators/rust-ic-net`
    },
    {
      name: 'tree-net',
      kicker: 'Shared rules',
      blurb: 'The net rules, abstract net and independent answer checker that the strand lattice is tested against.',
      href: `${REPO}/archive/evaluators/tree-net`
    },
    {
      name: 'Cascade and mesh',
      kicker: 'Archived',
      blurb: 'The first spatial machines. The cascade jammed on 30 of 160 terms, and the mesh needed an address and a router in every tile.'
    }
  ]
</script>

<svelte:head>
  <title>Evaluators · disp</title>
  <meta name="description" content="The machines that run disp, and what each one was built to find out." />
</svelte:head>

{#snippet card(c: Card)}
  <svelte:element
    this={c.href ? 'a' : 'div'}
    class="ev-card"
    href={c.href}
    data-sveltekit-reload={c.reload ? true : undefined}
  >
    {#if c.image}<img src={c.image} alt={c.alt} loading="lazy" />{/if}
    <div class="text">
      <span class="kicker">{c.kicker}</span>
      <h3>{c.name}</h3>
      <p>{c.blurb}</p>
    </div>
  </svelte:element>
{/snippet}

<div class="container page">
  <h1>Evaluators</h1>
  <p class="lede">
    Anything that can reduce a tree can run disp, so it's cheap to try very different machines.
    Each one tests an idea — see
    <a href="{REPO_BLOB}/SUBSTRATE_GOALS.md" target="_blank" rel="noopener">SUBSTRATE_GOALS.md</a>
    for the reversible/local substrate checks and
    <a href="{REPO_BLOB}/research/LINEAR_EFFECT_WIRING.md" target="_blank" rel="noopener">LINEAR_EFFECT_WIRING.md</a>
    for the Wire-Tree Studio design.
  </p>

  <h2>Watch them run</h2>
  <div class="grid">
    {#each WATCH as c}{@render card(c)}{/each}
  </div>

  <h2>No visuals</h2>
  <div class="grid">
    {#each BEHIND as c}{@render card(c)}{/each}
  </div>
</div>

<style>
  .page { padding-block: 3rem; }
  h2 { margin-top: 2.2rem; }
  .grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(17rem, 1fr)); gap: 1rem; }
  .grid :global(.ev-card) {
    display: flex;
    flex-direction: column;
    overflow: hidden;
    border: 1px solid var(--border);
    border-radius: var(--radius);
    background: var(--bg-elev);
    color: inherit;
    text-decoration: none;
    transition: border-color 0.15s ease, transform 0.15s ease;
  }
  .grid :global(a.ev-card:hover) { border-color: var(--accent); transform: translateY(-2px); }
  img { display: block; width: 100%; aspect-ratio: 16 / 10; object-fit: cover; object-position: top; border-bottom: 1px solid var(--border); }
  .text { padding: 0.8rem 1rem 1rem; }
  .kicker { font-size: 0.75rem; color: var(--fg-faint); }
  h3 { margin: 0.1rem 0 0.35rem; font-size: 1.05rem; }
  p { margin: 0; font-size: 0.9rem; color: var(--fg-muted); }
</style>
