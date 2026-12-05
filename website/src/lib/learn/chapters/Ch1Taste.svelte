<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Code from '../Code.svelte'
  import Gloss from '../Gloss.svelte'
  import { samples } from '../code-samples'
</script>

<section>
  <h2 id="taste"><span class="secnum">Section 1</span>Disp in two minutes</h2>

  <h3 id="first-program">1.1 · A real checked program</h3>
  <p>
    Before any theory, here is a real piece of disp. Hit <strong>Run &amp; check</strong> to run
    both the unit tests and disp's self-hosted type checker in your tab — then hit
    <strong>Break it</strong> to see the checker catch a bug that unit tests miss. Everything in the
    box is editable.
  </p>
  <Code
    code={samples['taste'].code}
    runnable
    context={samples['taste'].context}
    verifyTypes={samples['taste'].verifyTypes}
    breakIt={samples['taste'].breakIt}
    lesson={samples['taste'].lesson}
  />
  <p>
    Two things in that snippet are unusual if you come from mainstream languages:
  </p>
  <ul>
    <li>
      <strong>Types are ordinary runnable values.</strong> <code>Nat(3)</code> evaluates to
      <code>true</code>; <code>(Nat -&gt; Nat)(succ)</code> evaluates to <code>true</code>. There is
      no separate "type world" trapped inside a host compiler — types live in disp itself.
    </li>
    <li>
      <strong><code>test</code> checks examples; <code>:</code> checks every input at once.</strong>
      In the broken version, <code>sneaky(true) = 0</code> passes its unit test (because
      <code>true</code> and <code>0</code> happen to share the same tiny tree shape), yet the
      checker rejects <code>sneaky : Bool -&gt; Nat</code> because it symbolically tests
      <em>both</em> boolean cases and catches <code>false</code>.
    </li>
  </ul>

  <h3 id="the-bet">1.2 · The idea behind disp</h3>
  <p>
    Most languages force an uncomfortable trade: fast languages like Rust cannot prove your
    functions preserve behavior across rewrites; proof assistants like Lean can, but writing fast
    low-level code in them is hard and their trusted checkers live in C++ or OCaml, outside the
    language itself.
  </p>
  <p>
    Disp is built around a different workflow:
  </p>
  <blockquote>
    Write the simple, obvious specification first. Let a machine — an optimizer, or a coding agent —
    produce a fast implementation. Let a small self-hosted checker prove the fast code matches the
    spec before it is allowed to replace it.
  </blockquote>
  <p>
    Everything else in disp exists to make that loop clean and trustworthy. Underneath, every
    program compiles to a binary tree in Barry Jay's
    <Gloss tip="a tiny computation model with one leaf and five rewrite rules where programs can inspect the structure of other programs by reduction alone">tree calculus</Gloss>
    (§3). Because programs <em>are</em> data with no quote/eval wall, the type checker, the rewrite
    guards, and the optimizer all live inside disp as ordinary code.
  </p>
  <Aside title="How to read this page.">
    <p>
      <strong>Learning to write disp?</strong> Read straight through §1–§6, clicking
      <em>Run &amp; check</em> and <em>Break it</em> as you go, or jump into the interactive
      exercises in the <a href="{base}/playground/?lesson=t1-leaf">Playground Guide</a>.
      <strong>Directing coding agents in disp?</strong> §1, §2, §4, §5.2, and especially
      <a href="#practice">§6 (trust boundaries &amp; review red flags)</a> give you everything you
      need to write tight specs and catch shortcuts in agent diffs. Deep theory lives in collapsible
      drawers so you can open it when curious and skip it when busy.
    </p>
  </Aside>
</section>
