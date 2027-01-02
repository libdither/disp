<script lang="ts">
  // Botanical-stem graph diagrams of the tree calculus reduction rules,
  // grouped by category (construction, K, S, triage). Soft curved stems with
  // bark buds denote tree nodes (△), open rings denote application (@), and
  // rose dashed stems mark branches dropped by the reduction.
</script>

<div class="rules-cats" aria-label="Tree calculus reduction rules">
  <div class="rcat-row">
    <span class="rcat-lbl">construction</span>
    <div class="rcat-items">
      <svg viewBox="0 0 68 34" aria-label="t applied to x reduces to t(x)">
        <title>t(x) — stem (△ @ x ⟶ △ x)</title>
        <path d="M14 7 Q13 14.5 7 22" class="wire" />
        <path d="M14 7 Q15 14.5 21 22" class="ka" />
        <circle cx="14" cy="7" r="2.35" class="app" />
        <circle cx="7" cy="22" r="2.45" class="node" />
        <text x="21" y="30" class="lbl ka-t">x</text>
        <path d="M31 17 L42 17 M39.5 14.9 L42 17 L39.5 19.1" class="arw" />
        <path d="M55 9 Q55 15.5 55 22" class="ka" />
        <circle cx="55" cy="9" r="2.45" class="node" />
        <text x="55" y="30" class="lbl ka-t">x</text>
      </svg>

      <svg viewBox="0 0 82 34" aria-label="t(x) applied to y reduces to t(x, y)">
        <title>t(x)(y) ⟶ t(x, y) — fork ((△ x) @ y ⟶ △ x y)</title>
        <path d="M16 6 Q15 10.5 9 15" class="wire" />
        <path d="M9 15 Q9 19.5 9 24" class="ka" />
        <path d="M16 6 Q17.3 12 25 18" class="kb" />
        <circle cx="16" cy="6" r="2.35" class="app" />
        <circle cx="9" cy="15" r="2.45" class="node" />
        <text x="9" y="32" class="lbl ka-t">x</text>
        <text x="25" y="26" class="lbl kb-t">y</text>
        <path d="M35 17 L46 17 M43.5 14.9 L46 17 L43.5 19.1" class="arw" />
        <path d="M65 9 Q63.9 15.5 57 22" class="ka" />
        <path d="M65 9 Q66.1 15.5 73 22" class="kb" />
        <circle cx="65" cy="9" r="2.45" class="node" />
        <text x="57" y="30" class="lbl ka-t">x</text>
        <text x="73" y="30" class="lbl kb-t">y</text>
      </svg>
    </div>
  </div>

  <div class="rcat-row">
    <span class="rcat-lbl">K</span>
    <div class="rcat-items">
      <svg viewBox="0 0 76 34" aria-label="t(t, y) applied to z reduces to y">
        <title>t(t, y)(z) ⟶ y (K: drop z)</title>
        <path d="M21 5 Q19.9 9.5 13 14" class="wire" />
        <path d="M21 5 Q22.5 10.5 32 16" class="del" />
        <path d="M13 14 Q12 19 6 24" class="del" />
        <path d="M13 14 Q14 19 20 24" class="ka" />
        <circle cx="21" cy="5" r="2.35" class="app" />
        <circle cx="13" cy="14" r="2.45" class="node" />
        <circle cx="6" cy="24" r="2.45" class="node-del" />
        <text x="20" y="32" class="lbl ka-t">y</text>
        <text x="32" y="24" class="lbl del-t">z</text>
        <path d="M42 17 L53 17 M50.5 14.9 L53 17 L50.5 19.1" class="arw" />
        <text x="64" y="20" class="lbl ka-t">y</text>
      </svg>
    </div>
  </div>

  <div class="rcat-row">
    <span class="rcat-lbl">S</span>
    <div class="rcat-items">
      <svg viewBox="0 0 98 34" aria-label="t(t(x), y) applied to z reduces to x(z)(y(z))">
        <title>t(t(x), y)(z) ⟶ x(z)(y(z)) (S: share z)</title>
        <path d="M22 5 Q20.7 9 13 13" class="wire" />
        <path d="M22 5 Q23.4 10 32 15" class="kc" />
        <path d="M13 13 Q12.2 16.5 7 20" class="wire" />
        <path d="M7 20 Q7 23 7 26" class="ka" />
        <path d="M13 13 Q13.8 18 19 23" class="kb" />
        <circle cx="22" cy="5" r="2.35" class="app" />
        <circle cx="13" cy="13" r="2.45" class="node" />
        <circle cx="7" cy="20" r="2.45" class="node" />
        <text x="7" y="33" class="lbl ka-t">x</text>
        <text x="19" y="31" class="lbl kb-t">y</text>
        <text x="32" y="23" class="lbl kc-t">z</text>
        <path d="M40 17 L50 17 M47.5 14.9 L50 17 L47.5 19.1" class="arw" />
        <path d="M74 5 Q72.6 9.5 64 14" class="wire" />
        <path d="M74 5 Q75.4 9.5 84 14" class="wire" />
        <path d="M64 14 Q63.3 19 59 24" class="ka" />
        <path d="M64 14 Q64.7 19 69 24" class="kc" />
        <path d="M84 14 Q83.3 19 79 24" class="kb" />
        <path d="M84 14 Q84.7 19 89 24" class="kc" />
        <circle cx="74" cy="5" r="2.35" class="app" />
        <circle cx="64" cy="14" r="2.35" class="app" />
        <circle cx="84" cy="14" r="2.35" class="app" />
        <text x="59" y="32" class="lbl ka-t">x</text>
        <text x="69" y="32" class="lbl kc-t">z</text>
        <text x="79" y="32" class="lbl kb-t">y</text>
        <text x="89" y="32" class="lbl kc-t">z</text>
      </svg>
    </div>
  </div>

  <div class="rcat-row">
    <span class="rcat-lbl">triage</span>
    <div class="rcat-items">
      <svg viewBox="0 0 74 34" aria-label="t(t(w, x), y) applied to t reduces to w">
        <title>t(t(w, x), y)(t) ⟶ w (triage: leaf)</title>
        <path d="M23 5 Q21.6 8.5 13 12" class="wire" />
        <path d="M23 5 Q24.5 10.5 34 16" class="del" />
        <path d="M13 12 Q12.3 15.5 8 19" class="wire" />
        <path d="M13 12 Q14 16.5 20 21" class="del" />
        <path d="M8 19 Q7.3 22.5 3 26" class="ka" />
        <path d="M8 19 Q8.7 22.5 13 26" class="del" />
        <circle cx="23" cy="5" r="2.35" class="app" />
        <circle cx="13" cy="12" r="2.45" class="node" />
        <circle cx="8" cy="19" r="2.45" class="node" />
        <circle cx="34" cy="16" r="2.45" class="node-del" />
        <text x="3" y="33" class="lbl ka-t">w</text>
        <text x="13" y="33" class="lbl del-t">x</text>
        <text x="20" y="29" class="lbl del-t">y</text>
        <path d="M42 17 L52 17 M49.5 14.9 L52 17 L49.5 19.1" class="arw" />
        <text x="63" y="20" class="lbl ka-t">w</text>
      </svg>

      <svg viewBox="0 0 84 34" aria-label="t(t(w, x), y) applied to t(u) reduces to x(u)">
        <title>t(t(w, x), y)(t(u)) ⟶ x(u) (triage: stem)</title>
        <path d="M23 5 Q21.6 8.5 13 12" class="wire" />
        <path d="M23 5 Q24.5 9.5 34 14" class="wire" />
        <path d="M34 14 Q34 19 34 24" class="kc" />
        <path d="M13 12 Q12.3 15.5 8 19" class="wire" />
        <path d="M13 12 Q14 16.5 20 21" class="del" />
        <path d="M8 19 Q7.3 22.5 3 26" class="del" />
        <path d="M8 19 Q8.7 22.5 13 26" class="kb" />
        <circle cx="23" cy="5" r="2.35" class="app" />
        <circle cx="13" cy="12" r="2.45" class="node" />
        <circle cx="8" cy="19" r="2.45" class="node" />
        <circle cx="34" cy="14" r="2.45" class="node" />
        <text x="3" y="33" class="lbl del-t">w</text>
        <text x="13" y="33" class="lbl kb-t">x</text>
        <text x="20" y="29" class="lbl del-t">y</text>
        <text x="34" y="32" class="lbl kc-t">u</text>
        <path d="M42 17 L51 17 M48.5 14.9 L51 17 L48.5 19.1" class="arw" />
        <path d="M67 9 Q66 16 60 23" class="kb" />
        <path d="M67 9 Q68 16 74 23" class="kc" />
        <circle cx="67" cy="9" r="2.35" class="app" />
        <text x="60" y="31" class="lbl kb-t">x</text>
        <text x="74" y="31" class="lbl kc-t">u</text>
      </svg>

      <svg viewBox="0 0 92 34" aria-label="t(t(w, x), y) applied to t(u, v) reduces to y(u, v)">
        <title>t(t(w, x), y)(t(u, v)) ⟶ y(u, v) (triage: fork)</title>
        <path d="M23 5 Q21.6 8.5 13 12" class="wire" />
        <path d="M23 5 Q24.7 9.5 35 14" class="wire" />
        <path d="M35 14 Q34.3 19 30 24" class="kc" />
        <path d="M35 14 Q35.7 19 40 24" class="kb" />
        <path d="M13 12 Q12.2 15.5 7 19" class="del" />
        <path d="M13 12 Q13.8 17 19 22" class="ka" />
        <path d="M7 19 Q6.4 22.5 3 26" class="del" />
        <path d="M7 19 Q7.6 22.5 11 26" class="del" />
        <circle cx="23" cy="5" r="2.35" class="app" />
        <circle cx="13" cy="12" r="2.45" class="node" />
        <circle cx="7" cy="19" r="2.45" class="node-del" />
        <circle cx="35" cy="14" r="2.45" class="node" />
        <text x="3" y="33" class="lbl del-t">w</text>
        <text x="11" y="33" class="lbl del-t">x</text>
        <text x="19" y="30" class="lbl ka-t">y</text>
        <text x="30" y="32" class="lbl kc-t">u</text>
        <text x="40" y="32" class="lbl kb-t">v</text>
        <path d="M46 17 L55 17 M52.5 14.9 L55 17 L52.5 19.1" class="arw" />
        <path d="M74 6 Q73 10.5 67 15" class="wire" />
        <path d="M74 6 Q75.4 15 84 24" class="kb" />
        <path d="M67 15 Q66.3 19.5 62 24" class="ka" />
        <path d="M67 15 Q67.7 19.5 72 24" class="kc" />
        <circle cx="74" cy="6" r="2.35" class="app" />
        <circle cx="67" cy="15" r="2.35" class="app" />
        <text x="62" y="32" class="lbl ka-t">y</text>
        <text x="72" y="32" class="lbl kc-t">u</text>
        <text x="84" y="32" class="lbl kb-t">v</text>
      </svg>
    </div>
  </div>

  <p class="rules-key">
    <span class="key-item"><svg viewBox="0 0 10 10" width="9" height="9" aria-hidden="true"><circle cx="5" cy="5" r="3" class="node" /></svg> leaf <code>t</code></span>
    <span class="key-sep" aria-hidden="true">·</span>
    <span class="key-item"><svg viewBox="0 0 10 10" width="9" height="9" aria-hidden="true"><circle cx="5" cy="5" r="3" class="app" /></svg> apply</span>
    <span class="key-sep" aria-hidden="true">·</span>
    <span class="key-item"><svg viewBox="0 0 14 10" width="13" height="9" aria-hidden="true"><path d="M1 5 L13 5" class="del" /></svg> dropped</span>
  </p>
</div>

<style>
  .rules-cats {
    display: flex;
    flex-direction: column;
    gap: 9px;
    margin-top: 8px;
  }
  .rcat-row {
    display: grid;
    grid-template-columns: 82px 1fr;
    align-items: center;
    gap: 8px;
  }
  .rcat-lbl {
    font-family: var(--font-mono);
    font-size: 11px;
    color: var(--fg-faint);
    letter-spacing: 0.01em;
  }
  .rcat-items {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 14px;
  }
  .rcat-items svg {
    display: block;
    height: 34px;
    width: auto;
    overflow: visible;
  }

  .wire,
  .ka,
  .kb,
  .kc,
  .del {
    fill: none;
    stroke-width: 1.22;
    stroke-linecap: round;
  }
  .wire {
    stroke: var(--bark);
  }
  .ka {
    stroke: var(--accent);
  }
  .kb {
    stroke: var(--accent-2);
  }
  .kc {
    stroke: var(--warn);
  }
  .del {
    stroke: var(--err);
    stroke-dasharray: 2.1 1.9;
    opacity: 0.72;
  }
  .arw {
    stroke: var(--fg-faint);
    stroke-width: 0.95;
    fill: none;
    stroke-linecap: round;
    stroke-linejoin: round;
  }
  .node {
    fill: var(--bark);
  }
  .node-del {
    fill: var(--err);
    opacity: 0.74;
  }
  .app {
    fill: var(--bg);
    stroke: var(--fg-muted);
    stroke-width: 1.15;
  }
  .lbl {
    text-anchor: middle;
    font-family: var(--font-mono);
    font-size: 8px;
    font-weight: 600;
  }
  .ka-t {
    fill: var(--accent);
  }
  .kb-t {
    fill: var(--accent-2);
  }
  .kc-t {
    fill: var(--warn);
  }
  .del-t {
    fill: var(--err);
    font-weight: 400;
    opacity: 0.78;
  }
  .rules-key {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px;
    margin: 2px 0 0;
    font-size: 0.74rem;
    line-height: 1.4;
    color: var(--fg-faint);
  }
  .key-item {
    display: inline-flex;
    align-items: center;
    gap: 4px;
  }
  .key-item code {
    font-size: 0.72rem;
    padding: 0 3px;
  }
  .key-sep {
    opacity: 0.55;
  }
</style>
