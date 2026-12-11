<script lang="ts">
  // Compact circle-node graph diagrams of the tree calculus reduction rules,
  // grouped by category (construction, K, S, triage). Solid circles are tree
  // nodes (△), open circles are application (@), and rose dashed lines mark
  // branches dropped by the reduction.
</script>

<div class="rules-cats" aria-label="Tree calculus reduction rules">
  <div class="rcat-row">
    <span class="rcat-lbl">construction</span>
    <div class="rcat-items">
      <svg viewBox="0 0 68 34" aria-label="△ @ x reduces to △ x">
        <title>△ @ x ⟶ △ x (stem)</title>
        <line x1="14" y1="7" x2="7" y2="22" class="wire" />
        <line x1="14" y1="7" x2="21" y2="22" class="ka" />
        <circle cx="14" cy="7" r="2.4" class="app" />
        <circle cx="7" cy="22" r="2.4" class="node" />
        <text x="21" y="30" class="lbl ka-t">x</text>
        <path d="M31 17 L42 17 M39.4 14.8 L42 17 L39.4 19.2" class="arw" />
        <line x1="55" y1="9" x2="55" y2="22" class="ka" />
        <circle cx="55" cy="9" r="2.4" class="node" />
        <text x="55" y="30" class="lbl ka-t">x</text>
      </svg>

      <svg viewBox="0 0 82 34" aria-label="(△ x) @ y reduces to △ x y">
        <title>(△ x) @ y ⟶ △ x y (fork)</title>
        <line x1="16" y1="6" x2="9" y2="15" class="wire" />
        <line x1="9" y1="15" x2="9" y2="24" class="ka" />
        <line x1="16" y1="6" x2="25" y2="18" class="kb" />
        <circle cx="16" cy="6" r="2.4" class="app" />
        <circle cx="9" cy="15" r="2.4" class="node" />
        <text x="9" y="32" class="lbl ka-t">x</text>
        <text x="25" y="26" class="lbl kb-t">y</text>
        <path d="M35 17 L46 17 M43.4 14.8 L46 17 L43.4 19.2" class="arw" />
        <line x1="65" y1="9" x2="57" y2="22" class="ka" />
        <line x1="65" y1="9" x2="73" y2="22" class="kb" />
        <circle cx="65" cy="9" r="2.4" class="node" />
        <text x="57" y="30" class="lbl ka-t">x</text>
        <text x="73" y="30" class="lbl kb-t">y</text>
      </svg>
    </div>
  </div>

  <div class="rcat-row">
    <span class="rcat-lbl">K</span>
    <div class="rcat-items">
      <svg viewBox="0 0 76 34" aria-label="△ △ y z reduces to y">
        <title>△ △ y z ⟶ y</title>
        <line x1="21" y1="5" x2="13" y2="14" class="wire" />
        <line x1="21" y1="5" x2="32" y2="16" class="del" />
        <line x1="13" y1="14" x2="6" y2="24" class="del" />
        <line x1="13" y1="14" x2="20" y2="24" class="ka" />
        <circle cx="21" cy="5" r="2.4" class="app" />
        <circle cx="13" cy="14" r="2.4" class="node" />
        <circle cx="6" cy="24" r="2.4" class="node-del" />
        <text x="20" y="32" class="lbl ka-t">y</text>
        <text x="32" y="24" class="lbl del-t">z</text>
        <path d="M42 17 L53 17 M50.4 14.8 L53 17 L50.4 19.2" class="arw" />
        <text x="64" y="20" class="lbl ka-t">y</text>
      </svg>
    </div>
  </div>

  <div class="rcat-row">
    <span class="rcat-lbl">S</span>
    <div class="rcat-items">
      <svg viewBox="0 0 98 34" aria-label="△ (△ x) y z reduces to x z (y z)">
        <title>△ (△ x) y z ⟶ x z (y z)</title>
        <line x1="22" y1="5" x2="13" y2="13" class="wire" />
        <line x1="22" y1="5" x2="32" y2="15" class="kc" />
        <line x1="13" y1="13" x2="7" y2="20" class="wire" />
        <line x1="7" y1="20" x2="7" y2="26" class="ka" />
        <line x1="13" y1="13" x2="19" y2="23" class="kb" />
        <circle cx="22" cy="5" r="2.4" class="app" />
        <circle cx="13" cy="13" r="2.4" class="node" />
        <circle cx="7" cy="20" r="2.4" class="node" />
        <text x="7" y="33" class="lbl ka-t">x</text>
        <text x="19" y="31" class="lbl kb-t">y</text>
        <text x="32" y="23" class="lbl kc-t">z</text>
        <path d="M40 17 L50 17 M47.4 14.8 L50 17 L47.4 19.2" class="arw" />
        <line x1="74" y1="5" x2="64" y2="14" class="wire" />
        <line x1="74" y1="5" x2="84" y2="14" class="wire" />
        <line x1="64" y1="14" x2="59" y2="24" class="ka" />
        <line x1="64" y1="14" x2="69" y2="24" class="kc" />
        <line x1="84" y1="14" x2="79" y2="24" class="kb" />
        <line x1="84" y1="14" x2="89" y2="24" class="kc" />
        <circle cx="74" cy="5" r="2.4" class="app" />
        <circle cx="64" cy="14" r="2.4" class="app" />
        <circle cx="84" cy="14" r="2.4" class="app" />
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
      <svg viewBox="0 0 74 34" aria-label="△ (△ w x) y △ reduces to w">
        <title>△ (△ w x) y △ ⟶ w</title>
        <line x1="23" y1="5" x2="13" y2="12" class="wire" />
        <line x1="23" y1="5" x2="34" y2="16" class="del" />
        <line x1="13" y1="12" x2="8" y2="19" class="wire" />
        <line x1="13" y1="12" x2="20" y2="21" class="del" />
        <line x1="8" y1="19" x2="3" y2="26" class="ka" />
        <line x1="8" y1="19" x2="13" y2="26" class="del" />
        <circle cx="23" cy="5" r="2.4" class="app" />
        <circle cx="13" cy="12" r="2.4" class="node" />
        <circle cx="8" cy="19" r="2.4" class="node" />
        <circle cx="34" cy="16" r="2.4" class="node-del" />
        <text x="3" y="33" class="lbl ka-t">w</text>
        <text x="13" y="33" class="lbl del-t">x</text>
        <text x="20" y="29" class="lbl del-t">y</text>
        <path d="M42 17 L52 17 M49.4 14.8 L52 17 L49.4 19.2" class="arw" />
        <text x="63" y="20" class="lbl ka-t">w</text>
      </svg>

      <svg viewBox="0 0 84 34" aria-label="△ (△ w x) y (△ u) reduces to x u">
        <title>△ (△ w x) y (△ u) ⟶ x u</title>
        <line x1="23" y1="5" x2="13" y2="12" class="wire" />
        <line x1="23" y1="5" x2="34" y2="14" class="wire" />
        <line x1="34" y1="14" x2="34" y2="24" class="kc" />
        <line x1="13" y1="12" x2="8" y2="19" class="wire" />
        <line x1="13" y1="12" x2="20" y2="21" class="del" />
        <line x1="8" y1="19" x2="3" y2="26" class="del" />
        <line x1="8" y1="19" x2="13" y2="26" class="kb" />
        <circle cx="23" cy="5" r="2.4" class="app" />
        <circle cx="13" cy="12" r="2.4" class="node" />
        <circle cx="8" cy="19" r="2.4" class="node" />
        <circle cx="34" cy="14" r="2.4" class="node" />
        <text x="3" y="33" class="lbl del-t">w</text>
        <text x="13" y="33" class="lbl kb-t">x</text>
        <text x="20" y="29" class="lbl del-t">y</text>
        <text x="34" y="32" class="lbl kc-t">u</text>
        <path d="M42 17 L51 17 M48.4 14.8 L51 17 L48.4 19.2" class="arw" />
        <line x1="67" y1="9" x2="60" y2="23" class="kb" />
        <line x1="67" y1="9" x2="74" y2="23" class="kc" />
        <circle cx="67" cy="9" r="2.4" class="app" />
        <text x="60" y="31" class="lbl kb-t">x</text>
        <text x="74" y="31" class="lbl kc-t">u</text>
      </svg>

      <svg viewBox="0 0 92 34" aria-label="△ (△ w x) y (△ u v) reduces to y u v">
        <title>△ (△ w x) y (△ u v) ⟶ y u v</title>
        <line x1="23" y1="5" x2="13" y2="12" class="wire" />
        <line x1="23" y1="5" x2="35" y2="14" class="wire" />
        <line x1="35" y1="14" x2="30" y2="24" class="kc" />
        <line x1="35" y1="14" x2="40" y2="24" class="kb" />
        <line x1="13" y1="12" x2="7" y2="19" class="del" />
        <line x1="13" y1="12" x2="19" y2="22" class="ka" />
        <line x1="7" y1="19" x2="3" y2="26" class="del" />
        <line x1="7" y1="19" x2="11" y2="26" class="del" />
        <circle cx="23" cy="5" r="2.4" class="app" />
        <circle cx="13" cy="12" r="2.4" class="node" />
        <circle cx="7" cy="19" r="2.4" class="node-del" />
        <circle cx="35" cy="14" r="2.4" class="node" />
        <text x="3" y="33" class="lbl del-t">w</text>
        <text x="11" y="33" class="lbl del-t">x</text>
        <text x="19" y="30" class="lbl ka-t">y</text>
        <text x="30" y="32" class="lbl kc-t">u</text>
        <text x="40" y="32" class="lbl kb-t">v</text>
        <path d="M46 17 L55 17 M52.4 14.8 L55 17 L52.4 19.2" class="arw" />
        <line x1="74" y1="6" x2="67" y2="15" class="wire" />
        <line x1="74" y1="6" x2="84" y2="24" class="kb" />
        <line x1="67" y1="15" x2="62" y2="24" class="ka" />
        <line x1="67" y1="15" x2="72" y2="24" class="kc" />
        <circle cx="74" cy="6" r="2.4" class="app" />
        <circle cx="67" cy="15" r="2.4" class="app" />
        <text x="62" y="32" class="lbl ka-t">y</text>
        <text x="72" y="32" class="lbl kc-t">u</text>
        <text x="84" y="32" class="lbl kb-t">v</text>
      </svg>
    </div>
  </div>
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

  .wire {
    stroke: var(--border-strong);
    stroke-width: 1.05;
    stroke-linecap: round;
  }
  .ka {
    stroke: var(--accent);
    stroke-width: 1.05;
    stroke-linecap: round;
  }
  .kb {
    stroke: var(--accent-2);
    stroke-width: 1.05;
    stroke-linecap: round;
  }
  .kc {
    stroke: var(--warn);
    stroke-width: 1.05;
    stroke-linecap: round;
  }
  .del {
    stroke: var(--err);
    stroke-width: 1.05;
    stroke-linecap: round;
    stroke-dasharray: 2 1.8;
    opacity: 0.78;
  }
  .arw {
    stroke: var(--fg-faint);
    stroke-width: 0.95;
    fill: none;
    stroke-linecap: round;
    stroke-linejoin: round;
  }
  .node {
    fill: var(--fg);
  }
  .node-del {
    fill: var(--err);
    opacity: 0.78;
  }
  .app {
    fill: var(--bg);
    stroke: var(--fg);
    stroke-width: 1.05;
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
    opacity: 0.82;
  }
</style>
