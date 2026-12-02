// Browser entry point bundled into research/parsing/index.html.
import {
  type DefId,
  type NamingScheme,
  PRIM_DEFAULT_NAMES,
  apps,
  buildNameEnv,
  createDemoStore,
  defaultNamingSchemes,
  evalCore,
  formatVal,
  ref,
} from "./core_store.js"
import {
  type SyntaxConfig,
  checkSyntaxConfig,
  cloneConfig,
  compareViews,
  createSyntaxPresets,
} from "./syntax_config.js"
import {
  projectDef,
  updateFromView,
  verifyRoundTrip,
} from "./engine.js"

const { store, samples } = createDemoStore()
const presets = createSyntaxPresets()
const schemes: Record<string, NamingScheme> = defaultNamingSchemes()

interface PaneState {
  id: "A" | "B"
  cfg: SyntaxConfig
  namingId: string
  dirty: boolean
  customOpen: boolean
  status?: { kind: "ok" | "err" | "info"; layer?: number; text: string }
}

let activeDefId: DefId = "fact"
let activeTab: "gallery" | "lattice" | "store" | "matrix" = "gallery"

const paneA: PaneState = {
  id: "A",
  cfg: cloneConfig(presets.python),
  namingId: "snake",
  dirty: false,
  customOpen: false,
}

const paneB: PaneState = {
  id: "B",
  cfg: cloneConfig(presets.haskell),
  namingId: "camel",
  dirty: false,
  customOpen: false,
}

function el<K extends keyof HTMLElementTagNameMap>(
  tag: K,
  attrs: Record<string, string> = {},
  ...children: (Node | string)[]
): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag)
  for (const [k, v] of Object.entries(attrs)) {
    if (k === "class") node.className = v
    else node.setAttribute(k, v)
  }
  for (const c of children) node.append(typeof c === "string" ? document.createTextNode(c) : c)
  return node
}

function evalCurrentDef(): { label: string; output: string; ok: boolean } {
  const sample = samples.find(s => s.defId === activeDefId)
  if (!sample) return { label: activeDefId, output: "(no sample)", ok: true }
  try {
    const h = store.heads.get(activeDefId)!
    const v = evalCore(apps(ref(h), ...sample.args), store)
    return { label: sample.label, output: formatVal(v), ok: true }
  } catch (err) {
    return { label: sample.label, output: err instanceof Error ? err.message : String(err), ok: false }
  }
}

function renderHeader() {
  const pills = document.getElementById("def-pills")!
  pills.innerHTML = ""
  for (const id of store.order) {
    const btn = el(
      "button",
      { class: `pill ${id === activeDefId ? "active" : ""}` },
      store.defaultNames.get(id) ?? id,
    )
    btn.onclick = () => {
      activeDefId = id
      paneA.dirty = false
      paneB.dirty = false
      paneA.status = undefined
      paneB.status = undefined
      renderAll()
    }
    pills.append(btn)
  }

  const headHash = store.heads.get(activeDefId)!
  const def = store.defs.get(headHash)!
  const ev = evalCurrentDef()

  document.getElementById("meta-l1-hash")!.textContent = def.hash
  document.getElementById("meta-l0-hash")!.textContent = `${def.treeHash} (${def.treeSize} nodes)`
  const evEl = document.getElementById("meta-eval")!
  evEl.textContent = `${ev.label}  ⇒  ${ev.output}`
  evEl.className = `meta-val ${ev.ok ? "eval-ok" : "eval-err"}`
}

function renderCustomizer(pane: PaneState, container: HTMLElement) {
  container.innerHTML = ""
  if (!pane.customOpen) {
    container.style.display = "none"
    return
  }
  container.style.display = "grid"
  const cfg = pane.cfg

  const addSelect = (
    label: string,
    value: string,
    opts: [string, string][],
    onChange: (v: string) => void,
  ) => {
    const wrap = el("label", { class: "cfg-field" }, el("span", {}, label))
    const sel = el("select")
    for (const [val, text] of opts) {
      const o = el("option", { value: val }, text)
      if (val === value) o.selected = true
      sel.append(o)
    }
    sel.onchange = () => {
      onChange(sel.value)
      pane.dirty = false
      renderAll()
    }
    wrap.append(sel)
    container.append(wrap)
  }

  const addToggle = (label: string, checked: boolean, onChange: (b: boolean) => void) => {
    const wrap = el("label", { class: "cfg-field cfg-toggle" })
    const inp = el("input", { type: "checkbox" }) as HTMLInputElement
    inp.checked = checked
    inp.onchange = () => {
      onChange(inp.checked)
      pane.dirty = false
      renderAll()
    }
    wrap.append(inp, el("span", {}, label))
    container.append(wrap)
  }

  addSelect(
    "Grammar Family",
    cfg.family,
    [
      ["pratt", "Pratt / Infix"],
      ["sexp", "S-expr (Lisp)"],
      ["postfix", "Postfix (RPN)"],
    ],
    v => {
      cfg.family = v as SyntaxConfig["family"]
      cfg.id = `custom-${v}`
    },
  )

  if (cfg.family === "pratt") {
    const p = cfg.pratt
    addSelect("Call Style", p.callStyle, [["juxt", "f a b (juxt)"], ["paren_comma", "f(a, b)"]], v => { p.callStyle = v as any })
    addSelect("Blocks", p.blockStyle, [["expr", "expr (let..in)"], ["braces", "{ ... } braces"], ["indent", "Python indent"]], v => { p.blockStyle = v as any })
    addSelect("If Style", p.ifStyle, [["if_then_else", "if c then t else e"], ["if_brace_else", "if c { t } else { e }"], ["py_if", "Python if:/else:"]], v => { p.ifStyle = v as any })
    addSelect("Def Header", p.defStyle, [
      ["haskell_sig", "Haskell (::)"],
      ["ml_let", "ML (val / let)"],
      ["rust_fn", "Rust (fn)"],
      ["python_def", "Python (def)"],
      ["disp_colon", "Disp (:: :=>)"],
    ], v => { p.defStyle = v as any })
    addSelect("Lambda", p.lambdaStyle, [
      ["backslash_arrow", "\\x ->"],
      ["fun_arrow", "fun x ->"],
      ["pipe_bar", "|x|"],
      ["py_lambda", "lambda x:"],
      ["disp_brace", "{x} =>"],
    ], v => { p.lambdaStyle = v as any })
    addSelect("Record", p.recordStyle, [["brace_eq", "{ k = v }"], ["brace_colon", "{ k: v }"], ["disp_walrus", "{ k := v }"]], v => { p.recordStyle = v as any })
    addToggle("Infix ops (+, *, ==)", p.useInfixOps, b => { p.useInfixOps = b })
    addToggle("Pipe |> (auto >= 2)", p.pipeOp !== null && p.autoPipeMinDepth > 0, b => {
      p.pipeOp = b ? "|>" : null
      p.autoPipeMinDepth = b ? 2 : 0
    })
    addToggle("Hyphen idents (test collision!)", cfg.allowHyphenIdent, b => { cfg.allowHyphenIdent = b })
  } else if (cfg.family === "sexp") {
    addSelect("Brackets", cfg.sexp.openParen, [["(", "( ... )"], ["[", "[ ... ]"]], v => {
      cfg.sexp.openParen = v as "(" | "["
      cfg.sexp.closeParen = v === "(" ? ")" : "]"
    })
    addSelect("Def keyword", cfg.sexp.defKw, [["define", "define"], ["defn", "defn"], ["def", "def"]], v => { cfg.sexp.defKw = v })
    addSelect("Lambda keyword", cfg.sexp.lamKw, [["lambda", "lambda"], ["fn", "fn"], ["lam", "lam"]], v => { cfg.sexp.lamKw = v })
    addToggle("Operator aliases (+, *, =)", cfg.sexp.useOperatorAliases, b => { cfg.sexp.useOperatorAliases = b })
  } else {
    addSelect("Quotations", cfg.postfix.quoteOpen, [["[", "[ ... ]"], ["{", "{ ... }"]], v => {
      cfg.postfix.quoteOpen = v as "[" | "{"
      cfg.postfix.quoteClose = v === "[" ? "]" : "}"
    })
    addToggle("Operator aliases (+, *, ==)", cfg.postfix.useOperatorAliases, b => { cfg.postfix.useOperatorAliases = b })
  }
}

function renderPane(pane: PaneState) {
  const root = document.getElementById(`pane-${pane.id}`)!
  const presetSel = root.querySelector(".preset-select") as HTMLSelectElement
  const namingSel = root.querySelector(".naming-select") as HTMLSelectElement
  const customBtn = root.querySelector(".custom-btn") as HTMLButtonElement
  const customBox = root.querySelector(".custom-box") as HTMLElement
  const checkBadge = root.querySelector(".check-badge") as HTMLElement
  const editor = root.querySelector(".code-editor") as HTMLTextAreaElement
  const syncBtn = root.querySelector(".sync-btn") as HTMLButtonElement
  const resetBtn = root.querySelector(".reset-btn") as HTMLButtonElement
  const statusEl = root.querySelector(".pane-status") as HTMLElement

  // Populate selectors once
  if (presetSel.options.length === 0) {
    for (const p of Object.values(presets)) {
      presetSel.append(el("option", { value: p.id }, p.label))
    }
    presetSel.onchange = () => {
      const chosen = presets[presetSel.value]
      pane.cfg = cloneConfig(chosen)
      pane.namingId = chosen.defaultNamingId
      pane.dirty = false
      pane.status = undefined
      renderAll()
    }
  }
  if (presets[pane.cfg.id]) presetSel.value = pane.cfg.id

  if (namingSel.options.length === 0) {
    for (const sc of Object.values(schemes)) {
      namingSel.append(el("option", { value: sc.id }, sc.label))
    }
    namingSel.onchange = () => {
      pane.namingId = namingSel.value
      pane.dirty = false
      pane.status = undefined
      renderAll()
    }
  }
  namingSel.value = pane.namingId

  customBtn.textContent = pane.customOpen ? "Hide Axes ▴" : "Tune Axes ▾"
  customBtn.onclick = () => {
    pane.customOpen = !pane.customOpen
    renderCustomizer(pane, customBox)
  }
  renderCustomizer(pane, customBox)

  // Config check badge
  const check = checkSyntaxConfig(pane.cfg)
  if (check.ok && check.issues.length === 0) {
    checkBadge.textContent = `✓ ${pane.cfg.family} config valid`
    checkBadge.className = "check-badge ok"
    checkBadge.title = "Unambiguous grammar coordinates"
  } else if (check.ok) {
    checkBadge.textContent = `⚠ ${check.issues.length} warning`
    checkBadge.className = "check-badge warn"
    checkBadge.title = check.issues.map(i => `${i.code}: ${i.message}`).join("\n")
  } else {
    const err = check.issues.find(i => i.severity === "error")!
    checkBadge.textContent = `✕ ${err.code}`
    checkBadge.className = "check-badge err"
    checkBadge.title = err.message
  }

  // Project text into textarea unless user is actively typing
  const scheme = schemes[pane.namingId]
  if (!pane.dirty) {
    const proj = projectDef(store, activeDefId, pane.cfg, scheme)
    editor.value = proj.text
  }

  editor.oninput = () => {
    pane.dirty = true
    syncBtn.classList.add("pulse")
  }

  const doSync = () => {
    try {
      const outcome = updateFromView(store, activeDefId, editor.value, pane.cfg, scheme)
      pane.dirty = false
      // Also force the sibling pane to re-project from the updated store!
      const other = pane.id === "A" ? paneB : paneA
      other.dirty = false
      pane.status = { kind: "ok", layer: outcome.layer, text: outcome.message }
      other.status = {
        kind: "info",
        layer: outcome.layer,
        text: `Synced from View ${pane.id} (${outcome.layer === 1 ? "new L1 hash" : outcome.layer === 2 ? "L2 overlay" : outcome.layer === 3 ? "L3 rename in sibling" : "unchanged"})`,
      }
      syncBtn.classList.remove("pulse")
      renderAll()
    } catch (err) {
      pane.status = { kind: "err", text: err instanceof Error ? err.message : String(err) }
      renderStatus(pane, statusEl)
    }
  }

  syncBtn.onclick = doSync
  editor.onkeydown = e => {
    if ((e.metaKey || e.ctrlKey) && e.key === "Enter") {
      e.preventDefault()
      doSync()
    }
  }
  resetBtn.onclick = () => {
    pane.dirty = false
    pane.status = undefined
    syncBtn.classList.remove("pulse")
    renderAll()
  }

  renderStatus(pane, statusEl)
}

function renderStatus(pane: PaneState, statusEl: HTMLElement) {
  if (!pane.status) {
    statusEl.textContent = "Edit code and click Sync (or Ctrl+Enter) to project back into the store."
    statusEl.className = "pane-status idle"
    return
  }
  const layerClass =
    pane.status.kind === "err"
      ? "err"
      : pane.status.layer === 1
        ? "l1"
        : pane.status.layer === 2
          ? "l2"
          : pane.status.layer === 3
            ? "l3"
            : "info"
  statusEl.textContent = pane.status.text
  statusEl.className = `pane-status ${layerClass}`
}

function renderBottomPanel() {
  const tabs = document.querySelectorAll<HTMLButtonElement>(".tab-btn")
  tabs.forEach(b => {
    b.classList.toggle("active", b.dataset.tab === activeTab)
    b.onclick = () => {
      activeTab = b.dataset.tab as any
      renderBottomPanel()
    }
  })

  const body = document.getElementById("tab-body")!
  body.innerHTML = ""

  if (activeTab === "gallery") {
    const grid = el("div", { class: "gallery-grid" })
    for (const p of Object.values(presets)) {
      const sc = schemes[p.defaultNamingId]
      const proj = projectDef(store, activeDefId, p, sc)
      const card = el(
        "div",
        { class: "gallery-card" },
        el(
          "div",
          { class: "gallery-head" },
          el("strong", {}, p.label),
          el("span", { class: `fam-tag fam-${p.family}` }, p.family),
          el("span", { class: "naming-tag" }, sc.convention),
        ),
        el("div", { class: "gallery-sub" }, p.tagline),
        el("pre", { class: "gallery-code" }, proj.text),
      )
      card.onclick = () => {
        paneB.cfg = cloneConfig(p)
        paneB.namingId = p.defaultNamingId
        paneB.dirty = false
        renderAll()
      }
      grid.append(card)
    }
    body.append(grid)
    return
  }

  if (activeTab === "lattice") {
    const rep = compareViews(
      paneA.cfg,
      schemes[paneA.namingId].label,
      paneB.cfg,
      schemes[paneB.namingId].label,
    )
    const wrap = el("div", { class: "lattice-wrap" })
    wrap.append(el("div", { class: "lattice-summary" }, rep.summary))

    const tbl = el("table", { class: "data-table" })
    tbl.append(
      el(
        "thead",
        {},
        el(
          "tr",
          {},
          el("th", {}, "Layer"),
          el("th", {}, "Axis"),
          el("th", {}, `View A (${paneA.cfg.label})`),
          el("th", {}, `View B (${paneB.cfg.label})`),
          el("th", {}, "Alignment"),
        ),
      ),
    )
    const tb = el("tbody")
    for (const r of rep.rows) {
      tb.append(
        el(
          "tr",
          { class: r.shared ? "row-shared" : "row-diverge" },
          el("td", { class: "mono" }, r.layer),
          el("td", {}, r.axis),
          el("td", { class: "mono" }, r.aVal),
          el("td", { class: "mono" }, r.bVal),
          el("td", {}, r.shared ? "● Aligned" : "○ Diverges"),
        ),
      )
    }
    tbl.append(tb)
    wrap.append(tbl)

    // Config diagnostics for both panes
    const diagBox = el("div", { class: "diag-grid" })
    for (const pane of [paneA, paneB]) {
      const ck = checkSyntaxConfig(pane.cfg)
      const box = el("div", { class: "diag-card" })
      box.append(el("h4", {}, `View ${pane.id} Config Diagnostics (${pane.cfg.family})`))
      if (ck.issues.length === 0) {
        box.append(el("div", { class: "diag-ok" }, "✓ No token or grammar collisions detected."))
      } else {
        for (const iss of ck.issues) {
          box.append(el("div", { class: `diag-${iss.severity}` }, `[${iss.code}] ${iss.message}`))
        }
      }
      diagBox.append(box)
    }
    wrap.append(diagBox)
    body.append(wrap)
    return
  }

  if (activeTab === "store") {
    const grid = el("div", { class: "store-grid" })
    const headHash = store.heads.get(activeDefId)!
    const def = store.defs.get(headHash)!
    const ov = store.overlays.get(headHash)!
    const projA = projectDef(store, activeDefId, paneA.cfg, schemes[paneA.namingId])

    // Left: Canonical Core IR & Overlay
    const left = el("div", { class: "store-col" })
    left.append(
      el("h4", {}, "L1 Canonical Nameless Core IR (Source of Truth)"),
      el("pre", { class: "mono-box" }, projA.canonicalCore),
      el("h4", {}, "L2 Presentation Overlay (Unhashed)"),
      el("pre", { class: "mono-box" }, JSON.stringify(ov, null, 2)),
    )

    // Middle: Personal Naming Overlay Editor (for View A's NamingScheme!)
    const mid = el("div", { class: "store-col" })
    const scA = schemes[paneA.namingId]
    mid.append(el("h4", {}, `L3 Personal Naming Overrides (${scA.label})`))
    const envA = buildNameEnv(store, scA, paneA.cfg.allowHyphenIdent)
    const nameList = el("div", { class: "rename-list" })
    const editableItems: [string, string, string][] = [
      ...store.order.map(id => {
        const h = store.heads.get(id)!
        return [id, store.defaultNames.get(id) ?? id, envA.hashToName.get(h) ?? id] as [string, string, string]
      }),
      ...Object.entries(PRIM_DEFAULT_NAMES)
        .filter(([, n]) => ["is_zero", "nat_pred", "succ", "is_nil", "head", "tail", "cons"].includes(n))
        .map(([h, n]) => [h, n, envA.hashToName.get(h) ?? n] as [string, string, string]),
    ]
    for (const [key, defNm, curNm] of editableItems) {
      const row = el("div", { class: "rename-row" }, el("span", { class: "mono dim" }, defNm), el("span", {}, "→"))
      const inp = el("input", { class: "rename-input", value: curNm }) as HTMLInputElement
      inp.onchange = () => {
        const v = inp.value.trim()
        if (v) scA.overrides[key] = v
        else delete scA.overrides[key]
        paneA.dirty = false
        paneB.dirty = false
        renderAll()
      }
      row.append(inp)
      nameList.append(row)
    }
    mid.append(nameList)

    // Right: Version History DAG
    const right = el("div", { class: "store-col" })
    right.append(el("h4", {}, `Version History (${store.history.length} commits)`))
    const hList = el("div", { class: "history-list" })
    for (const c of store.history.slice(0, 14)) {
      const item = el(
        "div",
        { class: `hist-item hist-l${c.layer}` },
        el("span", { class: `layer-pill l${c.layer}` }, `L${c.layer}`),
        el("span", { class: "mono hist-hash" }, c.coreHash),
        el("span", { class: "hist-msg" }, c.summary),
      )
      if (c.defId === activeDefId && c.coreHash !== def.hash && store.defs.has(c.coreHash)) {
        const revBtn = el("button", { class: "mini-btn" }, "Checkout")
        revBtn.onclick = () => {
          store.heads.set(activeDefId, c.coreHash)
          paneA.dirty = false
          paneB.dirty = false
          renderAll()
        }
        item.append(revBtn)
      }
      hList.append(item)
    }
    right.append(hList)

    grid.append(left, mid, right)
    body.append(grid)
    return
  }

  if (activeTab === "matrix") {
    const wrap = el("div", { class: "matrix-wrap" })
    const presetList = Object.values(presets)
    let passed = 0
    let total = 0

    const tbl = el("table", { class: "data-table matrix-table" })
    const headRow = el("tr", {}, el("th", {}, "Definition"))
    for (const p of presetList) headRow.append(el("th", {}, p.label))
    tbl.append(el("thead", {}, headRow))

    const tb = el("tbody")
    for (const defId of store.order) {
      const tr = el("tr", {}, el("td", { class: "mono" }, store.defaultNames.get(defId) ?? defId))
      for (const p of presetList) {
        let okCount = 0
        let errMsg = ""
        for (const sc of Object.values(schemes)) {
          total++
          const r = verifyRoundTrip(store, defId, p, sc)
          if (r.ok) { passed++; okCount++ }
          else if (!errMsg) errMsg = r.error ?? "failed"
        }
        const td = el(
          "td",
          { class: okCount === 4 ? "cell-ok" : "cell-err", title: errMsg || "Exact Core IR hash match across all 4 naming schemes" },
          okCount === 4 ? "✓ 4/4" : `✕ ${okCount}/4`,
        )
        tr.append(td)
      }
      tb.append(tr)
    }
    tbl.append(tb)

    wrap.append(
      el(
        "div",
        { class: `matrix-banner ${passed === total ? "ok" : "err"}` },
        `Live Round-Trip Proof: ${passed} / ${total} exact Core IR hash matches (parse(pretty(def)) === def across 8 defs × 7 syntaxes × 4 naming schemes)`,
      ),
      tbl,
    )
    body.append(wrap)
  }
}

function renderAll() {
  renderHeader()
  renderPane(paneA)
  renderPane(paneB)
  renderBottomPanel()
}

// Initial boot + round-trip count on top badge
window.addEventListener("DOMContentLoaded", () => {
  let ok = 0
  let total = 0
  for (const p of Object.values(presets)) {
    for (const sc of Object.values(schemes)) {
      for (const id of store.order) {
        total++
        if (verifyRoundTrip(store, id, p, sc).ok) ok++
      }
    }
  }
  const rtBadge = document.getElementById("rt-badge")!
  rtBadge.textContent = `✓ ${ok}/${total} Round-Trips Verified`
  rtBadge.onclick = () => {
    activeTab = "matrix"
    renderBottomPanel()
    document.getElementById("bottom-panel")!.scrollIntoView({ behavior: "smooth" })
  }

  renderAll()
})
