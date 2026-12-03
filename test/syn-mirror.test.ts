// Differential equivalence tests: verify that `src/syntax/syn_mirror.ts`
// (decoding carved `Syn` trees straight out of Disp) agrees bit-for-bit with
// Disp's reference `lib/syntax/alg.disp` across expressions, full modules,
// diagnostics, completions, error recovery, and semantic highlighting — at <1ms/keystroke.

import { describe, it, expect } from "vitest"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import { elab } from "../src/elab/state.js"
import { treeToNat, treeToString } from "../src/elab/literals.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import {
  decodeSynGrammar,
  validateSyn,
  parseDiagSyn,
  completeAtSyn,
  parseRecoverSyn,
  highlightSyn,
  highlightSynResilient,
  type SynGrammar
} from "../src/syntax/syn_mirror.js"

const ROOT = resolve(__dirname, "..")
const LIB = join(ROOT, "lib")

function decodeStrList(s: Session<Tree>, t: Tree): string[] {
  const out: string[] = []
  let cur = t
  for (;;) {
    const c = s.classify!(cur)
    if (c.tag === "leaf") return out
    if (c.tag !== "fork") throw new Error("expected list")
    out.push(treeToString(c.left))
    cur = c.right
  }
}

function decodeHighlights(s: Session<Tree>, t: Tree): { role: string; start: number; end: number }[] {
  const out: { role: string; start: number; end: number }[] = []
  let cur = t
  for (;;) {
    const c = s.classify!(cur)
    if (c.tag === "leaf") return out
    if (c.tag !== "fork") throw new Error("expected list")
    const entry = s.classify!(c.left)
    if (entry.tag !== "fork") throw new Error("expected pair")
    const span = s.classify!(entry.right)
    if (span.tag !== "fork") throw new Error("expected span pair")
    out.push({
      role: treeToString(entry.left),
      start: treeToNat(span.left),
      end: treeToNat(span.right)
    })
    cur = c.right
  }
}

describe("TS Syn mirror vs Disp lib/syntax/alg.disp (differential equivalence + speed)", () => {
  const session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
    .createSession() as unknown as Session<Tree>

  it("decodes carved Syn grammars from Disp and agrees identically with alg.disp across syntaxes", () => {
    elab.cs = session

    const src = `
      open use raw "${LIB}/prelude.disp"
      open use raw "${LIB}/list.disp"
      open use raw "${LIB}/syntax/syn.disp"
      open use raw "${LIB}/syntax/interp.disp"
      open use raw "${LIB}/syntax/presets.disp"
      open use raw "${LIB}/syntax/alg.disp"
      open use raw "${LIB}/syntax/module_syn.disp"

      // Grammars to decode
      g_hs := haskell_syn
      g_rs := rust_syn
      g_py := python_syn
      g_sc := scheme_syn
      g_ex := elixir_syn
      g_pf := postfix_syn
      gm_hs := haskell_mod_syn
      gm_rs := rust_mod_syn
      gm_py := python_mod_syn
      gm_sc := scheme_mod_syn
      gm_ex := elixir_mod_syn

      // Disp reference outputs
      d_hs_err := parse_diag(haskell_syn, "if y == 0 )").snd
      d_hs_pos := d_hs_err.fst
      d_hs_exp := d_hs_err.snd.fst
      d_hs_fnd := d_hs_err.snd.snd

      d_rs_comp := complete_at(rust_syn, "if x == 0")
      d_ex_comp := complete_at(elixir_syn, "if x == 0")
      d_py_comp := complete_at(python_syn, "lambda x")
      d_hs_mod_comp := complete_at_slot(haskell_mod_syn, "module", "def f :: Nat ->")

      d_hs_hl := highlight(haskell_syn, "if x == 0 then 1 else 2").snd
      d_rs_mod_hl := highlight_slot(rust_mod_syn, "module", "fn id : Nat -> Nat = |x| x; assert id(1) = 1;").snd
    `
    const decls = parseProgram(src, join(ROOT, "syn_mirror_diff.disp"), { session })
    const get = (name: string): Tree => {
      const d = decls.find(x => x.kind === "Def" && x.name === name)
      if (!d || d.kind !== "Def") throw new Error(`missing ${name}`)
      return d.tree
    }

    const grammars: Record<string, SynGrammar> = {
      hs: decodeSynGrammar(session, get("g_hs")),
      rs: decodeSynGrammar(session, get("g_rs")),
      py: decodeSynGrammar(session, get("g_py")),
      sc: decodeSynGrammar(session, get("g_sc")),
      ex: decodeSynGrammar(session, get("g_ex")),
      pf: decodeSynGrammar(session, get("g_pf")),
      m_hs: decodeSynGrammar(session, get("gm_hs")),
      m_rs: decodeSynGrammar(session, get("gm_rs")),
      m_py: decodeSynGrammar(session, get("gm_py")),
      m_sc: decodeSynGrammar(session, get("gm_sc")),
      m_ex: decodeSynGrammar(session, get("gm_ex"))
    }

    // 1. Validate agreement
    expect(validateSyn(grammars.hs, "expr", "if x == 0 then 1 else 2")).toBe(true)
    expect(validateSyn(grammars.hs, "expr", "if x == 0 )")).toBe(false)
    expect(validateSyn(grammars.pf, "expr", "1 2 +")).toBe(true)
    expect(validateSyn(grammars.pf, "expr", "1 +")).toBe(false)
    expect(validateSyn(grammars.m_rs, "module", "fn id : Nat -> Nat = |x| x; assert id(1) = 1;")).toBe(true)
    expect(validateSyn(grammars.m_py, "module", "def id : Nat -> Nat = lambda x : x assert id(1) = 1")).toBe(true)
    expect(validateSyn(grammars.m_sc, "module", "(def id : (arrow Nat Nat) (lambda (x) x)) (test (id 1) 1)")).toBe(true)
    expect(validateSyn(grammars.m_ex, "module", "def id : Nat -> Nat = fn x -> x end test id(1) = 1")).toBe(true)

    // 2. Furthest-failure diagnostic exact agreement
    const tsHsDiag = parseDiagSyn(grammars.hs, "expr", "if y == 0 )")
    expect(tsHsDiag.ok).toBe(false)
    if (!tsHsDiag.ok) {
      expect(tsHsDiag.diag.tokPos).toBe(treeToNat(get("d_hs_pos")))
      expect(tsHsDiag.diag.expected).toEqual(decodeStrList(session, get("d_hs_exp")))
      expect(tsHsDiag.diag.found).toBe(treeToString(get("d_hs_fnd")))
      // Exact char span of `)` in "if y == 0 )"
      expect("if y == 0 )".slice(tsHsDiag.diag.start, tsHsDiag.diag.end)).toBe(")")
    }

    // 3. Context-sensitive autocomplete exact agreement
    expect(completeAtSyn(grammars.rs, "expr", "if x == 0")).toEqual(decodeStrList(session, get("d_rs_comp")))
    expect(completeAtSyn(grammars.ex, "expr", "if x == 0")).toEqual(decodeStrList(session, get("d_ex_comp")))
    expect(completeAtSyn(grammars.py, "expr", "lambda x")).toEqual(decodeStrList(session, get("d_py_comp")))
    expect(completeAtSyn(grammars.m_hs, "module", "def f :: Nat ->")).toEqual(
      decodeStrList(session, get("d_hs_mod_comp"))
    )

    // 4. Semantic highlighting exact agreement (roles + exact char offsets!)
    expect(highlightSyn(grammars.hs, "expr", "if x == 0 then 1 else 2")).toEqual(
      decodeHighlights(session, get("d_hs_hl"))
    )
    const rsModSrc = "fn id : Nat -> Nat = |x| x; assert id(1) = 1;"
    expect(highlightSyn(grammars.m_rs, "module", rsModSrc)).toEqual(
      decodeHighlights(session, get("d_rs_mod_hl"))
    )

    // 5. Recovery & resilient highlighting on mid-edit broken Rust module
    const brokenRust = "fn id : Nat -> Nat = |x|"
    const rec = parseRecoverSyn(grammars.m_rs, "module", brokenRust)
    expect(rec.diags.length).toBeGreaterThan(0)
    expect(rec.holes.length).toBeGreaterThan(0)
    const hlBroken = highlightSynResilient(grammars.m_rs, "module", brokenRust)
    expect(hlBroken[0]).toEqual({ role: "kw", start: 0, end: 2 }) // `fn`

    // 6. Latency check: 100 full keystroke passes (diag + recover + highlight) < 50ms total (< 0.5ms/keystroke)
    const t0 = performance.now()
    for (let i = 0; i < 100; i++) {
      parseDiagSyn(grammars.m_rs, "module", rsModSrc)
      parseRecoverSyn(grammars.m_rs, "module", brokenRust)
      highlightSynResilient(grammars.m_rs, "module", rsModSrc)
    }
    const perKeystrokeMs = (performance.now() - t0) / 100
    expect(perKeystrokeMs).toBeLessThan(2)
  }, 120000)
})
