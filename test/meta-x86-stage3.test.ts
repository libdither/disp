import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  decodeBool,
  decodeList,
  decodeNat,
  decodePair,
  decodeStr,
  encodeNat,
  encodeStr,
  loadNativeFrontend,
  runNativeFile,
} from "../src/frontend/native_driver.js"
import { DEFAULT_STDIO_CAPS, RecordingIoHost, ReplayIoHost } from "../src/io/index.js"
import { createNodeIoHost } from "../src/io/node.js"
import { createX86Compiler, loadX86CertHarness } from "../src/x86/backend.js"
import { runDispOuterMetaOptimizer } from "../scripts/meta-opt-x86.js"

const ROOT = resolve(import.meta.dirname, "..")

function x86NativeAvailable(): boolean {
  if (!wasmEvalAvailable()) return false
  const s = wasmEvalBackend.createSession()
  try {
    return Boolean(s.x86Supported?.())
  } finally {
    s.dispose()
  }
}

describe.skipIf(!x86NativeAvailable())("Stage 3: Pure-Disp Outer Meta-Optimization over MetaOptSpec", () => {
  it("certifies sound declarative XPseudo peepholes and strictly rejects unsound ones via x86_verify_lower_mod", () => {
    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    const compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      expect(harness.acceleratedTools).toContain("x86_verify_lower_mod_core@x86")
      expect(harness.acceleratedTools).toContain("x86_opt_fo_mod_pseudos_core@x86")
      expect(harness.acceleratedTools).toContain("x86_assemble_pseudos_core@x86")

      // Load `lib/flywheel/meta_spec.disp` + `lib/x86/isa.disp` to test the pattern engine & Disp patch parser directly
      const decls = parseProgram(
        [
          `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `open use raw "${join(ROOT, "lib/x86/isa.disp")}"`,
          `open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
          `open use raw "${join(ROOT, "lib/flywheel/cert.disp")}"`,
          `open use raw "${join(ROOT, "lib/flywheel/meta_driver.disp")}"`,
          `open use raw "${join(ROOT, "lib/flywheel/meta_spec.disp")}"`,
          `open use raw "${join(ROOT, "lib/flywheel/meta_outer.disp")}"`,
          `_verify_linmem := fw_verify_linmem_equiv`,
          `_verify_alg := fw_verify_alg_equiv`,
          `_build_prompt := meta_build_outer_llm_prompt`,
          `_builtin_peeps := meta_builtin_x86_peeps`,
          `_default_eg_rules := meta_default_eg_rules`,
          `_check_eg_synth := meta_check_eg_rules_synth`,
          `_check_peeps_synth := meta_check_peeps_synth`,
          `_peep_mov0 := xp_rule_mov0_to_xor`,
          `_peep_add0 := xp_rule_add0_elim`,
          `_should_promote := meta_outer_should_promote`,
          `_mk_eval := MetaOuterEval.new`,
          `_u64_of_nat := U64.of_nat`,
          `_apply_fn := meta_apply_x86_peeps_fn`,
          `_apply_mod := meta_apply_x86_peeps_mod`,
          `_eg_opt_with := meta_eg_opt_mod_with`,
          `_id_remap := meta_id_remap`,
          `_parse_patch := meta_parse_llm_spec_patch`,
          `_spec_minimal := meta_spec_minimal`,
          `_spec_default := meta_spec_default`,
          `_spec_to_disp := meta_spec_to_disp`,
          `_load_spec_disp := meta_load_spec_disp`,
          `_spec_summary := meta_spec_summary`,
          `_synth_redundant := [`,
          `  pair("Ins", pair("MovReg", pair(Reg.RAX, Reg.RAX))),`,
          `  pair("Ins", pair("MovReg", pair(Reg.RBX, Reg.RAX))),`,
          `  pair("Ins", pair("MovReg", pair(Reg.RAX, Reg.RBX))),`,
          `  pair("Ins", pair("Load", pair(Reg.RCX, pair(Reg.RSP, 16)))),`,
          `  pair("Ins", pair("Store", pair(Reg.RSP, pair(16, Reg.RCX)))),`,
          `  pair("Ins", pair("Ret", t))`,
          `]`,
        ].join("\n") + "\n",
        join(ROOT, "_stage3_peep_unit.disp"),
        { session: s },
      )
      const defOf = (nm: string): Tree => {
        const d = decls.find((x): x is Extract<Decl, { kind: "Def" }> => x.kind === "Def" && x.name === nm)
        if (!d) throw new Error(`missing '${nm}'`)
        return d.tree
      }

      // 1) Synthetic redundant XPseudo stream actually shrinks under `meta_builtin_x86_peeps` AND passes `x86_verify_pseudo_opt`
      const origSynth = defOf("_synth_redundant")
      const optSynth = s.apply(s.apply(defOf("_apply_fn"), defOf("_builtin_peeps")), origSynth)
      const origList = decodeList(s, origSynth)
      const optList = decodeList(s, optSynth)
      expect(origList.length).toBe(6)
      expect(optList.length).toBe(3) // MovReg(RBX, RAX), Load(RCX, [RSP+16]), Ret
      const synthTvOk = decodeBool(
        s,
        s.apply(s.apply(harness.verifyX86PseudoOptFn as unknown as Tree, origSynth), optSynth),
      )
      expect(synthTvOk).toBe(true)

      // 1b) Universal synthetic soundness pre-checks (`meta_check_eg_rules_synth` & `meta_check_peeps_synth`):
      //     accept all sound defaults and reject unsound/flag-clobbering rules EVEN WITHOUT held-out targets!
      expect(decodeStr(s, decodePair(s, s.apply(defOf("_check_eg_synth"), defOf("_default_eg_rules")))[0])).toBe("Ok")
      expect(
        decodeStr(
          s,
          decodePair(s, s.apply(s.apply(defOf("_check_peeps_synth"), harness.verifyX86PseudoOptFn as unknown as Tree), defOf("_builtin_peeps")))[0],
        ),
      ).toBe("Ok")
      // Flag-clobbering `mov0_to_xor` and `add0_elim` MUST be rejected by the live-flags synthetic witness!
      for (const badPeep of [defOf("_peep_mov0"), defOf("_peep_add0")]) {
        const oneList = s.fork(badPeep, s.leaf())
        const res = s.apply(s.apply(defOf("_check_peeps_synth"), harness.verifyX86PseudoOptFn as unknown as Tree), oneList)
        expect(decodeStr(s, decodePair(s, res)[0])).toBe("Err")
      }

      // 2) Real module `lib/raw_util.disp:raw_rev`: sound built-in peeps pass `x86_verify_lower_mod` & match silicon outputs
      const modRes = runNativeFile(fe, join(ROOT, "lib/raw_util.disp"), { raw: true })
      const ext = compiler.extractFromModArt(ws, modRes.art as unknown as number, "raw_rev")
      expect(ext.ok).toBe(true)
      if (!ext.ok) return
      const foModH = ext.optFoModH as unknown as Tree
      const optPseudosRes = s.apply(harness.optFoModPseudosFn as unknown as Tree, foModH)
      const [trampFnsH, tconstsH] = decodePair(s, optPseudosRes)
      const [trampH, optFnsH] = decodePair(s, trampFnsH)

      const soundFnsH = s.apply(s.apply(defOf("_apply_mod"), defOf("_builtin_peeps")), optFnsH)
      const soundBytesH = s.apply(s.apply(harness.assemblePseudosFn as unknown as Tree, trampH), soundFnsH)
      let soundTv = harness.verifyX86LowerModFn as unknown as Tree
      for (const a of [foModH, trampH, soundFnsH, soundBytesH, tconstsH]) soundTv = s.apply(soundTv, a)
      expect(decodeBool(s, soundTv)).toBe(true)

      // 3) Parse an UNSOUND custom x86 peephole via Disp-native `meta_parse_llm_spec_patch` (zero JSON!)
      const minSpecH = s.apply(defOf("_spec_minimal"), harness.defaultCpuModelH as unknown as Tree)
      const unsoundPatch = [
        "```disp",
        "add_x86_peeps := [",
        "  xp_rule(\"bad_zero_rax\",",
        "    [xp_ins(\"MovReg\", xp_pair(xp_reg(Reg.RAX), xp_var(\"s\")))],",
        "    [xp_ins(\"MovImm\", xp_pair(xp_reg(Reg.RAX), xp_u64(0)))]",
        "  )",
        "]",
        "```",
      ].join("\n")
      const parsedPatch = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, unsoundPatch)), minSpecH)
      const [pTagH, pSpecH] = decodePair(s, parsedPatch)
      expect(decodeStr(s, pTagH)).toBe("Ok")
      expect(decodeStr(s, s.apply(defOf("_spec_summary"), pSpecH))).toContain("bad_zero_rax")

      // Extract `x86_peeps` field (4th tuple element) and apply to `raw_rev` -> MUST FAIL `x86_verify_lower_mod`!
      const [, sp1] = decodePair(s, pSpecH)
      const [, sp2] = decodePair(s, sp1)
      const [, sp3] = decodePair(s, sp2)
      const [unsoundPeepsH] = decodePair(s, sp3)
      const badFnsH = s.apply(s.apply(defOf("_apply_mod"), unsoundPeepsH), optFnsH)
      expect(badFnsH).not.toBe(optFnsH) // confirms peephole actually fired on `raw_rev`!
      const badBytesH = s.apply(s.apply(harness.assemblePseudosFn as unknown as Tree, trampH), badFnsH)
      let badTv = harness.verifyX86LowerModFn as unknown as Tree
      for (const a of [foModH, trampH, badFnsH, badBytesH, tconstsH]) badTv = s.apply(badTv, a)
      expect(decodeBool(s, badTv)).toBe(false)

      // 4) Unsound e-graph rules (`Fst(x) -> Snd(x)` AND `Not(Not(x)) -> x`) MUST FAIL universal synthetic check AND `Fo.verify_opt_mod`!
      const badEgPatch = [
        "```disp",
        "add_eg_rules := [eg_rule(eg_pnode(\"Fst\", [eg_pvar(\"x\")]), eg_pnode(\"Snd\", [eg_pvar(\"x\")]))]",
        "```",
      ].join("\n")
      const badEgRes = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, badEgPatch)), minSpecH)
      const [egTagH, egSpecH] = decodePair(s, badEgRes)
      expect(decodeStr(s, egTagH)).toBe("Ok")
      const [, egS1] = decodePair(s, egSpecH)
      const [badEgRulesH] = decodePair(s, egS1)
      expect(decodeStr(s, decodePair(s, s.apply(defOf("_check_eg_synth"), badEgRulesH))[0])).toBe("Err")
      const badEgModH = s.apply(s.apply(defOf("_eg_opt_with"), badEgRulesH), foModH)
      expect(badEgModH).not.toBe(foModH)
      const idRemapH = s.apply(defOf("_id_remap"), foModH)
      const egCertH = s.apply(s.apply(s.apply(harness.verifyOptModFn as unknown as Tree, foModH), badEgModH), idRemapH)
      expect(decodeBool(s, egCertH)).toBe(false)

      // Even an UNUSED unsound rule like `Not(Not(x)) -> x` (false on `Fork(t, stem(t))`) fails universal check!
      const badNotNotPatch = [
        "```disp",
        "add_eg_rules := [eg_rule(eg_pnode(\"Not\", [eg_pnode(\"Not\", [eg_pvar(\"x\")])]), eg_pvar(\"x\"))]",
        "```",
      ].join("\n")
      const [, nnSpecH] = decodePair(s, s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, badNotNotPatch)), minSpecH))
      const [nnRulesH] = decodePair(s, decodePair(s, nnSpecH)[1])
      expect(decodeStr(s, decodePair(s, s.apply(defOf("_check_eg_synth"), nnRulesH))[0])).toBe("Err")

      // 4b) `x86_peeps` composes cleanly on top of `use_memo` (`optFoModPseudosMemoFn` + `verifyX86LowerModMemoFn`)
      const memoPsRes = s.apply(harness.optFoModPseudosMemoFn as unknown as Tree, foModH)
      const [mTrampFnsH, mTcH] = decodePair(s, memoPsRes)
      const [mTrampH, mOptFnsH] = decodePair(s, mTrampFnsH)
      const mSoundFnsH = s.apply(s.apply(defOf("_apply_mod"), defOf("_builtin_peeps")), mOptFnsH)
      const mSoundBytesH = s.apply(s.apply(harness.assemblePseudosFn as unknown as Tree, mTrampH), mSoundFnsH)
      let mSoundTv = harness.verifyX86LowerModMemoFn as unknown as Tree
      for (const a of [foModH, mTrampH, mSoundFnsH, mSoundBytesH, mTcH]) mSoundTv = s.apply(mSoundTv, a)
      expect(decodeBool(s, mSoundTv)).toBe(true)

      // 5) Lossless `meta_spec_to_disp` -> `meta_load_spec_disp` exact round-trip (incl. 64-bit `xp_u64_hex` + CPU model params!)
      const defSpecH = s.apply(defOf("_spec_default"), harness.defaultCpuModelH as unknown as Tree)
      const richPatch = [
        "```disp",
        "cpu_load_lat := 6",
        "cpu_branch_lat := 2",
        "enable_peep := \"dup_mov_cancel\"",
        "add_x86_peeps := [",
        "  xp_rule(\"custom_self_mov\", [xp_ins(\"MovReg\", xp_pair(xp_var(\"r\"), xp_var(\"r\")))], []),",
        "  xp_rule(\"max_u64_noop\", [xp_ins(\"MovImm\", xp_pair(xp_var(\"r\"), xp_u64_hex(\"0xffffffffffffffff\"))), xp_ins(\"MovReg\", xp_pair(xp_var(\"r\"), xp_var(\"r\")))], [xp_ins(\"MovImm\", xp_pair(xp_var(\"r\"), xp_u64_hex(\"0xffffffffffffffff\")))])",
        "]",
        "```",
      ].join("\n")
      const [, richSpecH] = decodePair(s, s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, richPatch)), defSpecH))
      const dispTxtH = s.apply(defOf("_spec_to_disp"), richSpecH)
      const dispTxt = decodeStr(s, dispTxtH)
      expect(dispTxt).toContain("xp_u64_hex(\"0xffffffffffffffff\")")
      expect(dispTxt).toContain("cpu_load_lat := 6")
      expect(dispTxt).toContain("cpu_branch_lat := 2")
      const rtRes = s.apply(s.apply(defOf("_load_spec_disp"), dispTxtH), harness.defaultCpuModelH as unknown as Tree)
      const [rtTagH, rtSpecH] = decodePair(s, rtRes)
      expect(decodeStr(s, rtTagH)).toBe("Ok")
      expect(rtSpecH).toBe(richSpecH)

      // 5b) Real-LLM patch parser hardening: multi-fence last-to-first scan, list alias `enable_peep := [...]`,
      // empty stdout diagnostic, and rejection of the unsound tree-calculus eta rule `Fork(Fst(p), Snd(p)) -> p`.
      const multiFenceOut = [
        "> build · live-llm",
        "Current baseline:",
        "```text",
        "not a disp patch",
        "```",
        "Proposed patch:",
        "```disp",
        "use_memo := true",
        "sched := [\"base\", \"opt\"]",
        "enable_peep := [\"dup_mov_cancel\", \"self_mov_elim\"]",
        "eg_rules := [eg_rule(eg_pnode(\"Fork\", [eg_pnode(\"Fst\", [eg_pvar(\"p\")]), eg_pnode(\"Snd\", [eg_pvar(\"p\")])]), eg_pvar(\"p\"))]",
        "```",
      ].join("\n")
      const mfRes = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, multiFenceOut)), minSpecH)
      const [mfTagH, mfSpecH] = decodePair(s, mfRes)
      expect(decodeStr(s, mfTagH)).toBe("Ok")
      const mfSummary = decodeStr(s, s.apply(defOf("_spec_summary"), mfSpecH))
      expect(mfSummary).toContain("memo=true")
      expect(mfSummary).toContain("dup_mov_cancel")
      expect(mfSummary).toContain("self_mov_elim")
      const [etaRulesH] = decodePair(s, decodePair(s, mfSpecH)[1])
      expect(decodeStr(s, decodePair(s, s.apply(defOf("_check_eg_synth"), etaRulesH))[0])).toBe("Err")

      const emptyRes = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, "   \n  ")), minSpecH)
      const [emptyTagH, emptyMsgH] = decodePair(s, emptyRes)
      expect(decodeStr(s, emptyTagH)).toBe("Err")
      expect(decodeStr(s, emptyMsgH)).toContain("empty LLM stdout")

      // 5c) Flexible 1..16 hex `xp_u64_hex("0x0")` / `"0xff"`, actionable diagnostics for bad tactic/peep/eg-op, & sharper prompt
      const shortHexPatch = [
        "```disp",
        "add_x86_peeps := [xp_rule(\"short_hex_ok\", [xp_ins(\"MovImm\", xp_pair(xp_var(\"r\"), xp_u64_hex(\"0x0\"))), xp_ins(\"MovReg\", xp_pair(xp_var(\"r\"), xp_var(\"r\")))], [xp_ins(\"MovImm\", xp_pair(xp_var(\"r\"), xp_u64_hex(\"0x00\")))])]",
        "```",
      ].join("\n")
      const shRes = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, shortHexPatch)), minSpecH)
      expect(decodeStr(s, decodePair(s, shRes)[0])).toBe("Ok")

      const badTacticPatch = "```disp\ntactic_sched := [\"base\", \"inline+egraph+opt\"]\n```"
      const btRes = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, badTacticPatch)), minSpecH)
      const [btTagH, btMsgH] = decodePair(s, btRes)
      expect(decodeStr(s, btTagH)).toBe("Err")
      expect(decodeStr(s, btMsgH)).toContain("inline+egraph+opt")

      const badPeepRulePatch = "```disp\nadd_x86_peeps := [xp_rule(\"bad_hex_len\", [xp_ins(\"MovImm\", xp_pair(xp_var(\"r\"), xp_u64_hex(\"0x1234567890abcdef0\")))], [])]\n```"
      const bprRes = s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, badPeepRulePatch)), minSpecH)
      const [bprTagH, bprMsgH] = decodePair(s, bprRes)
      expect(decodeStr(s, bprTagH)).toBe("Err")
      expect(decodeStr(s, bprMsgH)).toContain("bad_hex_len")

      const unknownOpPeepPatch = "```disp\nadd_x86_peeps := [xp_rule(\"bad_op_mov64\", [xp_ins(\"MovImm64\", xp_pair(xp_var(\"r\"), xp_u64(0)))], [])]\n```"
      const [, uoSpecH] = decodePair(s, s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, unknownOpPeepPatch)), minSpecH))
      const [uoPeepsH] = decodePair(s, decodePair(s, decodePair(s, decodePair(s, uoSpecH)[1])[1])[1])
      const uoChk = s.apply(s.apply(defOf("_check_peeps_synth"), harness.verifyX86PseudoOptFn as unknown as Tree), uoPeepsH)
      expect(decodeStr(s, decodePair(s, uoChk)[0])).toBe("Err")
      expect(decodeStr(s, decodePair(s, uoChk)[1])).toContain("MovImm64")

      const unknownEgOpPatch = "```disp\nadd_eg_rules := [eg_rule(eg_pnode(\"Add\", [eg_pvar(\"a\"), eg_pvar(\"b\")]), eg_pnode(\"Add\", [eg_pvar(\"b\"), eg_pvar(\"a\")]))]\n```"
      const [, uegSpecH] = decodePair(s, s.apply(s.apply(defOf("_parse_patch"), encodeStr(s, unknownEgOpPatch)), minSpecH))
      const [uegRulesH] = decodePair(s, decodePair(s, uegSpecH)[1])
      const uegChk = s.apply(defOf("_check_eg_synth"), uegRulesH)
      expect(decodeStr(s, decodePair(s, uegChk)[0])).toBe("Err")
      expect(decodeStr(s, decodePair(s, uegChk)[1])).toContain("Add")

      // Prompt mentions 3-shape Disp trees (`Leaf`, `Stem`, `Fork`), valid tactics, and valid `XInstr` tags
      const promptEval = (() => {
        let cur = defOf("_mk_eval")
        for (const a of [
          s.fork(encodeStr(s, "Some"), encodeNat(s, 1000)),
          s.apply(defOf("_u64_of_nat"), encodeNat(s, 1000)),
          encodeNat(s, 500),
          s.leaf(),
          encodeStr(s, ""),
          s.leaf(),
        ]) cur = s.apply(cur, a)
        return cur
      })()
      let promptH = defOf("_build_prompt")
      for (const a of [minSpecH, promptEval, s.leaf(), s.leaf()]) promptH = s.apply(promptH, a)
      const promptTxt = decodeStr(s, promptH)
      expect(promptTxt).toContain("Leaf, Stem(c), Fork(l,r)")
      expect(promptTxt).toContain("only these 5 names are valid")
      expect(promptTxt).toContain("Valid XInstr tags:")

      // 5d) Relational linear-memory certifier (`fw_verify_linmem_equiv`): certifies real `uf_find` & rejects tampered linmem IR
      const egMod = runNativeFile(fe, join(ROOT, "lib/search/egraph.disp"), { raw: true })
      const ufExt = compiler.extractFromModArt(ws, egMod.art as unknown as number, "uf_find")
      expect(ufExt.ok).toBe(true)
      if (ufExt.ok) {
        const ufBaseH = ufExt.optFoModH as unknown as Tree
        const ufLinOpt = s.apply(harness.lowerLinmemModFn as unknown as Tree, ufBaseH)
        const [lmTagH, ufLinH] = decodePair(s, ufLinOpt)
        expect(decodeStr(s, lmTagH)).toBe("Some")
        expect(decodeBool(s, s.apply(s.apply(defOf("_verify_linmem"), ufBaseH), ufLinH))).toBe(true)

        // Tamper: corrupt wrapper `wrap_fn` (last fn in `c_fns`) by changing its entry to `Leaf` -> MUST reject!
        const [mTagH, mPayH] = decodePair(s, ufLinH)
        const [cFnsH, cEntryH] = decodePair(s, mPayH)
        const cFnsList = decodeList(s, cFnsH)
        const tamperedWrap = s.fork(encodeStr(s, "FoFn"), s.fork(s.fork(encodeNat(s, 2), encodeNat(s, 0)), s.fork(encodeStr(s, "Leaf"), s.leaf())))
        const badFnsH = [...cFnsList.slice(0, -1), tamperedWrap].reduceRight((acc, item) => s.fork(item, acc), s.leaf())
        const badLinH = s.fork(mTagH, s.fork(badFnsH, cEntryH))
        expect(decodeBool(s, s.apply(s.apply(defOf("_verify_linmem"), ufBaseH), badLinH))).toBe(false)

        // Tamper 2: corrupt `init_fn` (second-to-last fn) -> MUST reject!
        const tamperedInit = s.fork(encodeStr(s, "FoFn"), s.fork(s.fork(encodeNat(s, 1), encodeNat(s, 0)), s.fork(encodeStr(s, "Leaf"), s.leaf())))
        const badInitFnsH = [...cFnsList.slice(0, -2), tamperedInit, cFnsList[cFnsList.length - 1]!].reduceRight((acc, item) => s.fork(item, acc), s.leaf())
        const badInitLinH = s.fork(mTagH, s.fork(badInitFnsH, cEntryH))
        expect(decodeBool(s, s.apply(s.apply(defOf("_verify_linmem"), ufBaseH), badInitLinH))).toBe(false)
      }

      // 5e) Structural-induction `fw_verify_alg_equiv` on `slow_len -> len_acc` (positive + off-by-one rejection)
      const lenTmp = mkdtempSync(join(tmpdir(), "disp-cert-len-"))
      try {
        const lenBaseF = join(lenTmp, "len_base.disp")
        const lenAccF = join(lenTmp, "len_acc.disp")
        const lenBadF = join(lenTmp, "len_bad.disp")
        const hdr = `raw open use raw "${join(ROOT, "lib/prelude.disp")}"\nraw open use raw "${join(ROOT, "lib/list.disp")}"\n`
        writeFileSync(lenBaseF, `${hdr}raw rec slow_len := {xs} => if (xs.is_nil) { 0 } else { succ(slow_len(xs.tail)) }\n`)
        writeFileSync(lenAccF, `${hdr}raw let rec len_go := {acc, xs} => if (xs.is_nil) { acc } else { len_go(succ(acc), xs.tail) }\nraw slow_len := {xs} => len_go(0, xs)\n`)
        writeFileSync(lenBadF, `${hdr}raw let rec len_go := {acc, xs} => if (xs.is_nil) { acc } else { len_go(succ(acc), xs.tail) }\nraw slow_len := {xs} => len_go(1, xs)\n`)
        const bMod = compiler.extractFromModArt(ws, runNativeFile(fe, lenBaseF, { raw: true }).art as unknown as number, "slow_len")
        const gMod = compiler.extractFromModArt(ws, runNativeFile(fe, lenAccF, { raw: true }).art as unknown as number, "slow_len")
        const xMod = compiler.extractFromModArt(ws, runNativeFile(fe, lenBadF, { raw: true }).art as unknown as number, "slow_len")
        expect(bMod.ok && gMod.ok && xMod.ok).toBe(true)
        if (bMod.ok && gMod.ok && xMod.ok) {
          const checkAlg = (candH: number) =>
            decodeBool(
              s,
              s.apply(
                s.apply(
                  s.apply(defOf("_verify_alg"), harness.verifyOptModFn as unknown as Tree),
                  bMod.optFoModH as unknown as Tree,
                ),
                candH as unknown as Tree,
              ),
            )
          expect(checkAlg(gMod.optFoModH)).toBe(true)
          expect(checkAlg(xMod.optFoModH)).toBe(false)
        }
      } finally {
        rmSync(lenTmp, { recursive: true, force: true })
      }

      // 6) Promotion hysteresis (`meta_outer_should_promote` with `min_improve_pct = 102`):
      //    rejects <2% jitter (1000 -> 990), promotes >=2% speedup (1000 -> 975) & strict byte shrink at <= cycles
      const mkEv = (sc: number, cyc: number, bytes: number): Tree => {
        let cur = defOf("_mk_eval")
        const args: Tree[] = [
          s.fork(encodeStr(s, "Some"), encodeNat(s, sc)),
          s.apply(defOf("_u64_of_nat"), encodeNat(s, cyc)),
          encodeNat(s, bytes),
          s.leaf(),
          encodeStr(s, ""),
          s.leaf(),
        ]
        for (const a of args) cur = s.apply(cur, a)
        return cur
      }
      const evInc = mkEv(1000, 1000, 500)
      const evJitter = mkEv(990, 990, 500)
      const evReal = mkEv(975, 975, 500)
      const evSmaller = mkEv(1000, 1000, 480)
      const checkProm = (cand: Tree): boolean => {
        let cur = defOf("_should_promote")
        for (const a of [s.leaf(), encodeNat(s, 102), evInc, cand]) cur = s.apply(cur, a)
        return decodeBool(s, cur)
      }
      expect(checkProm(evJitter)).toBe(false)
      expect(checkProm(evReal)).toBe(true)
      expect(checkProm(evSmaller)).toBe(true)
    } finally {
      compiler.dispose()
      ws.dispose()
    }
  }, 60_000)

  it("zero-LLM outer meta-opt mines corpus rules, promotes certified spec on held-out silicon, persists spec_active.disp, and hot-swaps", async () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-meta-stage3-zero-"))
    const stateDir = join(tmpDir, "state")
    const ws = wasmEvalBackend.createSession()
    try {
      // Disjoint train & held-out Disp modules
      const trainFile = join(tmpDir, "train_corpus.disp")
      writeFileSync(
        trainFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw alg_train := {x} => {`,
          `  let a := pair(x, t).fst`,
          `  if (not(not(true))) { a } else { t }`,
          `}`,
          `raw rec dp_train := {n} =>`,
          `  if (is_zero(n)) { 0 }`,
          `  else if (is_zero(nat_pred(n))) { 1 }`,
          `  else { pair(dp_train(nat_pred(n)), dp_train(nat_pred(nat_pred(n)))) }`,
        ].join("\n") + "\n",
      )
      const heldoutFile = join(tmpDir, "heldout_corpus.disp")
      writeFileSync(
        heldoutFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw rec dp_dag_ho := {n} =>`,
          `  if (is_zero(n)) { 1 }`,
          `  else if (is_zero(nat_pred(n))) { 0 }`,
          `  else { pair(dp_dag_ho(nat_pred(n)), dp_dag_ho(nat_pred(nat_pred(n)))) }`,
        ].join("\n") + "\n",
      )

      const caps = {
        ...DEFAULT_STDIO_CAPS,
        fs: { allowAllRead: true, writeRoots: [stateDir] },
      }
      const res = await runDispOuterMetaOptimizer({
        session: ws,
        trainTargets: [
          {
            filePath: trainFile,
            fnName: "alg_train",
            raw: true,
            useRawBaseline: true,
            makeSamples: sess => [
              [encodeNat(sess as unknown as Session<Tree>, 3) as unknown as number],
              [encodeNat(sess as unknown as Session<Tree>, 7) as unknown as number],
            ],
          },
        ],
        heldoutTargets: [
          {
            filePath: heldoutFile,
            fnName: "dp_dag_ho",
            raw: true,
            weight: 2,
            makeSamples: sess => [
              [encodeNat(sess as unknown as Session<Tree>, 14) as unknown as number],
              [encodeNat(sess as unknown as Session<Tree>, 16) as unknown as number],
            ],
          },
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_rev",
            raw: true,
            useRawBaseline: true,
            weight: 1,
            makeSamples: sess => [
              [encodeStr(sess as unknown as Session<Tree>, "heldout-meta-opt-stage3") as unknown as number],
            ],
          },
        ],
        initSpec: "minimal",
        outerRounds: 2,
        stateDir,
        requireCert: true,
        installLive: true,
        enableZeroLlmProposals: true,
        capabilities: caps,
        repoRoot: ROOT,
      })

      expect(res.allCertified).toBe(true)
      expect(res.llmCalls).toBe(0)
      expect(res.promotedCount).toBeGreaterThanOrEqual(1)
      expect(res.finalSpecVersion).toBeGreaterThanOrEqual(1)
      expect(res.heldoutScore).not.toBeNull()
      expect(res.finalSpecSummary).toContain("memo=true")
      expect(res.finalSpecSummary).toContain("egraph+opt")
      expect(res.installedCount).toBe(2)

      // Atomic disk persistence verified (`spec_v0.disp`, `spec_v1.disp`, `spec_active.disp`, `outer_r0.meta`)
      expect(existsSync(join(stateDir, "spec_v0.disp"))).toBe(true)
      expect(existsSync(join(stateDir, "spec_v1.disp"))).toBe(true)
      expect(existsSync(join(stateDir, "spec_active.disp"))).toBe(true)
      expect(existsSync(join(stateDir, "outer_r0.meta"))).toBe(true)
      expect(readFileSync(join(stateDir, "spec_active.disp"), "utf8")).toBe(res.finalSpecDisp)

      // Live hot-swapped `dp_dag_ho` runs O(n) memoized native `@x86` at n=24 (O(2^24) without memo!)
      const dpH = res.heldoutHandles.get("dp_dag_ho")
      expect(dpH).toBeDefined()
      const t0 = performance.now()
      const out24 = ws.apply(dpH!, encodeNat(ws as unknown as Session<Tree>, 24) as unknown as number)
      const ms24 = performance.now() - t0
      expect(ws.classify!(out24).tag).toBe("fork")
      expect(ms24).toBeLessThan(100)

      // Persistent resume: a 2nd run on the same `stateDir` (even with `initSpec: "minimal"`, `outerRounds: 0`)
      // automatically loads `spec_active.disp` via `IO.read_file` + `parse_disp_source` and preserves promoted state!
      const resumed = await runDispOuterMetaOptimizer({
        trainTargets: [{ filePath: trainFile, fnName: "alg_train", raw: true }],
        heldoutTargets: [
          {
            filePath: heldoutFile,
            fnName: "dp_dag_ho",
            raw: true,
            weight: 2,
            makeSamples: sess => [
              [encodeNat(sess as unknown as Session<Tree>, 14) as unknown as number],
            ],
          },
        ],
        initSpec: "minimal",
        outerRounds: 0,
        stateDir,
        requireCert: true,
        installLive: false,
        capabilities: caps,
        repoRoot: ROOT,
      })
      expect(resumed.finalSpecVersion).toBe(res.finalSpecVersion)
      expect(resumed.finalSpecSummary).toBe(res.finalSpecSummary)
      expect(resumed.finalSpecDisp).toBe(res.finalSpecDisp)
    } finally {
      ws.dispose()
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 90_000)

  it("LLM meta-proposal CEGIS rejects unsound x86 peephole with rollback, promotes certified round-1 patch, and replays bit-for-bit offline", async () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-meta-stage3-llm-"))
    const stateDir = join(tmpDir, "state")
    const mockScript = join(tmpDir, "mock-outer-llm.mjs")
    const promptLog0 = join(tmpDir, "prompt_0.txt")
    const promptLog1 = join(tmpDir, "prompt_1.txt")
    const heldoutFile = join(tmpDir, "ho_dp.disp")
    try {
      writeFileSync(
        heldoutFile,
        [
          `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
          `raw open use raw "${join(ROOT, "lib/nat.disp")}"`,
          `raw rec dp_ho_llm := {n} =>`,
          `  if (is_zero(n)) { 0 }`,
          `  else if (is_zero(nat_pred(n))) { 1 }`,
          `  else { pair(dp_ho_llm(nat_pred(n)), dp_ho_llm(nat_pred(nat_pred(n)))) }`,
        ].join("\n") + "\n",
      )

      // Mock LLM:
      //  - Round 0 (no "REJECTED" in prompt): proposes an UNSOUND custom x86 peephole alongside `use_memo := true`.
      //    Stage 3's zero-trust `x86_verify_lower_mod` gate MUST reject it -> Score.inf -> ROLLBACK!
      //  - Round 1 (sees "REJECTED" + "x86_verify_lower_mod" in prompt): proposes a SOUND certified Disp spec patch
      //    (`use_memo := true`, full `tactic_sched`, sound `add_eg_rules`, `enable_peep := "dup_mov_cancel"`).
      writeFileSync(
        mockScript,
        `#!/usr/bin/env node
import { readFileSync, writeFileSync } from "node:fs";
const prompt = readFileSync(0, "utf8");
if (!prompt.includes("REJECTED")) {
  writeFileSync(${JSON.stringify(promptLog0)}, prompt);
  process.stdout.write([
    "\`\`\`disp",
    "use_memo := true",
    "add_x86_peeps := [",
    "  xp_rule(\\"bad_zero_rax\\",",
    "    [xp_ins(\\"MovReg\\", xp_pair(xp_reg(Reg.RAX), xp_var(\\"s\\")))],",
    "    [xp_ins(\\"MovImm\\", xp_pair(xp_reg(Reg.RAX), xp_u64(0)))]",
    "  )",
    "]",
    "\`\`\`",
  ].join("\\n") + "\\n");
} else {
  writeFileSync(${JSON.stringify(promptLog1)}, prompt);
  process.stdout.write([
    "\`\`\`disp",
    "use_memo := true",
    "tactic_sched := [\\"base\\", \\"opt\\", \\"inline+opt\\", \\"egraph+opt\\"]",
    "add_eg_rules := [",
    "  eg_rule(eg_pnode(\\"Fst\\", [eg_pnode(\\"Fork\\", [eg_pvar(\\"l\\"), eg_pvar(\\"r\\")])]), eg_pvar(\\"l\\")),",
    "  eg_rule(eg_pnode(\\"Not\\", [eg_pnode(\\"Not\\", [eg_pnode(\\"Not\\", [eg_pvar(\\"x\\")])])]), eg_pnode(\\"Not\\", [eg_pvar(\\"x\\")]))",
    "]",
    "enable_peep := \\"dup_mov_cancel\\"",
    "\`\`\`",
  ].join("\\n") + "\\n");
}
`,
      )
      chmodSync(mockScript, 0o755)

      const caps = {
        ...DEFAULT_STDIO_CAPS,
        fs: { allowAllRead: true, writeRoots: [stateDir] },
        proc: { allowCommands: [mockScript] },
      }
      const baseHost = createNodeIoHost(caps, { cwd: ROOT })
      const recorder = new RecordingIoHost(baseHost)

      const trainTargets = [
        {
          filePath: "lib/raw_util.disp",
          fnName: "raw_len",
          raw: true,
          makeSamples: (sess: ReturnType<typeof wasmEvalBackend.createSession>) => [
            [encodeStr(sess as unknown as Session<Tree>, "train-sample") as unknown as number],
          ],
        },
      ]
      const heldoutTargets = [
        {
          filePath: heldoutFile,
          fnName: "dp_ho_llm",
          raw: true,
          weight: 2,
          makeSamples: (sess: ReturnType<typeof wasmEvalBackend.createSession>) => [
            [encodeNat(sess as unknown as Session<Tree>, 15) as unknown as number],
          ],
        },
        {
          filePath: "lib/raw_util.disp",
          fnName: "raw_rev",
          raw: true,
          useRawBaseline: true,
          weight: 1,
          makeSamples: (sess: ReturnType<typeof wasmEvalBackend.createSession>) => [
            [encodeStr(sess as unknown as Session<Tree>, "cegis-outer-heldout") as unknown as number],
          ],
        },
      ]

      const live = await runDispOuterMetaOptimizer({
        trainTargets,
        heldoutTargets,
        initSpec: "minimal",
        outerRounds: 2,
        stateDir,
        llmCmd: mockScript,
        requireCert: true,
        installLive: true,
        enableZeroLlmProposals: false,
        host: recorder,
        repoRoot: ROOT,
      })

      expect(live.llmCalls).toBe(2)
      expect(live.allCertified).toBe(true)
      expect(live.rounds).toHaveLength(2)

      // Round 0: unsound custom x86 peephole MUST be rejected & rolled back
      expect(live.rounds[0]!.promoted).toBe(false)
      expect(live.rounds[0]!.specVersion).toBe(0)
      expect(live.rollbackCount).toBe(1)

      // Round 1 LLM prompt received the exact `x86_verify_lower_mod` rejection diagnostic
      expect(existsSync(promptLog0)).toBe(true)
      expect(existsSync(promptLog1)).toBe(true)
      const p1 = readFileSync(promptLog1, "utf8")
      expect(p1).toContain("REJECTED")
      expect(p1).toContain("x86_verify_lower_mod")

      // Round 1: sound Disp patch certified & promoted with strict held-out speedup
      expect(live.rounds[1]!.promoted).toBe(true)
      expect(live.rounds[1]!.winnerLabel).toBe("llm:spec_patch")
      expect(live.rounds[1]!.specVersion).toBe(1)
      expect(live.promotedCount).toBe(1)
      expect(live.finalSpecVersion).toBe(1)
      expect(live.finalSpecSummary).toContain("memo=true")
      expect(live.finalSpecSummary).toContain("dup_mov_cancel")
      expect(live.finalSpecSummary).toContain("eg=2")
      expect(live.rounds[1]!.heldoutCycles).toBeLessThan(live.rounds[0]!.heldoutCycles)

      // Delete mock LLM script & state dir, then replay 100% offline via `ReplayIoHost`!
      rmSync(mockScript, { force: true })
      rmSync(stateDir, { recursive: true, force: true })
      const replayHost = new ReplayIoHost(recorder.trace)
      const replayed = await runDispOuterMetaOptimizer({
        trainTargets,
        heldoutTargets,
        initSpec: "minimal",
        outerRounds: 2,
        stateDir,
        llmCmd: mockScript,
        requireCert: true,
        installLive: true,
        enableZeroLlmProposals: false,
        host: replayHost,
        repoRoot: ROOT,
      })

      expect(replayed.finalSpecVersion).toBe(live.finalSpecVersion)
      expect(replayed.finalSpecSummary).toBe(live.finalSpecSummary)
      expect(replayed.promotedCount).toBe(live.promotedCount)
      expect(replayed.rollbackCount).toBe(live.rollbackCount)
      expect(replayed.llmCalls).toBe(live.llmCalls)
      expect(replayed.heldoutScore).toBe(live.heldoutScore)
      expect(replayed.heldoutCycles).toBe(live.heldoutCycles)
      expect(replayed.heldoutBytes).toBe(live.heldoutBytes)
      expect(replayed.rounds.map(r => [r.promoted, r.winnerLabel, r.specVersion, r.heldoutCycles])).toEqual(
        live.rounds.map(r => [r.promoted, r.winnerLabel, r.specVersion, r.heldoutCycles]),
      )
    } finally {
      rmSync(tmpDir, { recursive: true, force: true })
    }
  }, 120_000)
})
