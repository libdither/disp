// End-to-end tests for P1 (x86 / CLI / Flywheel Kernel Trust Chain):
//   P1.1: Standalone `lib/frontend/cli.disp` (`cli_verify_batch`) pins `core/kernel.disp`
//         `check_module_eff` + handler stacks and rejects shadowed `seed_eff_root` / `seed_handler_stack` / `seed_root`.
//   P1.2: `lib/x86/verify_laws.disp` proves universal soundness laws of `lib/x86/verify.disp`
//         directly under `core/kernel.lock.json` (`t0-root`).
//   P1.3: `lib/flywheel/kernel_cert.disp` + `meta_eval_llm_fo_with_kernel` certifies algorithmic
//         rewrites (`slow_rev -> rev_acc`) under pinned `check_module_eff(H_FULL, ...)` and rejects lies.

import { afterEach, describe, expect, it } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import { getSessionProvenance, trustedEffRootHash, trustedKernelLocks } from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const SURFACE = join(REPO, "lib", "surface.disp")
const CLI_STATE = join(REPO, "lib", "frontend", "state.disp")
const CLI_MOD = join(REPO, "lib", "frontend", "cli.disp")
const VERIFY_LAWS = join(REPO, "lib", "x86", "verify_laws.disp")
const KERNEL_CERT = join(REPO, "lib", "flywheel", "kernel_cert.disp")
const META_DRIVER = join(REPO, "lib", "flywheel", "meta_driver.disp")

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}
const makeSession = () =>
  getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName).createSession() as unknown as Session<Tree>

afterEach(() => {
  verifiedModules.delete(VERIFY_LAWS)
  delete process.env.DISP_VERIFY_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("P1 kernel trust chain (CLI pinning, x86 TV universal laws, flywheel kernel cert)", () => {
  it("P1.1: `lib/frontend/cli.disp` pins `check_module_eff` and rejects shadowed/forged checkers", () => {
    const dir = mkTmp("disp-p11-")
    const s = makeSession()
    try {
      const src = [
        `open use ${JSON.stringify(SURFACE)}`,
        `open use raw ${JSON.stringify(CLI_STATE)}`,
        `open use raw ${JSON.stringify(CLI_MOD)}`,
        `let mk_st := {bs} => mk_front_state(mk_front_config(false, [], false, [], []), [], [], bs, [], [], [], [], [], [])`,
        `let lie_batch := [pair("lie", pair(t, Empty))]`,
        `let ok_batch := [pair("ok_n", pair(3, Nat))]`,
        // 1. Valid pinned `elab_settings` accepts valid batch and rejects lie
        `let r_ok := cli_verify_batch(ok_batch, mk_st([pair("elab_settings", elab_settings)]))`,
        `test r_ok.fst = "Ok"`,
        `let r_lie := cli_verify_batch(lie_batch, mk_st([pair("elab_settings", elab_settings)]))`,
        `test r_lie.fst = "Err"`,
        // 2. Shadowed `seed_eff_root` MUST be rejected with provenance error
        `let forged_eff := cons(pair("seed_eff_root", {_s, _f, _e, _p} => true), elab_settings)`,
        `let r_forged_eff := cli_verify_batch(lie_batch, mk_st([pair("elab_settings", forged_eff)]))`,
        `test r_forged_eff.fst = "Err"`,
        // 3. Forged `seed_handler_stack` MUST be rejected
        `let forged_stack := cons(pair("seed_handler_stack", {_g, _f} => true), elab_settings)`,
        `let r_forged_stack := cli_verify_batch(lie_batch, mk_st([pair("elab_settings", forged_stack)]))`,
        `test r_forged_stack.fst = "Err"`,
        // 4. Bare `seed_root` without pinned `seed_eff_root` MUST be rejected by default
        `let forged_sr := [pair("seed_root", {_d, _f, _e} => true)]`,
        `let r_forged_sr := cli_verify_batch(lie_batch, mk_st([pair("elab_settings", forged_sr)]))`,
        `test r_forged_sr.fst = "Err"`,
        // 5. No `elab_settings` routes through pinned `H_PURE` (accepts valid pred, rejects bad pred)
        `let r_pure_ok := cli_verify_batch(ok_batch, mk_st([]))`,
        `test r_pure_ok.fst = "Ok"`,
        `let r_pure_bad := cli_verify_batch(lie_batch, mk_st([]))`,
        `test r_pure_bad.fst = "Err"`,
      ].join("\n")
      const decls = parseProgram(src, join(dir, "cli_pin.disp"), { session: s })
      const tests = decls.filter(d => d.kind === "Test")
      expect(tests.length).toBe(7)
      for (const t of tests) {
        expect(t.kind === "Test" && s.equal!(t.lhs, t.rhs)).toBe(true)
      }
    } finally {
      s.dispose?.()
    }
  }, 90_000)

  it("P1.2: `lib/x86/verify_laws.disp` verifies universal TV soundness laws under `t0-root`", () => {
    const dir = mkTmp("disp-p12-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")
    const s = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(VERIFY_LAWS)}\nx := tv_mem_disjoint_rsp_sym\n`, join(dir, "tv_laws.disp"), {
        session: s,
      })
      const prov = getSessionProvenance(s).find(p => p.label.includes("verify_laws.disp"))
      expect(prov).toBeDefined()
      expect(prov!.tier).toBe("t0-root")
      expect(prov!.checkerHash).toBe(trustedKernelLocks()!.defs.check_mod)
      expect(prov!.certChain?.slice(0, 2)).toEqual([trustedEffRootHash(), prov!.checkerHash])
    } finally {
      s.dispose?.()
    }
  }, 120_000)

  it("P1.3: flywheel kernel bridge certifies `slow_rev -> rev_acc` under `t0-root` and rejects lying rewrites", () => {
    const dir = mkTmp("disp-p13-")
    const s = makeSession()
    try {
      const src = [
        `open use ${JSON.stringify(SURFACE)}`,
        `open use raw ${JSON.stringify(KERNEL_CERT)}`,
        `open use raw ${JSON.stringify(META_DRIVER)}`,
        `let ListT := List(Tree)`,
        `let lem_app_ty := Pi(ListT, {_xs} => Pi(ListT, {_ys} => ListT))`,
        `let rec my_app_raw := {xs, ys} => if (is_nil(xs)) { ys } else { cons(xs.fst, my_app_raw(xs.snd, ys)) }`,
        `let my_app := as(lem_app_ty, my_app_raw)`,
        `let lem_slow_rev_ty := Pi(ListT, {_xs} => ListT)`,
        `let rec slow_rev_raw := {xs} => if (is_nil(xs)) { nil } else { my_app(slow_rev_raw(xs.snd), cons(xs.fst, nil)) }`,
        `let slow_rev := as(lem_slow_rev_ty, slow_rev_raw)`,
        `let lem_rev_acc_fn_ty := Pi(ListT, {_xs} => Pi(ListT, {_acc} => ListT))`,
        `let rec rev_acc_raw := {xs, acc} => if (is_nil(xs)) { acc } else { rev_acc_raw(xs.snd, cons(xs.fst, acc)) }`,
        `let rev_acc := as(lem_rev_acc_fn_ty, rev_acc_raw)`,
        `let fast_rev := {xs} => rev_acc(xs, nil)`,
        // Cross-entry lemmas promoted via `check_module_eff` lemma barrier (explicit `b_as` cuts):
        `let lem_app_nil_ty := Pi(ListT, {xs} => Eq(my_app(xs, nil), xs))`,
        `let rec lem_app_nil_pf := {xs} => if (is_nil(xs)) { qed } else { seq(lem_app_nil_pf(xs.snd), qed) }`,
        `let lem_app_nil := as(lem_app_nil_ty, lem_app_nil_pf)`,
        `let lem_app_assoc_ty := Pi(ListT, {xs} => Pi(ListT, {ys} => Pi(ListT, {zs} => Eq(my_app(my_app(xs, ys), zs), my_app(xs, my_app(ys, zs))))))`,
        `let rec lem_app_assoc_pf := {xs, ys, zs} => if (is_nil(xs)) { qed } else { seq(lem_app_assoc_pf(xs.snd, ys, zs), qed) }`,
        `let lem_app_assoc := as(lem_app_assoc_ty, lem_app_assoc_pf)`,
        `let lem_rev_acc_ty := Pi(ListT, {xs} => Pi(ListT, {acc} => Eq(rev_acc(xs, acc), my_app(slow_rev(xs), acc))))`,
        `let rec lem_rev_acc_pf := {xs, acc} => if (is_nil(xs)) { qed } else { seq(lem_rev_acc_pf(xs.snd, cons(xs.fst, acc)), lem_app_assoc(slow_rev(xs.snd), cons(xs.fst, nil), acc)) }`,
        `let lem_rev_acc := as(lem_rev_acc_ty, lem_rev_acc_pf)`,
        `let lemmas := [`,
        `  pair("app_ty", pair(lem_app_ty, my_app_raw)),`,
        `  pair("slow_rev_ty", pair(lem_slow_rev_ty, slow_rev_raw)),`,
        `  pair("rev_acc_ty", pair(lem_rev_acc_fn_ty, rev_acc_raw)),`,
        `  pair("app_nil", pair(lem_app_nil_ty, lem_app_nil_pf)),`,
        `  pair("app_assoc", pair(lem_app_assoc_ty, lem_app_assoc_pf)),`,
        `  pair("rev_acc_lem", pair(lem_rev_acc_ty, lem_rev_acc_pf))`,
        `]`,
        `let main_pf := {xs} => seq(lem_rev_acc(xs, nil), lem_app_nil(slow_rev(xs)))`,
        // 1. Real algorithmic rewrite `slow_rev -> fast_rev` earns a genuine `t0-root` kernel certificate!
        `test fw_kernel_cert_equiv_1(5, 16384, lemmas, ListT, slow_rev, fast_rev, main_pf) = true`,
        // 2. Lying rewrite `slow_rev -> id` is REJECTED by pinned `check_module_eff`!
        `test fw_kernel_cert_equiv_1(5, 16384, lemmas, ListT, slow_rev, {xs} => xs, main_pf) = false`,
        // 3. `meta_extract_proof_fence` extracts optional second fence cleanly
        `let llm_reply := "\`\`\`disp\nfast_rev\n\`\`\`\n\`\`\`disp\nmain_pf\n\`\`\`\n"`,
        `test meta_extract_proof_fence(llm_reply).fst = "Some"`,
        `test meta_extract_proof_fence("\`\`\`disp\nonly_one\n\`\`\`\n").fst = "None"`,
      ].join("\n")
      const decls = parseProgram(src, join(dir, "flywheel_kcert.disp"), { session: s })
      const tests = decls.filter(d => d.kind === "Test")
      expect(tests.length).toBe(4)
      for (const t of tests) {
        expect(t.kind === "Test" && s.equal!(t.lhs, t.rhs)).toBe(true)
      }
    } finally {
      s.dispose?.()
    }
  }, 90_000)
})
