// Stage 2 end-to-end tests: `#syntax "<path>"` headers selecting Disp-written
// frontends (`lib/syntax/sexp.disp` and `lib/syntax/ml.disp`) running inside the
// tree-calculus evaluator, with full cross-syntax imports, kernel verification,
// guard protocol, and exact `file:line:col` span attribution.

import { describe, it, expect } from "vitest"
import { mkdtempSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import { parseProgram, extractSyntaxHeader } from "../src/compile.js"
import { runFile } from "../src/run.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const ROOT = process.cwd()
const LIB = join(ROOT, "lib")
const session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
  .createSession() as unknown as Session<Tree>

function defTree(decls: ReturnType<typeof parseProgram>, name: string): Tree {
  const d = decls.find(x => x.kind === "Def" && x.name === name)
  if (!d || d.kind !== "Def") throw new Error(`missing def '${name}'`)
  return d.tree
}

describe("Stage 2: #syntax headers & Disp-hosted frontends", () => {
  it("extracts #syntax header while preserving 1-based line numbers", () => {
    const h = extractSyntaxHeader('\n#syntax "lib/syntax/ml.disp"\ndef x = t\n')
    expect(h?.spec).toBe("lib/syntax/ml.disp")
    expect(h?.body).toBe("\n\ndef x = t\n")
    expect(extractSyntaxHeader("x := t\n")).toBeNull()
  })

  it("produces hash-cons-identical trees across Disp, Disp-hosted S-expr, and Disp-hosted ML", () => {
    const dispDecls = parseProgram(`
      open use raw "${LIB}/prelude.disp" {}
      id := {x} => x
      add := fix({self, a, b} => if (is_zero(a)) { b } else { succ(self(nat_pred(a), b)) })
      five := add(2, 3)
    `, undefined, { session })

    const sexpDecls = parseProgram(`#syntax "${LIB}/syntax/sexp.disp"
      (open (use-raw "${LIB}/prelude.disp" ()))
      (def id (lam (x) x))
      (def add (fix (lam (self a b) (if (is_zero a) b (succ (self (nat_pred a) b))))))
      (def five (add 2 3))
    `, undefined, { session })

    const mlDecls = parseProgram(`#syntax "${LIB}/syntax/ml.disp"
      open raw "${LIB}/prelude.disp"
      def id = \\x -> x
      def add = fix (\\self a b -> if is_zero a then b else succ (self (nat_pred a) b))
      def five = 3 |> add 2
    `, undefined, { session })

    for (const name of ["id", "add", "five"]) {
      const ref = defTree(dispDecls, name)
      expect(session.equal!(defTree(sexpDecls, name), ref)).toBe(true)
      expect(session.equal!(defTree(mlDecls, name), ref)).toBe(true)
    }
  }, 120000)

  it("runs the 3-syntax cross-importing demo (Disp + S-expr + ML) via runFile with zero flags", () => {
    const res = runFile(join(ROOT, "examples/stage2-syntax/demo_ml.disp"), { session })
    expect(res.failed).toEqual([])
    expect(res.tests).toBe(5)
    expect(res.passed).toBe(5)
  }, 180000)

  it("rejects ill-typed exports in Disp-hosted S-expr and ML modules via lib/kernel check_module", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-stage2-chk-"))
    const badSexp = join(dir, "bad_sexp.disp")
    writeFileSync(badSexp, `#syntax "${LIB}/syntax/sexp.disp"
(open (use "${LIB}/kernel/prelude.disp"))
(def bad_fn : (arrow Nat Nat) (lam (n) (pair n n)))
`)
    const badMl = join(dir, "bad_ml.disp")
    writeFileSync(badMl, `#syntax "${LIB}/syntax/ml.disp"
open "${LIB}/kernel/prelude.disp"
def bad_fn : Nat -> Nat = \\n -> pair n n
`)
    expect(() => parseProgram(`open use "${badSexp}"\n`, join(dir, "r1.disp"), { session }))
      .toThrow(/type check failed.*failing entry: bad_fn/)
    expect(() => parseProgram(`open use "${badMl}"\n`, join(dir, "r2.disp"), { session }))
      .toThrow(/type check failed.*failing entry: bad_fn/)
  }, 180000)

  it("reports exact file:line:col spans from Disp-hosted parsers (counting the #syntax line)", () => {
    expect(() => parseProgram(`#syntax "${LIB}/syntax/sexp.disp"
(def a t)
(def b (lam (x) (ghost x)))
`, "s2_err.disp", { session })).toThrow(/unresolved free variable ghost at .*s2_err\.disp:3:18/)

    expect(() => parseProgram(`#syntax "${LIB}/syntax/ml.disp"
def a = t
def b = \\x -> ghost x
`, "ml_err.disp", { session })).toThrow(/unresolved free variable ghost at .*ml_err\.disp:3:15/)
  }, 120000)
})
