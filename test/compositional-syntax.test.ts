import { describe, it, expect } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { runFile } from "../src/run.js"
import { parseProgram } from "../src/compile.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const ROOT = resolve(__dirname, "..")
const LIB = join(ROOT, "lib")
const FRONTENDS = join(LIB, "syntax", "frontends")

function defTree(decls: ReturnType<typeof parseProgram>, name: string): Tree {
  const d = decls.find(x => x.kind === "Def" && x.name === name)
  if (!d || d.kind !== "Def") throw new Error(`missing def '${name}'`)
  return d.tree
}

describe("Compositional algebraic-effect bidirectional syntax (14 languages + 6 ParseAlg modes + full modules)", () => {
  it("runs lib/syntax/transpile.test.disp (33/33 assertions across 14 syntaxes + custom hybrid + 14-lang ring)", () => {
    const res = runFile(resolve(ROOT, "lib/syntax/transpile.test.disp"))
    expect(res.tests).toBeGreaterThanOrEqual(33)
    expect(res.failed).toEqual([])
  })

  it("runs lib/syntax/alg.test.disp (62/62 assertions across first_set, validate, parse_diag, complete_at, parse_recover, highlight, and streaming)", () => {
    const res = runFile(resolve(ROOT, "lib/syntax/alg.test.disp"))
    expect(res.tests).toBeGreaterThanOrEqual(62)
    expect(res.failed).toEqual([])
  })

  it("runs lib/syntax/module_syn.test.disp (35/35 assertions across all 13 carved full-module syntaxes)", () => {
    const res = runFile(resolve(ROOT, "lib/syntax/module_syn.test.disp"))
    expect(res.tests).toBeGreaterThanOrEqual(35)
    expect(res.failed).toEqual([])
  })

  it("authors real kernel-checked .disp modules via #syntax across carved Haskell, Rust, Python, Scheme, and Elixir frontends", () => {
    const session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
      .createSession() as unknown as Session<Tree>

    const dispDecls = parseProgram(`
      open use raw "${LIB}/prelude.disp" {}
      id := {x} => x
      inc2 := {n} => succ(succ(n))
      four := inc2(2)
    `, undefined, { session })

    const haskellDecls = parseProgram(`#syntax "${FRONTENDS}/haskell.disp"
      import raw "${LIB}/prelude.disp"
      def id = \\x -> x
      def inc2 = \\n -> succ (succ n)
      def four = inc2 2
    `, undefined, { session })

    const rustDecls = parseProgram(`#syntax "${FRONTENDS}/rust.disp"
      use raw "${LIB}/prelude.disp";
      fn id = |x| x;
      fn inc2 = |n| succ(succ(n));
      fn four = inc2(2);
    `, undefined, { session })

    const pythonDecls = parseProgram(`#syntax "${FRONTENDS}/python.disp"
      import raw "${LIB}/prelude.disp"
      def id = lambda x : x
      def inc2 = lambda n : succ(succ(n))
      def four = inc2(2)
    `, undefined, { session })

    const schemeDecls = parseProgram(`#syntax "${FRONTENDS}/scheme.disp"
      (open (use_raw "${LIB}/prelude.disp"))
      (def id (lambda (x) x))
      (def inc2 (lambda (n) (succ (succ n))))
      (def four (inc2 2))
    `, undefined, { session })

    const elixirDecls = parseProgram(`#syntax "${FRONTENDS}/elixir.disp"
      import raw "${LIB}/prelude.disp"
      def id = fn x -> x end
      def inc2 = fn n -> succ(succ(n)) end
      def four = inc2(2)
    `, undefined, { session })

    for (const name of ["id", "inc2", "four"]) {
      const ref = defTree(dispDecls, name)
      expect(session.equal!(defTree(haskellDecls, name), ref)).toBe(true)
      expect(session.equal!(defTree(rustDecls, name), ref)).toBe(true)
      expect(session.equal!(defTree(pythonDecls, name), ref)).toBe(true)
      expect(session.equal!(defTree(schemeDecls, name), ref)).toBe(true)
      expect(session.equal!(defTree(elixirDecls, name), ref)).toBe(true)
    }

    // Kernel typecheck: accept well-typed carved Rust & Haskell modules, reject ill-typed Rust module
    const dir = mkdtempSync(join(tmpdir(), "disp-mod-syn-chk-"))
    try {
      const goodRust = join(dir, "good_rust.disp")
      writeFileSync(goodRust, `#syntax "${FRONTENDS}/rust.disp"
use "${LIB}/kernel/prelude.disp";
fn id_nat : Nat -> Nat = |n| n;
`)
      const goodHaskell = join(dir, "good_hs.disp")
      writeFileSync(goodHaskell, `#syntax "${FRONTENDS}/haskell.disp"
import "${LIB}/kernel/prelude.disp"
def id_nat :: Nat -> Nat = \\n -> n
`)
      const badRust = join(dir, "bad_rust.disp")
      writeFileSync(badRust, `#syntax "${FRONTENDS}/rust.disp"
use "${LIB}/kernel/prelude.disp";
fn bad_nat : Nat -> Nat = |n| pair(n)(n);
`)
      expect(() => parseProgram(`open use "${goodRust}"\n`, join(dir, "ok1.disp"), { session })).not.toThrow()
      expect(() => parseProgram(`open use "${goodHaskell}"\n`, join(dir, "ok2.disp"), { session })).not.toThrow()
      expect(() => parseProgram(`open use "${badRust}"\n`, join(dir, "bad.disp"), { session }))
        .toThrow(/type check failed.*failing entry: bad_nat/)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180000)
})
