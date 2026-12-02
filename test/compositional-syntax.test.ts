import { describe, it, expect } from "vitest"
import { resolve } from "node:path"
import { runFile } from "../src/run.js"

const ROOT = resolve(__dirname, "..")

describe("Compositional algebraic-effect bidirectional syntax (14 languages + 6 ParseAlg modes)", () => {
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
})
