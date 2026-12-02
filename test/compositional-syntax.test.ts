import { describe, it, expect } from "vitest"
import { resolve } from "node:path"
import { runFile } from "../src/run.js"

const ROOT = resolve(__dirname, "..")

describe("Compositional algebraic-effect bidirectional syntax (14 languages)", () => {
  it("runs lib/syntax/transpile.test.disp (33/33 assertions across 14 syntaxes + custom hybrid + 14-lang ring)", () => {
    const res = runFile(resolve(ROOT, "lib/syntax/transpile.test.disp"))
    expect(res.tests).toBeGreaterThanOrEqual(33)
    expect(res.failed).toEqual([])
  })
})
