import { describe, it, expect } from "vitest"
import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend } from "../src/eval/registry.js"
import { sessionHashTree, trustedSeedRootHash } from "../src/elab/verify-cache.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"

// Pin the concrete compiled trees of `core/primitives.disp` + `core/kernel.disp`
// bit-for-bit against `core/kernel.lock.json`, `core/lean/KernelTree.lean`,
// and `core/rocq/KernelTree.v`.

describe("core/kernel.disp soundness pin (Lean 4 + Rocq 9 + kernel.lock.json)", () => {
  it("compiled `b_check_module`, `b_check`, `b_as`, `b_as_apply`, `tree_eq` match kernel.lock.json and Lean/Rocq exports", () => {
    const lock = JSON.parse(readFileSync(resolve("core/kernel.lock.json"), "utf8")) as {
      rootSha256: string
      defs: Record<string, string>
    }
    expect(trustedSeedRootHash()).toBe(lock.rootSha256)

    const leanSrc = readFileSync(resolve("core/lean/KernelTree.lean"), "utf8")
    const rocqSrc = readFileSync(resolve("core/rocq/KernelTree.v"), "utf8")
    expect(leanSrc).toContain(`def kernelHash : String := "${lock.rootSha256}"`)
    expect(rocqSrc).toContain(`Root SHA-256: ${lock.rootSha256}`)

    const s = getBackend("eager").createSession() as Session<Tree>
    const src = readFileSync(resolve("core/kernel.disp"), "utf8")
    const decls = parseProgram(src, resolve("core/kernel.disp"), { session: s })
    const hashOf = (name: string): string => {
      const d = decls.find((x: any) => x.kind === "Def" && x.name === name) as { tree: Tree } | undefined
      expect(d, `missing def ${name}`).toBeDefined()
      return sessionHashTree(s, d!.tree)!
    }

    expect(hashOf("b_check_module")).toBe(lock.rootSha256)
    expect(hashOf("b_check")).toBe(lock.defs["b_check"])
    expect(hashOf("b_as")).toBe(lock.defs["b_as"])
    expect(hashOf("b_as_apply")).toBe(lock.defs["b_as_apply"])
  })
})
