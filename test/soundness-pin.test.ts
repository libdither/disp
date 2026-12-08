import { describe, it, expect } from "vitest"
import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend } from "../src/eval/registry.js"
import {
  resolvePinnedHandlerStack,
  sessionHashTree,
  trustedEffRootHash,
  trustedSeedRootHash,
} from "../src/elab/verify-cache.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"

// Pin the concrete compiled trees of the segmented verified core:
//   `core/primitives.disp` + `core/eff.disp` + `core/sym_machine.disp` + `core/kernel.disp`
// bit-for-bit against `core/kernel.lock.json`, `core/lean/KernelTree.lean`,
// and `core/rocq/KernelTree.v` — including every individual handler and composed stack.

describe("segmented algebraic-effect core soundness pin (Lean 4 + Rocq 9 + kernel.lock.json)", () => {
  it("compiled `check_module_eff`, `check_eff`, handlers (`h_fail`..`h_w`), and stacks (`H_PURE`..`H_FULL`) match kernel.lock.json and Lean/Rocq exports", () => {
    const lock = JSON.parse(readFileSync(resolve("core/kernel.lock.json"), "utf8")) as {
      schemaVersion: number
      root: string
      rootSha256: string
      handlers: Record<string, string>
      stacks: Record<string, { sha256: string; handlers: string[] }>
      defs: Record<string, string>
    }
    expect(lock.schemaVersion).toBe(2)
    expect(lock.root).toBe("check_module_eff")
    expect(trustedEffRootHash()).toBe(lock.rootSha256)
    expect(trustedSeedRootHash()).toBe(lock.rootSha256)

    const leanSrc = readFileSync(resolve("core/lean/KernelTree.lean"), "utf8")
    const rocqSrc = readFileSync(resolve("core/rocq/KernelTree.v"), "utf8")
    expect(leanSrc).toContain(`def kernelHash : String := "${lock.rootSha256}"`)
    expect(rocqSrc).toContain(`Root SHA-256: ${lock.rootSha256}`)

    const s = getBackend("eager").createSession() as Session<Tree>
    const symDecls = parseProgram(readFileSync(resolve("core/sym_machine.disp"), "utf8"), resolve("core/sym_machine.disp"), { session: s, raw: true })
    const kernDecls = parseProgram(readFileSync(resolve("core/kernel.disp"), "utf8"), resolve("core/kernel.disp"), { session: s })
    const decls = [...symDecls, ...kernDecls]
    const hashOf = (name: string): string => {
      const d = decls.find((x: any) => x.kind === "Def" && x.name === name) as { tree: Tree } | undefined
      expect(d, `missing def ${name}`).toBeDefined()
      return sessionHashTree(s, d!.tree)!
    }

    expect(hashOf("check_module_eff")).toBe(lock.rootSha256)
    expect(hashOf("check_eff")).toBe(lock.defs["check_eff"])
    expect(hashOf("b_as")).toBe(lock.defs["b_as"])
    expect(hashOf("b_as_apply")).toBe(lock.defs["b_as_apply"])

    for (const hName of ["h_fail", "h_pure", "h_pi", "h_univ", "h_ind", "h_w"]) {
      expect(hashOf(hName)).toBe(lock.handlers[hName])
    }

    for (const sName of ["H_PURE", "H_BASE", "H_IND", "H_FULL"]) {
      const h = hashOf(sName)
      expect(h).toBe(lock.stacks[sName].sha256)
      const resolved = resolvePinnedHandlerStack(h)
      expect(resolved).not.toBeNull()
      expect(resolved!.name).toBe(sName)
      expect(resolved!.handlers.map(x => x.name)).toEqual(lock.stacks[sName].handlers)
    }
  })
})
