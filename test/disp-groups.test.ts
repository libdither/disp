import { describe, it, expect } from "vitest"
import { existsSync } from "node:fs"
import { join } from "node:path"
import {
  BASE_GROUPS,
  FILE_WEIGHTS,
  PRESHEAF_TEST_FILES,
  filterDispTestFiles,
  findDispTestFiles,
} from "./disp-groups.js"

const libDir = join(import.meta.dirname, "..", "lib")

describe("DISP_TEST_GROUP partition", () => {
  it("partitions 100% of lib/**/*.test.disp across base groups with zero omissions and zero overlaps", () => {
    const all = findDispTestFiles(libDir)
    expect(all.length).toBeGreaterThan(40)

    const seen = new Map<string, string>()
    for (const group of BASE_GROUPS) {
      const files = filterDispTestFiles(all, group)
      expect(files.length).toBeGreaterThan(0)
      for (const f of files) {
        expect(seen.has(f), `duplicate test file '${f}' in '${seen.get(f)}' and '${group}'`).toBe(false)
        seen.set(f, group)
      }
    }

    const covered = [...seen.keys()].sort()
    expect(covered).toEqual(all)
  })

  it("partitions x86 and wasm exactly into proofs + runtime sub-groups", () => {
    const all = findDispTestFiles(libDir)

    const x86All = filterDispTestFiles(all, "x86")
    const x86Proofs = filterDispTestFiles(all, "x86-proofs")
    const x86Runtime = filterDispTestFiles(all, "x86-runtime")
    expect(x86Proofs.length).toBeGreaterThan(0)
    expect(x86Runtime.length).toBeGreaterThan(0)
    expect([...x86Proofs, ...x86Runtime].sort()).toEqual(x86All)
    expect(x86Proofs.filter(f => x86Runtime.includes(f))).toEqual([])

    const wasmAll = filterDispTestFiles(all, "wasm")
    const wasmProofs = filterDispTestFiles(all, "wasm-proofs")
    const wasmRuntime = filterDispTestFiles(all, "wasm-runtime")
    expect(wasmProofs.length).toBeGreaterThan(0)
    expect(wasmRuntime.length).toBeGreaterThan(0)
    expect([...wasmProofs, ...wasmRuntime].sort()).toEqual(wasmAll)
    expect(wasmProofs.filter(f => wasmRuntime.includes(f))).toEqual([])
  })

  it("keeps explicit presheaf and weight entries in sync with files on disk", () => {
    for (const rel of PRESHEAF_TEST_FILES) {
      expect(existsSync(join(libDir, rel)), `missing presheaf test '${rel}'`).toBe(true)
    }
    for (const rel of Object.keys(FILE_WEIGHTS)) {
      expect(existsSync(join(libDir, rel)), `stale FILE_WEIGHTS entry '${rel}'`).toBe(true)
    }
  })

  it("rejects unknown DISP_TEST_GROUP names", () => {
    const all = findDispTestFiles(libDir)
    expect(() => filterDispTestFiles(all, "bogus-group")).toThrow(/Invalid DISP_TEST_GROUP/)
  })
})
