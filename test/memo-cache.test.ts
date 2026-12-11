import { describe, it, expect, afterEach } from "vitest"
import { existsSync, mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join } from "node:path"
import { findMainCheckoutRoot } from "../src/eval/worktree.js"
import { findMemoSnapshots, loadMemoCache, saveMemoCache } from "../src/eval/memo-cache.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

afterEach(() => {
  delete process.env.DISP_MEMO_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("worktree and memo-cache helpers", () => {
  it("detects a linked git worktree's main checkout via .git + commondir", () => {
    const base = mkTmp("disp-wt-")
    const main = join(base, "main")
    const wt = join(base, "wt")
    const wtGit = join(main, ".git", "worktrees", "wt")
    mkdirSync(wtGit, { recursive: true })
    mkdirSync(wt, { recursive: true })
    writeFileSync(join(wtGit, "commondir"), "../..\n")
    writeFileSync(join(wt, ".git"), `gitdir: ${wtGit}\n`)

    expect(findMainCheckoutRoot(wt)).toBe(main)
    expect(findMainCheckoutRoot(main)).toBeNull()
  })

  it("orders local snapshots ahead of main-checkout fallback and respects exactName", () => {
    const base = mkTmp("disp-cache-order-")
    const main = join(base, "main")
    const wt = join(base, "wt")
    const wtGit = join(main, ".git", "worktrees", "wt")
    mkdirSync(wtGit, { recursive: true })
    mkdirSync(join(main, ".disp-test-cache"), { recursive: true })
    mkdirSync(join(wt, ".disp-test-cache"), { recursive: true })
    writeFileSync(join(wtGit, "commondir"), "../..\n")
    writeFileSync(join(wt, ".git"), `gitdir: ${wtGit}\n`)

    const mainShard = join(main, ".disp-test-cache", "memo-1of1.bin")
    const mainArchive = join(main, ".disp-test-cache", "memo-archive.bin")
    const wtShard = join(wt, ".disp-test-cache", "memo-1of3.bin")
    writeFileSync(mainShard, "m1")
    writeFileSync(mainArchive, "ma")
    writeFileSync(wtShard, "w1")

    expect(findMemoSnapshots({ root: wt, preferredName: "memo-1of3.bin" })).toEqual([wtShard, mainShard])
    expect(findMemoSnapshots({ root: wt, exactName: "memo-archive.bin" })).toEqual([mainArchive])
  })

  it.skipIf(!wasmEvalAvailable())("atomically saves and reloads a native reduction snapshot without leaving staging files", () => {
    const cacheDir = mkTmp("disp-snap-")
    const prevMemoCache = process.env.DISP_MEMO_CACHE
    delete process.env.DISP_MEMO_CACHE
    process.env.DISP_MEMO_CACHE_DIR = cacheDir
    const target = join(cacheDir, "memo-unit.bin")

    try {
      const s1 = wasmEvalBackend.createSession()
      try {
        s1.recordCosts?.()
        const id = s1.loadTernary("21100")
        expect(s1.dumpTernary(s1.apply(id, s1.leaf()))).toBe("0")
        const saved = saveMemoCache(s1, target, 0)
        expect(saved.outcome).toBe(1)
        expect(existsSync(target)).toBe(true)
        expect(readdirSync(cacheDir)).toEqual(["memo-unit.bin"])
      } finally {
        s1.dispose()
      }

      const s2 = wasmEvalBackend.createSession()
      try {
        const loaded = loadMemoCache(s2, { exactName: "memo-unit.bin" })
        expect(loaded.loaded).toBe(true)
        expect(loaded.path).toBe(target)
      } finally {
        s2.dispose()
      }
    } finally {
      if (prevMemoCache === undefined) delete process.env.DISP_MEMO_CACHE
      else process.env.DISP_MEMO_CACHE = prevMemoCache
    }
  })
})
