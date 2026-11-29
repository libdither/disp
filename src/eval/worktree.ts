// Git worktree helpers: resolve repo-root paths and fall back to the main checkout
// for gitignored local build artifacts and caches (e.g. `rust_eager.node`, `.disp-test-cache`).

import { existsSync, readFileSync, statSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..", "..")
const mainRootCache = new Map<string, string | null>()

/// Repository root directory (parent of `src/`).
export function repoRoot(): string {
  return REPO_ROOT
}

/// If `root` is a linked git worktree (`.git` is a `gitdir:` file), return the main checkout's
/// root directory; otherwise return `null`. Pure fs lookup (no git subprocess), memoized.
export function findMainCheckoutRoot(root = REPO_ROOT): string | null {
  const abs = resolve(root)
  if (mainRootCache.has(abs)) return mainRootCache.get(abs)!
  let result: string | null = null
  try {
    const dotGit = join(abs, ".git")
    if (existsSync(dotGit) && statSync(dotGit).isFile()) {
      const text = readFileSync(dotGit, "utf8")
      const m = text.match(/^gitdir:\s*(.+)$/m)
      if (m) {
        const gitDir = resolve(abs, m[1].trim())
        const commonFile = join(gitDir, "commondir")
        const commonGitDir = existsSync(commonFile)
          ? resolve(gitDir, readFileSync(commonFile, "utf8").trim())
          : resolve(gitDir, "..", "..")
        const candidate = dirname(commonGitDir)
        if (candidate !== abs && existsSync(candidate)) result = candidate
      }
    }
  } catch {
    result = null
  }
  mainRootCache.set(abs, result)
  return result
}

/// Resolve a repo-relative build artifact: explicit `envOverride` wins, then local checkout,
/// then the main checkout when running inside a git worktree.
export function resolveRepoArtifact(relPath: string, envOverride?: string): string {
  if (envOverride) return envOverride
  const local = join(REPO_ROOT, relPath)
  if (existsSync(local)) return local
  const main = findMainCheckoutRoot(REPO_ROOT)
  if (main) {
    const fallback = join(main, relPath)
    if (existsSync(fallback)) return fallback
  }
  return local
}
