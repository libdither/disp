// Which `.disp` files the kernel checks: a file reached only by plain `use` is
// `checked`, one reached by both `use raw` and plain `use` is `bootstrap`
// (double-imported), one reached only by `use raw` is `raw`, and one nothing
// `use`s is a `root` (run directly, annotations never verified).

import { execFileSync } from "node:child_process"
import { readdirSync, readFileSync } from "node:fs"
import { dirname, join, relative, resolve, sep } from "node:path"
import { tokenize } from "../parse.js"

export type LoadCategory = "checked" | "bootstrap" | "raw" | "root"
export type UseEdge = { from: string; to: string; raw: boolean; line?: number }

/// Repo-relative `/`-separated path.
const rel = (repoRoot: string, abs: string): string => relative(repoRoot, abs).split(sep).join("/")

const outsideArchive = (f: string): boolean => !f.startsWith("archive/")

/// Every `.disp` file outside `archive/`: tracked ones when `repoRoot` is a git checkout, else a directory walk.
export function listDispFiles(repoRoot: string): string[] {
  try {
    const out = execFileSync("git", ["ls-files", "-z", "--", "*.disp"], { cwd: repoRoot, encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] })
    return out.split("\0").filter(f => f.length > 0 && outsideArchive(f)).sort()
  } catch {
    const found: string[] = []
    const walk = (dir: string) => {
      for (const e of readdirSync(dir, { withFileTypes: true })) {
        if (e.name.startsWith(".") || e.name === "node_modules") continue
        const p = join(dir, e.name)
        if (e.isDirectory()) walk(p)
        else if (e.name.endsWith(".disp")) found.push(rel(repoRoot, p))
      }
    }
    walk(repoRoot)
    return found.filter(outsideArchive).sort()
  }
}

/// The `use "path"` / `use raw "path"` edges in one file, read from its tokens (comments and strings never count).
export function useEdges(repoRoot: string, file: string, src?: string): UseEdge[] {
  const abs = resolve(repoRoot, file)
  const toks = tokenize(src ?? readFileSync(abs, "utf8"))
  const edges: UseEdge[] = []
  for (let i = 0; i < toks.length; i++) {
    const t = toks[i]
    if (t.t !== "kw" || t.v !== "use") continue
    const next = toks[i + 1]
    const raw = next?.t === "id" && next.v === "raw"
    const path = toks[i + (raw ? 2 : 1)]
    if (path?.t !== "str") continue
    edges.push({ from: rel(repoRoot, abs), to: rel(repoRoot, resolve(dirname(abs), path.v)), raw, line: t.line })
  }
  return edges
}

/// Classify `files` (default: every `.disp` file outside `archive/`) by how the others load them.
/// A file that fails to tokenize contributes no edges; the caller reports the error when it reads it.
export function classifyDispFiles(repoRoot: string, files?: string[]): Map<string, LoadCategory> {
  const root = resolve(repoRoot)
  const list = (files ?? listDispFiles(root)).map(f => rel(root, resolve(root, f)))
  const checked = new Set<string>(), raw = new Set<string>()
  for (const f of list) {
    let edges: UseEdge[]
    try { edges = useEdges(root, f) } catch { continue }
    for (const e of edges) (e.raw ? raw : checked).add(e.to)
  }
  return new Map(list.map(f => [
    f,
    checked.has(f) && raw.has(f) ? "bootstrap"
      : checked.has(f) ? "checked"
      : raw.has(f) ? "raw"
      : "root",
  ]))
}
