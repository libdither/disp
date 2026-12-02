// Find doc annotations (`::`, never verified) in modules whose `:` annotations the
// kernel would check, so a declaration that could be checked isn't left as a doc.
//
//   npx tsx scripts/lint-doc-annotations.ts [--all] [--only checked|bootstrap|raw|root]… [--strict] [--quiet] [files…]
//
// Default: every tracked `.disp` file outside archive/, warnings for checked modules
// only, then a one-line count per load category; exits 0. `--strict` exits 1 when it
// printed a warning; a file that fails to tokenize or parse exits 2.

import { readFileSync } from "node:fs"
import { dirname, relative, resolve, sep } from "node:path"
import { fileURLToPath } from "node:url"
import { tokenize, parseItems, type Tok } from "../src/parse.js"
import { extractSyntaxHeader } from "../src/frontend/disp_hosted.js"
import { spanOf, type Span } from "../src/core/ir.js"
import { classifyDispFiles, listDispFiles, type LoadCategory } from "../src/tools/load-graph.js"

export type FindingKind = "decl" | "nested" | "record"
export type Finding = {
  file: string; line: number; col: number
  kind: FindingKind; name: string
  /** A declaration assigned through its annotation with `:=>`. */
  bound: boolean
  load: LoadCategory
}

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const OPEN = new Set(["(", "call(", "idx[", "[", "{"])
const CLOSE = new Set([")", "]", "}"])

const isPunct = (t: Tok | undefined, v: string): boolean => t?.t === "punct" && t.v === v
const before = (a: Span, b: Span): boolean => a.line < b.line || (a.line === b.line && a.col < b.col)
const within = (s: Span, item: Span): boolean =>
  !before(s, item) && (s.line < item.endLine || (s.line === item.endLine && s.col < item.endCol))

/// The name written right before `::`: `f`, `T.f`, or `(key)` for a computed braced key.
function nameBefore(toks: Tok[], k: number): string {
  const t = toks[k - 1]
  if (t?.t !== "id") return "(key)"
  const owner = toks[k - 3]
  return isPunct(toks[k - 2], ".") && owner?.t === "id" ? `${owner.v}.${t.v}` : t.v
}

/// Doc-annotation sites in one file's source; `load` is the file's category.
export function lintSource(src: string, file: string, load: LoadCategory): Finding[] {
  const hdr = extractSyntaxHeader(src)
  if (hdr && hdr.spec !== "disp") return []
  const toks = tokenize(src, file)
  const items = parseItems(src, file)
  const groups = new Map<Span, string>()
  for (const it of items) {
    const s = spanOf(it)
    if (s && !groups.has(s) && "name" in it) groups.set(s, it.name)
  }
  const spans = [...groups.keys()]
  const findings: Finding[] = []
  const reported = new Set<Span>()
  for (let k = 0; k < toks.length; k++) {
    if (!isPunct(toks[k], "::")) continue
    const at = spanOf(toks[k])!
    const item = spans.find(s => within(at, s))
    let start = 0
    if (item) while (start < k && before(spanOf(toks[start])!, item)) start++
    while (start < k && toks[start].t === "nl") start++
    const head = toks[start]
    const base = { file, line: at.line, col: at.col, load }
    if (item && head.t === "id" && head.v === "record") {
      if (!reported.has(item)) findings.push({ ...base, kind: "record", name: groups.get(item)!, bound: false })
      reported.add(item)
      continue
    }
    let depth = 0
    for (let j = start; j < k; j++) {
      const t = toks[j]
      if (t.t === "punct" && OPEN.has(t.v)) depth++
      else if (t.t === "punct" && CLOSE.has(t.v)) depth--
    }
    if (depth > 0) { findings.push({ ...base, kind: "nested", name: nameBefore(toks, k), bound: false }); continue }
    let bound = false
    for (let j = k + 1, d = 0; j < toks.length && toks[j].t !== "eof"; j++) {
      const t = toks[j]
      if (item && !within(spanOf(t)!, item)) break
      if (t.t !== "punct") continue
      if (OPEN.has(t.v)) d++
      else if (CLOSE.has(t.v)) d--
      else if (d === 0 && (t.v === ":=>" || t.v === ":=")) { bound = t.v === ":=>"; break }
    }
    findings.push({ ...base, kind: "decl", name: nameBefore(toks, k), bound })
  }
  return findings
}

/// Doc-annotation sites in `files`, each tagged with how the rest of `repoRoot` loads it.
/// Throws `<file>: <message>` on a tokenize or parse error.
export function lint(files: string[], repoRoot: string = REPO_ROOT): Finding[] {
  const root = resolve(repoRoot)
  const relOf = (f: string) => {
    const r = relative(root, resolve(root, f))
    return r.startsWith("..") ? resolve(root, f) : r.split(sep).join("/")
  }
  const targets = files.map(relOf)
  const loads = classifyDispFiles(root, [...new Set([...listDispFiles(root), ...targets])])
  return targets.flatMap(f => {
    try {
      return lintSource(readFileSync(resolve(root, f), "utf8"), f, loads.get(f) ?? "root")
    } catch (e) {
      throw new Error(`${f}: ${e instanceof Error ? e.message : String(e)}`)
    }
  })
}

/// One GCC-style warning line.
export function format(f: Finding): string {
  const what = f.kind === "record" ? `record '${f.name}'`
    : f.kind === "nested" ? `nested field '${f.name}'`
    : `declaration '${f.name}'${f.bound ? " (bound with ':=>')" : ""}`
  return `${f.file}:${f.line}:${f.col}: warning: doc annotation '::' on ${what} [${f.load}]`
}

function main(argv: string[]): number {
  const only = new Set<LoadCategory>()
  let all = false, strict = false, quiet = false
  const files: string[] = []
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i]
    if (a === "--all") all = true
    else if (a === "--strict") strict = true
    else if (a === "--quiet") quiet = true
    else if (a === "--only") {
      const c = argv[++i]
      if (c !== "checked" && c !== "bootstrap" && c !== "raw" && c !== "root") { console.error(`--only takes checked, bootstrap, raw or root (got ${c ?? "nothing"})`); return 2 }
      only.add(c)
    } else if (a.startsWith("--")) { console.error(`unknown option ${a}`); return 2 }
    else files.push(resolve(process.cwd(), a))
  }
  const shown: Set<LoadCategory> = all ? new Set(["checked", "bootstrap", "raw", "root"]) : only.size > 0 ? only : new Set(["checked"])
  const scanned = files.length > 0 ? files : listDispFiles(REPO_ROOT)
  let findings: Finding[]
  try {
    findings = lint(scanned)
  } catch (e) {
    console.error(`error: ${e instanceof Error ? e.message : String(e)}`)
    return 2
  }
  const printed = findings.filter(f => shown.has(f.load))
  for (const f of printed) console.log(format(f))
  if (!quiet) {
    const n = (c: LoadCategory) => findings.filter(f => f.load === c).length
    console.log(`doc annotations: ${n("checked")} in checked modules, ${n("bootstrap")} in bootstrap modules, ${n("raw")} in raw modules, ${n("root")} in root files (${scanned.length} files)`)
  }
  return strict && printed.length > 0 ? 1 : 0
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) process.exitCode = main(process.argv.slice(2))
