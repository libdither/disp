import { readFileSync, writeFileSync } from "node:fs"
import { relative, resolve, sep } from "node:path"
import { parseItems, tokenize } from "../parse.js"
import { extractSyntaxHeader } from "../frontend/disp_hosted.js"
import { classifyDispFiles, listDispFiles, type LoadCategory } from "../tools/load-graph.js"
import { clarityRules } from "./rules/clarity.js"
import { safetyRules } from "./rules/safety.js"
import { styleRules } from "./rules/style.js"
import { syntaxRules } from "./rules/syntax.js"
import { typeRules } from "./rules/types.js"
import { isSuppressed, parseSuppressions } from "./suppress.js"
import type { Diagnostic, LintContext, LintRule, RepoUsedFields, RuleCategory, Severity, TextEdit } from "./types.js"
import { walkAst } from "./util.js"

export * from "./types.js"
export * from "./suppress.js"

export const ALL_RULES: LintRule[] = [
  ...syntaxRules,
  ...clarityRules,
  ...safetyRules,
  ...typeRules,
  ...styleRules,
]

export const RULE_MAP = new Map<string, LintRule>(ALL_RULES.map(r => [r.id, r]))

export type LintOptions = {
  rules?: Set<string>
  categories?: Set<RuleCategory>
  minSeverity?: Severity
  includeWarnings?: boolean
  repoUsedFields?: RepoUsedFields
}

const isPascalTypeName = (s: string): boolean => /^[A-Z][A-Za-z0-9]*$/.test(s) && /[a-z]/.test(s)

/// Collect all field projections (`.f`, `Type.f`) across AST items (skipping generated record accessors).
export function collectProjectedFields(items: readonly unknown[], into?: { instance: Set<string>; qualified: Set<string> }): { instance: Set<string>; qualified: Set<string> } {
  const out = into ?? { instance: new Set<string>(), qualified: new Set<string>() }
  for (const it of items) {
    const obj = it as { tag?: string; recordField?: { generated?: boolean } }
    if (obj.tag === "field" && obj.recordField?.generated) continue
    walkAst(it, n => {
      if (n.tag !== "proj") return
      if (n.target.tag === "var" && isPascalTypeName(n.target.name)) {
        out.qualified.add(`${n.target.name}.${n.field}`)
      } else {
        out.instance.add(n.field)
      }
    })
  }
  return out
}

/// Default repo files under strict lint: `lib/`, `examples/`, and `bench/`.
export function defaultLintFiles(repoRoot: string): string[] {
  return listDispFiles(repoRoot).filter(
    f => f.startsWith("lib/") || f.startsWith("examples/") || f.startsWith("bench/"),
  )
}

function buildLineStarts(src: string): number[] {
  const starts = [0]
  for (let i = 0; i < src.length; i++) {
    if (src[i] === "\n") starts.push(i + 1)
  }
  return starts
}

/// Run enabled lint rules on a single source string.
export function lintSource(
  src: string,
  file: string,
  load: LoadCategory = "root",
  opts: LintOptions = {},
): Diagnostic[] {
  const hdr = extractSyntaxHeader(src)
  if (hdr && hdr.spec !== "disp") return []
  const lines = src.split("\n")
  const lineStarts = buildLineStarts(src)
  const toks = tokenize(src, file)
  const items = parseItems(src, file)
  const suppressions = parseSuppressions(lines)
  const diagnostics: Diagnostic[] = []

  const activeRules = ALL_RULES.filter(r => {
    if (opts.rules && opts.rules.size > 0 && !opts.rules.has(r.id)) return false
    if (opts.categories && opts.categories.size > 0 && !opts.categories.has(r.category)) return false
    if (opts.minSeverity === "error" && r.severity !== "error") return false
    return true
  })

  const offsetOf = (line: number, col: number): number =>
    (lineStarts[line - 1] ?? src.length) + (col - 1)

  for (const rule of activeRules) {
    const ctx: LintContext = {
      file,
      src,
      lines,
      lineStarts,
      toks,
      items,
      load,
      repoUsedFields: opts.repoUsedFields,
      offsetOf,
      report(input) {
        if (isSuppressed(suppressions, rule.id, input.line)) return
        diagnostics.push({
          file,
          line: input.line,
          col: input.col,
          rule: rule.id,
          category: rule.category,
          severity: rule.severity,
          message: input.message,
          hint: input.hint,
          fix: input.fix,
        })
      },
    }
    rule.check(ctx)
  }

  diagnostics.sort((a, b) => a.line - b.line || a.col - b.col || a.rule.localeCompare(b.rule))
  return diagnostics
}

/// Apply all non-overlapping `TextEdit` fixes to `src`, returning `{ output, applied }`.
export function applyFixesOnce(src: string, diagnostics: Diagnostic[]): { output: string; applied: number } {
  const edits: TextEdit[] = diagnostics
    .map(d => d.fix)
    .filter((f): f is TextEdit => f !== undefined && f.start >= 0 && f.end >= f.start && f.end <= src.length)
    .sort((a, b) => a.start - b.start || b.end - a.end)

  if (edits.length === 0) return { output: src, applied: 0 }

  // Select non-overlapping edits greedily left-to-right.
  const chosen: TextEdit[] = []
  let lastEnd = -1
  for (const e of edits) {
    if (e.start >= lastEnd) {
      chosen.push(e)
      lastEnd = e.end
    }
  }
  if (chosen.length === 0) return { output: src, applied: 0 }

  let out = ""
  let cursor = 0
  for (const e of chosen) {
    out += src.slice(cursor, e.start) + e.replacement
    cursor = e.end
  }
  out += src.slice(cursor)
  return { output: out, applied: chosen.length }
}

/// Iteratively apply autofixes up to `maxPasses` (for nested fixes like `((a) && ((b) && (c)))`).
export function fixSource(
  src: string,
  file: string,
  load: LoadCategory = "root",
  opts: LintOptions = {},
  maxPasses = 6,
): { output: string; totalApplied: number; remaining: Diagnostic[] } {
  let cur = src
  let totalApplied = 0
  for (let pass = 0; pass < maxPasses; pass++) {
    const diags = lintSource(cur, file, load, opts)
    const { output, applied } = applyFixesOnce(cur, diags)
    if (applied === 0 || output === cur) {
      return { output: cur, totalApplied, remaining: diags }
    }
    cur = output
    totalApplied += applied
  }
  return { output: cur, totalApplied, remaining: lintSource(cur, file, load, opts) }
}

/// Lint a set of files relative to `repoRoot`.
export function lintFiles(
  files: string[],
  repoRoot: string,
  opts: LintOptions & { fix?: boolean } = {},
): { diagnostics: Diagnostic[]; fixedFiles: number; totalFixes: number } {
  const root = resolve(repoRoot)
  const relOf = (f: string) => {
    const r = relative(root, resolve(root, f))
    return r.startsWith("..") ? resolve(root, f) : r.split(sep).join("/")
  }
  const targets = files.map(relOf)
  const allRepoFiles = [...new Set([...listDispFiles(root), ...targets])]
  const loads = classifyDispFiles(root, allRepoFiles)

  // Collect cross-file field accesses once so `no-unused-field` sees usages in importing modules.
  const repoUsedFields = opts.repoUsedFields ?? (() => {
    const acc = { instance: new Set<string>(), qualified: new Set<string>() }
    for (const f of allRepoFiles) {
      try {
        const s = readFileSync(resolve(root, f), "utf8")
        collectProjectedFields(parseItems(s, f), acc)
      } catch {}
    }
    return acc
  })()
  const runOpts = { ...opts, repoUsedFields }

  const diagnostics: Diagnostic[] = []
  let fixedFiles = 0
  let totalFixes = 0

  for (const f of targets) {
    const abs = resolve(root, f)
    const load = loads.get(f) ?? "root"
    const src = readFileSync(abs, "utf8")
    try {
      if (opts.fix) {
        const res = fixSource(src, f, load, runOpts)
        if (res.totalApplied > 0 && res.output !== src) {
          writeFileSync(abs, res.output, "utf8")
          fixedFiles++
          totalFixes += res.totalApplied
        }
        diagnostics.push(...res.remaining)
      } else {
        diagnostics.push(...lintSource(src, f, load, runOpts))
      }
    } catch (e) {
      throw new Error(`${f}: ${e instanceof Error ? e.message : String(e)}`)
    }
  }

  return { diagnostics, fixedFiles, totalFixes }
}

/// Format one diagnostic GCC-style.
export function formatDiagnostic(d: Diagnostic): string {
  const hint = d.hint ? ` (try: ${d.hint})` : ""
  return `${d.file}:${d.line}:${d.col}: ${d.severity}[${d.rule}]: ${d.message}${hint}`
}
