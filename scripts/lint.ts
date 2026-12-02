// Unified Disp readability & correctness linter.
//
//   npx tsx scripts/lint.ts [--strict] [--fix] [--all] [--errors-only]
//                           [--summary] [--quiet] [--list-rules]
//                           [--rule <id>]… [--category <cat>]… [files…]
//
// Default scope: tracked `.disp` files in `lib/`, `examples/`, and `bench/`.
// Use `--all` to scan every tracked `.disp` file outside `archive/`.
// Suppress intentional exceptions inline with:
//   // lint-allow(rule-id)
//   // lint-allow-file(rule-id)

import { statSync } from "node:fs"
import { dirname, relative, resolve, sep } from "node:path"
import { fileURLToPath } from "node:url"
import {
  ALL_RULES,
  defaultLintFiles,
  expandRuleName,
  formatDiagnostic,
  lintFiles,
  RULE_GROUPS,
  RULE_MAP,
  type RuleCategory,
} from "../src/lint/index.js"
import { listDispFiles } from "../src/tools/load-graph.js"

const REPO_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const VALID_CATEGORIES = new Set<RuleCategory>(["syntax", "clarity", "safety", "types", "style"])

function main(argv: string[]): number {
  let strict = false
  let fix = false
  let all = false
  let errorsOnly = false
  let summary = false
  let quiet = false
  let listRules = false
  const rules = new Set<string>()
  const categories = new Set<RuleCategory>()
  const files: string[] = []

  for (let i = 0; i < argv.length; i++) {
    const a = argv[i]
    if (a === "--strict") strict = true
    else if (a === "--fix") fix = true
    else if (a === "--all") all = true
    else if (a === "--errors-only") errorsOnly = true
    else if (a === "--summary") summary = true
    else if (a === "--quiet") quiet = true
    else if (a === "--list-rules") listRules = true
    else if (a === "--rule") {
      const r = argv[++i]
      const expanded = r ? expandRuleName(r) : []
      if (!r || !expanded.every(id => RULE_MAP.has(id))) {
        console.error(`unknown rule or group '${r ?? ""}' (run --list-rules to see all rules)`)
        return 2
      }
      for (const id of expanded) rules.add(id)
    } else if (a === "--category") {
      const c = argv[++i] as RuleCategory
      if (!c || !VALID_CATEGORIES.has(c)) {
        console.error(`--category takes syntax, clarity, safety, types, or style (got '${c ?? ""}')`)
        return 2
      }
      categories.add(c)
    } else if (a.startsWith("--")) {
      console.error(`unknown option ${a}`)
      return 2
    } else {
      files.push(resolve(process.cwd(), a))
    }
  }

  if (listRules) {
    for (const r of ALL_RULES) {
      const tag = `${r.severity.padEnd(7)} ${r.category.padEnd(7)} ${r.fixable ? "[fix]" : "     "}`
      console.log(`${r.id.padEnd(28)} ${tag}  ${r.description}`)
    }
    console.log("\nRule groups (usable in --rule and lint-allow(...)):")
    for (const [grp, members] of Object.entries(RULE_GROUPS)) {
      console.log(`  ${grp.padEnd(26)} ${members.join(", ")}`)
    }
    return 0
  }

  const expandPaths = (inputs: string[]): string[] => {
    const allTracked = listDispFiles(REPO_ROOT)
    const out: string[] = []
    for (const p of inputs) {
      let isDir = false
      try { isDir = statSync(p).isDirectory() } catch {}
      if (isDir) {
        const rel = relative(REPO_ROOT, p).split(sep).join("/").replace(/\/+$/, "")
        const prefix = rel ? `${rel}/` : ""
        out.push(...allTracked.filter(f => f.startsWith(prefix)))
      } else {
        out.push(p)
      }
    }
    return out
  }

  const targets = files.length > 0 ? expandPaths(files) : (all ? listDispFiles(REPO_ROOT) : defaultLintFiles(REPO_ROOT))
  let res
  try {
    res = lintFiles(targets, REPO_ROOT, {
      rules: rules.size > 0 ? rules : undefined,
      categories: categories.size > 0 ? categories : undefined,
      minSeverity: errorsOnly ? "error" : undefined,
      fix,
    })
  } catch (e) {
    console.error(`error: ${e instanceof Error ? e.message : String(e)}`)
    return 2
  }

  const { diagnostics, fixedFiles, totalFixes } = res
  if (!summary && !quiet) {
    for (const d of diagnostics) console.log(formatDiagnostic(d))
  }

  const errors = diagnostics.filter(d => d.severity === "error")
  const warnings = diagnostics.filter(d => d.severity === "warning")

  if (summary) {
    const byRule = new Map<string, number>()
    for (const d of diagnostics) byRule.set(d.rule, (byRule.get(d.rule) ?? 0) + 1)
    const sorted = [...byRule.entries()].sort((a, b) => b[1] - a[1])
    for (const [ruleId, count] of sorted) {
      const r = RULE_MAP.get(ruleId)!
      console.log(`${String(count).padStart(5)}  ${r.severity.padEnd(7)}  ${ruleId.padEnd(28)}  ${r.fixable ? "[fix]" : ""}`)
    }
  }

  if (!quiet) {
    const fixNote = fix ? `, fixed ${totalFixes} in ${fixedFiles} files` : ""
    console.log(`disp lint: ${errors.length} errors, ${warnings.length} warnings (${targets.length} files${fixNote})`)
  }

  if (strict) return errors.length > 0 ? 1 : 0
  return 0
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  process.exitCode = main(process.argv.slice(2))
}
