// Parse inline lint opt-out comments:
//   // lint-allow(rule-a, rule-b)        suppresses on this line or the next line
//   // lint-allow(unused)                suppresses an entire rule group (like Rust's #[allow(unused)])
//   // lint-allow(*)                     suppresses all rules on this line or the next line
//   // lint-allow-file(rule-a, rule-b)   suppresses across the whole file
//   // lint-allow-file(*)                suppresses all rules across the whole file

export const RULE_GROUPS: Readonly<Record<string, readonly string[]>> = {
  unused: ["no-unused-binding", "no-unused-field"],
}

/// Expand a rule or group name (e.g. `unused`) into its concrete rule IDs.
export function expandRuleName(name: string): readonly string[] {
  return RULE_GROUPS[name] ?? [name]
}

export type SuppressionMap = {
  fileRules: Set<string>
  lineRules: Map<number, Set<string>>
}

const FILE_RE = /\/\/\s*lint-allow-file\(\s*([^)]+?)\s*\)/
const LINE_RE = /\/\/\s*lint-allow\(\s*([^)]+?)\s*\)/

const splitRules = (raw: string): string[] =>
  raw.split(",").map(s => s.trim()).filter(Boolean).flatMap(expandRuleName)

/// Scan source lines for `lint-allow(...)` and `lint-allow-file(...)` directives.
export function parseSuppressions(lines: string[]): SuppressionMap {
  const fileRules = new Set<string>()
  const lineRules = new Map<number, Set<string>>()

  const addLine = (lineNo: number, rules: string[]) => {
    let s = lineRules.get(lineNo)
    if (!s) { s = new Set(); lineRules.set(lineNo, s) }
    for (const r of rules) s.add(r)
  }

  for (let i = 0; i < lines.length; i++) {
    const ln = lines[i]
    const lineNo = i + 1
    const fm = FILE_RE.exec(ln)
    if (fm) {
      for (const r of splitRules(fm[1])) fileRules.add(r)
    }
    const lm = LINE_RE.exec(ln)
    if (lm) {
      const rules = splitRules(lm[1])
      addLine(lineNo, rules)
      // If the directive is on a comment-only line, it applies to the next non-blank line too.
      const before = ln.slice(0, lm.index).trim()
      if (before.length === 0) {
        let next = i + 1
        while (next < lines.length && lines[next].trim().length === 0) next++
        if (next < lines.length) addLine(next + 1, rules)
      }
    }
  }
  return { fileRules, lineRules }
}

/// True when `rule` is suppressed at 1-based `line`.
export function isSuppressed(map: SuppressionMap, rule: string, line: number): boolean {
  if (map.fileRules.has("*") || map.fileRules.has(rule)) return true
  const s = map.lineRules.get(line)
  return s !== undefined && (s.has("*") || s.has(rule))
}
