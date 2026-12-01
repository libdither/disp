import type { Tok, RecMember } from "../parse.js"
import type { LoadCategory } from "../tools/load-graph.js"

export type RuleCategory = "syntax" | "clarity" | "safety" | "types" | "style"
export type Severity = "error" | "warning"

export type TextEdit = {
  /** Inclusive 0-based char offset in `src`. */
  start: number
  /** Exclusive 0-based char offset in `src`. */
  end: number
  replacement: string
}

export type Diagnostic = {
  file: string
  line: number
  col: number
  rule: string
  category: RuleCategory
  severity: Severity
  message: string
  hint?: string
  fix?: TextEdit
}

export type ReportInput = {
  line: number
  col: number
  message: string
  hint?: string
  fix?: TextEdit
}

export type LintContext = {
  file: string
  src: string
  lines: string[]
  /** 0-based char offset of the start of each 1-based line (`lineStarts[line - 1]`). */
  lineStarts: number[]
  toks: Tok[]
  items: RecMember[]
  load: LoadCategory
  /** Convert 1-based `(line, col)` to 0-based char offset in `src`. */
  offsetOf(line: number, col: number): number
  report(input: ReportInput): void
}

export type LintRule = {
  id: string
  category: RuleCategory
  severity: Severity
  description: string
  fixable?: boolean
  check(ctx: LintContext): void
}
