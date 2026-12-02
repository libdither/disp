// Layer 4 & 5: Factored Syntax Configuration Space, Presets (Haskell, Python,
// Rust, Lisp, ML, Postfix, Disp), Ambiguity Checker, and Lattice Meet Inspector.

import { PRIM, type Hash } from "./core_store.js"

export type GrammarFamily = "pratt" | "sexp" | "postfix"

export interface InfixOp {
  symbol: string
  hash: Hash
  prec: number
  assoc: "left" | "right"
}

export type CallStyle = "juxt" | "paren_comma"
export type BlockStyle = "expr" | "braces" | "indent"
export type IfStyle = "if_then_else" | "if_brace_else" | "py_if"
export type LambdaStyleId = "backslash_arrow" | "fun_arrow" | "pipe_bar" | "py_lambda" | "disp_brace"
export type DefStyleId = "haskell_sig" | "ml_let" | "rust_fn" | "python_def" | "disp_colon"
export type RecordStyleId = "brace_eq" | "brace_colon" | "disp_walrus"

export interface PrattOptions {
  callStyle: CallStyle
  blockStyle: BlockStyle
  ifStyle: IfStyle
  lambdaStyle: LambdaStyleId
  defStyle: DefStyleId
  recordStyle: RecordStyleId
  /// Optional pipe operator (`|>`): desugars `x |> f` <-> `f(x)` with identical Core IR!
  pipeOp: string | null
  /// Automatically render chains of >= N unary calls using `pipeOp` (0 = only when hinted/off).
  autoPipeMinDepth: number
  /// Use infix operators (`+`, `-`, `*`, `==`, `<`) instead of prefix calls.
  useInfixOps: boolean
  infixOps: InfixOp[]
}

export interface SexpOptions {
  openParen: "(" | "["
  closeParen: ")" | "]"
  defKw: string
  lamKw: string
  letKw: string
  ifKw: string
  piKw: string
  arrowKw: string
  recKw: string
  listKw: string
  useOperatorAliases: boolean
}

export interface PostfixOptions {
  defOpen: string
  defClose: string
  quoteOpen: "[" | "{"
  quoteClose: "]" | "}"
  ifWord: string
  letArrow: string
  useOperatorAliases: boolean
}

export interface SyntaxConfig {
  id: string
  label: string
  tagline: string
  family: GrammarFamily
  lineComment: string
  allowHyphenIdent: boolean
  defaultNamingId: string
  pratt: PrattOptions
  sexp: SexpOptions
  postfix: PostfixOptions
}

export const DEFAULT_INFIX_OPS: InfixOp[] = [
  { symbol: "==", hash: PRIM.eq, prec: 3, assoc: "left" },
  { symbol: "<", hash: PRIM.lt, prec: 3, assoc: "left" },
  { symbol: "+", hash: PRIM.add, prec: 5, assoc: "left" },
  { symbol: "-", hash: PRIM.sub, prec: 5, assoc: "left" },
  { symbol: "*", hash: PRIM.mul, prec: 6, assoc: "left" },
]

export const DEFAULT_PRATT: PrattOptions = {
  callStyle: "juxt",
  blockStyle: "expr",
  ifStyle: "if_then_else",
  lambdaStyle: "backslash_arrow",
  defStyle: "haskell_sig",
  recordStyle: "brace_eq",
  pipeOp: null,
  autoPipeMinDepth: 0,
  useInfixOps: true,
  infixOps: DEFAULT_INFIX_OPS.map(o => ({ ...o })),
}

export const DEFAULT_SEXP: SexpOptions = {
  openParen: "(",
  closeParen: ")",
  defKw: "define",
  lamKw: "lambda",
  letKw: "let",
  ifKw: "if",
  piKw: "pi",
  arrowKw: "->",
  recKw: "record",
  listKw: "list",
  useOperatorAliases: true,
}

export const DEFAULT_POSTFIX: PostfixOptions = {
  defOpen: ":",
  defClose: ";",
  quoteOpen: "[",
  quoteClose: "]",
  ifWord: "if",
  letArrow: "->",
  useOperatorAliases: true,
}

// ── The 7 Language Presets (all generated from the 3 factored families!) ─────

export function createSyntaxPresets(): Record<string, SyntaxConfig> {
  return {
    haskell: {
      id: "haskell",
      label: "Haskell",
      tagline: "Pratt · juxt calls · top :: sig · \\x -> · camelCase",
      family: "pratt",
      lineComment: "--",
      allowHyphenIdent: false,
      defaultNamingId: "camel",
      pratt: {
        ...DEFAULT_PRATT,
        callStyle: "juxt",
        blockStyle: "expr",
        ifStyle: "if_then_else",
        lambdaStyle: "backslash_arrow",
        defStyle: "haskell_sig",
        recordStyle: "brace_eq",
        pipeOp: null,
        autoPipeMinDepth: 0,
        useInfixOps: true,
        infixOps: DEFAULT_INFIX_OPS.map(o => ({ ...o })),
      },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
    ml: {
      id: "ml",
      label: "ML (OCaml)",
      tagline: "Pratt · juxt calls · let/fun · |> pipes · snake_case",
      family: "pratt",
      lineComment: "--",
      allowHyphenIdent: false,
      defaultNamingId: "snake",
      pratt: {
        ...DEFAULT_PRATT,
        callStyle: "juxt",
        blockStyle: "expr",
        ifStyle: "if_then_else",
        lambdaStyle: "fun_arrow",
        defStyle: "ml_let",
        recordStyle: "brace_eq",
        pipeOp: "|>",
        autoPipeMinDepth: 2,
        useInfixOps: true,
        infixOps: DEFAULT_INFIX_OPS.map(o => ({ ...o })),
      },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
    python: {
      id: "python",
      label: "Python",
      tagline: "Pratt · f(x) calls · indent blocks · def/return · snake_case",
      family: "pratt",
      lineComment: "#",
      allowHyphenIdent: false,
      defaultNamingId: "snake",
      pratt: {
        ...DEFAULT_PRATT,
        callStyle: "paren_comma",
        blockStyle: "indent",
        ifStyle: "py_if",
        lambdaStyle: "py_lambda",
        defStyle: "python_def",
        recordStyle: "brace_colon",
        pipeOp: null,
        autoPipeMinDepth: 0,
        useInfixOps: true,
        infixOps: DEFAULT_INFIX_OPS.map(o => ({ ...o })),
      },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
    rust: {
      id: "rust",
      label: "Rust",
      tagline: "Pratt · f(x) calls · { } blocks · fn/|x| · snake_case",
      family: "pratt",
      lineComment: "//",
      allowHyphenIdent: false,
      defaultNamingId: "snake",
      pratt: {
        ...DEFAULT_PRATT,
        callStyle: "paren_comma",
        blockStyle: "braces",
        ifStyle: "if_brace_else",
        lambdaStyle: "pipe_bar",
        defStyle: "rust_fn",
        recordStyle: "brace_colon",
        pipeOp: null,
        autoPipeMinDepth: 0,
        useInfixOps: true,
        infixOps: DEFAULT_INFIX_OPS.map(o => ({ ...o })),
      },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
    disp: {
      id: "disp",
      label: "Disp",
      tagline: "Pratt · f(x) calls · {x} => · :: :=> · snake_case",
      family: "pratt",
      lineComment: "//",
      allowHyphenIdent: false,
      defaultNamingId: "snake",
      pratt: {
        ...DEFAULT_PRATT,
        callStyle: "paren_comma",
        blockStyle: "braces",
        ifStyle: "if_brace_else",
        lambdaStyle: "disp_brace",
        defStyle: "disp_colon",
        recordStyle: "disp_walrus",
        pipeOp: null,
        autoPipeMinDepth: 0,
        useInfixOps: true,
        infixOps: DEFAULT_INFIX_OPS.map(o => ({ ...o })),
      },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
    lisp: {
      id: "lisp",
      label: "Lisp (Scheme)",
      tagline: "S-expr · uniform prefix (f a b) · kebab-case",
      family: "sexp",
      lineComment: ";",
      allowHyphenIdent: true,
      defaultNamingId: "kebab",
      pratt: { ...DEFAULT_PRATT },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
    postfix: {
      id: "postfix",
      label: "Postfix (Factor / Joy)",
      tagline: "Postfix RPN · stack order a b + · [ ] quotes · kebab-case",
      family: "postfix",
      lineComment: "\\",
      allowHyphenIdent: true,
      defaultNamingId: "kebab",
      pratt: { ...DEFAULT_PRATT },
      sexp: { ...DEFAULT_SEXP },
      postfix: { ...DEFAULT_POSTFIX },
    },
  }
}

export function cloneConfig(c: SyntaxConfig): SyntaxConfig {
  return {
    ...c,
    pratt: { ...c.pratt, infixOps: c.pratt.infixOps.map(o => ({ ...o })) },
    sexp: { ...c.sexp },
    postfix: { ...c.postfix },
  }
}

// ── Config Ambiguity & Compatibility Checker ─────────────────────────────────

export interface ConfigCheckIssue {
  severity: "error" | "warning"
  code: string
  message: string
}

export interface ConfigCheckResult {
  ok: boolean
  issues: ConfigCheckIssue[]
}

export function checkSyntaxConfig(cfg: SyntaxConfig): ConfigCheckResult {
  const issues: ConfigCheckIssue[] = []

  if (cfg.family === "pratt") {
    const p = cfg.pratt
    // 1. Hyphenated identifiers collide with infix subtraction `-`
    if (cfg.allowHyphenIdent && p.useInfixOps && p.infixOps.some(o => o.symbol === "-")) {
      issues.push({
        severity: "error",
        code: "HYPHEN_MINUS_COLLISION",
        message: "Hyphenated identifiers (kebab-case) collide with infix `-` unless spaces are strictly enforced or infix `-` is disabled.",
      })
    }
    // 2. Duplicate infix operator symbols
    const seenSyms = new Set<string>()
    for (const op of p.infixOps) {
      if (seenSyms.has(op.symbol)) {
        issues.push({
          severity: "error",
          code: "DUP_INFIX_OP",
          message: `Duplicate infix operator symbol '${op.symbol}'.`,
        })
      }
      seenSyms.add(op.symbol)
    }
    if (p.pipeOp && seenSyms.has(p.pipeOp)) {
      issues.push({
        severity: "error",
        code: "PIPE_OP_COLLISION",
        message: `Pipe operator '${p.pipeOp}' collides with an infix operator.`,
      })
    }
    // 3. Block/If compatibility constraints
    if (p.blockStyle === "indent" && p.ifStyle === "if_brace_else") {
      issues.push({
        severity: "warning",
        code: "MIXED_INDENT_BRACES",
        message: "Using brace `if c { ... }` inside indentation-delimited blocks mixes two grouping disciplines.",
      })
    }
    if (p.blockStyle === "expr" && p.defStyle === "python_def") {
      issues.push({
        severity: "error",
        code: "PY_DEF_NEEDS_INDENT",
        message: "`def f(x):` requires `blockStyle = \"indent\"` for body framing.",
      })
    }
    if (p.blockStyle === "indent" && p.defStyle === "rust_fn") {
      issues.push({
        severity: "warning",
        code: "RUST_FN_PREFERS_BRACES",
        message: "`fn f(x) { ... }` normally pairs with `blockStyle = \"braces\"`.",
      })
    }
    if (p.lambdaStyle === "disp_brace" && p.recordStyle === "brace_eq" && p.blockStyle === "braces") {
      issues.push({
        severity: "warning",
        code: "BRACE_OVERLOAD",
        message: "`{` is overloaded across lambdas, records, and blocks (requires lookahead disambiguation).",
      })
    }
    if (p.autoPipeMinDepth > 0 && !p.pipeOp) {
      issues.push({
        severity: "warning",
        code: "AUTO_PIPE_WITHOUT_OP",
        message: "autoPipeMinDepth > 0 has no effect when pipeOp is disabled.",
      })
    }
  } else if (cfg.family === "sexp") {
    const s = cfg.sexp
    const kws = [s.defKw, s.lamKw, s.letKw, s.ifKw, s.piKw, s.arrowKw, s.recKw, s.listKw]
    const seen = new Set<string>()
    for (const k of kws) {
      if (seen.has(k)) {
        issues.push({
          severity: "error",
          code: "DUP_SEXP_KW",
          message: `Duplicate S-expr special-form head '${k}'.`,
        })
      }
      seen.add(k)
    }
  } else if (cfg.family === "postfix") {
    const pf = cfg.postfix
    if (pf.defOpen === pf.defClose || pf.quoteOpen === pf.quoteClose) {
      issues.push({
        severity: "error",
        code: "BAD_POSTFIX_DELIMS",
        message: "Postfix opening and closing delimiters must be distinct.",
      })
    }
    if (cfg.lineComment === pf.defOpen || cfg.lineComment === pf.defClose) {
      issues.push({
        severity: "error",
        code: "COMMENT_DELIM_COLLISION",
        message: `Line comment '${cfg.lineComment}' collides with postfix definition delimiters.`,
      })
    }
  }

  return {
    ok: !issues.some(i => i.severity === "error"),
    issues,
  }
}

// ── Lattice Alignment / Shared-Structure Comparison ──────────────────────────

export interface AlignmentRow {
  layer: string
  axis: string
  aVal: string
  bVal: string
  shared: boolean
}

export interface AlignmentReport {
  highestSharedLevel: number
  sharedAxes: number
  totalAxes: number
  summary: string
  rows: AlignmentRow[]
}

export function compareViews(
  a: SyntaxConfig,
  aNamingLabel: string,
  b: SyntaxConfig,
  bNamingLabel: string,
): AlignmentReport {
  const rows: AlignmentRow[] = [
    { layer: "L0", axis: "Disp Binary Tree", aVal: "Identical Merkle hash", bVal: "Identical Merkle hash", shared: true },
    { layer: "L1", axis: "Core IR (Nameless)", aVal: "Identical Core hash", bVal: "Identical Core hash", shared: true },
    { layer: "L2", axis: "Presentation (doc / binders)", aVal: "Shared overlay", bVal: "Shared overlay", shared: true },
    { layer: "L3", axis: "Naming Scheme", aVal: aNamingLabel, bVal: bNamingLabel, shared: aNamingLabel === bNamingLabel },
    { layer: "L4", axis: "Grammar Family", aVal: a.family, bVal: b.family, shared: a.family === b.family },
  ]

  if (a.family === "pratt" && b.family === "pratt") {
    rows.push(
      { layer: "L4", axis: "Call Application", aVal: a.pratt.callStyle, bVal: b.pratt.callStyle, shared: a.pratt.callStyle === b.pratt.callStyle },
      { layer: "L4", axis: "Block Discipline", aVal: a.pratt.blockStyle, bVal: b.pratt.blockStyle, shared: a.pratt.blockStyle === b.pratt.blockStyle },
      { layer: "L4", axis: "If / Branching", aVal: a.pratt.ifStyle, bVal: b.pratt.ifStyle, shared: a.pratt.ifStyle === b.pratt.ifStyle },
      { layer: "L4", axis: "Lambda Syntax", aVal: a.pratt.lambdaStyle, bVal: b.pratt.lambdaStyle, shared: a.pratt.lambdaStyle === b.pratt.lambdaStyle },
      { layer: "L4", axis: "Infix Operators", aVal: a.pratt.useInfixOps ? "enabled" : "prefix only", bVal: b.pratt.useInfixOps ? "enabled" : "prefix only", shared: a.pratt.useInfixOps === b.pratt.useInfixOps },
      { layer: "L4", axis: "Pipe Operator", aVal: a.pratt.pipeOp ?? "none", bVal: b.pratt.pipeOp ?? "none", shared: a.pratt.pipeOp === b.pratt.pipeOp },
    )
  } else {
    rows.push(
      { layer: "L4", axis: "Linearization Order", aVal: a.family === "postfix" ? "RPN (postfix)" : "Prefix", bVal: b.family === "postfix" ? "RPN (postfix)" : "Prefix", shared: (a.family === "postfix") === (b.family === "postfix") },
      { layer: "L4", axis: "Precedence Table", aVal: a.family === "pratt" ? "Pratt prec" : "None needed", bVal: b.family === "pratt" ? "Pratt prec" : "None needed", shared: (a.family === "pratt") === (b.family === "pratt") },
    )
  }

  const sharedAxes = rows.filter(r => r.shared).length
  const highestSharedLevel =
    a.family === b.family ? 4 : aNamingLabel === bNamingLabel ? 3 : 2

  const summary =
    a.family === b.family
      ? `Same ${a.family} family — aligned through L4 (${sharedAxes}/${rows.length} axes shared)`
      : `Different grammar families (${a.family} vs ${b.family}) — aligned at L0–L${highestSharedLevel} (${sharedAxes}/${rows.length} axes shared)`

  return { highestSharedLevel, sharedAxes, totalAxes: rows.length, summary, rows }
}
