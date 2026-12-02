// Parameterized Bidirectional Pratt / Infix Engine.
// Generates Haskell, ML (OCaml), Python, Rust, Disp, and custom hybrids
// purely from a SyntaxConfig data record.

import {
  type CoreNode,
  type Hash,
  type PresentationOverlay,
  type ResolvedNameEnv,
  PRIM,
  app,
  asBinaryRef,
  asIf,
  asListLit,
  bvar,
  emptyOverlay,
  lam,
  letBind,
  mentionsBvar,
  mkIf,
  mkListLit,
  natLit,
  pi,
  rec,
  ref,
  shiftBvars,
  strLit,
} from "./core_store.js"
import type { InfixOp, SyntaxConfig } from "./syntax_config.js"
import type { ParsedDefResult } from "./engine_sexp.js"

// ── Pretty-printer (Core IR + Overlay + Naming -> Pratt-family Text) ─────────

export function prettyPratt(
  defName: string,
  body: CoreNode,
  type: CoreNode | null,
  overlay: PresentationOverlay,
  env: ResolvedNameEnv,
  cfg: SyntaxConfig,
): string {
  const p = cfg.pratt
  const lines: string[] = []
  if (overlay.doc) lines.push(`${cfg.lineComment} ${overlay.doc}`)

  const hashToOp = new Map<Hash, InfixOp>()
  if (p.useInfixOps) {
    for (const op of p.infixOps) hashToOp.set(op.hash, op)
  }

  // Detect top-level self-recursion
  let innerBody = body
  let baseStack: string[] = []
  let basePath = "val"
  let isRec = false
  if (body.tag === "app" && body.fn.tag === "ref" && body.fn.hash === PRIM.fix && body.arg.tag === "lam") {
    innerBody = body.arg.body
    baseStack = [defName]
    basePath = "val.arg.0"
    isRec = true
  }

  // Peel outer lambdas as function parameters
  const params: { name: string; ty?: CoreNode; tyPath?: string }[] = []
  let curBody = innerBody
  let curBodyPath = basePath
  let curType = type
  let curTypePath = "ty"

  while (curBody.tag === "lam") {
    const pName = overlay.binderNames[curBodyPath] ?? overlay.binderNames[curTypePath] ?? `x${params.length}`
    if (curType && curType.tag === "pi") {
      params.push({ name: pName, ty: curType.domain, tyPath: curTypePath })
      curType = curType.codomain
      curTypePath = `${curTypePath}.1`
    } else {
      params.push({ name: pName })
    }
    baseStack.push(pName)
    curBody = curBody.body
    curBodyPath = `${curBodyPath}.0`
  }

  const fmtRef = (h: Hash): string => env.hashToName.get(h) ?? h

  const recAssign =
    p.recordStyle === "brace_colon" ? ": " : p.recordStyle === "disp_walrus" ? " := " : " = "

  // Try extracting a unary call pipeline chain for `|>` rendering
  const extractPipeChain = (node: CoreNode): { base: CoreNode; steps: CoreNode[] } | null => {
    if (!p.pipeOp) return null
    const minDepth = p.autoPipeMinDepth
    if (minDepth <= 0) return null
    const steps: CoreNode[] = []
    let cur = node
    while (cur.tag === "app" && !asIf(cur) && !asListLit(cur)) {
      const bin = asBinaryRef(cur)
      if (bin && hashToOp.has(bin.hash)) break
      // Unary application where fn is a simple ref/bvar (not itself an application)
      if (cur.fn.tag === "ref" || cur.fn.tag === "bvar") {
        steps.unshift(cur.fn)
        cur = cur.arg
      } else {
        break
      }
    }
    if (steps.length >= minDepth) return { base: cur, steps }
    return null
  }

  const fmtType = (node: CoreNode, stack: string[], path: string, minPrec = 0): string => {
    if (node.tag === "pi") {
      const needsParen = minPrec > 1
      let s: string
      if (mentionsBvar(node.codomain, 0)) {
        const nm = overlay.binderNames[path] ?? `T${stack.length}`
        const dom = fmtType(node.domain, stack, `${path}.0`, 0)
        const cod = fmtType(node.codomain, [...stack, nm], `${path}.1`, 0)
        const binder = p.defStyle === "disp_colon" ? `{${nm} : ${dom}}` : `(${nm} : ${dom})`
        s = `${binder} -> ${cod}`
      } else {
        const dom = fmtType(node.domain, stack, `${path}.0`, 2)
        const cod = fmtType(shiftBvars(node.codomain, -1, 0), stack, `${path}.1`, 0)
        s = `${dom} -> ${cod}`
      }
      return needsParen ? `(${s})` : s
    }
    return fmtExpr(node, stack, path, minPrec, 0)
  }

  // Format an expression in inline position with minimum precedence
  const fmtExpr = (
    node: CoreNode,
    stack: string[],
    path: string,
    minPrec: number,
    indent: number,
  ): string => {
    const listElems = asListLit(node)
    if (listElems !== null) {
      return `[${listElems.map((e, i) => fmtExpr(e, stack, `${path}.l${i}`, 0, indent)).join(", ")}]`
    }

    const ifp = asIf(node)
    if (ifp) {
      let s: string
      if (p.ifStyle === "py_if") {
        // Inline Python conditional: t if c else e
        const t = fmtExpr(ifp.thenBr, stack, `${path}.t`, 2, indent)
        const c = fmtExpr(ifp.cond, stack, `${path}.c`, 2, indent)
        const e = fmtExpr(ifp.elseBr, stack, `${path}.arg`, 1, indent)
        s = `${t} if ${c} else ${e}`
      } else if (p.ifStyle === "if_brace_else") {
        const c = fmtExpr(ifp.cond, stack, `${path}.c`, 0, indent)
        const condWrapped = p.defStyle === "disp_colon" ? `(${c})` : c
        const pad = " ".repeat(indent)
        const t = fmtBlockBody(ifp.thenBr, stack, `${path}.t`, indent + 2)
        const e = fmtBlockBody(ifp.elseBr, stack, `${path}.arg`, indent + 2)
        s = `if ${condWrapped} {\n${t}\n${pad}} else {\n${e}\n${pad}}`
      } else {
        const c = fmtExpr(ifp.cond, stack, `${path}.c`, 0, indent)
        const t = fmtExpr(ifp.thenBr, stack, `${path}.t`, 0, indent + 2)
        const e = fmtExpr(ifp.elseBr, stack, `${path}.arg`, 0, indent + 2)
        if (c.length + t.length + e.length > 42 || t.includes("\n") || e.includes("\n")) {
          const pad = " ".repeat(indent)
          s = `if ${c}\n${pad}  then ${t}\n${pad}  else ${e}`
        } else {
          s = `if ${c} then ${t} else ${e}`
        }
      }
      return minPrec > 1 ? `(${s})` : s
    }

    switch (node.tag) {
      case "bvar": return stack[stack.length - 1 - node.index] ?? `^${node.index}`
      case "ref": return fmtRef(node.hash)
      case "lit": return node.kind === "nat" ? String(node.value) : JSON.stringify(node.value)
      case "pi": return fmtType(node, stack, path, minPrec)
      case "rec": {
        const fs = node.fields
          .map(([k, v]) => `${k}${recAssign}${fmtExpr(v, stack, `${path}.f.${k}`, 0, indent)}`)
          .join(", ")
        return `{ ${fs} }`
      }
      case "lam": {
        const lParams: string[] = []
        let cur: CoreNode = node
        let lp = path
        const nextStack = [...stack]
        while (cur.tag === "lam") {
          const nm = overlay.binderNames[lp] ?? `v${nextStack.length}`
          lParams.push(nm)
          nextStack.push(nm)
          cur = cur.body
          lp = `${lp}.0`
        }
        const bodyStr = fmtExpr(cur, nextStack, lp, 0, indent)
        let s: string
        if (p.lambdaStyle === "backslash_arrow") s = `\\${lParams.join(" ")} -> ${bodyStr}`
        else if (p.lambdaStyle === "fun_arrow") s = `fun ${lParams.join(" ")} -> ${bodyStr}`
        else if (p.lambdaStyle === "pipe_bar") s = `|${lParams.join(", ")}| ${bodyStr}`
        else if (p.lambdaStyle === "py_lambda") s = `lambda ${lParams.join(", ")}: ${bodyStr}`
        else s = `{${lParams.join(", ")}} => ${bodyStr}`
        return minPrec > 1 ? `(${s})` : s
      }
      case "let": {
        if (p.blockStyle === "braces") {
          const pad = " ".repeat(indent)
          const inner = fmtBlockBody(node, stack, path, indent + 2)
          return `{\n${inner}\n${pad}}`
        }
        const nm = overlay.binderNames[path] ?? `v${stack.length}`
        const valStr = fmtExpr(node.value, stack, `${path}.v`, 0, indent)
        const bodyStr = fmtExpr(node.body, [...stack, nm], `${path}.0`, 0, indent)
        const s = `let ${nm} = ${valStr} in ${bodyStr}`
        return minPrec > 1 ? `(${s})` : s
      }
      case "app": {
        // 1. Pipeline check (`|>`)
        const pipe = extractPipeChain(node)
        if (pipe) {
          const pipePrec = 2
          const baseStr = fmtExpr(pipe.base, stack, `${path}.pb`, pipePrec, indent)
          const stepStrs = pipe.steps.map((st, idx) => fmtExpr(st, stack, `${path}.ps${idx}`, 9, indent))
          const s = `${baseStr} ${p.pipeOp} ${stepStrs.join(` ${p.pipeOp} `)}`
          return minPrec > pipePrec ? `(${s})` : s
        }

        // 2. Binary infix operator check
        const bin = asBinaryRef(node)
        if (bin) {
          const op = hashToOp.get(bin.hash)
          if (op) {
            const leftPrec = op.assoc === "left" ? op.prec : op.prec + 1
            const rightPrec = op.assoc === "left" ? op.prec + 1 : op.prec
            const lStr = fmtExpr(bin.left, stack, `${path}.0`, leftPrec, indent)
            const rStr = fmtExpr(bin.right, stack, `${path}.1`, rightPrec, indent)
            const s = `${lStr} ${op.symbol} ${rStr}`
            return minPrec > op.prec ? `(${s})` : s
          }
        }

        // 3. Function application: juxt `f a b` vs paren_comma `f(a, b)`
        const args: CoreNode[] = []
        let head: CoreNode = node
        while (head.tag === "app") {
          args.unshift(head.arg)
          head = head.fn
        }
        if (p.callStyle === "juxt") {
          const headStr = fmtExpr(head, stack, `${path}.h`, 9, indent)
          const argStrs = args.map((a, idx) => fmtExpr(a, stack, `${path}.a${idx}`, 10, indent))
          const s = `${headStr} ${argStrs.join(" ")}`
          return minPrec > 9 ? `(${s})` : s
        } else {
          const headStr = fmtExpr(head, stack, `${path}.h`, 10, indent)
          const argStrs = args.map((a, idx) => fmtExpr(a, stack, `${path}.a${idx}`, 0, indent))
          return `${headStr}(${argStrs.join(", ")})`
        }
      }
    }
  }

  // Format a statement-oriented block body (for Rust/Disp `{ ... }` or Python indented blocks)
  const fmtBlockBody = (node: CoreNode, stack: string[], path: string, indent: number): string => {
    const pad = " ".repeat(indent)

    if (p.blockStyle === "indent") {
      // Python indented statements: `x = v`, `if c:\n  ...\nelse:\n  ...`, `return expr`
      if (node.tag === "let") {
        const nm = overlay.binderNames[path] ?? `v${stack.length}`
        const valStr = fmtExpr(node.value, stack, `${path}.v`, 0, indent)
        const restStr = fmtBlockBody(node.body, [...stack, nm], `${path}.0`, indent)
        return `${pad}${nm} = ${valStr}\n${restStr}`
      }
      const ifp = asIf(node)
      if (ifp && p.ifStyle === "py_if") {
        const c = fmtExpr(ifp.cond, stack, `${path}.c`, 0, indent)
        const t = fmtBlockBody(ifp.thenBr, stack, `${path}.t`, indent + 2)
        const e = fmtBlockBody(ifp.elseBr, stack, `${path}.arg`, indent + 2)
        return `${pad}if ${c}:\n${t}\n${pad}else:\n${e}`
      }
      return `${pad}return ${fmtExpr(node, stack, path, 0, indent)}`
    }

    // Brace block (Rust / Disp)
    if (node.tag === "let") {
      const nm = overlay.binderNames[path] ?? `v${stack.length}`
      const assign = p.defStyle === "disp_colon" ? ":=" : "="
      const semi = p.defStyle === "disp_colon" ? "" : ";"
      const valStr = fmtExpr(node.value, stack, `${path}.v`, 0, indent)
      const restStr = fmtBlockBody(node.body, [...stack, nm], `${path}.0`, indent)
      return `${pad}let ${nm} ${assign} ${valStr}${semi}\n${restStr}`
    }
    return `${pad}${fmtExpr(node, stack, path, 0, indent)}`
  }

  // ── Top-level definition header & body by `defStyle` ────────────────────────

  if (p.defStyle === "haskell_sig") {
    if (type !== null) {
      lines.push(`${defName} :: ${fmtType(type, [], "ty", 0)}`)
    }
    const paramPart = params.length > 0 ? ` ${params.map(x => x.name).join(" ")}` : ""
    const bodyStr = p.blockStyle === "braces"
      ? `{\n${fmtBlockBody(curBody, baseStack, curBodyPath, 2)}\n}`
      : fmtExpr(curBody, baseStack, curBodyPath, 0, 2)
    if (bodyStr.includes("\n") || bodyStr.length > 52) {
      lines.push(`${defName}${paramPart} =`)
      lines.push(`  ${bodyStr.replace(/\n/g, "\n  ")}`)
    } else {
      lines.push(`${defName}${paramPart} = ${bodyStr}`)
    }
  } else if (p.defStyle === "ml_let") {
    if (type !== null) {
      lines.push(`val ${defName} : ${fmtType(type, [], "ty", 0)}`)
    }
    const recKw = isRec ? "rec " : ""
    const paramPart = params.length > 0 ? ` ${params.map(x => x.name).join(" ")}` : ""
    const bodyStr = p.blockStyle === "braces"
      ? `{\n${fmtBlockBody(curBody, baseStack, curBodyPath, 2)}\n}`
      : fmtExpr(curBody, baseStack, curBodyPath, 0, 2)
    if (bodyStr.includes("\n") || bodyStr.length > 52) {
      lines.push(`let ${recKw}${defName}${paramPart} =`)
      lines.push(`  ${bodyStr.replace(/\n/g, "\n  ")}`)
    } else {
      lines.push(`let ${recKw}${defName}${paramPart} = ${bodyStr}`)
    }
  } else if (p.defStyle === "rust_fn") {
    if (params.length > 0 && params.every(x => x.ty !== undefined) && curType !== null) {
      const sigStack: string[] = []
      const pStrs = params.map(x => {
        const ts = fmtType(x.ty!, sigStack, `${x.tyPath}.0`, 0)
        sigStack.push(x.name)
        return `${x.name}: ${ts}`
      })
      const retStr = fmtType(curType, sigStack, curTypePath, 0)
      const bodyStr = fmtBlockBody(curBody, baseStack, curBodyPath, 2)
      lines.push(`fn ${defName}(${pStrs.join(", ")}) -> ${retStr} {`)
      lines.push(bodyStr)
      lines.push("}")
    } else if (params.length > 0) {
      const bodyStr = fmtBlockBody(curBody, baseStack, curBodyPath, 2)
      lines.push(`fn ${defName}(${params.map(x => x.name).join(", ")}) {`)
      lines.push(bodyStr)
      lines.push("}")
    } else {
      const tyPart = type ? `: ${fmtType(type, [], "ty", 0)}` : ""
      lines.push(`const ${defName}${tyPart} = ${fmtExpr(curBody, baseStack, curBodyPath, 0, 0)};`)
    }
  } else if (p.defStyle === "python_def") {
    if (params.length > 0 && params.every(x => x.ty !== undefined) && curType !== null) {
      const sigStack: string[] = []
      const pStrs = params.map(x => {
        const ts = fmtType(x.ty!, sigStack, `${x.tyPath}.0`, 0)
        sigStack.push(x.name)
        return `${x.name}: ${ts}`
      })
      const retStr = fmtType(curType, sigStack, curTypePath, 0)
      lines.push(`def ${defName}(${pStrs.join(", ")}) -> ${retStr}:`)
      lines.push(fmtBlockBody(curBody, baseStack, curBodyPath, 2))
    } else if (params.length > 0) {
      lines.push(`def ${defName}(${params.map(x => x.name).join(", ")}):`)
      lines.push(fmtBlockBody(curBody, baseStack, curBodyPath, 2))
    } else {
      const tyPart = type ? `: ${fmtType(type, [], "ty", 0)}` : ""
      lines.push(`${defName}${tyPart} = ${fmtExpr(curBody, baseStack, curBodyPath, 0, 0)}`)
    }
  } else {
    // disp_colon
    const recPrefix = isRec ? "rec " : ""
    const sigPart = type ? ` :: ${fmtType(type, [], "ty", 0)} :=>` : " :="
    const paramWrap = params.length > 0 ? `{${params.map(x => x.name).join(", ")}} => ` : ""
    const needsBlock = curBody.tag === "let" || (asIf(curBody) !== null && p.ifStyle === "if_brace_else")
    if (needsBlock) {
      lines.push(`${recPrefix}${defName}${sigPart} ${paramWrap}{`)
      lines.push(fmtBlockBody(curBody, baseStack, curBodyPath, 2))
      lines.push("}")
    } else {
      lines.push(`${recPrefix}${defName}${sigPart} ${paramWrap}${fmtExpr(curBody, baseStack, curBodyPath, 0, 2)}`)
    }
  }

  return lines.join("\n")
}

// ── Tokenizer (supports both free-form and Python INDENT/DEDENT offside!) ────

type TokKind = "id" | "num" | "str" | "op" | "punct" | "nl" | "indent" | "dedent" | "eof"

interface Tok {
  kind: TokKind
  text: string
  line: number
}

function tokenizePratt(src: string, cfg: SyntaxConfig): { doc?: string; tokens: Tok[] } {
  const indentMode = cfg.pratt.blockStyle === "indent"
  const comment = cfg.lineComment
  const docLines: string[] = []
  const tokens: Tok[] = []

  const opSymbols = new Set<string>([
    "::=", ":=>", "::", ":=", "->", "=>", "==", "<=", ">=", "!=", "|>",
    "+", "-", "*", "/", "<", ">", "=", ":", "|", "\\",
  ])
  if (cfg.pratt.pipeOp) opSymbols.add(cfg.pratt.pipeOp)
  for (const op of cfg.pratt.infixOps) opSymbols.add(op.symbol)
  const sortedOps = [...opSymbols].sort((a, b) => b.length - a.length)

  const rawLines = src.replace(/\r\n/g, "\n").split("\n")
  const indentStack = [0]
  let bracketDepth = 0
  let seenToken = false

  for (let lineIdx = 0; lineIdx < rawLines.length; lineIdx++) {
    const raw = rawLines[lineIdx]
    const lineNo = lineIdx + 1
    let i = 0
    while (i < raw.length && (raw[i] === " " || raw[i] === "\t")) i++

    // Blank or comment-only line
    if (i >= raw.length) continue
    if (raw.startsWith(comment, i)) {
      if (!seenToken) docLines.push(raw.slice(i + comment.length).trim())
      continue
    }

    if (indentMode && bracketDepth === 0) {
      const col = i
      const top = indentStack[indentStack.length - 1]
      if (col > top) {
        indentStack.push(col)
        tokens.push({ kind: "indent", text: "<INDENT>", line: lineNo })
      } else {
        while (col < indentStack[indentStack.length - 1]) {
          indentStack.pop()
          tokens.push({ kind: "dedent", text: "<DEDENT>", line: lineNo })
        }
      }
    }

    while (i < raw.length) {
      if (raw[i] === " " || raw[i] === "\t") { i++; continue }
      if (raw.startsWith(comment, i)) break
      seenToken = true

      // String literal
      if (raw[i] === '"') {
        i++
        let out = ""
        while (i < raw.length && raw[i] !== '"') {
          if (raw[i] === "\\" && i + 1 < raw.length) {
            const c = raw[++i]
            out += c === "n" ? "\n" : c === "t" ? "\t" : c
            i++
          } else out += raw[i++]
        }
        if (raw[i] !== '"') throw new Error(`Line ${lineNo}: unterminated string`)
        i++
        tokens.push({ kind: "str", text: out, line: lineNo })
        continue
      }

      // Number
      if (/[0-9]/.test(raw[i])) {
        const start = i
        while (i < raw.length && /[0-9]/.test(raw[i])) i++
        tokens.push({ kind: "num", text: raw.slice(start, i), line: lineNo })
        continue
      }

      // Identifier
      if (/[A-Za-z_]/.test(raw[i])) {
        const start = i
        while (
          i < raw.length &&
          (/[A-Za-z0-9_?]/.test(raw[i]) || (cfg.allowHyphenIdent && raw[i] === "-"))
        ) i++
        tokens.push({ kind: "id", text: raw.slice(start, i), line: lineNo })
        continue
      }

      // Punctuation
      if ("()[]{},;".includes(raw[i])) {
        const ch = raw[i++]
        if (ch === "(" || ch === "[" || ch === "{") bracketDepth++
        if (ch === ")" || ch === "]" || ch === "}") bracketDepth = Math.max(0, bracketDepth - 1)
        tokens.push({ kind: "punct", text: ch, line: lineNo })
        continue
      }

      // Multi-char operators
      let matchedOp: string | null = null
      for (const op of sortedOps) {
        if (raw.startsWith(op, i)) { matchedOp = op; break }
      }
      if (matchedOp) {
        tokens.push({ kind: "op", text: matchedOp, line: lineNo })
        i += matchedOp.length
        continue
      }

      throw new Error(`Line ${lineNo}: unexpected character '${raw[i]}'`)
    }

    if (indentMode && bracketDepth === 0) {
      tokens.push({ kind: "nl", text: "<NL>", line: lineNo })
    }
  }

  while (indentStack.length > 1) {
    indentStack.pop()
    tokens.push({ kind: "dedent", text: "<DEDENT>", line: rawLines.length })
  }
  tokens.push({ kind: "eof", text: "<EOF>", line: rawLines.length })
  return { doc: docLines.length > 0 ? docLines.join("\n") : undefined, tokens }
}

// ── Parser (Pratt-family Text + Naming -> Core IR + Overlay) ─────────────────

const RESERVED_KEYWORDS = new Set([
  "if", "then", "else", "let", "in", "fun", "return", "lambda",
])

export function parsePratt(
  src: string,
  env: ResolvedNameEnv,
  cfg: SyntaxConfig,
): ParsedDefResult {
  const p = cfg.pratt
  const { doc, tokens } = tokenizePratt(src, cfg)
  let pos = 0

  const peek = (offset = 0): Tok => tokens[Math.min(pos + offset, tokens.length - 1)]
  const next = (): Tok => tokens[Math.min(pos++, tokens.length - 1)]
  const isId = (w: string, offset = 0) => peek(offset).kind === "id" && peek(offset).text === w
  const isOp = (o: string, offset = 0) => peek(offset).kind === "op" && peek(offset).text === o
  const isPunct = (ch: string, offset = 0) => peek(offset).kind === "punct" && peek(offset).text === ch
  const skipNls = () => { while (peek().kind === "nl") next() }

  const expectId = (w?: string): string => {
    const t = next()
    if (t.kind !== "id" || (w !== undefined && t.text !== w)) {
      throw new Error(`Line ${t.line}: expected ${w ? `'${w}'` : "identifier"}, got '${t.text}'`)
    }
    return t.text
  }
  const expectOp = (o: string) => {
    const t = next()
    if (t.kind !== "op" || t.text !== o) {
      throw new Error(`Line ${t.line}: expected '${o}', got '${t.text}'`)
    }
  }
  const expectPunct = (ch: string) => {
    const t = next()
    if (t.kind !== "punct" || t.text !== ch) {
      throw new Error(`Line ${t.line}: expected '${ch}', got '${t.text}'`)
    }
  }

  const symToOp = new Map<string, InfixOp>()
  if (p.useInfixOps) {
    for (const op of p.infixOps) symToOp.set(op.symbol, op)
  }

  const overlay = emptyOverlay()
  if (doc) overlay.doc = doc

  const resolveIdent = (name: string, stack: string[]): CoreNode => {
    for (let i = stack.length - 1; i >= 0; i--) {
      if (stack[i] === name) return bvar(stack.length - 1 - i)
    }
    const h = env.nameToHash.get(name)
    if (h) return ref(h)
    throw new Error(`Unknown identifier '${name}'`)
  }

  // Lookahead: is `{ ... }` a Disp lambda `{x, y} =>`?
  const isDispLambdaAhead = (): boolean => {
    if (!isPunct("{")) return false
    let k = 1
    if (peek(k).kind !== "id") return false
    k++
    while (isPunct(",", k)) {
      k++
      if (peek(k).kind !== "id") return false
      k++
    }
    return isPunct("}", k) && isOp("=>", k + 1)
  }

  // Lookahead: is `{ ... }` a record literal `{ k = v, ... }` / `{ k: v, ... }` / `{ k := v, ... }`?
  const isRecordAhead = (): boolean => {
    if (!isPunct("{")) return false
    if (isPunct("}", 1)) return true
    if (peek(1).kind !== "id" || RESERVED_KEYWORDS.has(peek(1).text)) return false
    const t2 = peek(2)
    return t2.kind === "op" && (t2.text === "=" || t2.text === ":" || t2.text === ":=")
  }

  // Lookahead: is `(x : T) ->` or `{x : T} ->` a dependent Pi binder?
  const isDepPiAhead = (): boolean => {
    const open = peek().text
    const close = open === "(" ? ")" : open === "{" ? "}" : null
    if (peek().kind !== "punct" || !close) return false
    if (peek(1).kind !== "id" || !isOp(":", 2)) return false
    // Find matching close paren/brace and check for `->`
    let depth = 0
    for (let k = 0; pos + k < tokens.length; k++) {
      const tk = peek(k)
      if (tk.kind === "punct" && (tk.text === "(" || tk.text === "{" || tk.text === "[")) depth++
      else if (tk.kind === "punct" && (tk.text === ")" || tk.text === "}" || tk.text === "]")) {
        depth--
        if (depth === 0) return isOp("->", k + 1)
      }
    }
    return false
  }

  // Parse type expression (supports `(A : Type) -> A -> A`, `{A : Type} -> ...`, `Nat -> Nat`, `List(Nat)`, `List Nat`)
  const parseType = (stack: string[], path: string, stopAtLineEnd = false): CoreNode => {
    const startLine = peek().line
    if (isDepPiAhead()) {
      const open = next().text
      const close = open === "(" ? ")" : "}"
      const nm = expectId()
      expectOp(":")
      const dom = parseType(stack, `${path}.0`, stopAtLineEnd)
      expectPunct(close)
      expectOp("->")
      overlay.binderNames[path] = nm
      const cod = parseType([...stack, nm], `${path}.1`, stopAtLineEnd)
      return pi(dom, cod)
    }
    const lhs = parseApp(stack, `${path}.0`, stopAtLineEnd ? startLine : undefined)
    if (isOp("->")) {
      next()
      const rhs = parseType(stack, `${path}.1`, stopAtLineEnd)
      return pi(lhs, shiftBvars(rhs, 1, 0))
    }
    return lhs
  }

  const canStartAtom = (): boolean => {
    const t = peek()
    if (t.kind === "num" || t.kind === "str") return true
    if (t.kind === "id" && !RESERVED_KEYWORDS.has(t.text)) return true
    if (t.kind === "punct" && (t.text === "(" || t.text === "[" || t.text === "{")) return true
    return false
  }

  // Parse a brace block `{ let x = v; ... expr }`
  const parseBraceBlock = (stack: string[], path: string): CoreNode => {
    expectPunct("{")
    const res = parseBraceStmts(stack, path)
    expectPunct("}")
    return res
  }

  const parseBraceStmts = (stack: string[], path: string): CoreNode => {
    if (isId("let")) {
      next()
      const nm = expectId()
      if (isOp(":=")) next()
      else expectOp("=")
      const val = parseExpr(stack, `${path}.v`, 0)
      if (isPunct(";")) next()
      overlay.binderNames[path] = nm
      const rest = parseBraceStmts([...stack, nm], `${path}.0`)
      return letBind(val, rest)
    }
    const e = parseExpr(stack, path, 0)
    if (isPunct(";")) next()
    return e
  }

  // Parse a Python indented block: `INDENT (name = expr NL | if c: block else: block | return expr NL) DEDENT`
  const parseIndentBlock = (stack: string[], path: string): CoreNode => {
    skipNls()
    const t = next()
    if (t.kind !== "indent") throw new Error(`Line ${t.line}: expected indented block, got '${t.text}'`)
    const res = parseIndentStmts(stack, path)
    skipNls()
    const end = next()
    if (end.kind !== "dedent") throw new Error(`Line ${end.line}: expected dedent, got '${end.text}'`)
    return res
  }

  const parseIndentStmts = (stack: string[], path: string): CoreNode => {
    skipNls()
    if (isId("return")) {
      next()
      const e = parseExpr(stack, path, 0)
      skipNls()
      return e
    }
    if (isId("if")) {
      next()
      const cond = parseExpr(stack, `${path}.c`, 0)
      expectOp(":")
      const thenBr = parseIndentBlock(stack, `${path}.t`)
      skipNls()
      expectId("else")
      expectOp(":")
      const elseBr = parseIndentBlock(stack, `${path}.arg`)
      skipNls()
      return mkIf(cond, thenBr, elseBr)
    }
    // Local assignment: `name = expr`
    if (peek().kind === "id" && !RESERVED_KEYWORDS.has(peek().text) && isOp("=", 1)) {
      const nm = next().text
      next() // `=`
      const val = parseExpr(stack, `${path}.v`, 0)
      skipNls()
      overlay.binderNames[path] = nm
      const rest = parseIndentStmts([...stack, nm], `${path}.0`)
      return letBind(val, rest)
    }
    const e = parseExpr(stack, path, 0)
    skipNls()
    return e
  }

  const parseAtom = (stack: string[], path: string): CoreNode => {
    const t = peek()

    // Lambdas
    if (isOp("\\")) {
      next()
      const pNames: string[] = []
      while (peek().kind === "id") pNames.push(next().text)
      expectOp("->")
      let lp = path
      for (const pn of pNames) { overlay.binderNames[lp] = pn; lp = `${lp}.0` }
      let body = parseExpr([...stack, ...pNames], lp, 0)
      for (let i = pNames.length - 1; i >= 0; i--) body = lam(body)
      return body
    }
    if (isId("fun")) {
      next()
      const pNames: string[] = []
      while (peek().kind === "id") pNames.push(next().text)
      expectOp("->")
      let lp = path
      for (const pn of pNames) { overlay.binderNames[lp] = pn; lp = `${lp}.0` }
      let body = parseExpr([...stack, ...pNames], lp, 0)
      for (let i = pNames.length - 1; i >= 0; i--) body = lam(body)
      return body
    }
    if (isId("lambda")) {
      next()
      const pNames: string[] = []
      if (peek().kind === "id") {
        pNames.push(expectId())
        while (isPunct(",")) { next(); pNames.push(expectId()) }
      }
      expectOp(":")
      let lp = path
      for (const pn of pNames) { overlay.binderNames[lp] = pn; lp = `${lp}.0` }
      let body = parseExpr([...stack, ...pNames], lp, 0)
      for (let i = pNames.length - 1; i >= 0; i--) body = lam(body)
      return body
    }
    if (isOp("|")) {
      next()
      const pNames: string[] = []
      if (!isOp("|")) {
        pNames.push(expectId())
        while (isPunct(",")) { next(); pNames.push(expectId()) }
      }
      expectOp("|")
      let lp = path
      for (const pn of pNames) { overlay.binderNames[lp] = pn; lp = `${lp}.0` }
      let body = parseExpr([...stack, ...pNames], lp, 0)
      for (let i = pNames.length - 1; i >= 0; i--) body = lam(body)
      return body
    }
    if (isDispLambdaAhead()) {
      expectPunct("{")
      const pNames: string[] = [expectId()]
      while (isPunct(",")) { next(); pNames.push(expectId()) }
      expectPunct("}")
      expectOp("=>")
      let lp = path
      for (const pn of pNames) { overlay.binderNames[lp] = pn; lp = `${lp}.0` }
      let body = parseExpr([...stack, ...pNames], lp, 0)
      for (let i = pNames.length - 1; i >= 0; i--) body = lam(body)
      return body
    }

    // `let x = v in body`
    if (isId("let")) {
      next()
      const nm = expectId()
      if (isOp(":=")) next()
      else expectOp("=")
      const val = parseExpr(stack, `${path}.v`, 0)
      expectId("in")
      overlay.binderNames[path] = nm
      const body = parseExpr([...stack, nm], `${path}.0`, 0)
      return letBind(val, body)
    }

    // `if` expression (either `if c then t else e` or `if c { t } else { e }`)
    if (isId("if")) {
      next()
      const cond = parseExpr(stack, `${path}.c`, 0)
      if (isPunct("{")) {
        const tBr = parseBraceBlock(stack, `${path}.t`)
        expectId("else")
        const eBr = isId("if") ? parseAtom(stack, `${path}.arg`) : parseBraceBlock(stack, `${path}.arg`)
        return mkIf(cond, tBr, eBr)
      }
      expectId("then")
      const tBr = parseExpr(stack, `${path}.t`, 0)
      expectId("else")
      const eBr = parseExpr(stack, `${path}.arg`, 0)
      return mkIf(cond, tBr, eBr)
    }

    // Parenthesized expression (or dependent Pi inside parens)
    if (isPunct("(")) {
      if (isDepPiAhead()) return parseType(stack, path)
      next()
      const e = parseExpr(stack, path, 0)
      expectPunct(")")
      return e
    }

    // List literal `[a, b, c]`
    if (isPunct("[")) {
      next()
      const elems: CoreNode[] = []
      if (!isPunct("]")) {
        elems.push(parseExpr(stack, `${path}.l0`, 0))
        while (isPunct(",")) {
          next()
          if (isPunct("]")) break
          elems.push(parseExpr(stack, `${path}.l${elems.length}`, 0))
        }
      }
      expectPunct("]")
      return mkListLit(elems)
    }

    // Record literal OR brace block
    if (isPunct("{")) {
      if (isRecordAhead()) {
        next()
        const fields: [string, CoreNode][] = []
        if (!isPunct("}")) {
          while (true) {
            const k = expectId()
            const assignTok = next()
            if (assignTok.kind !== "op" || (assignTok.text !== "=" && assignTok.text !== ":" && assignTok.text !== ":=")) {
              throw new Error(`Line ${assignTok.line}: expected '=', ':', or ':=' in record field '${k}'`)
            }
            const val = parseExpr(stack, `${path}.f.${k}`, 0)
            fields.push([k, val])
            if (isPunct(",")) { next(); if (isPunct("}")) break; continue }
            break
          }
        }
        expectPunct("}")
        return rec(fields)
      }
      return parseBraceBlock(stack, path)
    }

    if (t.kind === "num") { next(); return natLit(Number(t.text)) }
    if (t.kind === "str") { next(); return strLit(t.text) }
    if (t.kind === "id" && !RESERVED_KEYWORDS.has(t.text)) {
      next()
      return resolveIdent(t.text, stack)
    }

    throw new Error(`Line ${t.line}: unexpected token '${t.text}'`)
  }

  // Parse atom + postfix `f(a, b)` calls (or juxtaposition `f a b` when callStyle === "juxt")
  const parseApp = (stack: string[], path: string, sameLineOnly?: number): CoreNode => {
    let lhs = parseAtom(stack, path)

    if (p.callStyle === "paren_comma") {
      while (isPunct("(") && (sameLineOnly === undefined || peek().line === sameLineOnly)) {
        next()
        if (isPunct(")")) { next(); continue }
        const args: CoreNode[] = [parseExpr(stack, `${path}.a0`, 0)]
        while (isPunct(",")) {
          next()
          args.push(parseExpr(stack, `${path}.a${args.length}`, 0))
        }
        expectPunct(")")
        for (const a of args) lhs = app(lhs, a)
      }
    } else {
      // Juxtaposition: `f a b`
      let argIdx = 0
      while (canStartAtom() && (sameLineOnly === undefined || peek().line === sameLineOnly)) {
        const arg = parseAtom(stack, `${path}.a${argIdx++}`)
        lhs = app(lhs, arg)
      }
    }
    return lhs
  }

  // Pratt precedence climbing: infix ops, `|>` pipe, and Python inline `t if c else e`
  const parseExpr = (stack: string[], path: string, minPrec: number): CoreNode => {
    let lhs = parseApp(stack, path)

    while (true) {
      // Pipe operator `|>` (prec 2, left-assoc)
      if (p.pipeOp && isOp(p.pipeOp) && 2 >= minPrec) {
        next()
        const rhs = parseExpr(stack, `${path}.pr`, 3)
        lhs = app(rhs, lhs)
        continue
      }

      // Configured infix operators
      const t = peek()
      if (t.kind === "op") {
        const op = symToOp.get(t.text)
        if (op && op.prec >= minPrec) {
          next()
          const nextMin = op.assoc === "left" ? op.prec + 1 : op.prec
          const rhs = parseExpr(stack, `${path}.r`, nextMin)
          lhs = app(app(ref(op.hash), lhs), rhs)
          continue
        }
      }

      // Inline Python ternary `then_expr if cond else else_expr` (prec 1)
      if (p.ifStyle === "py_if" && isId("if") && 1 >= minPrec) {
        next()
        const cond = parseExpr(stack, `${path}.c`, 2)
        expectId("else")
        const elseBr = parseExpr(stack, `${path}.arg`, 1)
        lhs = mkIf(cond, lhs, elseBr)
        continue
      }

      break
    }

    return lhs
  }

  // ── Top-level definition parser (handles all 5 defStyles cleanly!) ─────────

  const finishDef = (
    defName: string,
    pNames: string[],
    rawInner: CoreNode,
    type: CoreNode | null,
    explicitRec = false,
  ): ParsedDefResult => {
    let wrapped = rawInner
    for (let i = pNames.length - 1; i >= 0; i--) wrapped = lam(wrapped)
    let finalBody: CoreNode
    if (explicitRec || mentionsBvar(wrapped, 0)) {
      const remapped: Record<string, string> = {}
      for (const [k, v] of Object.entries(overlay.binderNames)) {
        if (k === "val") remapped["val.arg.0"] = v
        else if (k.startsWith("val.")) remapped[`val.arg.0.${k.slice(4)}`] = v
        else remapped[k] = v
      }
      remapped["val.arg"] = defName
      overlay.binderNames = remapped
      finalBody = app(ref(PRIM.fix), lam(wrapped))
    } else {
      finalBody = shiftBvars(wrapped, -1, 0)
    }
    return { name: defName, body: finalBody, type, overlay }
  }

  skipNls()

  // 1. Rust `fn name(a: T, b: T) -> R { ... }` or `const name: T = expr;`
  if (isId("fn")) {
    next()
    const defName = expectId()
    expectPunct("(")
    const params: { name: string; ty?: CoreNode }[] = []
    const tyStack: string[] = []
    let tp = "ty"
    if (!isPunct(")")) {
      while (true) {
        const pn = expectId()
        let pty: CoreNode | undefined
        if (isOp(":")) {
          next()
          pty = parseType(tyStack, `${tp}.0`)
          overlay.binderNames[tp] = pn
          tp = `${tp}.1`
        }
        params.push({ name: pn, ty: pty })
        tyStack.push(pn)
        if (isPunct(",")) { next(); if (isPunct(")")) break; continue }
        break
      }
    }
    expectPunct(")")
    let type: CoreNode | null = null
    if (isOp("->")) {
      next()
      const retTy = parseType(tyStack, tp)
      if (params.every(x => x.ty !== undefined)) {
        let acc = retTy
        for (let i = params.length - 1; i >= 0; i--) acc = pi(params[i].ty!, acc)
        type = acc
      }
    }
    const pNames = params.map(x => x.name)
    let bp = "val"
    for (const pn of pNames) { overlay.binderNames[bp] = pn; bp = `${bp}.0` }
    const body = parseBraceBlock([defName, ...pNames], bp)
    return finishDef(defName, pNames, body, type)
  }

  if (isId("const")) {
    next()
    const defName = expectId()
    let type: CoreNode | null = null
    if (isOp(":")) { next(); type = parseType([], "ty") }
    expectOp("=")
    const body = parseExpr([defName], "val", 0)
    if (isPunct(";")) next()
    return finishDef(defName, [], body, type)
  }

  // 2. Python `def name(a: T, b: T) -> R:\n  ...`
  if (isId("def")) {
    next()
    const defName = expectId()
    expectPunct("(")
    const params: { name: string; ty?: CoreNode }[] = []
    const tyStack: string[] = []
    let tp = "ty"
    if (!isPunct(")")) {
      while (true) {
        const pn = expectId()
        let pty: CoreNode | undefined
        if (isOp(":")) {
          next()
          pty = parseType(tyStack, `${tp}.0`)
          overlay.binderNames[tp] = pn
          tp = `${tp}.1`
        }
        params.push({ name: pn, ty: pty })
        tyStack.push(pn)
        if (isPunct(",")) { next(); if (isPunct(")")) break; continue }
        break
      }
    }
    expectPunct(")")
    let type: CoreNode | null = null
    if (isOp("->")) {
      next()
      const retTy = parseType(tyStack, tp)
      if (params.every(x => x.ty !== undefined)) {
        let acc = retTy
        for (let i = params.length - 1; i >= 0; i--) acc = pi(params[i].ty!, acc)
        type = acc
      }
    }
    expectOp(":")
    const pNames = params.map(x => x.name)
    let bp = "val"
    for (const pn of pNames) { overlay.binderNames[bp] = pn; bp = `${bp}.0` }
    const body = parseIndentBlock([defName, ...pNames], bp)
    return finishDef(defName, pNames, body, type)
  }

  // 3. ML `val name : Type` followed by `let [rec] name params = body`
  let mlType: CoreNode | null = null
  if (isId("val")) {
    next()
    expectId() // name
    expectOp(":")
    mlType = parseType([], "ty", true)
    skipNls()
  }
  if (isId("let")) {
    next()
    let explicitRec = false
    if (isId("rec")) { next(); explicitRec = true }
    const defName = expectId()
    const pNames: string[] = []
    while (peek().kind === "id" && !RESERVED_KEYWORDS.has(peek().text)) {
      pNames.push(next().text)
    }
    if (isOp(":")) { next(); mlType = parseType([], "ty") }
    expectOp("=")
    let bp = "val"
    for (const pn of pNames) { overlay.binderNames[bp] = pn; bp = `${bp}.0` }
    const body = parseExpr([defName, ...pNames], bp, 0)
    return finishDef(defName, pNames, body, mlType, explicitRec)
  }

  // 4. Disp `[rec] name :: Type :=> body` or `name := body`
  let dispRec = false
  if (isId("rec")) { next(); dispRec = true }
  const firstId = expectId()

  if (isOp("::") || isOp(":=")) {
    let type: CoreNode | null = null
    if (isOp("::")) {
      next()
      type = parseType([], "ty", true)
      skipNls()
      if (isOp(":=>")) {
        // Disp form: `[rec] name :: Type :=> body`
        next()
        const body = parseExpr([firstId], "val", 0)
        return finishDef(firstId, [], body, type, dispRec)
      }
      // Haskell form: `name :: Type\nname a b = body`
      const defName2 = expectId()
      const pNames: string[] = []
      while (peek().kind === "id" && !RESERVED_KEYWORDS.has(peek().text)) {
        pNames.push(next().text)
      }
      expectOp("=")
      let bp = "val"
      for (const pn of pNames) { overlay.binderNames[bp] = pn; bp = `${bp}.0` }
      const body = parseExpr([defName2, ...pNames], bp, 0)
      return finishDef(defName2, pNames, body, type, dispRec)
    }
    // `name := body`
    next()
    const body = parseExpr([firstId], "val", 0)
    return finishDef(firstId, [], body, null, dispRec)
  }

  // 5. Python constant `name : Type = expr` or Haskell untyped `name a b = expr`
  if (isOp(":")) {
    next()
    const type = parseType([], "ty")
    expectOp("=")
    const body = parseExpr([firstId], "val", 0)
    return finishDef(firstId, [], body, type)
  }

  const pNames: string[] = []
  while (peek().kind === "id" && !RESERVED_KEYWORDS.has(peek().text)) {
    pNames.push(next().text)
  }
  expectOp("=")
  let bp = "val"
  for (const pn of pNames) { overlay.binderNames[bp] = pn; bp = `${bp}.0` }
  const body = parseExpr([firstId, ...pNames], bp, 0)
  return finishDef(firstId, pNames, body, null)
}
