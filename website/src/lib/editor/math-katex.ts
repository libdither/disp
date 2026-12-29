// KaTeX typesetting for Disp's `math` syntax view.
// Converts projected Math code lines into theme-colored LaTeX rendered via KaTeX,
// leaving comments and `@disp` escape lines untouched for plain token rendering.

import katex from 'katex'

const MATH_TYPE_TEX: Record<string, string> = {
  Nat: '\\mathbb{N}',
  Bool: '\\mathbb{B}',
  Unit: '\\mathbf{1}'
}

const MATH_CONST_TEX: Record<string, string> = {
  true: '\\top',
  false: '\\bot'
}

function escapeTexText(s: string): string {
  return s
    .replace(/\\/g, '\\textbackslash{}')
    .replace(/([{}#$%&_^~])/g, '\\$1')
}

function cls(role: string, tex: string): string {
  return `\\htmlClass{svp-tok-${role}}{${tex}}`
}

interface TopSplit {
  left: string
  right: string
}

function splitTopLevel(s: string, sep: string): TopSplit | null {
  let depth = 0
  let inStr = false
  for (let i = 0; i <= s.length - sep.length; i++) {
    const ch = s[i]
    if (ch === '"' && s[i - 1] !== '\\') {
      inStr = !inStr
      continue
    }
    if (inStr) continue
    if (ch === '(' || ch === '{' || ch === '[') depth++
    else if (ch === ')' || ch === '}' || ch === ']') depth--
    else if (depth === 0 && s.startsWith(sep, i)) {
      return { left: s.slice(0, i).trim(), right: s.slice(i + sep.length).trim() }
    }
  }
  return null
}

function stripOuterParens(s: string): string {
  const t = s.trim()
  if (!t.startsWith('(') || !t.endsWith(')')) return t
  let d = 0
  let inStr = false
  for (let i = 0; i < t.length - 1; i++) {
    const ch = t[i]
    if (ch === '"' && t[i - 1] !== '\\') inStr = !inStr
    if (inStr) continue
    if (ch === '(') d++
    else if (ch === ')') {
      d--
      if (d === 0) return t
    }
  }
  return t.slice(1, -1).trim()
}

/// Convert a Math-view expression fragment to LaTeX (preserving Disp theme token classes).
function exprToLatex(raw: string, opts?: { allowCases?: boolean }): string {
  const s = raw.trim()
  if (!s) return ''
  const allowCases = opts?.allowCases ?? true

  // Piecewise conditional: `(a if c, b otherwise)` or `a if c, b otherwise`
  const inner = stripOuterParens(s)
  if (allowCases && inner.endsWith(' otherwise')) {
    const comma = splitTopLevel(inner, ', ')
    if (comma && comma.right.endsWith(' otherwise')) {
      const ifSplit = splitTopLevel(comma.left, ' if ')
      if (ifSplit) {
        const thenTex = exprToLatex(ifSplit.left, { allowCases: false })
        const condTex = exprToLatex(ifSplit.right, { allowCases: false })
        const elseTex = exprToLatex(comma.right.slice(0, -' otherwise'.length), { allowCases: false })
        return `\\begin{cases} ${thenTex} & \\text{if } ${condTex} \\\\ ${elseTex} & \\text{otherwise} \\end{cases}`
      }
    }
  }

  // Set-builder refinement: `{x ∈ T | P(x)}`
  const refineM = s.match(/^\{\s*([A-Za-z_][\w']*)\s*∈\s*(.+?)\s*\|\s*(.+)\s*\}$/)
  if (refineM) {
    const v = mathIdentTex(refineM[1], false)
    const dom = exprToLatex(refineM[2], { allowCases: false })
    const pred = exprToLatex(refineM[3], { allowCases: false })
    return `\\{ ${v} \\in ${dom} \\mid ${pred} \\}`
  }

  // Lambda: `x ↦ body` or `(x, y) ↦ body`
  const mapSplit = splitTopLevel(s, '↦')
  if (mapSplit) {
    const lhs = exprToLatex(mapSplit.left, { allowCases: false })
    const rhs = exprToLatex(mapSplit.right, { allowCases })
    return `${lhs} ${cls('op', '\\mapsto')} ${rhs}`
  }

  // Universal / dependent Pi: `∀(x : T), body`
  const forallM = s.match(/^∀\s*\(([^)]+)\)\s*,\s*([\s\S]+)$/)
  if (forallM) {
    const binders = exprToLatex(forallM[1], { allowCases: false })
    const body = exprToLatex(forallM[2], { allowCases })
    return `${cls('kw', '\\forall')}\\,(${binders}),\\; ${body}`
  }

  // Function arrow `A → B`
  const arrowSplit = splitTopLevel(s, '→')
  if (arrowSplit) {
    const lhs = exprToLatex(arrowSplit.left, { allowCases: false })
    const rhs = exprToLatex(arrowSplit.right, { allowCases })
    return `${lhs} ${cls('op', '\\to')} ${rhs}`
  }

  // Token-level LaTeX emission for calls, operators, parens, literals, identifiers
  return tokensToLatex(s)
}

function mathIdentTex(word: string, isDef: boolean): string {
  if (isDef) {
    return cls('def', `\\mathrm{${escapeTexText(word)}}`)
  }
  if (MATH_TYPE_TEX[word]) {
    return cls('type', MATH_TYPE_TEX[word])
  }
  if (MATH_CONST_TEX[word]) {
    return cls('kw', MATH_CONST_TEX[word])
  }
  if (/^[A-Z]/.test(word)) {
    return cls('type', `\\mathsf{${escapeTexText(word)}}`)
  }
  if (word === 'if' || word === 'otherwise') {
    return `\\;${cls('kw', `\\text{${word}}`)}\\;`
  }
  if (word === 'open' || word === 'raw' || word === 'let' || word === 'rec') {
    return `${cls('kw', `\\mathsf{${escapeTexText(word)}}`)}\\;`
  }
  // Single-letter lowercase variables render as classic italic math variables (`b`, `n`, `x`, `y`)
  if (/^[a-z]$/.test(word)) {
    return word
  }
  return `\\mathrm{${escapeTexText(word)}}`
}

function tokensToLatex(s: string): string {
  const parts: string[] = []
  let i = 0
  const n = s.length

  while (i < n) {
    const ch = s[i]
    if (ch === ' ' || ch === '\t') {
      i++
      continue
    }
    if (ch === '"') {
      let j = i + 1
      while (j < n && s[j] !== '"') {
        if (s[j] === '\\' && j + 1 < n) j++
        j++
      }
      if (j < n) j++
      parts.push(cls('str', `\\texttt{${escapeTexText(s.slice(i, j))}}`))
      i = j
      continue
    }
    if (/[0-9]/.test(ch)) {
      let j = i + 1
      while (j < n && /[0-9_]/.test(s[j])) j++
      parts.push(cls('num', s.slice(i, j).replace(/_/g, '\\_')))
      i = j
      continue
    }
    if (/[A-Za-z_]/.test(ch)) {
      let j = i + 1
      while (j < n && /[A-Za-z0-9_']/.test(s[j])) j++
      const word = s.slice(i, j)
      parts.push(mathIdentTex(word, false))
      i = j
      continue
    }
    // Parenthesized sub-expression — recursively render so nested `→`, `↦`, `if` render cleanly
    if (ch === '(') {
      let d = 1
      let j = i + 1
      let inStr = false
      while (j < n && d > 0) {
        if (s[j] === '"' && s[j - 1] !== '\\') inStr = !inStr
        else if (!inStr) {
          if (s[j] === '(') d++
          else if (s[j] === ')') d--
        }
        j++
      }
      if (d === 0) {
        const inner = s.slice(i + 1, j - 1)
        const innerTex = exprToLatex(inner, { allowCases: false })
        parts.push(`${cls('punct', '(')}${innerTex}${cls('punct', ')')}`)
        i = j
        continue
      }
    }
    const two = s.slice(i, i + 2)
    if (two === '->') { parts.push(cls('op', '\\to')); i += 2; continue }
    if (two === '=>') { parts.push(cls('op', '\\mapsto')); i += 2; continue }
    if (two === ':=') { parts.push(cls('op', '\\triangleq')); i += 2; continue }
    if (two === '==') { parts.push(cls('op', '=')); i += 2; continue }
    if (two === '!=') { parts.push(cls('op', '\\neq')); i += 2; continue }
    if (two === '<=') { parts.push(cls('op', '\\le')); i += 2; continue }
    if (two === '>=') { parts.push(cls('op', '\\ge')); i += 2; continue }
    if (two === '++') { parts.push(cls('op', '\\mathbin{\\|\\!\\|}')); i += 2; continue }
    if (two === '&&') { parts.push(cls('op', '\\land')); i += 2; continue }
    if (two === '||') { parts.push(cls('op', '\\lor')); i += 2; continue }

    switch (ch) {
      case '→': parts.push(cls('op', '\\to')); break
      case '↦': parts.push(cls('op', '\\mapsto')); break
      case '≜': parts.push(cls('op', '\\triangleq')); break
      case '⊢': parts.push(cls('kw', '\\vdash')); break
      case '∀': parts.push(cls('kw', '\\forall')); break
      case '∈': parts.push(cls('op', '\\in')); break
      case '×': parts.push(cls('op', '\\times')); break
      case '≠': parts.push(cls('op', '\\neq')); break
      case '≤': parts.push(cls('op', '\\le')); break
      case '≥': parts.push(cls('op', '\\ge')); break
      case '∧': parts.push(cls('op', '\\land')); break
      case '∨': parts.push(cls('op', '\\lor')); break
      case '¬': parts.push(cls('op', '\\neg')); break
      case '·': parts.push(cls('op', '\\cdot')); break
      case '{': parts.push(cls('punct', '\\{')); break
      case '}': parts.push(cls('punct', '\\}')); break
      case '[': parts.push(cls('punct', '[')); break
      case ']': parts.push(cls('punct', ']')); break
      case ',': parts.push(`${cls('punct', ',')}\\,`); break
      case ':': parts.push(cls('op', ':')); break
      case '=': parts.push(cls('op', '=')); break
      case '+':
      case '-':
      case '<':
      case '>':
        parts.push(cls('op', ch))
        break
      case '*':
        parts.push(cls('op', '\\times'))
        break
      case '.':
        parts.push(cls('punct', '.'))
        break
      case '|':
        parts.push(cls('op', '\\mid'))
        break
      default:
        parts.push(escapeTexText(ch))
    }
    i++
  }

  return parts.join(' ')
}

/// Convert a single projected Math-view source line to LaTeX, or `null` if it should render
/// as plain text/tokens (blank lines, `%` comments, or `@disp` escape lines).
export function mathLineToLatex(line: string, isEscape = false): string | null {
  const trimmed = line.trim()
  if (!trimmed || isEscape || trimmed.startsWith('%')) return null

  // Strip unquoted trailing `%` comment (handled separately if needed)
  let code = trimmed
  let trailingCmt = ''
  let inStr = false
  for (let i = 0; i < trimmed.length; i++) {
    if (trimmed[i] === '"' && trimmed[i - 1] !== '\\') inStr = !inStr
    else if (!inStr && trimmed[i] === '%') {
      code = trimmed.slice(0, i).trimEnd()
      trailingCmt = trimmed.slice(i + 1).trim()
      break
    }
  }
  if (!code) return null

  let tex: string
  // Import: `open "../std.disp"` or `open raw "../std.disp"`
  const openM = code.match(/^open\s+(raw\s+)?"([^"]+)"$/)
  if (openM) {
    const rawPart = openM[1] ? `\\;${cls('kw', '\\mathsf{raw}')}` : ''
    tex = `${cls('kw', '\\mathsf{open}')}${rawPart}\\;${cls('str', `\\texttt{"${escapeTexText(openM[2])}"}`)}`
  } else if (code.startsWith('⊢')) {
    // Theorem / test line: `⊢ lhs = rhs`
    const rest = code.slice(1).trim()
    const eqSplit = splitTopLevel(rest, '=')
    if (eqSplit) {
      tex = `${cls('kw', '\\vdash')}\\; ${exprToLatex(eqSplit.left, { allowCases: false })} ${cls('op', '=')} ${exprToLatex(eqSplit.right, { allowCases: false })}`
    } else {
      tex = `${cls('kw', '\\vdash')}\\; ${exprToLatex(rest, { allowCases: false })}`
    }
  } else {
    // Definition: `[let ]name [: Type] ≜ body`
    const defSplit = splitTopLevel(code, '≜')
    if (defSplit) {
      let lhs = defSplit.left
      let letPrefix = ''
      if (lhs.startsWith('let ')) {
        letPrefix = `${cls('kw', '\\mathsf{let}')}\\;`
        lhs = lhs.slice(4).trim()
      }
      const sigSplit = splitTopLevel(lhs, ':')
      if (sigSplit) {
        const nm = sigSplit.left
        const ty = exprToLatex(sigSplit.right, { allowCases: false })
        const rhs = exprToLatex(defSplit.right, { allowCases: true })
        tex = `${letPrefix}${mathIdentTex(nm, true)} ${cls('op', ':')} ${ty} \\;${cls('op', '\\triangleq')}\\; ${rhs}`
      } else {
        const rhs = exprToLatex(defSplit.right, { allowCases: true })
        tex = `${letPrefix}${mathIdentTex(lhs, true)} \\;${cls('op', '\\triangleq')}\\; ${rhs}`
      }
    } else {
      tex = exprToLatex(code, { allowCases: true })
    }
  }

  if (trailingCmt) {
    tex += `\\quad ${cls('cmt', `\\textit{\\% ${escapeTexText(trailingCmt)}}`)}`
  }
  return tex
}

const katexCache = new Map<string, string>()

/// Render a projected Math-view line to KaTeX HTML (cached), or `null` for comments/blanks/escapes.
export function renderMathLineHtml(line: string, isEscape = false): string | null {
  const latex = mathLineToLatex(line, isEscape)
  if (!latex) return null
  const hit = katexCache.get(latex)
  if (hit !== undefined) return hit
  try {
    const html = katex.renderToString(latex, {
      displayMode: false,
      throwOnError: false,
      strict: 'ignore',
      output: 'html',
      trust: (ctx) => ctx.command === '\\htmlClass'
    })
    if (katexCache.size > 512) katexCache.clear()
    katexCache.set(latex, html)
    return html
  } catch {
    return null
  }
}
