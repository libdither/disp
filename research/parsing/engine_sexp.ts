// Bidirectional S-expression Engine (Lisp / Scheme / Clojure family).

import {
  type CoreNode,
  type Hash,
  type PresentationOverlay,
  type ResolvedNameEnv,
  PRIM,
  app,
  apps,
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
import type { SyntaxConfig } from "./syntax_config.js"

const SEXP_OP_ALIAS: Record<Hash, string> = {
  [PRIM.add]: "+",
  [PRIM.sub]: "-",
  [PRIM.mul]: "*",
  [PRIM.eq]: "=",
  [PRIM.lt]: "<",
}

const SEXP_ALIAS_TO_HASH: Record<string, Hash> = {
  "+": PRIM.add,
  "-": PRIM.sub,
  "*": PRIM.mul,
  "=": PRIM.eq,
  "==": PRIM.eq,
  "<": PRIM.lt,
}

export interface ParsedDefResult {
  name: string
  body: CoreNode
  type: CoreNode | null
  overlay: PresentationOverlay
}

// ── Pretty-printer (Core IR + Overlay + Naming -> S-expr Text) ────────────────

export function prettySexp(
  defName: string,
  body: CoreNode,
  type: CoreNode | null,
  overlay: PresentationOverlay,
  env: ResolvedNameEnv,
  cfg: SyntaxConfig,
): string {
  const s = cfg.sexp
  const O = s.openParen
  const C = s.closeParen
  const lines: string[] = []
  if (overlay.doc) lines.push(`${cfg.lineComment} ${overlay.doc}`)

  // Detect top-level self-recursion: app(ref(PRIM.fix), lam(inner))
  let innerBody = body
  let baseStack: string[] = []
  let basePath = "val"
  if (body.tag === "app" && body.fn.tag === "ref" && body.fn.hash === PRIM.fix && body.arg.tag === "lam") {
    innerBody = body.arg.body
    baseStack = [defName]
    basePath = "val.arg.0"
  }

  // Peel outer lambdas as function parameters if type also matches or body is a lambda
  const params: { name: string; ty?: CoreNode; tyPath?: string }[] = []
  let curBody = innerBody
  let curBodyPath = basePath
  let curType = type
  let curTypePath = "ty"
  let typeStack: string[] = []

  while (curBody.tag === "lam") {
    const pName = overlay.binderNames[curBodyPath] ?? overlay.binderNames[curTypePath] ?? `x${params.length}`
    if (curType && curType.tag === "pi") {
      params.push({ name: pName, ty: curType.domain, tyPath: curTypePath })
      typeStack.push(pName)
      curType = curType.codomain
      curTypePath = `${curTypePath}.1`
    } else {
      params.push({ name: pName })
    }
    baseStack.push(pName)
    curBody = curBody.body
    curBodyPath = `${curBodyPath}.0`
  }

  const fmtRef = (h: Hash): string => {
    if (s.useOperatorAliases && SEXP_OP_ALIAS[h]) return SEXP_OP_ALIAS[h]
    return env.hashToName.get(h) ?? h
  }

  const fmtExpr = (node: CoreNode, stack: string[], path: string, indent: number): string => {
    const pad = " ".repeat(indent)
    // Special: list literal
    const listElems = asListLit(node)
    if (listElems !== null) {
      if (listElems.length === 0) return `${O}${s.listKw}${C}`
      return `${O}${s.listKw} ${listElems.map((e, i) => fmtExpr(e, stack, `${path}.l${i}`, indent)).join(" ")}${C}`
    }
    // Special: if
    const ifp = asIf(node)
    if (ifp) {
      const cStr = fmtExpr(ifp.cond, stack, `${path}.c`, indent + 2)
      const tStr = fmtExpr(ifp.thenBr, stack, `${path}.t`, indent + 2)
      const eStr = fmtExpr(ifp.elseBr, stack, `${path}.arg`, indent + 2)
      if (cStr.length + tStr.length + eStr.length < 44 && !tStr.includes("\n") && !eStr.includes("\n")) {
        return `${O}${s.ifKw} ${cStr} ${tStr} ${eStr}${C}`
      }
      return `${O}${s.ifKw} ${cStr}\n${pad}  ${tStr}\n${pad}  ${eStr}${C}`
    }

    switch (node.tag) {
      case "bvar": return stack[stack.length - 1 - node.index] ?? `^${node.index}`
      case "ref": return fmtRef(node.hash)
      case "lit": return node.kind === "nat" ? String(node.value) : JSON.stringify(node.value)
      case "lam": {
        const lParams: string[] = []
        let cur: CoreNode = node
        let p = path
        const nextStack = [...stack]
        while (cur.tag === "lam") {
          const nm = overlay.binderNames[p] ?? `v${nextStack.length}`
          lParams.push(nm)
          nextStack.push(nm)
          cur = cur.body
          p = `${p}.0`
        }
        return `${O}${s.lamKw} ${O}${lParams.join(" ")}${C} ${fmtExpr(cur, nextStack, p, indent + 2)}${C}`
      }
      case "let": {
        const bindings: [string, string][] = []
        let cur: CoreNode = node
        let p = path
        const nextStack = [...stack]
        while (cur.tag === "let") {
          const nm = overlay.binderNames[p] ?? `v${nextStack.length}`
          bindings.push([nm, fmtExpr(cur.value, nextStack, `${p}.v`, indent + 4)])
          nextStack.push(nm)
          cur = cur.body
          p = `${p}.0`
        }
        const bStr = bindings.map(([n, v]) => `${O}${n} ${v}${C}`).join(" ")
        const bodyStr = fmtExpr(cur, nextStack, p, indent + 2)
        if (bStr.length + bodyStr.length < 48 && !bodyStr.includes("\n")) {
          return `${O}${s.letKw} ${O}${bStr}${C} ${bodyStr}${C}`
        }
        return `${O}${s.letKw} ${O}${bStr}${C}\n${pad}  ${bodyStr}${C}`
      }
      case "pi": {
        if (mentionsBvar(node.codomain, 0)) {
          const nm = overlay.binderNames[path] ?? `T${stack.length}`
          const dom = fmtExpr(node.domain, stack, `${path}.0`, indent)
          const cod = fmtExpr(node.codomain, [...stack, nm], `${path}.1`, indent)
          return `${O}${s.piKw} ${O}${nm} ${dom}${C} ${cod}${C}`
        }
        const parts: string[] = []
        let cur: CoreNode = node
        let p = path
        while (cur.tag === "pi" && !mentionsBvar(cur.codomain, 0)) {
          parts.push(fmtExpr(cur.domain, stack, `${p}.0`, indent))
          cur = shiftBvars(cur.codomain, -1, 0)
          p = `${p}.1`
        }
        parts.push(fmtExpr(cur, stack, p, indent))
        return `${O}${s.arrowKw} ${parts.join(" ")}${C}`
      }
      case "rec": {
        const fs = node.fields.map(([k, v]) => `${O}${k} ${fmtExpr(v, stack, `${path}.f.${k}`, indent + 2)}${C}`).join(" ")
        return `${O}${s.recKw} ${fs}${C}`
      }
      case "app": {
        const bin = asBinaryRef(node)
        if (bin && s.useOperatorAliases && SEXP_OP_ALIAS[bin.hash]) {
          return `${O}${SEXP_OP_ALIAS[bin.hash]} ${fmtExpr(bin.left, stack, `${path}.0`, indent)} ${fmtExpr(bin.right, stack, `${path}.1`, indent)}${C}`
        }
        // Unroll left-nested application spine: (f a b c)
        const args: CoreNode[] = []
        let head: CoreNode = node
        while (head.tag === "app") {
          args.unshift(head.arg)
          head = head.fn
        }
        const headStr = fmtExpr(head, stack, `${path}.h`, indent)
        const argStrs = args.map((a, i) => fmtExpr(a, stack, `${path}.a${i}`, indent + 2))
        return `${O}${headStr} ${argStrs.join(" ")}${C}`
      }
    }
  }

  if (params.length > 0 && params.every(p => p.ty !== undefined) && curType !== null) {
    // Typed function form: (define (name (a Nat) (b Nat)) -> Nat body)
    const sigStack: string[] = []
    const paramStrs = params.map(p => {
      const tStr = fmtExpr(p.ty!, sigStack, `${p.tyPath}.0`, 2)
      sigStack.push(p.name)
      return `${O}${p.name} ${tStr}${C}`
    })
    const retStr = fmtExpr(curType, sigStack, curTypePath, 2)
    const bodyStr = fmtExpr(curBody, baseStack, curBodyPath, 2)
    lines.push(`${O}${s.defKw} ${O}${defName} ${paramStrs.join(" ")}${C} : ${retStr}`)
    lines.push(`  ${bodyStr}${C}`)
  } else if (type !== null) {
    const tStr = fmtExpr(type, [], "ty", 2)
    const bStr = fmtExpr(innerBody, baseStack, basePath, 2)
    lines.push(`${O}${s.defKw} ${defName} : ${tStr}`)
    lines.push(`  ${bStr}${C}`)
  } else {
    const bStr = fmtExpr(innerBody, baseStack, basePath, 2)
    lines.push(`${O}${s.defKw} ${defName} ${bStr}${C}`)
  }

  return lines.join("\n")
}

// ── Parser (S-expr Text + Naming -> Core IR + Overlay) ────────────────────────

type SForm =
  | { tag: "atom"; text: string }
  | { tag: "str"; value: string }
  | { tag: "list"; items: SForm[] }

function lexSexp(src: string, cfg: SyntaxConfig): { doc?: string; forms: SForm[] } {
  const O = cfg.sexp.openParen
  const C = cfg.sexp.closeParen
  const comment = cfg.lineComment
  const docLines: string[] = []
  let i = 0
  let seenToken = false

  const skipWs = () => {
    while (i < src.length) {
      if (/\s/.test(src[i])) { i++; continue }
      if (src.startsWith(comment, i)) {
        i += comment.length
        const start = i
        while (i < src.length && src[i] !== "\n") i++
        if (!seenToken) docLines.push(src.slice(start, i).trim())
        continue
      }
      break
    }
  }

  const readForm = (): SForm => {
    skipWs()
    if (i >= src.length) throw new Error("Unexpected end of S-expression input")
    seenToken = true
    if (src[i] === O) {
      i++
      const items: SForm[] = []
      while (true) {
        skipWs()
        if (i >= src.length) throw new Error(`Unclosed '${O}'`)
        if (src[i] === C) { i++; break }
        items.push(readForm())
      }
      return { tag: "list", items }
    }
    if (src[i] === C) throw new Error(`Unexpected '${C}'`)
    if (src[i] === '"') {
      i++
      let out = ""
      while (i < src.length && src[i] !== '"') {
        if (src[i] === "\\" && i + 1 < src.length) {
          const n = src[++i]
          out += n === "n" ? "\n" : n === "t" ? "\t" : n
          i++
        } else {
          out += src[i++]
        }
      }
      if (src[i] !== '"') throw new Error("Unterminated string literal")
      i++
      return { tag: "str", value: out }
    }
    const start = i
    while (i < src.length && !/\s/.test(src[i]) && src[i] !== O && src[i] !== C && !src.startsWith(comment, i)) {
      i++
    }
    return { tag: "atom", text: src.slice(start, i) }
  }

  const forms: SForm[] = []
  while (true) {
    skipWs()
    if (i >= src.length) break
    forms.push(readForm())
  }
  return { doc: docLines.length > 0 ? docLines.join("\n") : undefined, forms }
}

export function parseSexp(
  src: string,
  env: ResolvedNameEnv,
  cfg: SyntaxConfig,
): ParsedDefResult {
  const s = cfg.sexp
  const { doc, forms } = lexSexp(src, cfg)
  if (forms.length !== 1 || forms[0].tag !== "list") {
    throw new Error(`Expected a single top-level (${s.defKw} ...) form`)
  }
  const top = forms[0].items
  if (top.length < 3 || top[0].tag !== "atom" || top[0].text !== s.defKw) {
    throw new Error(`Expected top-level form starting with '${s.defKw}'`)
  }

  const overlay = emptyOverlay()
  if (doc) overlay.doc = doc

  const resolveAtom = (name: string, stack: string[]): CoreNode => {
    for (let idx = stack.length - 1; idx >= 0; idx--) {
      if (stack[idx] === name) return bvar(stack.length - 1 - idx)
    }
    if (/^\d+$/.test(name)) return natLit(Number(name))
    if (s.useOperatorAliases && SEXP_ALIAS_TO_HASH[name]) return ref(SEXP_ALIAS_TO_HASH[name])
    const h = env.nameToHash.get(name)
    if (h) return ref(h)
    throw new Error(`Unknown identifier '${name}' in S-expr`)
  }

  const parseExpr = (form: SForm, stack: string[], path: string): CoreNode => {
    if (form.tag === "str") return strLit(form.value)
    if (form.tag === "atom") return resolveAtom(form.text, stack)
    const items = form.items
    if (items.length === 0) throw new Error("Empty () expression")
    const head = items[0]
    if (head.tag === "atom") {
      if (head.text === s.ifKw) {
        if (items.length !== 4) throw new Error(`(${s.ifKw} cond then else) expects 3 arguments`)
        return mkIf(
          parseExpr(items[1], stack, `${path}.c`),
          parseExpr(items[2], stack, `${path}.t`),
          parseExpr(items[3], stack, `${path}.arg`),
        )
      }
      if (head.text === s.lamKw) {
        if (items.length !== 3 || items[1].tag !== "list") {
          throw new Error(`(${s.lamKw} (params...) body) expects parameter list and body`)
        }
        const pNames = items[1].items.map(it => {
          if (it.tag !== "atom") throw new Error("Lambda param must be an identifier")
          return it.text
        })
        let p = path
        for (const pn of pNames) {
          overlay.binderNames[p] = pn
          p = `${p}.0`
        }
        let res = parseExpr(items[2], [...stack, ...pNames], p)
        for (let i = pNames.length - 1; i >= 0; i--) res = lam(res)
        return res
      }
      if (head.text === s.letKw) {
        if (items.length !== 3 || items[1].tag !== "list") {
          throw new Error(`(${s.letKw} ((x v) ...) body) expects bindings list and body`)
        }
        const pairs = items[1].items.map(b => {
          if (b.tag !== "list" || b.items.length !== 2 || b.items[0].tag !== "atom") {
            throw new Error(`Each ${s.letKw} binding must be (name expr)`)
          }
          return [b.items[0].text, b.items[1]] as const
        })
        const nextStack = [...stack]
        const vals: CoreNode[] = []
        let p = path
        for (const [nm, exprForm] of pairs) {
          overlay.binderNames[p] = nm
          vals.push(parseExpr(exprForm, nextStack, `${p}.v`))
          nextStack.push(nm)
          p = `${p}.0`
        }
        let body = parseExpr(items[2], nextStack, p)
        for (let i = vals.length - 1; i >= 0; i--) body = letBind(vals[i], body)
        return body
      }
      if (head.text === s.piKw) {
        if (items.length !== 3 || items[1].tag !== "list" || items[1].items.length !== 2 || items[1].items[0].tag !== "atom") {
          throw new Error(`(${s.piKw} (x A) B) expects (name Type) and codomain`)
        }
        const nm = items[1].items[0].text
        overlay.binderNames[path] = nm
        const dom = parseExpr(items[1].items[1], stack, `${path}.0`)
        const cod = parseExpr(items[2], [...stack, nm], `${path}.1`)
        return pi(dom, cod)
      }
      if (head.text === s.arrowKw) {
        if (items.length < 3) throw new Error(`(${s.arrowKw} A B ...) expects at least 2 types`)
        const ts = items.slice(1).map((it, idx) => parseExpr(it, stack, `${path}.${idx}`))
        let acc = ts[ts.length - 1]
        for (let i = ts.length - 2; i >= 0; i--) {
          acc = pi(ts[i], shiftBvars(acc, 1, 0))
        }
        return acc
      }
      if (head.text === s.listKw) {
        return mkListLit(items.slice(1).map((it, idx) => parseExpr(it, stack, `${path}.l${idx}`)))
      }
      if (head.text === s.recKw) {
        const fields: [string, CoreNode][] = items.slice(1).map(f => {
          if (f.tag !== "list" || f.items.length !== 2 || f.items[0].tag !== "atom") {
            throw new Error(`Each ${s.recKw} field must be (name expr)`)
          }
          const k = f.items[0].text
          return [k, parseExpr(f.items[1], stack, `${path}.f.${k}`)]
        })
        return rec(fields)
      }
    }
    // Application spine: (f a b ...)
    let acc = parseExpr(items[0], stack, `${path}.h`)
    for (let idx = 1; idx < items.length; idx++) {
      acc = app(acc, parseExpr(items[idx], stack, `${path}.a${idx - 1}`))
    }
    return acc
  }

  // Form A: (define (name (a Nat) (b Nat)) : Ret body)
  if (top[1].tag === "list") {
    const header = top[1].items
    if (header.length === 0 || header[0].tag !== "atom") {
      throw new Error("Function header must start with definition name")
    }
    const defName = header[0].text
    const params: { name: string; tyForm?: SForm }[] = header.slice(1).map(it => {
      if (it.tag === "atom") return { name: it.text }
      if (it.tag === "list" && it.items.length === 2 && it.items[0].tag === "atom") {
        return { name: it.items[0].text, tyForm: it.items[1] }
      }
      throw new Error("Parameter must be `x` or `(x Type)`")
    })

    let retForm: SForm | null = null
    let bodyForm: SForm
    if (top.length === 5 && top[2].tag === "atom" && top[2].text === ":") {
      retForm = top[3]
      bodyForm = top[4]
    } else if (top.length === 3) {
      bodyForm = top[2]
    } else {
      throw new Error(`Invalid (${s.defKw} (name ...) ...) shape`)
    }

    // Build Pi type if return type provided
    let type: CoreNode | null = null
    if (retForm && params.every(p => p.tyForm)) {
      const tyStack: string[] = []
      const doms: CoreNode[] = []
      let tp = "ty"
      for (const p of params) {
        overlay.binderNames[tp] = p.name
        doms.push(parseExpr(p.tyForm!, tyStack, `${tp}.0`))
        tyStack.push(p.name)
        tp = `${tp}.1`
      }
      let acc = parseExpr(retForm, tyStack, tp)
      for (let i = doms.length - 1; i >= 0; i--) acc = pi(doms[i], acc)
      type = acc
    }

    // Parse body with defName at stack[0] to detect self-recursion
    const pNames = params.map(p => p.name)
    let bodyPath = "val"
    for (const pn of pNames) {
      overlay.binderNames[bodyPath] = pn
      bodyPath = `${bodyPath}.0`
    }
    const rawInner = parseExpr(bodyForm, [defName, ...pNames], bodyPath)
    let wrapped = rawInner
    for (let i = pNames.length - 1; i >= 0; i--) wrapped = lam(wrapped)

    let finalBody: CoreNode
    if (mentionsBvar(wrapped, 0)) {
      // Shift binderNames keys under "val" -> "val.arg.0" for consistency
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

  // Form B: (define name : Type body) or (define name body)
  if (top[1].tag !== "atom") throw new Error("Definition name must be an identifier")
  const defName = top[1].text
  let type: CoreNode | null = null
  let bodyForm: SForm
  if (top.length === 5 && top[2].tag === "atom" && top[2].text === ":") {
    type = parseExpr(top[3], [], "ty")
    bodyForm = top[4]
  } else if (top.length === 3) {
    bodyForm = top[2]
  } else {
    throw new Error(`Invalid (${s.defKw} name ...) shape`)
  }

  const rawBody = parseExpr(bodyForm, [defName], "val")
  const finalBody = mentionsBvar(rawBody, 0)
    ? app(ref(PRIM.fix), lam(rawBody))
    : shiftBvars(rawBody, -1, 0)

  return { name: defName, body: finalBody, type, overlay }
}
