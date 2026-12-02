// Bidirectional Postfix / RPN Engine (Factor / Joy / Forth family).
// Zero operator precedence tables needed: every expression tree linearizes
// unambiguously in stack order!

import {
  type CoreNode,
  type Hash,
  type PresentationOverlay,
  type ResolvedNameEnv,
  type SemanticStore,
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
import type { SyntaxConfig } from "./syntax_config.js"
import type { ParsedDefResult } from "./engine_sexp.js"

const PF_OP_ALIAS: Record<Hash, string> = {
  [PRIM.add]: "+",
  [PRIM.sub]: "-",
  [PRIM.mul]: "*",
  [PRIM.eq]: "==",
  [PRIM.lt]: "<",
}

const PF_ALIAS_TO_HASH: Record<string, Hash> = {
  "+": PRIM.add,
  "-": PRIM.sub,
  "*": PRIM.mul,
  "==": PRIM.eq,
  "<": PRIM.lt,
}

const PRIM_ARITIES: Record<Hash, number> = {
  [PRIM.add]: 2,
  [PRIM.sub]: 2,
  [PRIM.mul]: 2,
  [PRIM.eq]: 2,
  [PRIM.lt]: 2,
  [PRIM.and]: 2,
  [PRIM.or]: 2,
  [PRIM.cons]: 2,
  [PRIM.pair]: 2,
  [PRIM.succ]: 1,
  [PRIM.pred]: 1,
  [PRIM.is_zero]: 1,
  [PRIM.not]: 1,
  [PRIM.is_nil]: 1,
  [PRIM.head]: 1,
  [PRIM.tail]: 1,
  [PRIM.fst]: 1,
  [PRIM.snd]: 1,
  [PRIM.fix]: 1,
  [PRIM.List]: 1,
  [PRIM.true]: 0,
  [PRIM.false]: 0,
  [PRIM.nil]: 0,
  [PRIM.Nat]: 0,
  [PRIM.Bool]: 0,
  [PRIM.Str]: 0,
  [PRIM.Type]: 0,
}

export function bodyArity(body: CoreNode): number {
  let cur = body
  if (cur.tag === "app" && cur.fn.tag === "ref" && cur.fn.hash === PRIM.fix && cur.arg.tag === "lam") {
    cur = cur.arg.body
  }
  let n = 0
  while (cur.tag === "lam") { n++; cur = cur.body }
  return n
}

function getArity(h: Hash, store: SemanticStore): number {
  if (PRIM_ARITIES[h] !== undefined) return PRIM_ARITIES[h]
  const d = store.defs.get(h)
  return d ? bodyArity(d.body) : 0
}

// ── Pretty-printer (Core IR + Overlay + Naming -> Postfix Text) ──────────────

export function prettyPostfix(
  defName: string,
  body: CoreNode,
  type: CoreNode | null,
  overlay: PresentationOverlay,
  env: ResolvedNameEnv,
  cfg: SyntaxConfig,
  store: SemanticStore,
): string {
  const pf = cfg.postfix
  const QO = pf.quoteOpen
  const QC = pf.quoteClose
  const lines: string[] = []
  if (overlay.doc) lines.push(`${cfg.lineComment} ${overlay.doc}`)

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

  const selfArity = params.length

  const fmtWord = (h: Hash): string => {
    if (pf.useOperatorAliases && PF_OP_ALIAS[h]) return PF_OP_ALIAS[h]
    return env.hashToName.get(h) ?? h
  }

  const fmtExpr = (node: CoreNode, stack: string[], path: string): string => {
    const listElems = asListLit(node)
    if (listElems !== null) {
      if (listElems.length === 0) return "#[ ]"
      return `#[ ${listElems.map((e, i) => fmtExpr(e, stack, `${path}.l${i}`)).join(", ")} ]`
    }
    const ifp = asIf(node)
    if (ifp) {
      const c = fmtExpr(ifp.cond, stack, `${path}.c`)
      const t = fmtExpr(ifp.thenBr, stack, `${path}.t`)
      const e = fmtExpr(ifp.elseBr, stack, `${path}.arg`)
      return `${c} ${QO} ${t} ${QC} ${QO} ${e} ${QC} ${pf.ifWord}`
    }

    switch (node.tag) {
      case "bvar": {
        const idx = stack.length - 1 - node.index
        const name = stack[idx] ?? `^${node.index}`
        // If bare self-ref with arity > 0 is used unapplied, quote it
        if (isRec && idx === 0 && selfArity > 0) return `'${name}`
        return name
      }
      case "ref": {
        const ar = getArity(node.hash, store)
        const w = fmtWord(node.hash)
        return ar > 0 ? `'${w}` : w
      }
      case "lit": return node.kind === "nat" ? String(node.value) : JSON.stringify(node.value)
      case "lam": {
        const pNames: string[] = []
        let cur: CoreNode = node
        let p = path
        const nextStack = [...stack]
        while (cur.tag === "lam") {
          const nm = overlay.binderNames[p] ?? `v${nextStack.length}`
          pNames.push(nm)
          nextStack.push(nm)
          cur = cur.body
          p = `${p}.0`
        }
        return `${QO} \\ ${pNames.join(" ")} ${pf.letArrow} ${fmtExpr(cur, nextStack, p)} ${QC}`
      }
      case "let": {
        const nm = overlay.binderNames[path] ?? `v${stack.length}`
        const valStr = fmtExpr(node.value, stack, `${path}.v`)
        const bodyStr = fmtExpr(node.body, [...stack, nm], `${path}.0`)
        return `${valStr} ${pf.letArrow} ${nm} ${bodyStr}`
      }
      case "rec": {
        const fs = node.fields.map(([k, v]) => `${k} = ${fmtExpr(v, stack, `${path}.f.${k}`)}`).join(", ")
        return `{ ${fs} }`
      }
      case "pi": {
        if (mentionsBvar(node.codomain, 0)) {
          const nm = overlay.binderNames[path] ?? `T${stack.length}`
          const dom = fmtExpr(node.domain, stack, `${path}.0`)
          const cod = fmtExpr(node.codomain, [...stack, nm], `${path}.1`)
          return `( ${nm}:${dom} -- ${cod} )`
        }
        const dom = fmtExpr(node.domain, stack, `${path}.0`)
        const cod = fmtExpr(shiftBvars(node.codomain, -1, 0), stack, `${path}.1`)
        return `( ${dom} -- ${cod} )`
      }
      case "app": {
        const bin = asBinaryRef(node)
        if (bin && pf.useOperatorAliases && PF_OP_ALIAS[bin.hash]) {
          return `${fmtExpr(bin.left, stack, `${path}.0`)} ${fmtExpr(bin.right, stack, `${path}.1`)} ${PF_OP_ALIAS[bin.hash]}`
        }
        // Unroll left-nested application spine
        const args: CoreNode[] = []
        let head: CoreNode = node
        while (head.tag === "app") {
          args.unshift(head.arg)
          head = head.fn
        }
        // Saturated call to known-arity ref word
        if (head.tag === "ref" && getArity(head.hash, store) === args.length) {
          const argStrs = args.map((a, i) => fmtExpr(a, stack, `${path}.a${i}`))
          return `${argStrs.join(" ")} ${fmtWord(head.hash)}`
        }
        // Saturated recursive self-call
        if (isRec && head.tag === "bvar" && stack.length - 1 - head.index === 0 && selfArity === args.length) {
          const argStrs = args.map((a, i) => fmtExpr(a, stack, `${path}.a${i}`))
          return `${argStrs.join(" ")} ${defName}`
        }
        // Higher-order / unsaturated call: head arg1 call arg2 call
        let out = fmtExpr(head, stack, `${path}.h`)
        for (let i = 0; i < args.length; i++) {
          out += ` ${fmtExpr(args[i], stack, `${path}.a${i}`)} call`
        }
        return out
      }
    }
  }

  // Header: `: name ( a:Nat b:Nat -- Nat )`
  let header = `${pf.defOpen} ${defName}`
  if (params.length > 0 && params.every(p => p.ty !== undefined) && curType !== null) {
    const sigStack: string[] = []
    const pStrs = params.map(p => {
      const t = fmtExpr(p.ty!, sigStack, `${p.tyPath}.0`)
      sigStack.push(p.name)
      return `${p.name}:${t}`
    })
    const ret = fmtExpr(curType, sigStack, curTypePath)
    header += ` ( ${pStrs.join(" ")} -- ${ret} )`
  } else if (params.length > 0) {
    header += ` ( ${params.map(p => p.name).join(" ")} -- _ )`
  } else if (type !== null) {
    header += ` ( -- ${fmtExpr(type, [], "ty")} )`
  }

  const bodyStr = fmtExpr(curBody, baseStack, curBodyPath)
  lines.push(header)
  lines.push(`  ${bodyStr} ${pf.defClose}`)
  return lines.join("\n")
}

// ── Parser (Postfix Text + Naming -> Core IR + Overlay) ──────────────────────

type PfTok =
  | { kind: "word"; text: string }
  | { kind: "str"; value: string }
  | { kind: "punct"; text: string }

function lexPostfix(src: string, cfg: SyntaxConfig): { doc?: string; tokens: PfTok[] } {
  const comment = cfg.lineComment
  const QO = cfg.postfix.quoteOpen
  const QC = cfg.postfix.quoteClose
  const docLines: string[] = []
  const tokens: PfTok[] = []
  let i = 0
  let seenToken = false

  while (i < src.length) {
    if (/\s/.test(src[i])) { i++; continue }
    // Line comment: in Factor `\` followed by space is a comment ONLY at line start or before space;
    // inside `[ \ x -> ... ]` we distinguish `\ ` inside a quotation vs top-level comment.
    const atLineStart = i === 0 || src[i - 1] === "\n"
    if (src.startsWith(comment, i) && (comment !== "\\" || (atLineStart && !seenToken))) {
      i += comment.length
      const start = i
      while (i < src.length && src[i] !== "\n") i++
      if (!seenToken) docLines.push(src.slice(start, i).trim())
      continue
    }
    seenToken = true
    if (src.startsWith("#[", i)) { tokens.push({ kind: "punct", text: "#[" }); i += 2; continue }
    if (src[i] === QO || src[i] === QC || src[i] === "(" || src[i] === ")" || src[i] === "{" || src[i] === "}" || src[i] === ",") {
      tokens.push({ kind: "punct", text: src[i++] })
      continue
    }
    if (src[i] === '"') {
      i++
      let out = ""
      while (i < src.length && src[i] !== '"') {
        if (src[i] === "\\" && i + 1 < src.length) {
          const n = src[++i]
          out += n === "n" ? "\n" : n === "t" ? "\t" : n
          i++
        } else out += src[i++]
      }
      if (src[i] !== '"') throw new Error("Unterminated string literal")
      i++
      tokens.push({ kind: "str", value: out })
      continue
    }
    const start = i
    while (
      i < src.length &&
      !/\s/.test(src[i]) &&
      src[i] !== QO && src[i] !== QC &&
      src[i] !== "(" && src[i] !== ")" &&
      src[i] !== "{" && src[i] !== "}" &&
      src[i] !== ","
    ) i++
    tokens.push({ kind: "word", text: src.slice(start, i) })
  }

  return { doc: docLines.length > 0 ? docLines.join("\n") : undefined, tokens }
}

export function parsePostfix(
  src: string,
  env: ResolvedNameEnv,
  cfg: SyntaxConfig,
  store: SemanticStore,
): ParsedDefResult {
  const pf = cfg.postfix
  const QO = pf.quoteOpen
  const QC = pf.quoteClose
  const { doc, tokens } = lexPostfix(src, cfg)
  let pos = 0

  const peek = (): PfTok | undefined => tokens[pos]
  const next = (): PfTok => {
    const t = tokens[pos++]
    if (!t) throw new Error("Unexpected end of Postfix input")
    return t
  }
  const expectWord = (w: string) => {
    const t = next()
    if (t.kind !== "word" || t.text !== w) throw new Error(`Expected '${w}', got '${t.kind === "str" ? t.value : t.text}'`)
  }
  const expectPunct = (p: string) => {
    const t = next()
    if (t.kind !== "punct" || t.text !== p) throw new Error(`Expected '${p}', got '${t.kind === "str" ? t.value : t.text}'`)
  }

  const overlay = emptyOverlay()
  if (doc) overlay.doc = doc

  expectWord(pf.defOpen)
  const nameTok = next()
  if (nameTok.kind !== "word") throw new Error("Expected definition name after ':'")
  const defName = nameTok.text

  let selfArity = 0

  // Parse a postfix expression sequence until one of `stopWords`/`stopPuncts` is seen
  const parseSeq = (
    stack: string[],
    path: string,
    stopWords: Set<string>,
    stopPuncts: Set<string>,
  ): CoreNode => {
    const vstack: CoreNode[] = []
    let exprIdx = 0

    const pop = (ctx: string): CoreNode => {
      const v = vstack.pop()
      if (!v) throw new Error(`Stack underflow at '${ctx}'`)
      return v
    }

    while (pos < tokens.length) {
      const t = peek()!
      if (t.kind === "word" && stopWords.has(t.text)) break
      if (t.kind === "punct" && stopPuncts.has(t.text)) break

      // Handle `-> name rest` (local let-binding!)
      if (t.kind === "word" && t.text === pf.letArrow) {
        next()
        const nmTok = next()
        if (nmTok.kind !== "word") throw new Error(`Expected binder name after '${pf.letArrow}'`)
        const val = pop(pf.letArrow)
        overlay.binderNames[path] = nmTok.text
        const rest = parseSeq([...stack, nmTok.text], `${path}.0`, stopWords, stopPuncts)
        vstack.push(letBind(val, rest))
        break
      }

      next()

      if (t.kind === "str") {
        vstack.push(strLit(t.value))
        continue
      }

      if (t.kind === "punct") {
        if (t.text === QO) {
          // Quotation: either lambda `[ \ x y -> body ]` or deferred expression `[ expr ]`
          const p0 = peek()
          if (p0 && p0.kind === "word" && p0.text === "\\") {
            next()
            const pNames: string[] = []
            while (peek() && !(peek()!.kind === "word" && peek()!.text === pf.letArrow)) {
              const pt = next()
              if (pt.kind !== "word") throw new Error("Expected lambda parameter name")
              pNames.push(pt.text)
            }
            expectWord(pf.letArrow)
            let p = `${path}.l${exprIdx++}`
            for (const pn of pNames) {
              overlay.binderNames[p] = pn
              p = `${p}.0`
            }
            let body = parseSeq([...stack, ...pNames], p, new Set(), new Set([QC]))
            expectPunct(QC)
            for (let i = pNames.length - 1; i >= 0; i--) body = lam(body)
            vstack.push(body)
          } else {
            const inner = parseSeq(stack, `${path}.q${exprIdx++}`, new Set(), new Set([QC]))
            expectPunct(QC)
            vstack.push(inner)
          }
          continue
        }
        if (t.text === "#[") {
          const elems: CoreNode[] = []
          if (!(peek()?.kind === "punct" && peek()!.text === "]")) {
            while (true) {
              elems.push(parseSeq(stack, `${path}.l${elems.length}`, new Set(), new Set([",", "]"])))
              if (peek()?.kind === "punct" && peek()!.text === ",") { next(); continue }
              break
            }
          }
          expectPunct("]")
          vstack.push(mkListLit(elems))
          continue
        }
        if (t.text === "{") {
          const fields: [string, CoreNode][] = []
          if (!(peek()?.kind === "punct" && peek()!.text === "}")) {
            while (true) {
              const kTok = next()
              if (kTok.kind !== "word") throw new Error("Expected record field name")
              expectWord("=")
              const val = parseSeq(stack, `${path}.f.${kTok.text}`, new Set(), new Set([",", "}"]))
              fields.push([kTok.text, val])
              if (peek()?.kind === "punct" && peek()!.text === ",") { next(); continue }
              break
            }
          }
          expectPunct("}")
          vstack.push(rec(fields))
          continue
        }
        if (t.text === "(") {
          // Function type `( A -- B )` or `( A:Type -- B )`
          const p0 = peek()
          if (p0 && p0.kind === "word" && p0.text.includes(":")) {
            next()
            const [nm, firstTy] = p0.text.split(":", 2)
            // Re-inject firstTy as a word by resolving it directly or parsing remaining before `--`
            const dom = parseInlineType(firstTy, stack, `${path}.0`)
            expectWord("--")
            overlay.binderNames[path] = nm
            const cod = parseSeq([...stack, nm], `${path}.1`, new Set(), new Set([")"]))
            expectPunct(")")
            vstack.push(pi(dom, cod))
          } else {
            const dom = parseSeq(stack, `${path}.0`, new Set(["--"]), new Set([")"]))
            expectWord("--")
            const cod = parseSeq(stack, `${path}.1`, new Set(), new Set([")"]))
            expectPunct(")")
            vstack.push(pi(dom, shiftBvars(cod, 1, 0)))
          }
          continue
        }
        throw new Error(`Unexpected punctuation '${t.text}' in Postfix`)
      }

      // Word token
      const w = t.text
      if (/^\d+$/.test(w)) {
        vstack.push(natLit(Number(w)))
        continue
      }
      if (w === pf.ifWord) {
        const elseBr = pop(pf.ifWord)
        const thenBr = pop(pf.ifWord)
        const cond = pop(pf.ifWord)
        vstack.push(mkIf(cond, thenBr, elseBr))
        continue
      }
      if (w === "call") {
        const arg = pop("call")
        const fn = pop("call")
        vstack.push(app(fn, arg))
        continue
      }
      // Quoted function value `'word`
      if (w.startsWith("'") && w.length > 1) {
        const raw = w.slice(1)
        const idx = stack.lastIndexOf(raw)
        if (idx >= 0) { vstack.push(bvar(stack.length - 1 - idx)); continue }
        const h = (pf.useOperatorAliases ? PF_ALIAS_TO_HASH[raw] : undefined) ?? env.nameToHash.get(raw)
        if (!h) throw new Error(`Unknown quoted word '${raw}'`)
        vstack.push(ref(h))
        continue
      }

      // Local bound variable (excluding self-ref at index 0 if saturated call)
      const localIdx = stack.lastIndexOf(w)
      if (localIdx > 0 || (localIdx === 0 && w !== defName)) {
        vstack.push(bvar(stack.length - 1 - localIdx))
        continue
      }
      if (localIdx === 0 && w === defName) {
        const args: CoreNode[] = []
        for (let k = 0; k < selfArity; k++) args.unshift(pop(defName))
        let acc: CoreNode = bvar(stack.length - 1)
        for (const a of args) acc = app(acc, a)
        vstack.push(acc)
        continue
      }

      // Operator alias or store/primitive word
      const h = (pf.useOperatorAliases ? PF_ALIAS_TO_HASH[w] : undefined) ?? env.nameToHash.get(w)
      if (!h) throw new Error(`Unknown Postfix word '${w}'`)
      const ar = getArity(h, store)
      const args: CoreNode[] = []
      for (let k = 0; k < ar; k++) args.unshift(pop(w))
      let acc: CoreNode = ref(h)
      for (const a of args) acc = app(acc, a)
      vstack.push(acc)
    }

    if (vstack.length !== 1) {
      throw new Error(`Expected 1 value on stack at end of expression, found ${vstack.length}`)
    }
    return vstack[0]
  }

  const parseInlineType = (firstWord: string, stack: string[], path: string): CoreNode => {
    // Parse a type starting with `firstWord` and optionally followed by arity-1 type constructors (like `List`)
    const localIdx = stack.lastIndexOf(firstWord)
    let cur: CoreNode
    if (localIdx >= 0) cur = bvar(stack.length - 1 - localIdx)
    else {
      const h = env.nameToHash.get(firstWord)
      if (!h) throw new Error(`Unknown type '${firstWord}'`)
      cur = ref(h)
    }
    while (peek()?.kind === "word" && peek()!.text !== "--" && !peek()!.text.includes(":")) {
      const nxt = peek()!.text
      const h = env.nameToHash.get(nxt)
      if (h && getArity(h, store) === 1) {
        next()
        cur = app(ref(h), cur)
      } else break
    }
    return cur
  }

  // Optional stack-effect signature: `( a:Nat b:Nat -- Nat )`
  const params: { name: string; ty?: CoreNode }[] = []
  let type: CoreNode | null = null

  if (peek()?.kind === "punct" && peek()!.text === "(") {
    next()
    const tyStack: string[] = []
    let tp = "ty"
    while (peek() && !(peek()!.kind === "word" && peek()!.text === "--")) {
      const pt = next()
      if (pt.kind !== "word") throw new Error("Expected parameter in stack-effect header")
      const colonIdx = pt.text.indexOf(":")
      if (colonIdx >= 0) {
        const pName = pt.text.slice(0, colonIdx)
        const firstTy = pt.text.slice(colonIdx + 1)
        const dom = parseInlineType(firstTy, tyStack, `${tp}.0`)
        overlay.binderNames[tp] = pName
        params.push({ name: pName, ty: dom })
        tyStack.push(pName)
        tp = `${tp}.1`
      } else {
        params.push({ name: pt.text })
        tyStack.push(pt.text)
      }
    }
    expectWord("--")
    if (peek()?.kind === "word" && peek()!.text === "_") {
      next()
      expectPunct(")")
    } else {
      const retTy = parseSeq(tyStack, tp, new Set(), new Set([")"]))
      expectPunct(")")
      if (params.every(p => p.ty !== undefined)) {
        let acc = retTy
        for (let i = params.length - 1; i >= 0; i--) acc = pi(params[i].ty!, acc)
        type = acc
      }
    }
  }

  selfArity = params.length
  const pNames = params.map(p => p.name)
  let bodyPath = "val"
  for (const pn of pNames) {
    overlay.binderNames[bodyPath] = pn
    bodyPath = `${bodyPath}.0`
  }

  const rawInner = parseSeq([defName, ...pNames], bodyPath, new Set([pf.defClose]), new Set())
  expectWord(pf.defClose)

  let wrapped = rawInner
  for (let i = pNames.length - 1; i >= 0; i--) wrapped = lam(wrapped)

  let finalBody: CoreNode
  if (mentionsBvar(wrapped, 0)) {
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
