/// Programmable Spacetime Wiring Calculus:
/// Minimal, local, reversible-by-default wire language with explicit `forget`,
/// partial compute/uncompute (`set`/`clr`), `blank`/`assert0`, `seal` coarse-graining,
/// `loop` time reuse, `inv(...)` syntactic inverse, and `read` (programs reading code cells).

export type OpTag =
  | 'not'     // not(a): a ^= 1
  | 'cnot'    // cnot(c, t): t ^= c
  | 'toff'    // toff(a, b, t): t ^= a & b
  | 'fred'    // fred(c, x, y): if c swap(x, y)
  | 'swap'    // swap(x, y): wire permutation
  | 'set_and' // set_and(a, b -> out): partial, requires out == 0, sets out := a & b
  | 'clr_and' // clr_and(a, b -> out): partial inverse of set_and, requires out == a & b, sets out := 0
  | 'set_xor' // set_xor(a, b -> out): partial, requires out == 0, sets out := a ^ b
  | 'clr_xor' // clr_xor(a, b -> out): partial inverse of set_xor, requires out == a ^ b, sets out := 0
  | 'set_maj' // set_maj(a, b, c -> out): partial, requires out == 0, sets out := maj(a,b,c)
  | 'clr_maj' // clr_maj(a, b, c -> out): partial inverse of set_maj, requires out == maj(a,b,c)
  | 'blank'   // blank(w): allocate known-0 cell onto wire w
  | 'assert0' // assert0(w): reclaim known-0 wire w (partial inverse of blank)
  | 'forget'  // forget(w): THE ONLY IRREVERSIBLE OP — vents bit w off grid (counts 1 forgotten bit)
  | 'read'    // read(idx -> out): reflection — copies code-cell bit at rest onto blank wire out (requires out == 0)

export type Stmt =
  | { readonly tag: 'op'; readonly id: string; readonly op: OpTag; readonly args: string[]; readonly line: number; readonly lane?: number }
  | { readonly tag: 'par'; readonly id: string; readonly branches: Stmt[][]; readonly line: number }
  | { readonly tag: 'seal'; readonly id: string; readonly name: string; readonly body: Stmt[]; readonly line: number }
  | { readonly tag: 'loop'; readonly id: string; readonly count: number; readonly body: Stmt[]; readonly line: number }
  | { readonly tag: 'inv'; readonly id: string; readonly body: Stmt[]; readonly line: number }

export interface Program {
  readonly name: string
  readonly inputs: string[]
  readonly outputs: string[]
  readonly initBits: Record<string, 0 | 1>
  readonly body: Stmt[]
  readonly source: string
}

/// Flat executable instruction produced after expanding `inv(...)` and `loop`, preserving seal/par provenance.
export interface FlatOp {
  readonly id: string
  readonly op: OpTag
  readonly args: string[]
  readonly sealPath: string[]  // enclosing seal names (outermost -> innermost)
  readonly parGroup: number    // >0 when originated from parallel `a | b` block
  readonly parLane: number     // which branch of `par` (used by GPU SIMT restriction!)
  readonly loopIter?: number
  readonly predicate?: string  // optional mask wire inserted by FPGA -> GPU predication compiler
}

export interface CodeCell {
  readonly addr: number
  readonly op: OpTag
  readonly args: number[] // register indices
  readonly bits: number   // 8-bit packed encoding readable by `read(idx -> out)`
}

export interface ParseResult {
  readonly ok: boolean
  readonly program?: Program
  readonly error?: string
}

// ── Arity & Reversibility Tables ──

export const OP_ARITY: Record<OpTag, number> = {
  not: 1, cnot: 2, toff: 3, fred: 3, swap: 2,
  set_and: 3, clr_and: 3, set_xor: 3, clr_xor: 3, set_maj: 4, clr_maj: 4,
  blank: 1, assert0: 1, forget: 1, read: 2
}

export const OP_REVERSIBLE: Record<OpTag, boolean> = {
  not: true, cnot: true, toff: true, fred: true, swap: true,
  set_and: true, clr_and: true, set_xor: true, clr_xor: true, set_maj: true, clr_maj: true,
  blank: true, assert0: true, forget: false, read: true
}

export function invertOpTag(op: OpTag): OpTag | null {
  switch (op) {
    case 'not': case 'cnot': case 'toff': case 'fred': case 'swap': return op
    case 'set_and': return 'clr_and'
    case 'clr_and': return 'set_and'
    case 'set_xor': return 'clr_xor'
    case 'clr_xor': return 'set_xor'
    case 'set_maj': return 'clr_maj'
    case 'clr_maj': return 'set_maj'
    case 'blank': return 'assert0'
    case 'assert0': return 'blank'
    case 'read': return 'read' // XOR-copy onto blank uncomputes itself
    case 'forget': return null
  }
}

export const OP_OPCODE: Record<OpTag, number> = {
  not: 1, cnot: 2, toff: 3, fred: 4, swap: 5,
  set_and: 6, clr_and: 7, set_xor: 8, clr_xor: 9, set_maj: 10, clr_maj: 11,
  blank: 12, assert0: 13, forget: 14, read: 15
}

// ── Clean Recursive-Descent Parser for the Programmable Calculus ──

let _sid = 1
const mkId = (p = 's') => `${p}${_sid++}`

interface Tok { kind: 'id' | 'num' | 'sym' | 'eof'; text: string; line: number }

function tokenize(src: string): Tok[] {
  const toks: Tok[] = []
  let i = 0, line = 1
  while (i < src.length) {
    const ch = src[i]
    if (ch === '\n') { line++; i++; continue }
    if (ch === ' ' || ch === '\t' || ch === '\r') { i++; continue }
    if (ch === '/' && src[i + 1] === '/') {
      while (i < src.length && src[i] !== '\n') i++
      continue
    }
    if (ch === '#') {
      while (i < src.length && src[i] !== '\n') i++
      continue
    }
    if (ch === '-' && src[i + 1] === '>') { toks.push({ kind: 'sym', text: '->', line }); i += 2; continue }
    if ('(){}[],;|=:'.includes(ch)) { toks.push({ kind: 'sym', text: ch, line }); i++; continue }
    if (/[0-9]/.test(ch)) {
      let j = i
      while (j < src.length && /[0-9]/.test(src[j])) j++
      toks.push({ kind: 'num', text: src.slice(i, j), line })
      i = j; continue
    }
    if (/[a-zA-Z_]/.test(ch)) {
      let j = i
      while (j < src.length && /[a-zA-Z0-9_]/.test(src[j])) j++
      toks.push({ kind: 'id', text: src.slice(i, j), line })
      i = j; continue
    }
    throw new Error(`Line ${line}: unexpected character '${ch}'`)
  }
  toks.push({ kind: 'eof', text: '', line })
  return toks
}

export function parseProgram(source: string, fallbackName = 'custom'): ParseResult {
  _sid = 1
  try {
    const toks = tokenize(source)
    let pos = 0
    const peek = () => toks[pos]
    const next = () => toks[pos++]
    const expectSym = (s: string) => {
      const t = next()
      if (t.kind !== 'sym' || t.text !== s) throw new Error(`Line ${t.line}: expected '${s}', got '${t.text || 'EOF'}'`)
    }
    const expectId = () => {
      const t = next()
      if (t.kind !== 'id') throw new Error(`Line ${t.line}: expected identifier, got '${t.text || 'EOF'}'`)
      return t.text
    }

    let name = fallbackName
    const inputs: string[] = []
    const outputs: string[] = []
    let hasExplicitOut = false
    const initBits: Record<string, 0 | 1> = {}

    // Parse optional header lines: `name ...`, `in a=1, b=0, ...`, `out s, c`
    while (peek().kind === 'id' && (peek().text === 'name' || peek().text === 'in' || peek().text === 'out')) {
      const kw = next().text
      if (kw === 'name') {
        name = expectId()
        if (peek().text === ';') next()
      } else if (kw === 'in') {
        while (peek().kind === 'id') {
          const w = next().text
          inputs.push(w)
          if (peek().text === '=') {
            next()
            const n = next()
            if (n.kind !== 'num' || (n.text !== '0' && n.text !== '1')) throw new Error(`Line ${n.line}: input bit must be 0 or 1`)
            initBits[w] = Number(n.text) as 0 | 1
          } else {
            initBits[w] = 0
          }
          if (peek().text === ',') next()
          else break
        }
        if (peek().text === ';') next()
      } else if (kw === 'out') {
        hasExplicitOut = true
        while (peek().kind === 'id') {
          outputs.push(next().text)
          if (peek().text === ',') next()
          else break
        }
        if (peek().text === ';') next()
      }
    }

    const parseBlock = (stopSym: string | null): Stmt[] => {
      const seq: Stmt[] = []
      while (peek().kind !== 'eof' && (stopSym === null || peek().text !== stopSym)) {
        if (peek().text === ';') { next(); continue }
        const first = parseAtom()
        if (peek().text === '|') {
          const branches: Stmt[][] = [[first]]
          while (peek().text === '|') {
            next()
            branches.push([parseAtom()])
          }
          seq.push({ tag: 'par', id: mkId('par'), branches, line: first.line })
        } else {
          seq.push(first)
        }
        if (peek().text === ';') next()
      }
      if (stopSym !== null) expectSym(stopSym)
      return seq
    }

    const parseAtom = (): Stmt => {
      const t = peek()
      if (t.kind === 'sym' && t.text === '{') {
        next()
        const body = parseBlock('}')
        return body.length === 1 ? body[0] : { tag: 'seal', id: mkId('grp'), name: 'block', body, line: t.line }
      }
      if (t.kind !== 'id') throw new Error(`Line ${t.line}: expected op or keyword, got '${t.text}'`)
      const kw = next().text

      if (kw === 'seal') {
        const sname = expectId()
        expectSym('{')
        const body = parseBlock('}')
        return { tag: 'seal', id: mkId('seal'), name: sname, body, line: t.line }
      }
      if (kw === 'loop') {
        const cntTok = next()
        if (cntTok.kind !== 'num') throw new Error(`Line ${cntTok.line}: loop requires integer repeat count`)
        const count = Math.max(1, Math.min(32, Number(cntTok.text)))
        expectSym('{')
        const body = parseBlock('}')
        return { tag: 'loop', id: mkId('loop'), count, body, line: t.line }
      }
      if (kw === 'inv') {
        expectSym('{')
        const body = parseBlock('}')
        return { tag: 'inv', id: mkId('inv'), body, line: t.line }
      }

      if (!(kw in OP_ARITY)) {
        throw new Error(`Line ${t.line}: unknown instruction '${kw}' (known: ${Object.keys(OP_ARITY).join(', ')}, seal, loop, inv)`)
      }
      const op = kw as OpTag
      expectSym('(')
      const args: string[] = []
      while (peek().text !== ')' && peek().kind !== 'eof') {
        if (peek().kind === 'id' || peek().kind === 'num') {
          args.push(next().text)
        } else {
          throw new Error(`Line ${peek().line}: expected wire name or index in ${op}(...)`)
        }
        if (peek().text === ',' || peek().text === '->') next()
        else break
      }
      expectSym(')')
      if (args.length !== OP_ARITY[op]) {
        throw new Error(`Line ${t.line}: ${op} expects ${OP_ARITY[op]} argument(s), got ${args.length}`)
      }
      // Distinctness check: a gate cannot alias two ports onto the same wire!
      const wireArgs = op === 'read' ? [args[1]] : args
      if (new Set(wireArgs).size !== wireArgs.length) {
        throw new Error(`Line ${t.line}: ${op}(${args.join(', ')}) aliases a wire onto two ports (violates linearity)`)
      }
      return { tag: 'op', id: mkId('op'), op, args, line: t.line }
    }

    const body = parseBlock(null)

    // Infer inputs/outputs if user omitted `in` / `out`
    const allWires = collectWires(body)
    if (inputs.length === 0) {
      for (const w of allWires) { inputs.push(w); initBits[w] = 0 }
    }
    if (!hasExplicitOut && outputs.length === 0) {
      // Default outputs = all input wires not consumed by forget/assert0
      const consumed = new Set<string>()
      const markConsumed = (list: Stmt[]) => {
        for (const s of list) {
          if (s.tag === 'op' && (s.op === 'forget' || s.op === 'assert0')) consumed.add(s.args[0])
          else if (s.tag === 'par') s.branches.forEach(markConsumed)
          else if (s.tag === 'seal' || s.tag === 'loop') markConsumed(s.body)
        }
      }
      markConsumed(body)
      for (const w of inputs) if (!consumed.has(w)) outputs.push(w)
    }

    return { ok: true, program: { name, inputs, outputs, initBits, body, source } }
  } catch (e) {
    return { ok: false, error: e instanceof Error ? e.message : String(e) }
  }
}

export function collectWires(stmts: Stmt[]): string[] {
  const seen = new Set<string>()
  const walk = (list: Stmt[]) => {
    for (const s of list) {
      if (s.tag === 'op') {
        const ws = s.op === 'read' ? [s.args[1]] : s.args
        for (const w of ws) seen.add(w)
      } else if (s.tag === 'par') {
        for (const br of s.branches) walk(br)
      } else {
        walk(s.body)
      }
    }
  }
  walk(stmts)
  return [...seen]
}

// ── Syntactic Inverse inv(P) & Flattening ──

export function invertStmts(stmts: Stmt[]): { ok: true; stmts: Stmt[] } | { ok: false; reason: string } {
  const out: Stmt[] = []
  for (let i = stmts.length - 1; i >= 0; i--) {
    const s = stmts[i]
    if (s.tag === 'op') {
      const invOp = invertOpTag(s.op)
      if (!invOp) return { ok: false, reason: `line ${s.line}: forget(${s.args[0]}) is irreversible and has no inverse` }
      out.push({ ...s, id: `${s.id}_i`, op: invOp })
    } else if (s.tag === 'par') {
      const invBranches: Stmt[][] = []
      for (const br of s.branches) {
        const r = invertStmts(br)
        if (!r.ok) return r
        invBranches.push(r.stmts)
      }
      out.push({ ...s, id: `${s.id}_i`, branches: invBranches })
    } else if (s.tag === 'seal') {
      const r = invertStmts(s.body)
      if (!r.ok) return r
      out.push({ ...s, id: `${s.id}_i`, name: `${s.name}†`, body: r.stmts })
    } else if (s.tag === 'loop') {
      const r = invertStmts(s.body)
      if (!r.ok) return r
      out.push({ ...s, id: `${s.id}_i`, body: r.stmts })
    } else if (s.tag === 'inv') {
      // inv(inv(P)) = P
      out.push(...s.body)
    }
  }
  return { ok: true, stmts: out }
}

export interface FlattenResult {
  readonly ok: boolean
  readonly ops: FlatOp[]
  readonly wires: string[]
  readonly forgetCount: number
  readonly reversible: boolean
  readonly error?: string
}

export function flattenProgram(prog: Program): FlattenResult {
  const ops: FlatOp[] = []
  const wireSet = new Set<string>([...prog.inputs, ...prog.outputs])
  let parSeq = 1
  let opSeq = 1
  let forgetCount = 0

  const go = (stmts: Stmt[], seals: string[], parGroup: number, parLane: number, loopIter?: number): string | null => {
    for (const s of stmts) {
      if (s.tag === 'op') {
        if (s.op === 'forget') forgetCount++
        const ws = s.op === 'read' ? [s.args[1]] : s.args
        for (const w of ws) wireSet.add(w)
        ops.push({ id: `f${opSeq++}`, op: s.op, args: s.args, sealPath: [...seals], parGroup, parLane, loopIter })
      } else if (s.tag === 'par') {
        const pg = parSeq++
        // Linearity check: parallel branches must operate on disjoint wires!
        const used = new Set<string>()
        for (let b = 0; b < s.branches.length; b++) {
          const bw = collectWires(s.branches[b])
          for (const w of bw) {
            if (used.has(w)) return `Line ${s.line}: parallel branches share wire '${w}' (race / linearity violation)`
            used.add(w)
          }
          const err = go(s.branches[b], seals, pg, b, loopIter)
          if (err) return err
        }
      } else if (s.tag === 'seal') {
        const err = go(s.body, [...seals, s.name], parGroup, parLane, loopIter)
        if (err) return err
      } else if (s.tag === 'loop') {
        for (let k = 0; k < s.count; k++) {
          const err = go(s.body, seals, parGroup, parLane, k)
          if (err) return err
        }
      } else if (s.tag === 'inv') {
        const inv = invertStmts(s.body)
        if (!inv.ok) return inv.reason
        const err = go(inv.stmts, seals, parGroup, parLane, loopIter)
        if (err) return err
      }
    }
    return null
  }

  const err = go(prog.body, [], 0, 0)
  if (err) return { ok: false, ops: [], wires: [], forgetCount: 0, reversible: false, error: err }

  // Strict wire-liveness linearity check (Check 5: blank/assert0/forget lifecycle!)
  const live = new Set<string>(prog.inputs)
  for (const o of ops) {
    if (o.op === 'blank') {
      const w = o.args[0]
      if (live.has(w)) return { ok: false, ops: [], wires: [], forgetCount: 0, reversible: false, error: `blank(${w}): wire '${w}' is already live` }
      live.add(w)
    } else if (o.op === 'assert0' || o.op === 'forget') {
      const w = o.args[0]
      if (!live.has(w)) return { ok: false, ops: [], wires: [], forgetCount: 0, reversible: false, error: `${o.op}(${w}): wire '${w}' is not live (missing input/blank or already consumed)` }
      live.delete(w)
    } else if (o.op === 'read') {
      const w = o.args[1]
      if (!live.has(w)) return { ok: false, ops: [], wires: [], forgetCount: 0, reversible: false, error: `read(${o.args[0]} -> ${w}): target wire '${w}' must be a live wire (input or blank)` }
    } else {
      for (const w of o.args) {
        if (!live.has(w)) return { ok: false, ops: [], wires: [], forgetCount: 0, reversible: false, error: `${o.op}(${o.args.join(', ')}): wire '${w}' is not live (declare in 'in' or allocate via blank(${w}))` }
      }
    }
  }
  for (const w of prog.outputs) {
    if (!live.has(w)) return { ok: false, ops: [], wires: [], forgetCount: 0, reversible: false, error: `out '${w}' is not live at end of program (was consumed by assert0/forget or never created)` }
  }

  return { ok: true, ops, wires: [...wireSet], forgetCount, reversible: forgetCount === 0 }
}

/// Encode compiled ops into physical code cells (Check 6: programs are cells at rest readable by `read`).
export function encodeCodeCells(ops: FlatOp[], wires: string[]): CodeCell[] {
  const wIdx = new Map(wires.map((w, i) => [w, i]))
  return ops.map((o, addr) => {
    const argNums = o.args.map((a, idx) => (o.op === 'read' && idx === 0) ? Number(a) : (wIdx.get(a) ?? 0))
    const packed = ((OP_OPCODE[o.op] & 0xf) << 4) | ((argNums[0] ?? 0) & 0xf)
    return { addr, op: o.op, args: argNums, bits: packed }
  })
}

// ── Curated Editable Program Library ──

export interface PresetProgram {
  readonly id: string
  readonly title: string
  readonly blurb: string
  readonly source: string
}

export const PRESET_PROGRAMS: PresetProgram[] = [
  {
    id: 'rev_adder',
    title: 'Reversible 2-Bit Ripple Adder (0 forgotten)',
    blurb: 'Pure partial-bijection adder: allocates blank ancillas (c1, t1), computes a+b, and uncomputes & reclaims both ancillas (0 bits forgotten). Flip (†) runs it physically backward.',
    source: `// Reversible 2-bit adder: (a1a0 + b1b0 = c2 s1 s0) with ZERO bits forgotten!
// Both ancillas (c1, t1) are allocated blank, used, uncomputed, and reclaimed via assert0.
name rev_adder
in a0=1, b0=1, a1=1, b1=0, s0=0, s1=0, c2=0
out s0, s1, c2

seal stage_xor {
  blank(c1) | blank(t1)
  set_xor(a0, b0 -> s0) | set_xor(a1, b1 -> t1)
}
seal stage_carry {
  set_and(a0, b0 -> c1)
  set_xor(t1, c1 -> s1)
  set_maj(a1, b1, c1 -> c2)
}
seal uncompute {
  clr_xor(a1, b1 -> t1) | clr_and(a0, b0 -> c1)
  assert0(t1) | assert0(c1)
}`
  },
  {
    id: 'simt_vec',
    title: '4-Lane Vector Ops (GPU-native vs Divergent)',
    blurb: '4 parallel lanes doing identical CNOTs pass GPU lockstep restriction directly; edit one lane to `not` to trigger GPU predication!',
    source: `// 4 homogeneous parallel lanes — meets GPU lockstep natively!
// Try changing one lane from cnot(...) to not(...) to see FPGA -> GPU predication kick in.
name simt_vec
in a0=1, b0=0, a1=1, b1=1, a2=0, b2=1, a3=1, b3=0
out b0, b1, b2, b3

seal warp_pass1 {
  cnot(a0, b0) | cnot(a1, b1) | cnot(a2, b2) | cnot(a3, b3)
}
seal warp_pass2 {
  not(b0) | not(b1) | not(b2) | not(b3)
}`
  },
  {
    id: 'divergent_fpga',
    title: 'Heterogeneous FPGA Pipeline (FPGA → GPU & CPU)',
    blurb: 'Different gates running in parallel (Fredkin + Toffoli + CNOT). Native on FPGA; compiles via predication to GPU and fetch-execute to CPU.',
    source: `// Heterogeneous spatial pipeline: native on FPGA, predicated on GPU, sequential on CPU!
name hetero_fpga
in c=1, x=1, y=0, p=1, q=1, r=0
out c, x, y, r

seal stage_a {
  fred(c, x, y) | toff(p, q, r)
}
seal stage_b {
  cnot(x, r) | not(y)
}`
  },
  {
    id: 'thick_restore',
    title: 'Thick Gate (3 Parallel Lanes + Majority + Forget)',
    blurb: 'Models a "thick" error-suppressing gate: copies input onto 3 lanes, couples via majority, and vents disagreement via explicit `forget` (heat!).',
    source: `// Thick reliable gate: fan-out to 3 parallel lanes, couple with majority,
// then explicitly forget the redundant lanes (heat = 2 forgotten bits).
name thick_restore
in x=1, d1=0, d2=0, out=0
out out

seal fanout {
  cnot(x, d1)
  cnot(x, d2)
}
seal parallel_not {
  not(x) | not(d1) | not(d2)
}
seal couple_and_vent {
  set_maj(x, d1, d2 -> out)
  forget(x) | forget(d1) | forget(d2)
}`
  },
  {
    id: 'reflect_read',
    title: 'Programs Reading Programs (Self-Inspection)',
    blurb: 'Check 6: copies opcode bits from its own code cells at rest onto blank wires via `read(idx -> out)` without consuming the code.',
    source: `// Self-inspecting program: reads bits of its own code cells (at rest!) onto blank wires,
// then combines them with input data reversibly (0 bits forgotten).
name self_reader
in x=1, bit0=0, bit1=0, acc=0
out bit0, bit1, acc

seal inspect_code {
  read(0 -> bit0) | read(2 -> bit1)
}
seal compute_from_code {
  toff(x, bit0, acc)
  cnot(bit1, acc)
}`
  },
  {
    id: 'inv_roundtrip',
    title: 'Compute → Copy → Uncompute (Bennett Clean)',
    blurb: 'Computes a Toffoli+Fredkin block, copies the answer onto a clean wire, then runs `inv { ... }` to uncompute all garbage back to 0!',
    source: `// Bennett's trick: compute, copy answer onto blank wire, uncompute garbage with inv { ... }!
name bennett_clean
in a=1, b=1, c=0, ans=0
out a, b, c, ans

seal forward {
  toff(a, b, c)
  fred(c, a, b)
}
cnot(b, ans)
seal cleanup {
  inv {
    toff(a, b, c)
    fred(c, a, b)
  }
}`
  }
]
