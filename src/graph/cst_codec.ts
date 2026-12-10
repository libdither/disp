/// Structured lossless binary CST codec (`DISPCST1`) for Disp (`src/graph/cst_codec.ts`).
///
/// 4-stream columnar binary format:
///   Header (28 bytes): magic "DISPCST1" (8B) | version (1B) | flags (1B) | reserved (2B) |
///                      stream1Len (u32 LE) | stream2Len (u32 LE) | stream3Len (u32 LE) | stream4Len (u32 LE)
///   Stream 1 (Structure): preorder packed opcodes (`GNode`, `GLeaf`, `GMissing`, `GError`, `GEscape`)
///                         with 1-byte fast-path opcodes for the hottest symbols/literals
///   Stream 2 (Symbols):   deduplicated UTF-8 table for slot names, identifiers, keywords, and 1-char symbols
///                         sorted by descending frequency so hot tokens take 1-byte indices
///   Stream 3 (Literals):  deduplicated UTF-8 table for numbers, strings, multi-char symbols, escapes, diagnostics
///   Stream 4 (Trivia):    deduplicated trivia piece table (`Ws`, `LineCmt`, `BlockCmt`) + per-token runs;
///                         skipped in O(1) when `decodeDispCst(bytes, { skipTrivia: true })` is called.

import { createHash } from "node:crypto"

// ---- Public CST types (structurally identical to `website/src/lib/disp/syn-wasm.ts`) ----

export type CstTriviaKind = "Ws" | "LineCmt" | "BlockCmt"

export interface CstTriviaPiece {
  kind: CstTriviaKind
  text: string
}

export type CstTokKind = "id" | "num" | "str" | "sym" | "escape" | "eof"

export interface CstGreenTok {
  leading: CstTriviaPiece[]
  kind: CstTokKind
  text: string
  trailing: CstTriviaPiece[]
  start: number
  end: number
}

export type CstGreenNode =
  | { tag: "GLeaf"; tok: CstGreenTok }
  | { tag: "GNode"; kind: string; children: CstGreenNode[] }
  | { tag: "GMissing"; expected: string; offset: number }
  | { tag: "GError"; toks: CstGreenTok[]; reason: string; offset: number }
  | { tag: "GEscape"; toks: CstGreenTok[]; commentPrefix: string }

export interface DispCstDecodeOptions {
  /** Skip decoding Stream 4 (trivia side-stream) in O(1), returning empty trivia arrays. */
  skipTrivia?: boolean
}

export interface DispCstHeaderInfo {
  version: number
  flags: number
  stream1Offset: number
  stream1Len: number
  stream2Offset: number
  stream2Len: number
  stream3Offset: number
  stream3Len: number
  stream4Offset: number
  stream4Len: number
}

// ---- Format constants ----

export const DISPCST_MAGIC = "DISPCST1"
export const DISPCST_VERSION = 1
const HEADER_BYTES = 28

const FLAG_HAS_TRIVIA = 0x01
const FLAG_EXPLICIT_OFFSETS = 0x02
const FLAG_HAS_TRAILING_TRIVIA = 0x04

// Stream 1 opcodes
const OP_LEAF_ID = 0x00
const OP_LEAF_SYM_S2 = 0x01
const OP_LEAF_SYM_S3 = 0x02
const OP_LEAF_NUM = 0x03
const OP_LEAF_STR = 0x04
const OP_LEAF_ESCAPE = 0x05
const OP_LEAF_EOF_EMPTY = 0x06
const OP_LEAF_EOF_TEXT = 0x07

const OP_GNODE = 0x10
const OP_GMISSING = 0x11
const OP_GERROR = 0x12
const OP_GESCAPE = 0x13
const OP_DELIM_PAREN = 0x14
const OP_DELIM_BRACKET = 0x15
const OP_DELIM_BLOCK = 0x16
const OP_DELIM_END = 0x17

// 1-byte hot leaf opcodes (opcode + table index packed into a single byte)
const OP_HOT_ID_BASE = 0x40     // 0x40..0x9F -> top 96 Stream 2 ids
const OP_HOT_ID_LIMIT = 96
const OP_HOT_SYM2_BASE = 0xa0   // 0xA0..0xBF -> top 32 Stream 2 single-char symbols
const OP_HOT_SYM2_LIMIT = 32
const OP_HOT_SYM3_BASE = 0xc0   // 0xC0..0xDF -> top 32 Stream 3 multi-char symbols
const OP_HOT_SYM3_LIMIT = 32
const OP_HOT_NUM_BASE = 0xe0    // 0xE0..0xFF -> top 32 Stream 3 numbers
const OP_HOT_NUM_LIMIT = 32

const TRIVIA_KIND_TO_CODE: Record<CstTriviaKind, number> = {
  Ws: 0,
  LineCmt: 1,
  BlockCmt: 2,
}
const CODE_TO_TRIVIA_KIND: readonly CstTriviaKind[] = ["Ws", "LineCmt", "BlockCmt"]

const TEXT_ENCODER = new TextEncoder()
const TEXT_DECODER = new TextDecoder()

// ---- Lossless Disp lexer & flattener ----

/// Multi-char symbols in Disp, sorted longest-first for maximal munch (matches `src/parse.ts` & `vm_lex`).
const DISP_MULTI_SYMS: readonly string[] = [
  "<->[",
  ":=>",
  "<->",
  "...",
  ":=",
  "::",
  "==",
  "!=",
  "<=",
  ">=",
  "&&",
  "||",
  "|>",
  "++",
  "--",
  "=>",
  "->",
  "<-",
]

function isWsCode(c: number): boolean {
  return c === 32 || c === 10 || c === 9 || c === 13
}

function isDigitCode(c: number): boolean {
  return c >= 48 && c <= 57
}

function isIdentHeadCode(c: number): boolean {
  return c === 95 || (c >= 97 && c <= 122) || (c >= 65 && c <= 90)
}

function isIdentContCode(c: number): boolean {
  return isIdentHeadCode(c) || isDigitCode(c) || c === 39 // allow primed identifiers like `x'`
}

function isDispEscapeMarker(source: string, idx: number, allowNewlines: boolean): boolean {
  let k = idx
  const len = source.length
  while (k < len) {
    const c = source.charCodeAt(k)
    if (c === 32 || c === 9 || (allowNewlines && (c === 10 || c === 13))) k++
    else break
  }
  return source.startsWith("@disp", k)
}

function matchMultiSym(source: string, idx: number): string | null {
  for (let s = 0; s < DISP_MULTI_SYMS.length; s++) {
    const sym = DISP_MULTI_SYMS[s]!
    if (source.startsWith(sym, idx)) return sym
  }
  return null
}

/// Losslessly lex a Disp source string into a structured `CstGreenNode` tree (`source_file` root
/// with balanced `paren`/`bracket`/`block` subtrees and `GEscape` islands).
/// Guarantees `flattenGreenCst(lexDispToGreenCst(src)) === src` for every string `src`.
export function lexDispToGreenCst(source: string): CstGreenNode {
  const len = source.length
  let pos = 0

  interface DelimFrame {
    kind: string
    closeText: string | null
    children: CstGreenNode[]
  }
  const root: DelimFrame = { kind: "source_file", closeText: null, children: [] }
  const stack: DelimFrame[] = [root]

  const pushNode = (node: CstGreenNode): void => {
    stack[stack.length - 1]!.children.push(node)
  }

  const pushToken = (tok: CstGreenTok): void => {
    if (tok.kind === "escape") {
      const commentPrefix = tok.text.startsWith("/*") ? "/*" : "//"
      pushNode({ tag: "GEscape", toks: [tok], commentPrefix })
      return
    }
    if (tok.kind === "sym") {
      if (tok.text === "(") {
        stack.push({ kind: "paren", closeText: ")", children: [{ tag: "GLeaf", tok }] })
        return
      }
      if (tok.text === "[") {
        stack.push({ kind: "bracket", closeText: "]", children: [{ tag: "GLeaf", tok }] })
        return
      }
      if (tok.text === "{") {
        stack.push({ kind: "block", closeText: "}", children: [{ tag: "GLeaf", tok }] })
        return
      }
      const top = stack[stack.length - 1]!
      if (top.closeText !== null && tok.text === top.closeText) {
        top.children.push({ tag: "GLeaf", tok })
        stack.pop()
        pushNode({ tag: "GNode", kind: top.kind, children: top.children })
        return
      }
    }
    pushNode({ tag: "GLeaf", tok })
  }

  while (pos < len) {
    // 1. Lex leading trivia: whitespace, `//` line comments, `/* */` block comments (excluding `@disp` escapes)
    const leading: CstTriviaPiece[] = []
    while (pos < len) {
      const c = source.charCodeAt(pos)
      if (isWsCode(c)) {
        const wsStart = pos
        pos++
        while (pos < len && isWsCode(source.charCodeAt(pos))) pos++
        leading.push({ kind: "Ws", text: source.slice(wsStart, pos) })
        continue
      }
      if (c === 47 && pos + 1 < len) {
        const c2 = source.charCodeAt(pos + 1)
        if (c2 === 47) {
          if (isDispEscapeMarker(source, pos + 2, false)) break
          const cmtStart = pos
          pos += 2
          while (pos < len && source.charCodeAt(pos) !== 10) pos++
          leading.push({ kind: "LineCmt", text: source.slice(cmtStart, pos) })
          continue
        }
        if (c2 === 42) {
          if (isDispEscapeMarker(source, pos + 2, true)) break
          const cmtStart = pos
          pos += 2
          const closeIdx = source.indexOf("*/", pos)
          pos = closeIdx >= 0 ? closeIdx + 2 : len
          leading.push({ kind: "BlockCmt", text: source.slice(cmtStart, pos) })
          continue
        }
      }
      break
    }

    if (pos >= len) {
      if (leading.length > 0) {
        pushToken({ leading, kind: "eof", text: "", trailing: [], start: pos, end: pos })
      }
      break
    }

    const start = pos
    const c = source.charCodeAt(pos)

    // 2. `@disp` comment escape tokens
    if (c === 47 && pos + 1 < len) {
      const c2 = source.charCodeAt(pos + 1)
      if (c2 === 47 && isDispEscapeMarker(source, pos + 2, false)) {
        pos += 2
        while (pos < len && source.charCodeAt(pos) !== 10) pos++
        pushToken({ leading, kind: "escape", text: source.slice(start, pos), trailing: [], start, end: pos })
        continue
      }
      if (c2 === 42 && isDispEscapeMarker(source, pos + 2, true)) {
        pos += 2
        const closeIdx = source.indexOf("*/", pos)
        pos = closeIdx >= 0 ? closeIdx + 2 : len
        pushToken({ leading, kind: "escape", text: source.slice(start, pos), trailing: [], start, end: pos })
        continue
      }
    }

    // 3. String literal `"..."` (handles `\"` / `\\` escapes, lossless if unterminated)
    if (c === 34) {
      pos++
      while (pos < len) {
        const ch = source.charCodeAt(pos)
        if (ch === 92 && pos + 1 < len) {
          pos += 2
        } else if (ch === 34) {
          pos++
          break
        } else {
          pos++
        }
      }
      pushToken({ leading, kind: "str", text: source.slice(start, pos), trailing: [], start, end: pos })
      continue
    }

    // 4. Character literal `'a'` or `'\n'`
    if (c === 39) {
      if (pos + 3 < len && source.charCodeAt(pos + 1) === 92 && source.charCodeAt(pos + 3) === 39) {
        pos += 4
        pushToken({ leading, kind: "str", text: source.slice(start, pos), trailing: [], start, end: pos })
        continue
      }
      if (
        pos + 2 < len &&
        source.charCodeAt(pos + 1) !== 39 &&
        source.charCodeAt(pos + 1) !== 10 &&
        source.charCodeAt(pos + 2) === 39
      ) {
        pos += 3
        pushToken({ leading, kind: "str", text: source.slice(start, pos), trailing: [], start, end: pos })
        continue
      }
    }

    // 5. Numeric literal
    if (isDigitCode(c)) {
      pos++
      while (pos < len && isDigitCode(source.charCodeAt(pos))) pos++
      pushToken({ leading, kind: "num", text: source.slice(start, pos), trailing: [], start, end: pos })
      continue
    }

    // 6. Identifier / keyword
    if (isIdentHeadCode(c)) {
      pos++
      while (pos < len && isIdentContCode(source.charCodeAt(pos))) pos++
      pushToken({ leading, kind: "id", text: source.slice(start, pos), trailing: [], start, end: pos })
      continue
    }

    // 7. Longest-first multi-char symbol
    const multi = matchMultiSym(source, pos)
    if (multi !== null) {
      pos += multi.length
      pushToken({ leading, kind: "sym", text: multi, trailing: [], start, end: pos })
      continue
    }

    // 8. Single Unicode codepoint symbol fallback (handles surrogate pairs cleanly)
    const cp = source.codePointAt(pos)!
    pos += cp > 0xffff ? 2 : 1
    pushToken({ leading, kind: "sym", text: source.slice(start, pos), trailing: [], start, end: pos })
  }

  // Unwind any unclosed delimiter frames in exact source order so no token is ever dropped.
  while (stack.length > 1) {
    const unclosed = stack.pop()!
    const parent = stack[stack.length - 1]!
    for (let i = 0; i < unclosed.children.length; i++) {
      parent.children.push(unclosed.children[i]!)
    }
  }

  return { tag: "GNode", kind: root.kind, children: root.children }
}

/// Flatten a single `CstGreenTok` back into its exact original source slice.
export function flattenGreenTok(tok: CstGreenTok): string {
  let out = ""
  for (let i = 0; i < tok.leading.length; i++) out += tok.leading[i]!.text
  out += tok.text
  for (let i = 0; i < tok.trailing.length; i++) out += tok.trailing[i]!.text
  return out
}

/// Iteratively flatten any `CstGreenNode` back into its exact original source string.
export function flattenGreenCst(node: CstGreenNode): string {
  const parts: string[] = []
  const stack: CstGreenNode[] = [node]
  while (stack.length > 0) {
    const cur = stack.pop()!
    switch (cur.tag) {
      case "GLeaf": {
        const tk = cur.tok
        for (let i = 0; i < tk.leading.length; i++) parts.push(tk.leading[i]!.text)
        if (tk.text.length > 0) parts.push(tk.text)
        for (let i = 0; i < tk.trailing.length; i++) parts.push(tk.trailing[i]!.text)
        break
      }
      case "GNode": {
        for (let i = cur.children.length - 1; i >= 0; i--) {
          stack.push(cur.children[i]!)
        }
        break
      }
      case "GMissing":
        break
      case "GError":
      case "GEscape": {
        for (let t = 0; t < cur.toks.length; t++) {
          const tk = cur.toks[t]!
          for (let i = 0; i < tk.leading.length; i++) parts.push(tk.leading[i]!.text)
          if (tk.text.length > 0) parts.push(tk.text)
          for (let i = 0; i < tk.trailing.length; i++) parts.push(tk.trailing[i]!.text)
        }
        break
      }
    }
  }
  return parts.join("")
}

// ---- Low-level binary reader/writer ----

class ByteWriter {
  private buf: Uint8Array
  private len = 0

  constructor(initialCap = 256) {
    this.buf = new Uint8Array(initialCap)
  }

  private ensure(extra: number): void {
    const needed = this.len + extra
    if (needed <= this.buf.length) return
    let next = this.buf.length * 2
    while (next < needed) next *= 2
    const grown = new Uint8Array(next)
    grown.set(this.buf.subarray(0, this.len))
    this.buf = grown
  }

  writeU8(v: number): void {
    this.ensure(1)
    this.buf[this.len++] = v & 0xff
  }

  writeUleb128(v: number): void {
    let n = v >>> 0
    if (v < 0 || !Number.isSafeInteger(v)) {
      throw new Error(`DISPCST: invalid uleb128 value ${v}`)
    }
    if (v <= 0xffffffff) {
      this.ensure(5)
      while (n >= 0x80) {
        this.buf[this.len++] = (n & 0x7f) | 0x80
        n >>>= 7
      }
      this.buf[this.len++] = n
      return
    }
    let big = BigInt(v)
    this.ensure(10)
    while (big >= 0x80n) {
      this.buf[this.len++] = Number(big & 0x7fn) | 0x80
      big >>= 7n
    }
    this.buf[this.len++] = Number(big)
  }

  writeSleb128(v: number): void {
    let big = BigInt(Math.trunc(v))
    this.ensure(10)
    while (true) {
      const byte = Number(big & 0x7fn)
      big >>= 7n
      const signBit = (byte & 0x40) !== 0
      if ((big === 0n && !signBit) || (big === -1n && signBit)) {
        this.buf[this.len++] = byte
        break
      }
      this.buf[this.len++] = byte | 0x80
    }
  }

  writeBytes(src: Uint8Array): void {
    this.ensure(src.length)
    this.buf.set(src, this.len)
    this.len += src.length
  }

  toUint8Array(): Uint8Array {
    return this.buf.subarray(0, this.len)
  }
}

class ByteReader {
  pos: number
  constructor(
    private readonly buf: Uint8Array,
    start: number,
    private readonly end: number,
  ) {
    this.pos = start
  }

  readU8(): number {
    if (this.pos >= this.end) throw new Error("DISPCST: unexpected end of stream")
    return this.buf[this.pos++]!
  }

  readUleb128(): number {
    let result = 0
    let shift = 0
    while (true) {
      if (this.pos >= this.end) throw new Error("DISPCST: truncated uleb128")
      const b = this.buf[this.pos++]!
      if (shift < 28) {
        result |= (b & 0x7f) << shift
        if ((b & 0x80) === 0) return result >>> 0
      } else {
        result += (b & 0x7f) * 2 ** shift
        if ((b & 0x80) === 0) return result
        if (shift > 49) throw new Error("DISPCST: uleb128 overflow")
      }
      shift += 7
    }
  }

  readSleb128(): number {
    let result = 0n
    let shift = 0n
    let b = 0
    while (true) {
      if (this.pos >= this.end) throw new Error("DISPCST: truncated sleb128")
      b = this.buf[this.pos++]!
      result |= BigInt(b & 0x7f) << shift
      shift += 7n
      if ((b & 0x80) === 0) break
      if (shift > 63n) throw new Error("DISPCST: sleb128 overflow")
    }
    if ((b & 0x40) !== 0) {
      result |= -1n << shift
    }
    return Number(result)
  }

  readUtf8(byteLen: number): string {
    const next = this.pos + byteLen
    if (next > this.end) throw new Error("DISPCST: truncated UTF-8 string")
    const s = TEXT_DECODER.decode(this.buf.subarray(this.pos, next))
    this.pos = next
    return s
  }
}

// ---- Frequency-sorted string & trivia tables ----

function buildFrequencyTable(counts: Map<string, number>): {
  entries: string[]
  indexByStr: Map<string, number>
} {
  const entries = Array.from(counts.keys())
  entries.sort((a, b) => {
    const diff = counts.get(b)! - counts.get(a)!
    if (diff !== 0) return diff
    return a < b ? -1 : a > b ? 1 : 0
  })
  const indexByStr = new Map<string, number>()
  for (let i = 0; i < entries.length; i++) indexByStr.set(entries[i]!, i)
  return { entries, indexByStr }
}

function writeStringTable(w: ByteWriter, entries: readonly string[]): void {
  w.writeUleb128(entries.length)
  for (let i = 0; i < entries.length; i++) {
    const raw = TEXT_ENCODER.encode(entries[i]!)
    w.writeUleb128(raw.length)
    w.writeBytes(raw)
  }
}

function readStringTable(r: ByteReader): string[] {
  const count = r.readUleb128()
  const out = new Array<string>(count)
  for (let i = 0; i < count; i++) {
    const byteLen = r.readUleb128()
    out[i] = r.readUtf8(byteLen)
  }
  return out
}

function triviaKey(piece: CstTriviaPiece): string {
  return `${TRIVIA_KIND_TO_CODE[piece.kind]}:${piece.text}`
}

function buildTriviaTable(
  counts: Map<string, { piece: CstTriviaPiece; count: number }>,
): { entries: CstTriviaPiece[]; indexByKey: Map<string, number> } {
  const items = Array.from(counts.entries())
  items.sort((a, b) => {
    const diff = b[1].count - a[1].count
    if (diff !== 0) return diff
    const ka = TRIVIA_KIND_TO_CODE[a[1].piece.kind]
    const kb = TRIVIA_KIND_TO_CODE[b[1].piece.kind]
    if (ka !== kb) return ka - kb
    return a[1].piece.text < b[1].piece.text ? -1 : a[1].piece.text > b[1].piece.text ? 1 : 0
  })
  const entries = new Array<CstTriviaPiece>(items.length)
  const indexByKey = new Map<string, number>()
  for (let i = 0; i < items.length; i++) {
    entries[i] = items[i]![1].piece
    indexByKey.set(items[i]![0], i)
  }
  return { entries, indexByKey }
}

// ---- Header inspection ----

/// Parse and validate the 28-byte `DISPCST1` header without decoding any stream payload.
export function inspectDispCstHeader(bytes: Uint8Array): DispCstHeaderInfo {
  if (bytes.byteLength < HEADER_BYTES) {
    throw new Error(`DISPCST: buffer too short (${bytes.byteLength} < ${HEADER_BYTES})`)
  }
  for (let i = 0; i < 8; i++) {
    if (bytes[i] !== DISPCST_MAGIC.charCodeAt(i)) {
      throw new Error("DISPCST: invalid magic header (expected DISPCST1)")
    }
  }
  const version = bytes[8]!
  if (version !== DISPCST_VERSION) {
    throw new Error(`DISPCST: unsupported version ${version}`)
  }
  const flags = bytes[9]!
  const dv = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength)
  const stream1Len = dv.getUint32(12, true)
  const stream2Len = dv.getUint32(16, true)
  const stream3Len = dv.getUint32(20, true)
  const stream4Len = dv.getUint32(24, true)

  const stream1Offset = HEADER_BYTES
  const stream2Offset = stream1Offset + stream1Len
  const stream3Offset = stream2Offset + stream2Len
  const stream4Offset = stream3Offset + stream3Len
  const totalLen = stream4Offset + stream4Len

  if (totalLen !== bytes.byteLength) {
    throw new Error(`DISPCST: length mismatch (header expects ${totalLen}, got ${bytes.byteLength})`)
  }

  return {
    version,
    flags,
    stream1Offset,
    stream1Len,
    stream2Offset,
    stream2Len,
    stream3Offset,
    stream3Len,
    stream4Offset,
    stream4Len,
  }
}

// ---- 4-Stream Encoder ----

/// Encode any `CstGreenNode` into the deterministic 4-stream `DISPCST1` binary format.
export function encodeDispCst(root: CstGreenNode): Uint8Array {
  const symCounts = new Map<string, number>()
  const litCounts = new Map<string, number>()
  const triviaCounts = new Map<string, { piece: CstTriviaPiece; count: number }>()

  const bumpSym = (s: string) => symCounts.set(s, (symCounts.get(s) ?? 0) + 1)
  const bumpLit = (s: string) => litCounts.set(s, (litCounts.get(s) ?? 0) + 1)
  const bumpTrivia = (p: CstTriviaPiece) => {
    const k = triviaKey(p)
    const ex = triviaCounts.get(k)
    if (ex) ex.count++
    else triviaCounts.set(k, { piece: p, count: 1 })
  }

  let hasTrivia = false
  let hasTrailingTrivia = false
  let explicitOffsets = false
  let cursor = 0

  const countToken = (tok: CstGreenTok): void => {
    let leadLen = 0
    if (tok.leading.length > 0) {
      hasTrivia = true
      for (let i = 0; i < tok.leading.length; i++) {
        const p = tok.leading[i]!
        bumpTrivia(p)
        leadLen += p.text.length
      }
    }
    const expectedStart = cursor + leadLen
    const expectedEnd = expectedStart + tok.text.length
    if (tok.start !== expectedStart || tok.end !== expectedEnd) {
      explicitOffsets = true
    }
    let trailLen = 0
    if (tok.trailing.length > 0) {
      hasTrivia = true
      hasTrailingTrivia = true
      for (let i = 0; i < tok.trailing.length; i++) {
        const p = tok.trailing[i]!
        bumpTrivia(p)
        trailLen += p.text.length
      }
    }
    cursor = expectedEnd + trailLen

    switch (tok.kind) {
      case "id":
        bumpSym(tok.text)
        break
      case "sym":
        if (tok.text.length <= 1) bumpSym(tok.text)
        else bumpLit(tok.text)
        break
      case "num":
      case "str":
      case "escape":
        bumpLit(tok.text)
        break
      case "eof":
        if (tok.text.length > 0) bumpLit(tok.text)
        break
    }
  }

  // Pass 1: preorder scan to gather frequencies & check sequential offset invariant
  {
    const stack: CstGreenNode[] = [root]
    while (stack.length > 0) {
      const node = stack.pop()!
      switch (node.tag) {
        case "GLeaf":
          countToken(node.tok)
          break
        case "GNode":
          bumpSym(node.kind)
          for (let i = node.children.length - 1; i >= 0; i--) {
            stack.push(node.children[i]!)
          }
          break
        case "GMissing":
          bumpLit(node.expected)
          break
        case "GError":
          bumpLit(node.reason)
          for (let i = 0; i < node.toks.length; i++) countToken(node.toks[i]!)
          break
        case "GEscape":
          bumpLit(node.commentPrefix)
          for (let i = 0; i < node.toks.length; i++) countToken(node.toks[i]!)
          break
      }
    }
  }

  // Build frequency-sorted tables (hot entries get indices 0..63 / 0..126 -> 1-byte encodings)
  const symTable = buildFrequencyTable(symCounts)
  const litTable = buildFrequencyTable(litCounts)
  const trivTable = buildTriviaTable(triviaCounts)

  const s1 = new ByteWriter(512)
  const s2 = new ByteWriter(256)
  const s3 = new ByteWriter(256)
  const s4 = new ByteWriter(hasTrivia ? 512 : 0)

  // Write Stream 2 (Interned Symbol & Slot Table) and Stream 3 (Literal Pool)
  writeStringTable(s2, symTable.entries)
  writeStringTable(s3, litTable.entries)

  // Write Stream 4 trivia table header (if any trivia exists)
  if (hasTrivia) {
    s4.writeUleb128(trivTable.entries.length)
    for (let i = 0; i < trivTable.entries.length; i++) {
      const piece = trivTable.entries[i]!
      const kindBits = TRIVIA_KIND_TO_CODE[piece.kind] << 6
      const raw = TEXT_ENCODER.encode(piece.text)
      if (raw.length < 63) {
        s4.writeU8(kindBits | raw.length)
      } else {
        s4.writeU8(kindBits | 63)
        s4.writeUleb128(raw.length)
      }
      s4.writeBytes(raw)
    }
  }

  let pendingEmptyTrivia = 0
  const flushEmptyTrivia = (): void => {
    while (pendingEmptyTrivia > 0) {
      const chunk = pendingEmptyTrivia > 64 ? 64 : pendingEmptyTrivia
      s4.writeU8(chunk - 1)
      pendingEmptyTrivia -= chunk
    }
  }

  const writeTriviaRun = (pieces: readonly CstTriviaPiece[]): void => {
    const n = pieces.length
    if (n === 0) {
      pendingEmptyTrivia++
      return
    }
    flushEmptyTrivia()
    if (n === 1) {
      const idx = trivTable.indexByKey.get(triviaKey(pieces[0]!))!
      if (idx < 64) {
        s4.writeU8(0x40 + idx)
        return
      }
      s4.writeU8(0x81)
      s4.writeUleb128(idx)
      return
    }
    if (n < 127) {
      s4.writeU8(0x80 | n)
    } else {
      s4.writeU8(0xff)
      s4.writeUleb128(n)
    }
    for (let i = 0; i < n; i++) {
      s4.writeUleb128(trivTable.indexByKey.get(triviaKey(pieces[i]!))!)
    }
  }

  let prevEnd = 0
  const emitTokenMeta = (tok: CstGreenTok): void => {
    if (explicitOffsets) {
      s1.writeSleb128(tok.start - prevEnd)
      s1.writeSleb128(tok.end - tok.start)
      prevEnd = tok.end
    }

    if (hasTrivia) {
      writeTriviaRun(tok.leading)
      if (hasTrailingTrivia) {
        writeTriviaRun(tok.trailing)
      }
    }
  }

  const emitToken = (tok: CstGreenTok): void => {
    switch (tok.kind) {
      case "id": {
        const idx = symTable.indexByStr.get(tok.text)!
        if (idx < OP_HOT_ID_LIMIT) {
          s1.writeU8(OP_HOT_ID_BASE + idx)
        } else {
          s1.writeU8(OP_LEAF_ID)
          s1.writeUleb128(idx)
        }
        break
      }
      case "sym": {
        if (tok.text.length <= 1) {
          const idx = symTable.indexByStr.get(tok.text)!
          if (idx < OP_HOT_SYM2_LIMIT) {
            s1.writeU8(OP_HOT_SYM2_BASE + idx)
          } else {
            s1.writeU8(OP_LEAF_SYM_S2)
            s1.writeUleb128(idx)
          }
        } else {
          const idx = litTable.indexByStr.get(tok.text)!
          if (idx < OP_HOT_SYM3_LIMIT) {
            s1.writeU8(OP_HOT_SYM3_BASE + idx)
          } else {
            s1.writeU8(OP_LEAF_SYM_S3)
            s1.writeUleb128(idx)
          }
        }
        break
      }
      case "num": {
        const idx = litTable.indexByStr.get(tok.text)!
        if (idx < OP_HOT_NUM_LIMIT) {
          s1.writeU8(OP_HOT_NUM_BASE + idx)
        } else {
          s1.writeU8(OP_LEAF_NUM)
          s1.writeUleb128(idx)
        }
        break
      }
      case "str": {
        s1.writeU8(OP_LEAF_STR)
        s1.writeUleb128(litTable.indexByStr.get(tok.text)!)
        break
      }
      case "escape": {
        s1.writeU8(OP_LEAF_ESCAPE)
        s1.writeUleb128(litTable.indexByStr.get(tok.text)!)
        break
      }
      case "eof": {
        if (tok.text.length === 0) {
          s1.writeU8(OP_LEAF_EOF_EMPTY)
        } else {
          s1.writeU8(OP_LEAF_EOF_TEXT)
          s1.writeUleb128(litTable.indexByStr.get(tok.text)!)
        }
        break
      }
    }

    emitTokenMeta(tok)
  }

  const matchDelimNode = (
    node: Extract<CstGreenNode, { tag: "GNode" }>,
  ): { op: number; openTok: CstGreenTok; closeTok: CstGreenTok } | null => {
    const len = node.children.length
    if (len < 2) return null
    let op: number
    let openText: string
    let closeText: string
    if (node.kind === "paren") {
      op = OP_DELIM_PAREN
      openText = "("
      closeText = ")"
    } else if (node.kind === "bracket") {
      op = OP_DELIM_BRACKET
      openText = "["
      closeText = "]"
    } else if (node.kind === "block") {
      op = OP_DELIM_BLOCK
      openText = "{"
      closeText = "}"
    } else {
      return null
    }
    const first = node.children[0]!
    const last = node.children[len - 1]!
    if (
      first.tag === "GLeaf" &&
      first.tok.kind === "sym" &&
      first.tok.text === openText &&
      last.tag === "GLeaf" &&
      last.tok.kind === "sym" &&
      last.tok.text === closeText
    ) {
      return { op, openTok: first.tok, closeTok: last.tok }
    }
    return null
  }

  // Pass 2: preorder emit into Stream 1 and Stream 4
  {
    type EmitTask = { tag: "node"; node: CstGreenNode } | { tag: "delim_close"; tok: CstGreenTok }
    const stack: EmitTask[] = [{ tag: "node", node: root }]
    while (stack.length > 0) {
      const task = stack.pop()!
      if (task.tag === "delim_close") {
        s1.writeU8(OP_DELIM_END)
        emitTokenMeta(task.tok)
        continue
      }
      const node = task.node
      switch (node.tag) {
        case "GLeaf":
          emitToken(node.tok)
          break
        case "GNode": {
          const delim = matchDelimNode(node)
          if (delim) {
            s1.writeU8(delim.op)
            emitTokenMeta(delim.openTok)
            stack.push({ tag: "delim_close", tok: delim.closeTok })
            for (let i = node.children.length - 2; i >= 1; i--) {
              stack.push({ tag: "node", node: node.children[i]! })
            }
          } else {
            s1.writeU8(OP_GNODE)
            s1.writeUleb128(symTable.indexByStr.get(node.kind)!)
            s1.writeUleb128(node.children.length)
            for (let i = node.children.length - 1; i >= 0; i--) {
              stack.push({ tag: "node", node: node.children[i]! })
            }
          }
          break
        }
        case "GMissing":
          s1.writeU8(OP_GMISSING)
          s1.writeUleb128(litTable.indexByStr.get(node.expected)!)
          s1.writeUleb128(node.offset)
          break
        case "GError":
          s1.writeU8(OP_GERROR)
          s1.writeUleb128(litTable.indexByStr.get(node.reason)!)
          s1.writeUleb128(node.offset)
          s1.writeUleb128(node.toks.length)
          for (let i = 0; i < node.toks.length; i++) emitToken(node.toks[i]!)
          break
        case "GEscape":
          s1.writeU8(OP_GESCAPE)
          s1.writeUleb128(litTable.indexByStr.get(node.commentPrefix)!)
          s1.writeUleb128(node.toks.length)
          for (let i = 0; i < node.toks.length; i++) emitToken(node.toks[i]!)
          break
      }
    }
    if (hasTrivia) flushEmptyTrivia()
  }

  const b1 = s1.toUint8Array()
  const b2 = s2.toUint8Array()
  const b3 = s3.toUint8Array()
  const b4 = s4.toUint8Array()

  const flags =
    (hasTrivia ? FLAG_HAS_TRIVIA : 0) |
    (explicitOffsets ? FLAG_EXPLICIT_OFFSETS : 0) |
    (hasTrailingTrivia ? FLAG_HAS_TRAILING_TRIVIA : 0)

  const total = HEADER_BYTES + b1.length + b2.length + b3.length + b4.length
  const out = new Uint8Array(total)
  for (let i = 0; i < 8; i++) out[i] = DISPCST_MAGIC.charCodeAt(i)
  out[8] = DISPCST_VERSION
  out[9] = flags
  out[10] = 0
  out[11] = 0

  const dv = new DataView(out.buffer, out.byteOffset, out.byteLength)
  dv.setUint32(12, b1.length, true)
  dv.setUint32(16, b2.length, true)
  dv.setUint32(20, b3.length, true)
  dv.setUint32(24, b4.length, true)

  let off = HEADER_BYTES
  out.set(b1, off)
  off += b1.length
  out.set(b2, off)
  off += b2.length
  out.set(b3, off)
  off += b3.length
  out.set(b4, off)

  return out
}

// ---- 4-Stream Decoder (with O(1) Stream-4 trivia skip) ----

const EMPTY_TRIVIA: CstTriviaPiece[] = Object.freeze([]) as unknown as CstTriviaPiece[]
const EMPTY_TRIVIA_RUN = Object.freeze({ pieces: EMPTY_TRIVIA, charLen: 0 })

/// Decode a `DISPCST1` binary buffer back into a `CstGreenNode`.
/// When `opts.skipTrivia` is true, Stream 4 is completely skipped in O(1) with zero trivia decoding or allocation.
export function decodeDispCst(bytes: Uint8Array, opts?: DispCstDecodeOptions): CstGreenNode {
  const hdr = inspectDispCstHeader(bytes)
  const skipTrivia = opts?.skipTrivia === true
  const hasTrivia = (hdr.flags & FLAG_HAS_TRIVIA) !== 0
  const explicitOffsets = (hdr.flags & FLAG_EXPLICIT_OFFSETS) !== 0
  const hasTrailingTrivia = (hdr.flags & FLAG_HAS_TRAILING_TRIVIA) !== 0
  const readTrivia = hasTrivia && !skipTrivia

  const r1 = new ByteReader(bytes, hdr.stream1Offset, hdr.stream2Offset)
  const r2 = new ByteReader(bytes, hdr.stream2Offset, hdr.stream3Offset)
  const r3 = new ByteReader(bytes, hdr.stream3Offset, hdr.stream4Offset)

  const symTable = readStringTable(r2)
  const litTable = readStringTable(r3)

  // Stream 4 is only touched when `readTrivia` is true; otherwise completely skipped in O(1)!
  let r4: ByteReader | null = null
  let triviaTable: CstTriviaPiece[] | null = null
  if (readTrivia) {
    r4 = new ByteReader(bytes, hdr.stream4Offset, hdr.stream4Offset + hdr.stream4Len)
    const pieceCount = r4.readUleb128()
    triviaTable = new Array<CstTriviaPiece>(pieceCount)
    for (let i = 0; i < pieceCount; i++) {
      const head = r4.readU8()
      const kindCode = head >>> 6
      if (kindCode > 2) throw new Error(`DISPCST: invalid trivia kind code ${kindCode}`)
      const low = head & 0x3f
      const byteLen = low === 63 ? r4.readUleb128() : low
      triviaTable[i] = {
        kind: CODE_TO_TRIVIA_KIND[kindCode]!,
        text: r4.readUtf8(byteLen),
      }
    }
  }

  let pendingEmptyTrivia = 0
  const readTriviaRun = (): { pieces: CstTriviaPiece[]; charLen: number } => {
    if (pendingEmptyTrivia > 0) {
      pendingEmptyTrivia--
      return EMPTY_TRIVIA_RUN
    }
    const b = r4!.readU8()
    if (b < 0x40) {
      pendingEmptyTrivia = b
      return EMPTY_TRIVIA_RUN
    }
    if (b < 0x80) {
      const p = triviaTable![b - 0x40]
      if (!p) throw new Error(`DISPCST: trivia index out of bounds (${b - 0x40})`)
      return { pieces: [p], charLen: p.text.length }
    }
    const count = b === 0xff ? r4!.readUleb128() : b & 0x7f
    const pieces = new Array<CstTriviaPiece>(count)
    let charLen = 0
    for (let i = 0; i < count; i++) {
      const idx = r4!.readUleb128()
      const p = triviaTable![idx]
      if (!p) throw new Error(`DISPCST: trivia index out of bounds (${idx})`)
      pieces[i] = p
      charLen += p.text.length
    }
    return { pieces, charLen }
  }

  let cursor = 0
  let prevEnd = 0

  const finishToken = (kind: CstTokKind, text: string): CstGreenTok => {
    let leading: CstTriviaPiece[]
    let trailing: CstTriviaPiece[]
    let start: number
    let end: number

    if (explicitOffsets) {
      start = prevEnd + r1.readSleb128()
      end = start + r1.readSleb128()
      prevEnd = end
      if (readTrivia) {
        leading = readTriviaRun().pieces
        trailing = hasTrailingTrivia ? readTriviaRun().pieces : EMPTY_TRIVIA
      } else {
        leading = EMPTY_TRIVIA
        trailing = EMPTY_TRIVIA
      }
    } else if (readTrivia) {
      const lead = readTriviaRun()
      leading = lead.pieces
      start = cursor + lead.charLen
      end = start + text.length
      if (hasTrailingTrivia) {
        const trail = readTriviaRun()
        trailing = trail.pieces
        cursor = end + trail.charLen
      } else {
        trailing = EMPTY_TRIVIA
        cursor = end
      }
    } else {
      leading = EMPTY_TRIVIA
      trailing = EMPTY_TRIVIA
      start = cursor
      end = cursor + text.length
      cursor = end
    }

    return { leading, kind, text, trailing, start, end }
  }

  const decodeTokenFromOp = (op: number): CstGreenTok => {
    let kind: CstTokKind
    let text: string

    if (op >= OP_HOT_ID_BASE) {
      if (op < OP_HOT_SYM2_BASE) {
        kind = "id"
        text = symTable[op - OP_HOT_ID_BASE]!
      } else if (op < OP_HOT_SYM3_BASE) {
        kind = "sym"
        text = symTable[op - OP_HOT_SYM2_BASE]!
      } else if (op < OP_HOT_NUM_BASE) {
        kind = "sym"
        text = litTable[op - OP_HOT_SYM3_BASE]!
      } else {
        kind = "num"
        text = litTable[op - OP_HOT_NUM_BASE]!
      }
    } else {
      switch (op) {
        case OP_LEAF_ID:
          kind = "id"
          text = symTable[r1.readUleb128()]!
          break
        case OP_LEAF_SYM_S2:
          kind = "sym"
          text = symTable[r1.readUleb128()]!
          break
        case OP_LEAF_SYM_S3:
          kind = "sym"
          text = litTable[r1.readUleb128()]!
          break
        case OP_LEAF_NUM:
          kind = "num"
          text = litTable[r1.readUleb128()]!
          break
        case OP_LEAF_STR:
          kind = "str"
          text = litTable[r1.readUleb128()]!
          break
        case OP_LEAF_ESCAPE:
          kind = "escape"
          text = litTable[r1.readUleb128()]!
          break
        case OP_LEAF_EOF_EMPTY:
          kind = "eof"
          text = ""
          break
        case OP_LEAF_EOF_TEXT:
          kind = "eof"
          text = litTable[r1.readUleb128()]!
          break
        default:
          throw new Error(`DISPCST: unexpected token opcode 0x${op.toString(16)}`)
      }
    }

    if (text === undefined) {
      throw new Error(`DISPCST: string table index out of bounds for opcode 0x${op.toString(16)}`)
    }

    return finishToken(kind, text)
  }

  interface OpenFrame {
    node: Extract<CstGreenNode, { tag: "GNode" }>
    remaining: number
    closeText?: string
  }
  const openStack: OpenFrame[] = []
  let rootNode: CstGreenNode | null = null

  const attachCompleted = (done: CstGreenNode): void => {
    let cur: CstGreenNode = done
    while (openStack.length > 0) {
      const top = openStack[openStack.length - 1]!
      top.node.children.push(cur)
      if (top.remaining < 0) return
      top.remaining--
      if (top.remaining > 0) return
      openStack.pop()
      cur = top.node
    }
    rootNode = cur
  }

  while (rootNode === null) {
    const op = r1.readU8()
    if (op === OP_DELIM_PAREN || op === OP_DELIM_BRACKET || op === OP_DELIM_BLOCK) {
      const kind = op === OP_DELIM_PAREN ? "paren" : op === OP_DELIM_BRACKET ? "bracket" : "block"
      const openText = op === OP_DELIM_PAREN ? "(" : op === OP_DELIM_BRACKET ? "[" : "{"
      const closeText = op === OP_DELIM_PAREN ? ")" : op === OP_DELIM_BRACKET ? "]" : "}"
      const openTok = finishToken("sym", openText)
      openStack.push({
        node: { tag: "GNode", kind, children: [{ tag: "GLeaf", tok: openTok }] },
        remaining: -1,
        closeText,
      })
    } else if (op === OP_DELIM_END) {
      const top = openStack.pop()
      if (!top || top.remaining >= 0 || !top.closeText) {
        throw new Error("DISPCST: unexpected OP_DELIM_END")
      }
      const closeTok = finishToken("sym", top.closeText)
      top.node.children.push({ tag: "GLeaf", tok: closeTok })
      attachCompleted(top.node)
    } else if (op === OP_GNODE) {
      const kindIdx = r1.readUleb128()
      const kind = symTable[kindIdx]
      if (kind === undefined) throw new Error(`DISPCST: slot index out of bounds (${kindIdx})`)
      const childCount = r1.readUleb128()
      const node: Extract<CstGreenNode, { tag: "GNode" }> = {
        tag: "GNode",
        kind,
        children: [],
      }
      if (childCount === 0) {
        attachCompleted(node)
      } else {
        openStack.push({ node, remaining: childCount })
      }
    } else if (op === OP_GMISSING) {
      const expected = litTable[r1.readUleb128()]
      if (expected === undefined) throw new Error("DISPCST: GMissing expected index out of bounds")
      const offset = r1.readUleb128()
      attachCompleted({ tag: "GMissing", expected, offset })
    } else if (op === OP_GERROR) {
      const reason = litTable[r1.readUleb128()]
      if (reason === undefined) throw new Error("DISPCST: GError reason index out of bounds")
      const offset = r1.readUleb128()
      const tokCount = r1.readUleb128()
      const toks = new Array<CstGreenTok>(tokCount)
      for (let i = 0; i < tokCount; i++) {
        toks[i] = decodeTokenFromOp(r1.readU8())
      }
      attachCompleted({ tag: "GError", toks, reason, offset })
    } else if (op === OP_GESCAPE) {
      const commentPrefix = litTable[r1.readUleb128()]
      if (commentPrefix === undefined) throw new Error("DISPCST: GEscape commentPrefix index out of bounds")
      const tokCount = r1.readUleb128()
      const toks = new Array<CstGreenTok>(tokCount)
      for (let i = 0; i < tokCount; i++) {
        toks[i] = decodeTokenFromOp(r1.readU8())
      }
      attachCompleted({ tag: "GEscape", toks, commentPrefix })
    } else {
      const tok = decodeTokenFromOp(op)
      attachCompleted({ tag: "GLeaf", tok })
    }
  }

  return rootNode
}

// ---- Merkle Hashing (Semantic Trivia-Insensitive + Exact Lossless) ----

function sha256Hex(data: string): string {
  return createHash("sha256").update(data).digest("hex")
}

function hashTriviaList(pieces: readonly CstTriviaPiece[]): string {
  if (pieces.length === 0) return ""
  let acc = ""
  for (let i = 0; i < pieces.length; i++) {
    const p = pieces[i]!
    acc += `${p.kind}:${p.text.length}:${p.text};`
  }
  return acc
}

function hashTokExact(tok: CstGreenTok): string {
  return sha256Hex(
    `CST:EXACT:T:${tok.kind}\0${tok.text}\0${hashTriviaList(tok.leading)}\0${hashTriviaList(tok.trailing)}`,
  )
}

function hashTokSemantic(tok: CstGreenTok): string | null {
  if (tok.kind === "eof" && tok.text.length === 0) return null
  return sha256Hex(`CST:SEM:T:${tok.kind}\0${tok.text}`)
}

/// Compute a trivia-insensitive semantic Merkle SHA-256 hash of a `CstGreenNode`.
/// Whitespace, indentation, line comments, block comments, byte offsets, and trailing EOF trivia
/// do not affect this hash — so formatting/comment edits preserve the exact same semantic CST hash,
/// and `decodeDispCst(bytes, { skipTrivia: true })` yields the identical semantic hash.
export function computeCstSemanticHash(root: CstGreenNode): string {
  const results = new Map<CstGreenNode, string | null>()
  const stack: [CstGreenNode, boolean][] = [[root, false]]

  while (stack.length > 0) {
    const [node, expanded] = stack.pop()!
    if (results.has(node)) continue

    switch (node.tag) {
      case "GLeaf":
        results.set(node, hashTokSemantic(node.tok))
        break
      case "GMissing":
        results.set(node, sha256Hex(`CST:SEM:M:${node.expected}`))
        break
      case "GError": {
        const tokHashes: string[] = []
        for (let i = 0; i < node.toks.length; i++) {
          const h = hashTokSemantic(node.toks[i]!)
          if (h !== null) tokHashes.push(h)
        }
        results.set(node, sha256Hex(`CST:SEM:E:${node.reason}\0${tokHashes.join(":")}`))
        break
      }
      case "GEscape": {
        const tokHashes: string[] = []
        for (let i = 0; i < node.toks.length; i++) {
          const h = hashTokSemantic(node.toks[i]!)
          if (h !== null) tokHashes.push(h)
        }
        results.set(node, sha256Hex(`CST:SEM:X:${node.commentPrefix}\0${tokHashes.join(":")}`))
        break
      }
      case "GNode": {
        if (!expanded) {
          stack.push([node, true])
          for (let i = node.children.length - 1; i >= 0; i--) {
            stack.push([node.children[i]!, false])
          }
        } else {
          const childHashes: string[] = []
          for (let i = 0; i < node.children.length; i++) {
            const ch = results.get(node.children[i]!) ?? null
            if (ch !== null) childHashes.push(ch)
          }
          results.set(node, sha256Hex(`CST:SEM:N:${node.kind}\0${childHashes.join(":")}`))
        }
        break
      }
    }
  }

  return results.get(root) ?? sha256Hex("CST:SEM:EOF")
}

/// Compute an exact lossless Merkle SHA-256 hash of a `CstGreenNode`, covering structure,
/// tokens, leading/trailing trivia, and recovery nodes.
export function computeCstExactHash(root: CstGreenNode): string {
  const results = new Map<CstGreenNode, string>()
  const stack: [CstGreenNode, boolean][] = [[root, false]]

  while (stack.length > 0) {
    const [node, expanded] = stack.pop()!
    if (results.has(node)) continue

    switch (node.tag) {
      case "GLeaf":
        results.set(node, hashTokExact(node.tok))
        break
      case "GMissing":
        results.set(node, sha256Hex(`CST:EXACT:M:${node.expected}\0${node.offset}`))
        break
      case "GError": {
        const tokHashes = node.toks.map(hashTokExact)
        results.set(node, sha256Hex(`CST:EXACT:E:${node.reason}\0${node.offset}\0${tokHashes.join(":")}`))
        break
      }
      case "GEscape": {
        const tokHashes = node.toks.map(hashTokExact)
        results.set(node, sha256Hex(`CST:EXACT:X:${node.commentPrefix}\0${tokHashes.join(":")}`))
        break
      }
      case "GNode": {
        if (!expanded) {
          stack.push([node, true])
          for (let i = node.children.length - 1; i >= 0; i--) {
            stack.push([node.children[i]!, false])
          }
        } else {
          const childHashes = node.children.map((c) => results.get(c)!)
          results.set(node, sha256Hex(`CST:EXACT:N:${node.kind}\0${childHashes.join(":")}`))
        }
        break
      }
    }
  }

  return results.get(root)!
}
