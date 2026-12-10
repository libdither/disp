/// Tests for the structured lossless binary CST codec (`DISPCST1`, `src/graph/cst_codec.ts`)
/// and its integration into `GraphStore` (`src/graph/store.ts`).

import { describe, it, expect } from "vitest"
import { existsSync, mkdtempSync, readdirSync, readFileSync, rmSync, statSync, unlinkSync } from "node:fs"
import { tmpdir } from "node:os"
import { dirname, join, relative } from "node:path"
import { fileURLToPath } from "node:url"
import { gzipSync } from "node:zlib"
import {
  computeCstExactHash,
  computeCstSemanticHash,
  decodeDispCst,
  DISPCST_MAGIC,
  encodeDispCst,
  flattenGreenCst,
  GraphStore,
  inspectDispCstHeader,
  lexDispToGreenCst,
  type CstGreenNode,
  type CstGreenTok,
} from "../src/graph/index.js"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = join(HERE, "..")

function collectNonTestDispFiles(roots: string[]): string[] {
  const out: string[] = []
  const walk = (dir: string) => {
    if (!existsSync(dir)) return
    for (const entry of readdirSync(dir)) {
      const full = join(dir, entry)
      const st = statSync(full)
      if (st.isDirectory()) {
        walk(full)
      } else if (entry.endsWith(".disp") && !entry.endsWith(".test.disp")) {
        out.push(full)
      }
    }
  }
  for (const r of roots) walk(r)
  out.sort()
  return out
}

function collectTokens(node: CstGreenNode): CstGreenTok[] {
  const toks: CstGreenTok[] = []
  const stack: CstGreenNode[] = [node]
  while (stack.length > 0) {
    const cur = stack.pop()!
    if (cur.tag === "GLeaf") {
      toks.push(cur.tok)
    } else if (cur.tag === "GNode") {
      for (let i = cur.children.length - 1; i >= 0; i--) stack.push(cur.children[i]!)
    } else if (cur.tag === "GError" || cur.tag === "GEscape") {
      for (const t of cur.toks) toks.push(t)
    }
  }
  return toks
}

const CORPUS_FILES = collectNonTestDispFiles([join(REPO, "core"), join(REPO, "lib")])

describe("DISPCST1 lossless binary CST codec", () => {
  it("round-trips every non-test .disp file in core/ and lib/ byte-for-byte (100+ files)", () => {
    expect(CORPUS_FILES.length).toBeGreaterThanOrEqual(100)

    let totalRawBytes = 0
    let totalCstBytes = 0
    let totalCstGzBytes = 0
    let totalRawGzBytes = 0

    for (const filePath of CORPUS_FILES) {
      const src = readFileSync(filePath, "utf-8")
      const cst = lexDispToGreenCst(src)
      expect(flattenGreenCst(cst), `lex lossless failed: ${relative(REPO, filePath)}`).toBe(src)

      const encoded = encodeDispCst(cst)
      const hdr = inspectDispCstHeader(encoded)
      expect(hdr.version).toBe(1)
      expect(hdr.stream4Offset + hdr.stream4Len).toBe(encoded.byteLength)

      // Deterministic binary encoding
      expect(encodeDispCst(cst)).toEqual(encoded)

      const decoded = decodeDispCst(encoded)
      expect(flattenGreenCst(decoded), `codec round-trip failed: ${relative(REPO, filePath)}`).toBe(src)
      expect(decoded).toEqual(cst)
      expect(computeCstExactHash(decoded)).toBe(computeCstExactHash(cst))
      expect(computeCstSemanticHash(decoded)).toBe(computeCstSemanticHash(cst))

      const rawBuf = Buffer.from(src, "utf-8")
      totalRawBytes += rawBuf.byteLength
      totalCstBytes += encoded.byteLength
      totalCstGzBytes += gzipSync(encoded, { level: 6 }).byteLength
      totalRawGzBytes += gzipSync(rawBuf, { level: 6 }).byteLength
    }

    const cstRatio = totalCstBytes / totalRawBytes
    const cstGzRatio = totalCstGzBytes / totalRawBytes
    const rawGzRatio = totalRawGzBytes / totalRawBytes
    const gzVsRawGz = totalCstGzBytes / totalRawGzBytes

    console.log(
      [
        `[DISPCST1 corpus (${CORPUS_FILES.length} files)]`,
        `raw .disp: ${(totalRawBytes / 1024).toFixed(1)} KB`,
        `DISPCST raw: ${(totalCstBytes / 1024).toFixed(1)} KB (${(cstRatio * 100).toFixed(1)}%)`,
        `DISPCST.gz: ${(totalCstGzBytes / 1024).toFixed(1)} KB (${(cstGzRatio * 100).toFixed(1)}%)`,
        `.disp.gz: ${(totalRawGzBytes / 1024).toFixed(1)} KB (${(rawGzRatio * 100).toFixed(1)}%)`,
        `DISPCST.gz / .disp.gz: ${(gzVsRawGz * 100).toFixed(1)}%`,
      ].join(" | "),
    )

    // Sensible size bounds across the real Disp corpus:
    // - DISPCST raw should be compact (<= 1.15x raw UTF-8 source, despite storing full tree + offsets + trivia)
    // - DISPCST gzipped should compress dramatically (<= 0.45x raw UTF-8 source and within 1.35x of plain .disp.gz)
    expect(cstRatio).toBeLessThanOrEqual(1.15)
    expect(cstGzRatio).toBeLessThanOrEqual(0.45)
    expect(gzVsRawGz).toBeLessThanOrEqual(1.35)
  })

  it("supports O(1) skipTrivia decoding with zero trivia pieces, identical tokens, and unread Stream 4", () => {
    const encodedCorpus: { path: string; cst: CstGreenNode; bytes: Uint8Array }[] = []

    for (const filePath of CORPUS_FILES) {
      const src = readFileSync(filePath, "utf-8")
      const cst = lexDispToGreenCst(src)
      const bytes = encodeDispCst(cst)
      encodedCorpus.push({ path: relative(REPO, filePath), cst, bytes })
    }

    // 1. Structural & semantic equivalence check + proof that Stream 4 is genuinely untouched
    let totalBytes = 0
    let skippedStream4Bytes = 0
    let fullTriviaPieces = 0
    let fastTriviaPieces = 0

    for (const item of encodedCorpus) {
      const hdr = inspectDispCstHeader(item.bytes)
      totalBytes += item.bytes.length
      skippedStream4Bytes += item.bytes.length - hdr.stream4Offset

      // Corrupt every byte of Stream 4 on a copy to prove skipTrivia never touches Stream 4!
      const corrupted = new Uint8Array(item.bytes)
      corrupted.fill(0xff, hdr.stream4Offset)

      const fast = decodeDispCst(corrupted, { skipTrivia: true })
      const fullToks = collectTokens(item.cst)
      const fastToks = collectTokens(fast)

      expect(fastToks.length, item.path).toBe(fullToks.length)
      for (let i = 0; i < fastToks.length; i++) {
        fullTriviaPieces += fullToks[i]!.leading.length + fullToks[i]!.trailing.length
        fastTriviaPieces += fastToks[i]!.leading.length + fastToks[i]!.trailing.length
        expect(fastToks[i]!.leading).toEqual([])
        expect(fastToks[i]!.trailing).toEqual([])
        expect(fastToks[i]!.kind).toBe(fullToks[i]!.kind)
        expect(fastToks[i]!.text).toBe(fullToks[i]!.text)
      }
      expect(computeCstSemanticHash(fast), item.path).toBe(computeCstSemanticHash(item.cst))
    }

    // 2. Deterministic work-avoidance guarantees (zero trivia allocations, non-trivial unread Stream 4)
    expect(fullTriviaPieces).toBeGreaterThan(5000)
    expect(fastTriviaPieces).toBe(0)
    expect(skippedStream4Bytes).toBeGreaterThan(totalBytes * 0.1)

    // Diagnostic decode timings (logged for visibility; never asserted on wall-clock jitter)
    for (const item of encodedCorpus) {
      decodeDispCst(item.bytes)
      decodeDispCst(item.bytes, { skipTrivia: true })
    }
    const t0 = performance.now()
    for (const item of encodedCorpus) decodeDispCst(item.bytes)
    const fullMs = performance.now() - t0

    const t1 = performance.now()
    for (const item of encodedCorpus) decodeDispCst(item.bytes, { skipTrivia: true })
    const fastMs = performance.now() - t1

    console.log(
      `[DISPCST1 decode (${CORPUS_FILES.length} files)] full: ${fullMs.toFixed(1)} ms (${fullTriviaPieces} trivia) | skipTrivia: ${fastMs.toFixed(1)} ms (0 trivia, ${((skippedStream4Bytes / totalBytes) * 100).toFixed(1)}% Stream-4 bytes unread)`,
    )
  })

  it("keeps semanticHash invariant across comment, whitespace, and indentation edits while changing exactHash", () => {
    const baseSrc = `
// Compute double of a Nat
dbl := {n} => {
\tif (n == 0) { 0 } else { succ(succ(dbl(pred(n)))) }
}
`
    const reformattedAndCommented = `/* Header block comment explaining dbl */
// Extra line comment
   dbl   :=   {  n  }  =>  {
       /* inline block comment */
       if ( n == 0 ) {
           0 // zero case
       } else {
           succ( succ( dbl( pred( n ) ) ) )
       }
   }
// Trailing comment at EOF
`
    const semanticallyChanged = `
// Compute double of a Nat
dbl := {n} => {
\tif (n == 0) { 1 } else { succ(succ(dbl(pred(n)))) }
}
`
    const cstBase = lexDispToGreenCst(baseSrc)
    const cstReformatted = lexDispToGreenCst(reformattedAndCommented)
    const cstChanged = lexDispToGreenCst(semanticallyChanged)

    expect(computeCstSemanticHash(cstBase)).toBe(computeCstSemanticHash(cstReformatted))
    expect(computeCstExactHash(cstBase)).not.toBe(computeCstExactHash(cstReformatted))

    expect(computeCstSemanticHash(cstBase)).not.toBe(computeCstSemanticHash(cstChanged))
    expect(computeCstExactHash(cstBase)).not.toBe(computeCstExactHash(cstChanged))
  })

  it("round-trips all 5 GreenNode variants, trailing trivia, escapes, edge cases, and explicit offsets", () => {
    // 1. Edge-case raw inputs
    const edgeSources = [
      "",
      "   \n\t// only trivia\n/* block */  ",
      "x' := 'a' // @disp raw_escape(1, 2)\n/* @disp block_escape */\n",
      `s := "unterminated \\"escape`,
      `/* unterminated block comment`,
      `unbalanced := ( [ { 1 + 2 ]`,
      `unicode := △ -> → // emoji 🚀`,
    ]
    for (const src of edgeSources) {
      const cst = lexDispToGreenCst(src)
      expect(flattenGreenCst(cst)).toBe(src)
      const decoded = decodeDispCst(encodeDispCst(cst))
      expect(flattenGreenCst(decoded)).toBe(src)
      expect(decoded).toEqual(cst)
    }

    // 2. Synthetic CST exercising GNode, GLeaf, GMissing, GError, GEscape, trailing trivia, and non-sequential offsets
    const synthetic: CstGreenNode = {
      tag: "GNode",
      kind: "program",
      children: [
        {
          tag: "GLeaf",
          tok: {
            leading: [{ kind: "LineCmt", text: "// head" }, { kind: "Ws", text: "\n" }],
            kind: "id",
            text: "foo",
            trailing: [{ kind: "Ws", text: " " }, { kind: "BlockCmt", text: "/* tail */" }],
            start: 100,
            end: 103,
          },
        },
        { tag: "GMissing", expected: ")", offset: 115 },
        {
          tag: "GError",
          reason: "unexpected token",
          offset: 120,
          toks: [
            {
              leading: [{ kind: "Ws", text: " " }],
              kind: "sym",
              text: "???",
              trailing: [],
              start: 121,
              end: 124,
            },
          ],
        },
        {
          tag: "GEscape",
          commentPrefix: "//",
          toks: [
            {
              leading: [{ kind: "Ws", text: "\n" }],
              kind: "escape",
              text: "// @disp magic",
              trailing: [{ kind: "Ws", text: "\n" }],
              start: 125,
              end: 139,
            },
          ],
        },
      ],
    }

    const encoded = encodeDispCst(synthetic)
    expect(Buffer.from(encoded.subarray(0, 8)).toString("ascii")).toBe(DISPCST_MAGIC)
    const decoded = decodeDispCst(encoded)
    expect(decoded).toEqual(synthetic)
    expect(flattenGreenCst(decoded)).toBe(flattenGreenCst(synthetic))

    const fast = decodeDispCst(encoded, { skipTrivia: true })
    expect(computeCstSemanticHash(fast)).toBe(computeCstSemanticHash(synthetic))
    for (const tk of collectTokens(fast)) {
      expect(tk.leading).toEqual([])
      expect(tk.trailing).toEqual([])
    }

    // 3. Reject malformed buffers cleanly
    expect(() => decodeDispCst(new Uint8Array(4))).toThrow(/too short/i)
    const badMagic = new Uint8Array(encoded)
    badMagic[0] = 0x00
    expect(() => decodeDispCst(badMagic)).toThrow(/magic/i)
    const badVersion = new Uint8Array(encoded)
    badVersion[8] = 99
    expect(() => decodeDispCst(badVersion)).toThrow(/version/i)
  })

  it("integrates with GraphStore: persistence, deduplication, skipTrivia, index rebuild, and transparent .cst.gz", () => {
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-cst-store-"))
    try {
      const store = new GraphStore(tmpDir)

      // 1. Small source -> uncompressed `.cst` blob
      const smallSrc = `// greeting\nid := {x} => x\n`
      const smallNode = store.putCstNode(smallSrc, { sourcePath: "examples/id.disp" })
      expect(smallNode.kind).toBe("cst")
      expect(smallNode.gzipped).toBe(false)
      expect(smallNode.sourcePath).toBe("examples/id.disp")
      expect(smallNode.byteLen).toBeGreaterThan(0)

      // Deduplication: storing identical CST again returns the same node & blobRef
      const dupNode = store.putCstNode(lexDispToGreenCst(smallSrc), { sourcePath: "examples/id_copy.disp" })
      expect(dupNode.id).toBe(smallNode.id)
      expect(dupNode.blobRef).toBe(smallNode.blobRef)
      expect(store.allNodes("cst").length).toBe(1)

      // Comment-only variant -> new CstNode (different exactHash), SAME semanticHash!
      const smallCommented = `/* updated comment */\nid := {x} => x\n`
      const smallCommentedNode = store.putCstNode(smallCommented)
      expect(smallCommentedNode.exactHash).not.toBe(smallNode.exactHash)
      expect(smallCommentedNode.semanticHash).toBe(smallNode.semanticHash)

      // 2. Large real Disp file (e.g. core/kernel.disp or largest file in corpus) -> transparent `.cst.gz`!
      const largeSrc = readFileSync(join(REPO, "core", "kernel.disp"), "utf-8")
      const largeNode = store.putCstNode(largeSrc, { sourcePath: "core/kernel.disp" })
      expect(largeNode.gzipped).toBe(true)
      const gzShardPath = join(tmpDir, "blobs", largeNode.blobRef.slice(0, 2), `${largeNode.blobRef}.cst.gz`)
      expect(existsSync(gzShardPath)).toBe(true)

      // Verify full & skipTrivia retrieval from disk after wiping index.json and reopening GraphStore
      unlinkSync(store.indexPath)
      const reopened = new GraphStore(tmpDir)
      expect(reopened.allNodes("cst").length).toBe(3)

      const loadedFull = reopened.getCstNode(largeNode.id)
      expect(loadedFull).not.toBeNull()
      expect(loadedFull!.node.exactHash).toBe(largeNode.exactHash)
      expect(loadedFull!.node.semanticHash).toBe(largeNode.semanticHash)
      expect(flattenGreenCst(loadedFull!.cst)).toBe(largeSrc)

      const loadedFast = reopened.getCstNode(largeNode.id, { skipTrivia: true })
      expect(loadedFast).not.toBeNull()
      expect(computeCstSemanticHash(loadedFast!.cst)).toBe(largeNode.semanticHash)
      for (const tk of collectTokens(loadedFast!.cst)) {
        expect(tk.leading).toEqual([])
        expect(tk.trailing).toEqual([])
      }

      // Raw blob API round-trip
      const rawBytes = reopened.getCstBlob(largeNode.blobRef)
      expect(rawBytes).not.toBeNull()
      expect(rawBytes!.byteLength).toBe(largeNode.byteLen)
      expect(reopened.getCstNode("nonexistent")).toBeNull()
    } finally {
      rmSync(tmpDir, { recursive: true, force: true })
    }
  })
})
