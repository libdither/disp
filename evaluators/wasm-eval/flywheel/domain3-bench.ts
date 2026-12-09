/// Domain 3 (Dynamic Lifetimes, Trees & Structured Data Parsing) native Disp benchmark pilot
/// on `evaluators/wasm-eval` (Cranelift JIT + V8 Wasm), matching the exact Programming Language
/// Benchmarks (PLB 2025) algorithms for:
///   1. `lru`              — LCG workload over general-purpose O(1) hash-table + doubly-linked list LRU
///   2. `merkletrees`      — stretch tree, long-lived tree, and multi-depth build + calHash + check
///   3. `coro-prime-sieve` — McIlroy daisy-chained coroutine filter pipeline (`n` primes + FNV-1a)
///   4. `json-serde`       — self-contained byte-level JSON parser -> AST tape -> canonical serializer + FNV-1a
///
/// Every kernel is verified bit-for-bit against an independent JS reference oracle and 3-way
/// across Cranelift JIT and V8 WebAssembly.

import { performance } from "node:perf_hooks"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { W, buildWFunc, buildWModule, type WFunc, type WInstr, type WModule } from "./ast.js"

const lget = W.lget
const lset = W.lset
const ltee = W.ltee
const i64 = (n: number | bigint) => W.const(n)

export interface Domain3BenchRow {
  key: "lru" | "merkletrees" | "coro" | "json_serde"
  name: string
  variant: string
  params: string
  verified: boolean
  jsRefMs: number
  craneliftMs: number
  v8WasmMs: number
  wasmBytes: number
  speedupVsJs: number
  dispSpecGzBytes?: number
}

// ─── Shared V8 Wasm + Cranelift measurement helper ────────────────────────────

function runV8Wasm(
  wasmBuf: Uint8Array,
  args: bigint[],
  memInit: bigint[],
  reps: number,
): { value: bigint; ms: number; memOut: bigint[] } {
  const mod = new WebAssembly.Module(wasmBuf as unknown as BufferSource)
  const inst = new WebAssembly.Instance(mod, {})
  const run = inst.exports.run as (...a: bigint[]) => bigint
  const mem = inst.exports.memory as WebAssembly.Memory | undefined
  const loadMem = () => {
    if (!mem) return
    const u64 = new BigUint64Array(mem.buffer)
    u64.fill(0n)
    for (let i = 0; i < memInit.length; i++) u64[i] = memInit[i]!
  }
  loadMem()
  const value = BigInt.asUintN(64, run(...args))
  const memOut: bigint[] = []
  if (mem) {
    const u64 = new BigUint64Array(mem.buffer)
    for (let i = 0; i < Math.min(memInit.length, u64.length); i++) memOut.push(u64[i]!)
  }
  const t0 = performance.now()
  for (let r = 0; r < reps; r++) {
    loadMem()
    run(...args)
  }
  const ms = (performance.now() - t0) / reps
  return { value, ms, memOut }
}

function benchOne(
  s: WasmEvalSession,
  prog: WFunc | WModule,
  args: bigint[],
  memInit: bigint[],
  reps: number,
): { value: bigint; craneliftMs: number; v8Ms: number; wasmBytes: number } {
  const h = "fns" in prog ? buildWModule(s, prog) : buildWFunc(s, prog)
  const wasmBuf = s.wasmEmitBytes(h)
  if (!wasmBuf) throw new Error("wasmEmitBytes returned null")
  const wasmBytes = wasmBuf.byteLength

  let value: bigint
  let craneliftMs: number
  const progMemWords = "fns" in prog ? Math.max(...prog.fns.map(f => f.memWords)) : prog.memWords
  if (memInit.length > 64 || progMemWords > 1024) {
    // Use in-process `wasmMeasure` so timing measures Cranelift JIT directly without
    // per-rep N-API decimal-string marshaling of linear memory.
    const m = s.wasmMeasure(h, args, memInit, 200_000_000n, reps)
    if (!m || m.status !== "Done" || !m.agree || m.jitNs == null) {
      throw new Error(`Cranelift measure failed: status=${m?.status} agree=${m?.agree} err=${m?.jitError}`)
    }
    value = BigInt(m.value)
    craneliftMs = m.jitNs / 1e6
  } else {
    const w0 = s.wasmRunJit(h, args, memInit)
    if (!w0 || w0.status !== "Done") throw new Error(`Cranelift failed: ${w0?.status}`)
    const t0 = performance.now()
    for (let r = 0; r < reps; r++) s.wasmRunJit(h, args, memInit)
    craneliftMs = (performance.now() - t0) / reps
    value = BigInt(w0.value)
  }

  const v8 = runV8Wasm(wasmBuf, args, memInit, reps)
  if (v8.value !== value) {
    throw new Error(`Cranelift (${value}) != V8 (${v8.value})`)
  }
  return { value, craneliftMs, v8Ms: v8.ms, wasmBytes }
}

function packBytesToWords(bytes: Uint8Array, wordOffset: number, totalWords: number): bigint[] {
  const mem = new Array<bigint>(totalWords).fill(0n)
  for (let i = 0; i < bytes.length; i++) {
    const w = wordOffset + (i >> 3)
    mem[w] = (mem[w] ?? 0n) | (BigInt(bytes[i]!) << BigInt((i & 7) * 8))
  }
  return mem
}

// ─── 1. LRU Cache (Exact PLB 2025 LCG + O(1) Hash-Table + Doubly-Linked List) ─

/// Exact PLB 2025 `lru` JS reference oracle.
export function refLru(cap: number, n: number): { hit: number; miss: number } {
  const A = 1103515245n
  const C = 12345n
  const MASK31 = 0x7fffffffn
  const mod = BigInt(cap * 10)
  let s0 = 0n
  let s1 = 1n
  const m = new Map<bigint, bigint>()
  let hit = 0
  let miss = 0
  for (let i = 0; i < n; i++) {
    s0 = (A * s0 + C) & MASK31
    const k0 = s0 % mod
    if (m.has(k0)) {
      m.delete(k0)
    } else if (m.size >= cap) {
      m.delete(m.keys().next().value!)
    }
    m.set(k0, k0)

    s1 = (A * s1 + C) & MASK31
    const k1 = s1 % mod
    if (m.has(k1)) {
      const v = m.get(k1)!
      m.delete(k1)
      m.set(k1, v)
      hit++
    } else {
      miss++
    }
  }
  return { hit, miss }
}

/// Linear-memory O(1) LRU with open-addressing hash table (backward-shift delete, zero tombstones)
/// + doubly-linked recency list. Memory layout (u64 words):
///   - `0 .. HT_SIZE-1`: hash table slots holding `nodeId` (`0` = empty)
///   - `HT_SIZE + nid*4 .. +3`: node fields `[key, val, prev, next]` for `nid in 1..cap`
export function wasmLru(htBits = 12): WFunc {
  const htSize = 1 << htBits
  const htMask = BigInt(htSize - 1)
  const nodeBase = BigInt(htSize)
  const totalWords = htSize + 4096 * 4

  // Params: 0=cap, 1=n
  // Locals: 2..20 (19 locals)
  const nodeOff = (nidLocal: number, field: number): WInstr[] => [
    lget(nidLocal), i64(2), W.bin("Shl"), i64(nodeBase + BigInt(field)), W.bin("Add"),
  ]
  const loadField = (nidLocal: number, field: number): WInstr[] => [...nodeOff(nidLocal, field), W.load(0)]
  const storeField = (nidLocal: number, field: number, v: WInstr[]): WInstr[] => [...nodeOff(nidLocal, field), ...v, W.store(0)]
  const hashSlot = (keyLocal: number): WInstr[] => [
    lget(keyLocal), i64(2654435761n), W.bin("Mul"), i64(16), W.bin("ShrU"), i64(htMask), W.bin("And"),
  ]
  const unlink = (nidLocal: number): WInstr[] => [
    ...loadField(nidLocal, 2), lset(15),
    ...loadField(nidLocal, 3), lset(16),
    lget(15), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"), W.if(storeField(15, 3, [lget(16)]), [lget(16), lset(5)]),
    lget(16), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"), W.if(storeField(16, 2, [lget(15)]), [lget(15), lset(6)]),
  ]
  const pushFront = (nidLocal: number): WInstr[] => [
    ...storeField(nidLocal, 2, [i64(0)]),
    ...storeField(nidLocal, 3, [lget(5)]),
    lget(5), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"), W.if(storeField(5, 2, [lget(nidLocal)]), [lget(nidLocal), lset(6)]),
    lget(nidLocal), lset(5),
  ]
  const htLookup = (): WInstr[] => [
    ...hashSlot(12), lset(13),
    i64(0), lset(14),
    W.block([
      W.loop([
        lget(13), W.load(0), ltee(14),
        i64(0), W.bin("Eq"), W.brIf(1),
        ...loadField(14, 0), lget(12), W.bin("Eq"), W.brIf(1),
        lget(13), i64(1), W.bin("Add"), i64(htMask), W.bin("And"), lset(13),
        W.br(0),
      ]),
    ]),
  ]
  const htDelete = (): WInstr[] => [
    ...hashSlot(19), lset(13),
    W.block([
      W.loop([
        lget(13), W.load(0), ltee(14),
        i64(0), W.bin("Eq"), W.brIf(1),
        ...loadField(14, 0), lget(19), W.bin("Eq"), W.brIf(1),
        lget(13), i64(1), W.bin("Add"), i64(htMask), W.bin("And"), lset(13),
        W.br(0),
      ]),
    ]),
    lget(13), i64(0), W.store(0),
    lget(13), i64(1), W.bin("Add"), i64(htMask), W.bin("And"), lset(17),
    W.block([
      W.loop([
        lget(17), W.load(0), ltee(14),
        i64(0), W.bin("Eq"), W.brIf(1),
        ...loadField(14, 0), i64(2654435761n), W.bin("Mul"), i64(16), W.bin("ShrU"), i64(htMask), W.bin("And"), lset(18),
        lget(13), lget(18), W.bin("Sub"), i64(htMask), W.bin("And"),
        lget(17), lget(18), W.bin("Sub"), i64(htMask), W.bin("And"),
        W.bin("LtU"),
        W.if([
          lget(13), lget(14), W.store(0),
          lget(17), i64(0), W.store(0),
          lget(17), lset(13),
        ], []),
        lget(17), i64(1), W.bin("Add"), i64(htMask), W.bin("And"), lset(17),
        W.br(0),
      ]),
    ]),
  ]

  return W.func(2, 19, totalWords, [
    lget(0), i64(10), W.bin("Mul"), lset(2),
    i64(0), lset(3),
    i64(1), lset(4),
    i64(0), lset(5),
    i64(0), lset(6),
    i64(0), lset(7),
    i64(1), lset(8),
    i64(0), lset(9),
    i64(0), lset(10),
    i64(0), lset(11),

    W.block([
      W.loop([
        lget(11), lget(1), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),

        // 1. rng0 -> put(k0, k0)
        lget(3), i64(1103515245n), W.bin("Mul"), i64(12345n), W.bin("Add"), i64(0x7fffffffn), W.bin("And"), ltee(3),
        lget(2), W.bin("RemU"), lset(12),
        ...htLookup(),
        lget(14), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
        W.if(
          [
            ...storeField(14, 1, [lget(12)]),
            lget(14), lget(5), W.bin("Eq"), i64(0), W.bin("Eq"),
            W.if([...unlink(14), ...pushFront(14)], []),
          ],
          [
            lget(7), lget(0), W.bin("LtU"),
            W.if(
              [
                lget(8), lset(20),
                lget(8), i64(1), W.bin("Add"), lset(8),
                lget(7), i64(1), W.bin("Add"), lset(7),
                ...storeField(20, 0, [lget(12)]),
                ...storeField(20, 1, [lget(12)]),
                lget(13), lget(20), W.store(0),
                ...pushFront(20),
              ],
              [
                lget(6), lset(20), // save evicted nid in local 20!
                ...loadField(20, 0), lset(19),
                ...unlink(20),
                ...htDelete(),
                ...hashSlot(12), lset(13),
                W.block([
                  W.loop([
                    lget(13), W.load(0), i64(0), W.bin("Eq"), W.brIf(1),
                    lget(13), i64(1), W.bin("Add"), i64(htMask), W.bin("And"), lset(13),
                    W.br(0),
                  ]),
                ]),
                ...storeField(20, 0, [lget(12)]),
                ...storeField(20, 1, [lget(12)]),
                lget(13), lget(20), W.store(0),
                ...pushFront(20),
              ],
            ),
          ],
        ),

        // 2. rng1 -> get(k1)
        lget(4), i64(1103515245n), W.bin("Mul"), i64(12345n), W.bin("Add"), i64(0x7fffffffn), W.bin("And"), ltee(4),
        lget(2), W.bin("RemU"), lset(12),
        ...htLookup(),
        lget(14), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
        W.if(
          [
            lget(14), lget(5), W.bin("Eq"), i64(0), W.bin("Eq"),
            W.if([...unlink(14), ...pushFront(14)], []),
            lget(9), i64(1), W.bin("Add"), lset(9),
          ],
          [
            lget(10), i64(1), W.bin("Add"), lset(10),
          ],
        ),

        lget(11), i64(1), W.bin("Add"), lset(11),
        W.br(0),
      ]),
    ]),
    lget(9), i64(32), W.bin("Shl"), lget(10), W.bin("Or"),
  ])
}

// ─── 2. Merkle Trees (Exact PLB 2025 stretch + long-lived + depth loop) ──────

interface JsMerkleNode {
  hash: number | undefined
  val: number | undefined
  left: JsMerkleNode | undefined
  right: JsMerkleNode | undefined
}

function jsMerkleCreate(d: number): JsMerkleNode {
  if (d > 0) return { hash: undefined, val: undefined, left: jsMerkleCreate(d - 1), right: jsMerkleCreate(d - 1) }
  return { hash: undefined, val: 1, left: undefined, right: undefined }
}
function jsMerkleCalHash(n: JsMerkleNode): void {
  if (n.hash === undefined) {
    if (n.val !== undefined) n.hash = n.val
    else {
      jsMerkleCalHash(n.left!)
      jsMerkleCalHash(n.right!)
      n.hash = n.left!.hash! + n.right!.hash!
    }
  }
}
function jsMerkleCheck(n: JsMerkleNode): boolean {
  if (n.hash === undefined) return false
  if (n.val !== undefined) return true
  return n.left !== undefined && n.right !== undefined && jsMerkleCheck(n.left) && jsMerkleCheck(n.right)
}

/// Exact PLB 2025 `merkletrees` JS oracle returning `(totalHashSum << 1) | allChecked`.
export function refMerkleTrees(maxDepth: number): bigint {
  const stretch = jsMerkleCreate(maxDepth + 1)
  jsMerkleCalHash(stretch)
  let ok = jsMerkleCheck(stretch)
  let total = BigInt(stretch.hash!)

  const longLived = jsMerkleCreate(maxDepth)
  for (let depth = 4; depth <= maxDepth; depth += 2) {
    const iters = 1 << (maxDepth - depth + 4)
    let sum = 0n
    for (let i = 0; i < iters; i++) {
      const t = jsMerkleCreate(depth)
      jsMerkleCalHash(t)
      sum += BigInt(t.hash!)
    }
    total += sum
  }
  jsMerkleCalHash(longLived)
  ok = ok && jsMerkleCheck(longLived)
  total += BigInt(longLived.hash!)
  return (total << 1n) | (ok ? 1n : 0n)
}

/// Linear-memory Merkle tree module:
///   word 0 = bump allocator cursor (starts at 4 words)
///   each node at word `p`: `[hash (0=unset), val, left, right]`
export function wasmMerkleTrees(memWords = 1 << 18): WModule {
  // fn 1: create(depth) -> node word offset
  const fnCreate = W.func(1, 3, memWords, [
    // p = mem[0]; mem[0] = p + 4
    i64(0), W.load(0), ltee(1),
    i64(0), lget(1), i64(4), W.bin("Add"), W.store(0),
    lget(1), i64(0), W.store(0), // hash = 0 (unset)
    lget(0), i64(0), W.bin("LeU"), i64(0), W.bin("Eq"),
    W.if(
      [
        lget(0), i64(1), W.bin("Sub"), W.call(1), lset(2),
        lget(0), i64(1), W.bin("Sub"), W.call(1), lset(3),
        lget(1), i64(0), W.store(1),
        lget(1), lget(2), W.store(2),
        lget(1), lget(3), W.store(3),
      ],
      [
        lget(1), i64(1), W.store(1),
        lget(1), i64(0), W.store(2),
        lget(1), i64(0), W.store(3),
      ],
    ),
    lget(1),
  ])

  // fn 2: calHash(p) -> hash
  const fnCalHash = W.func(1, 1, memWords, [
    lget(0), W.load(0), ltee(1),
    i64(0), W.bin("Eq"),
    W.if(
      [
        lget(0), W.load(1), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
        W.if(
          [lget(0), W.load(1), lset(1)],
          [
            lget(0), W.load(2), W.call(2),
            lget(0), W.load(3), W.call(2),
            W.bin("Add"), lset(1),
          ],
        ),
        lget(0), lget(1), W.store(0),
      ],
      [],
    ),
    lget(1),
  ])

  // fn 3: check(p) -> 0|1
  const fnCheck = W.func(1, 0, memWords, [
    lget(0), W.load(0), i64(0), W.bin("Eq"),
    W.if([i64(0)], [
      lget(0), W.load(1), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
      W.if([i64(1)], [
        lget(0), W.load(2), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
        lget(0), W.load(3), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
        W.bin("And"),
        W.if([
          lget(0), W.load(2), W.call(3),
          lget(0), W.load(3), W.call(3),
          W.bin("And"),
        ], [i64(0)]),
      ]),
    ]),
  ])

  // fn 0: run(maxDepth) -> (totalHashSum << 1) | allOk
  // Locals: 1=stretch, 2=longLived, 3=baseAfterLong, 4=depth, 5=iters, 6=i, 7=t, 8=total, 9=ok
  const fnRun = W.func(1, 9, memWords, [
    i64(0), i64(4), W.store(0),
    lget(0), i64(1), W.bin("Add"), W.call(1), lset(1),
    lget(1), W.call(2), lset(8),
    lget(1), W.call(3), lset(9),

    // Reset bump cursor, allocate longLivedTree
    i64(0), i64(4), W.store(0),
    lget(0), W.call(1), lset(2),
    i64(0), W.load(0), lset(3), // save bump watermark after longLived

    i64(4), lset(4),
    W.block([
      W.loop([
        lget(4), lget(0), W.bin("LeU"), i64(0), W.bin("Eq"), W.brIf(1),
        i64(1), lget(0), lget(4), W.bin("Sub"), i64(4), W.bin("Add"), W.bin("Shl"), lset(5),
        i64(0), lset(6),
        W.block([
          W.loop([
            lget(6), lget(5), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
            i64(0), lget(3), W.store(0), // reclaim temp tree arena
            lget(4), W.call(1), lset(7),
            lget(8), lget(7), W.call(2), W.bin("Add"), lset(8),
            lget(6), i64(1), W.bin("Add"), lset(6),
            W.br(0),
          ]),
        ]),
        lget(4), i64(2), W.bin("Add"), lset(4),
        W.br(0),
      ]),
    ]),
    lget(8), lget(2), W.call(2), W.bin("Add"), lset(8),
    lget(9), lget(2), W.call(3), W.bin("And"), lset(9),
    lget(8), i64(1), W.bin("Shl"), lget(9), W.bin("Or"),
  ])

  return W.module([fnRun, fnCreate, fnCalHash, fnCheck], 0)
}

// ─── 3. JSON-Serde (Self-contained byte JSON parser -> AST -> serializer) ────

/// Deterministic GeoJSON-shaped document (~28 KiB) for self-contained JSON parse + serialize benchmark.
export function buildSampleGeoJson(features = 180): Uint8Array {
  const parts: string[] = ['{"type":"FeatureCollection","count":', String(features), ',"features":[']
  for (let i = 0; i < features; i++) {
    if (i > 0) parts.push(",")
    const x = 1000 + ((i * 73) % 9000)
    const y = 2000 + ((i * 137) % 8000)
    parts.push(
      `{"id":${i},"active":${i % 2 === 0 ? "true" : "false"},"tag":${i % 5 === 0 ? "null" : `"f${i}"`},"pts":[[${x},${y}],[${x + 12},${y + 7}],[${x + 25},${y + 19}]]}`,
    )
  }
  parts.push("]}")
  return new TextEncoder().encode(parts.join(""))
}

const FNV_OFFSET = 0xcbf29ce484222325n
const FNV_PRIME = 0x100000001b3n
const MASK64 = 0xffffffffffffffffn

export function fnv1a64(bytes: Uint8Array): bigint {
  let h = FNV_OFFSET
  for (let i = 0; i < bytes.length; i++) {
    h = ((h ^ BigInt(bytes[i]!)) * FNV_PRIME) & MASK64
  }
  return h
}

/// JS reference oracle: `JSON.parse` + `JSON.stringify` `reps` times, returning FNV-1a 64-bit hash of output.
export function refJsonSerde(buf: Uint8Array, reps: number): bigint {
  const txt = new TextDecoder().decode(buf)
  const enc = new TextEncoder()
  let last = 0n
  for (let r = 0; r < reps; r++) {
    const obj = JSON.parse(txt)
    const out = enc.encode(JSON.stringify(obj))
    last = fnv1a64(out)
  }
  return last
}

/// Self-contained Wasm JSON parser + AST tape + canonical serializer + FNV-1a checksum.
/// Memory layout (u64 words):
///   - words `0..3`: globals `[inPos, inLen, astCursor, outPos]`
///   - bytes `32 .. 32+inLen`: input JSON UTF-8 bytes
///   - words `8192 .. 40960`: AST nodes (4 words each: `[tag, a, b, nextSibling]`)
///       tag 0=Null, 1=Bool(a=0|1), 2=Num(a=u64), 3=Str(a=byteOff, b=byteLen),
///       4=Arr(a=firstChild), 5=Obj(a=firstPair; pair has tag 6, a=keyOff, b=keyLen, next=valNode, field3=nextPair? -> use 2 nodes or store val in tag6!)
///       Even cleaner for Obj entry (tag 6): `[6, keyOff|(keyLen<<32), valNode, nextEntry]`!
///   - bytes `327680 ..`: serialized output JSON bytes (word offset 40960 = byte 327680)
export function wasmJsonSerde(memWords = 65536): WModule {
  const IN_BYTE_BASE = 32n
  const AST_WORD_BASE = 8192n
  const OUT_BYTE_BASE = 40960n * 8n

  const emitByte = (bInstr: WInstr[]): WInstr[] => [
    i64(3), W.load(0), ...bInstr, W.store8(0),
    i64(3), i64(3), W.load(0), i64(1), W.bin("Add"), W.store(0),
  ]
  const skipWs = (): WInstr[] => [
    W.block([
      W.loop([
        i64(0), W.load(0), i64(1), W.load(0), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
        i64(0), W.load(0), W.load8u(0),
        ltee(0), i64(32), W.bin("Eq"),
        lget(0), i64(9), W.bin("Eq"), W.bin("Or"),
        lget(0), i64(10), W.bin("Eq"), W.bin("Or"),
        lget(0), i64(13), W.bin("Eq"), W.bin("Or"),
        i64(0), W.bin("Eq"), W.brIf(1),
        i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
        W.br(0),
      ]),
    ]),
  ]

  // fn 1: parseVal() -> nodeWordOff
  // Locals: 0=ch, 1=node, 2=acc, 3=start, 4=head, 5=tail, 6=item, 7=kOff, 8=kLen, 9=valNode
  const allocNode = (dstLocal: number): WInstr[] => [
    i64(2), W.load(0), lset(dstLocal),
    i64(2), lget(dstLocal), i64(4), W.bin("Add"), W.store(0),
    lget(dstLocal), i64(0), W.store(3), // next = 0
  ]

  const fnParse = W.func(0, 10, memWords, [
    ...skipWs(),
    i64(0), W.load(0), W.load8u(0), lset(0),
    lget(0), i64(110), W.bin("Eq"), // 'n' null
    W.if([
      i64(0), i64(0), W.load(0), i64(4), W.bin("Add"), W.store(0),
      ...allocNode(1),
      lget(1), i64(0), W.store(0),
    ], [
      lget(0), i64(116), W.bin("Eq"), // 't' true
      W.if([
        i64(0), i64(0), W.load(0), i64(4), W.bin("Add"), W.store(0),
        ...allocNode(1),
        lget(1), i64(1), W.store(0),
        lget(1), i64(1), W.store(1),
      ], [
        lget(0), i64(102), W.bin("Eq"), // 'f' false
        W.if([
          i64(0), i64(0), W.load(0), i64(5), W.bin("Add"), W.store(0),
          ...allocNode(1),
          lget(1), i64(1), W.store(0),
          lget(1), i64(0), W.store(1),
        ], [
          lget(0), i64(34), W.bin("Eq"), // '"' string
          W.if([
            i64(0), W.load(0), i64(1), W.bin("Add"), lset(3),
            i64(0), lget(3), W.store(0),
            W.block([
              W.loop([
                i64(0), W.load(0), W.load8u(0), i64(34), W.bin("Eq"), W.brIf(1),
                i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                W.br(0),
              ]),
            ]),
            ...allocNode(1),
            lget(1), i64(3), W.store(0),
            lget(1), lget(3), W.store(1),
            lget(1), i64(0), W.load(0), lget(3), W.bin("Sub"), W.store(2),
            i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
          ], [
            lget(0), i64(91), W.bin("Eq"), // '[' array
            W.if([
              i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
              ...allocNode(1),
              lget(1), i64(4), W.store(0),
              i64(0), lset(4), i64(0), lset(5),
              ...skipWs(),
              i64(0), W.load(0), W.load8u(0), i64(93), W.bin("Eq"),
              W.if([i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0)], [
                W.block([
                  W.loop([
                    W.call(1), lset(6),
                    lget(4), i64(0), W.bin("Eq"),
                    W.if([lget(6), lset(4), lget(6), lset(5)], [lget(5), lget(6), W.store(3), lget(6), lset(5)]),
                    ...skipWs(),
                    i64(0), W.load(0), W.load8u(0), lset(0),
                    i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                    lget(0), i64(44), W.bin("Eq"), W.brIf(0),
                    W.br(1),
                  ]),
                ]),
              ]),
              lget(1), lget(4), W.store(1),
            ], [
              lget(0), i64(123), W.bin("Eq"), // '{' object
              W.if([
                i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                ...allocNode(1),
                lget(1), i64(5), W.store(0),
                i64(0), lset(4), i64(0), lset(5),
                ...skipWs(),
                i64(0), W.load(0), W.load8u(0), i64(125), W.bin("Eq"),
                W.if([i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0)], [
                  W.block([
                    W.loop([
                      ...skipWs(),
                      i64(0), W.load(0), i64(1), W.bin("Add"), lset(7),
                      i64(0), lget(7), W.store(0),
                      W.block([
                        W.loop([
                          i64(0), W.load(0), W.load8u(0), i64(34), W.bin("Eq"), W.brIf(1),
                          i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                          W.br(0),
                        ]),
                      ]),
                      i64(0), W.load(0), lget(7), W.bin("Sub"), lset(8),
                      i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                      ...skipWs(),
                      i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                      W.call(1), lset(9),
                      ...allocNode(6),
                      lget(6), i64(6), W.store(0),
                      lget(6), lget(7), lget(8), i64(32), W.bin("Shl"), W.bin("Or"), W.store(1),
                      lget(6), lget(9), W.store(2),
                      lget(4), i64(0), W.bin("Eq"),
                      W.if([lget(6), lset(4), lget(6), lset(5)], [lget(5), lget(6), W.store(3), lget(6), lset(5)]),
                      ...skipWs(),
                      i64(0), W.load(0), W.load8u(0), lset(0),
                      i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                      lget(0), i64(44), W.bin("Eq"), W.brIf(0),
                      W.br(1),
                    ]),
                  ]),
                ]),
                lget(1), lget(4), W.store(1),
              ], [
                // Number (digits)
                i64(0), lset(2),
                W.block([
                  W.loop([
                    i64(0), W.load(0), i64(1), W.load(0), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
                    i64(0), W.load(0), W.load8u(0), ltee(0),
                    i64(48), W.bin("LtU"), lget(0), i64(57), W.bin("LeU"), i64(0), W.bin("Eq"), W.bin("Or"), W.brIf(1),
                    lget(2), i64(10), W.bin("Mul"), lget(0), i64(48), W.bin("Sub"), W.bin("Add"), lset(2),
                    i64(0), i64(0), W.load(0), i64(1), W.bin("Add"), W.store(0),
                    W.br(0),
                  ]),
                ]),
                ...allocNode(1),
                lget(1), i64(2), W.store(0),
                lget(1), lget(2), W.store(1),
              ]),
            ]),
          ]),
        ]),
      ]),
    ]),
    lget(1),
  ])

  // fn 2: emitVal(node) -> 0
  // Locals: 1=tag, 2=a, 3=b, 4=cur, 5=first, 6=dBufStart, 7=i, 8=j, 9=tmp
  const fnEmit = W.func(1, 9, memWords, [
    lget(0), W.load(0), lset(1),
    lget(1), i64(0), W.bin("Eq"), // Null
    W.if([
      ...emitByte([i64(110)]), ...emitByte([i64(117)]), ...emitByte([i64(108)]), ...emitByte([i64(108)]),
    ], [
      lget(1), i64(1), W.bin("Eq"), // Bool
      W.if([
        lget(0), W.load(1), i64(0), W.bin("Eq"), i64(0), W.bin("Eq"),
        W.if(
          [...emitByte([i64(116)]), ...emitByte([i64(114)]), ...emitByte([i64(117)]), ...emitByte([i64(101)])],
          [...emitByte([i64(102)]), ...emitByte([i64(97)]), ...emitByte([i64(108)]), ...emitByte([i64(115)]), ...emitByte([i64(101)])],
        ),
      ], [
        lget(1), i64(2), W.bin("Eq"), // Num
        W.if([
          lget(0), W.load(1), ltee(2), i64(0), W.bin("Eq"),
          W.if([...emitByte([i64(48)])], [
            i64(3), W.load(0), lset(6),
            W.block([
              W.loop([
                lget(2), i64(0), W.bin("Eq"), W.brIf(1),
                ...emitByte([lget(2), i64(10), W.bin("RemU"), i64(48), W.bin("Add")]),
                lget(2), i64(10), W.bin("DivU"), lset(2),
                W.br(0),
              ]),
            ]),
            lget(6), lset(7),
            i64(3), W.load(0), i64(1), W.bin("Sub"), lset(8),
            W.block([
              W.loop([
                lget(7), lget(8), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
                lget(7), W.load8u(0), lset(9),
                lget(7), lget(8), W.load8u(0), W.store8(0),
                lget(8), lget(9), W.store8(0),
                lget(7), i64(1), W.bin("Add"), lset(7),
                lget(8), i64(1), W.bin("Sub"), lset(8),
                W.br(0),
              ]),
            ]),
          ]),
        ], [
          lget(1), i64(3), W.bin("Eq"), // Str
          W.if([
            lget(0), W.load(1), lset(2),
            lget(0), W.load(2), lset(3),
            ...emitByte([i64(34)]),
            i64(0), lset(7),
            W.block([
              W.loop([
                lget(7), lget(3), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
                ...emitByte([lget(2), lget(7), W.bin("Add"), W.load8u(0)]),
                lget(7), i64(1), W.bin("Add"), lset(7),
                W.br(0),
              ]),
            ]),
            ...emitByte([i64(34)]),
          ], [
            lget(1), i64(4), W.bin("Eq"), // Arr
            W.if([
              ...emitByte([i64(91)]),
              lget(0), W.load(1), lset(4),
              i64(1), lset(5),
              W.block([
                W.loop([
                  lget(4), i64(0), W.bin("Eq"), W.brIf(1),
                  lget(5), i64(0), W.bin("Eq"), W.if([...emitByte([i64(44)])], []),
                  i64(0), lset(5),
                  lget(4), W.call(2), W.drop,
                  lget(4), W.load(3), lset(4),
                  W.br(0),
                ]),
              ]),
              ...emitByte([i64(93)]),
            ], [
              // Obj
              ...emitByte([i64(123)]),
              lget(0), W.load(1), lset(4),
              i64(1), lset(5),
              W.block([
                W.loop([
                  lget(4), i64(0), W.bin("Eq"), W.brIf(1),
                  lget(5), i64(0), W.bin("Eq"), W.if([...emitByte([i64(44)])], []),
                  i64(0), lset(5),
                  lget(4), W.load(1), ltee(9),
                  i64(0xffffffffn), W.bin("And"), lset(2),
                  lget(9), i64(32), W.bin("ShrU"), lset(3),
                  ...emitByte([i64(34)]),
                  i64(0), lset(7),
                  W.block([
                    W.loop([
                      lget(7), lget(3), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
                      ...emitByte([lget(2), lget(7), W.bin("Add"), W.load8u(0)]),
                      lget(7), i64(1), W.bin("Add"), lset(7),
                      W.br(0),
                    ]),
                  ]),
                  ...emitByte([i64(34)]),
                  ...emitByte([i64(58)]),
                  lget(4), W.load(2), W.call(2), W.drop,
                  lget(4), W.load(3), lset(4),
                  W.br(0),
                ]),
              ]),
              ...emitByte([i64(125)]),
            ]),
          ]),
        ]),
      ]),
    ]),
    i64(0),
  ])

  // fn 0: run(inLen, reps) -> FNV-1a 64-bit hash of last serialized output
  // Locals: 2=r, 3=root, 4=h, 5=p, 6=outEnd
  const fnRun = W.func(2, 5, memWords, [
    i64(0), lset(2),
    i64(0), lset(4),
    W.block([
      W.loop([
        lget(2), lget(1), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
        i64(0), i64(IN_BYTE_BASE), W.store(0),
        i64(1), i64(IN_BYTE_BASE), lget(0), W.bin("Add"), W.store(0),
        i64(2), i64(AST_WORD_BASE), W.store(0),
        i64(3), i64(OUT_BYTE_BASE), W.store(0),
        W.call(1), lset(3),
        lget(3), W.call(2), W.drop,
        i64(3), W.load(0), lset(6),
        i64(FNV_OFFSET), lset(4),
        i64(OUT_BYTE_BASE), lset(5),
        W.block([
          W.loop([
            lget(5), lget(6), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),
            lget(4), lget(5), W.load8u(0), W.bin("Xor"), i64(FNV_PRIME), W.bin("Mul"), lset(4),
            lget(5), i64(1), W.bin("Add"), lset(5),
            W.br(0),
          ]),
        ]),
        lget(2), i64(1), W.bin("Add"), lset(2),
        W.br(0),
      ]),
    ]),
    lget(4),
  ])

  return W.module([fnRun, fnParse, fnEmit], 0)
}

// ─── 4. Coro-Prime-Sieve (PLB 2025 McIlroy daisy-chained coroutine pipeline) ──

function* genNats(): Generator<number> {
  for (let i = 2; ; i++) yield i
}

function* filterPrime(ch: Generator<number>, prime: number): Generator<number> {
  while (true) {
    const v = ch.next().value as number
    if (v % prime !== 0) yield v
  }
}

/// JS reference oracle using native daisy-chained generators (`function*`) matching PLB 2025.
export function refCoroPrimeSieve(n: number): bigint {
  let ch = genNats()
  let h = 0xcbf29ce484222325n
  const FNV_PRIME = 0x100000001b3n
  for (let i = 0; i < n; i++) {
    const p = ch.next().value as number
    h = BigInt.asUintN(64, (h ^ BigInt(p)) * FNV_PRIME)
    ch = filterPrime(ch, p)
  }
  return h
}

/// Linear-memory stackless coroutine pipeline for `coro-prime-sieve`:
/// Each discovered prime spawns a new coroutine frame `{prime[cid], upstream[cid]}`.
/// An explicit resumption stack suspends and resumes coroutine frames on every candidate,
/// yielding primes in identical order to McIlroy's daisy-chained filter pipeline.
export function wasmCoroPrimeSieve(maxCoros = 1024): WFunc {
  const PRIME_BASE = 0
  const UP_BASE = maxCoros
  const STACK_BASE = maxCoros * 2
  const memWords = maxCoros * 3 + 16
  const FNV_OFFSET = 0xcbf29ce484222325n
  const FNV_PRIME = 0x100000001b3n

  // Locals:
  // 0: n (param)
  // 1: found
  // 2: tail (current tail coroutine id; 0 = generator)
  // 3: genNext (generator state, starts at 2)
  // 4: sp (coroutine resumption stack pointer)
  // 5: hasVal (0 = requesting from upstream, 1 = returning yielded value)
  // 6: val (yielded value)
  // 7: cid (current coroutine frame id)
  // 8: hash (FNV-1a hash of all n primes)
  // 9: p (filter divisor)
  return W.func(1, 10, memWords, [
    i64(0), lset(1),
    i64(0), lset(2),
    i64(2), lset(3),
    i64(FNV_OFFSET), lset(8),

    W.block([
      W.loop([
        // if (found >= n) break
        lget(1), lget(0), W.bin("LtU"), i64(0), W.bin("Eq"), W.brIf(1),

        // Push tail coroutine onto resumption stack: stack[0] = tail; sp = 1; hasVal = 0
        i64(STACK_BASE), lget(2), W.store(0),
        i64(1), lset(4),
        i64(0), lset(5),

        // Coroutine scheduler loop: while (sp > 0)
        W.block([
          W.loop([
            lget(4), i64(0), W.bin("Eq"), W.brIf(1),
            // cid = stack[sp - 1]
            i64(STACK_BASE), lget(4), i64(1), W.bin("Sub"), W.bin("Add"), W.load(0), lset(7),
            lget(5), i64(0), W.bin("Eq"),
            W.if(
              [
                // Requesting from upstream
                lget(7), i64(0), W.bin("Eq"),
                W.if(
                  [
                    // Generator coroutine 0: yield genNext++
                    lget(3), lset(6),
                    lget(3), i64(1), W.bin("Add"), lset(3),
                    i64(1), lset(5),
                    lget(4), i64(1), W.bin("Sub"), lset(4),
                  ],
                  [
                    // Suspend filter coroutine `cid` and push `upstream[cid]`
                    i64(STACK_BASE), lget(4), W.bin("Add"),
                    i64(UP_BASE), lget(7), W.bin("Add"), W.load(0),
                    W.store(0),
                    lget(4), i64(1), W.bin("Add"), lset(4),
                  ],
                ),
              ],
              [
                // Resuming filter coroutine `cid` with yielded `val`
                i64(PRIME_BASE), lget(7), W.bin("Add"), W.load(0), lset(9),
                lget(6), lget(9), W.bin("RemU"), i64(0), W.bin("Eq"),
                W.if(
                  [
                    // Divisible: reject and re-suspend awaiting `upstream[cid]`
                    i64(0), lset(5),
                    i64(STACK_BASE), lget(4), W.bin("Add"),
                    i64(UP_BASE), lget(7), W.bin("Add"), W.load(0),
                    W.store(0),
                    lget(4), i64(1), W.bin("Add"), lset(4),
                  ],
                  [
                    // Coprime: yield `val` up to caller
                    lget(4), i64(1), W.bin("Sub"), lset(4),
                  ],
                ),
              ],
            ),
            W.br(0),
          ]),
        ]),

        // Prime `val` emerged from the pipeline: hash it and spawn a new filter coroutine
        lget(8), lget(6), W.bin("Xor"), i64(FNV_PRIME), W.bin("Mul"), lset(8),
        lget(2), i64(1), W.bin("Add"), lset(7), // new_cid = tail + 1
        i64(PRIME_BASE), lget(7), W.bin("Add"), lget(6), W.store(0),
        i64(UP_BASE), lget(7), W.bin("Add"), lget(2), W.store(0),
        lget(7), lset(2),
        lget(1), i64(1), W.bin("Add"), lset(1),
        W.br(0),
      ]),
    ]),
    lget(8),
  ])
}

const fmtMs = (ms: number) => +ms.toFixed(3)

/// Run all 4 Domain 3 native benchmarks (`lru`, `merkletrees`, `coro-prime-sieve`, `json-serde`) with 3-way verification.
export function runDomain3Benchmarks(s: WasmEvalSession): Domain3BenchRow[] {
  const out: Domain3BenchRow[] = []

  // Fair warmed-up JS reference timer (mirrors `benchOne` warmup + 3 timed reps).
  const timeJs = <T>(fn: () => T, reps = 3): { value: T; ms: number } => {
    const value = fn() // warmup JIT
    const t0 = performance.now()
    for (let i = 0; i < reps; i++) fn()
    return { value, ms: (performance.now() - t0) / reps }
  }

  // 1. lru (cap=1000, n=100_000 ops — exact PLB 2025 algorithm!)
  {
    const CAP = 1000
    const N = 100_000
    const { value: rJ, ms: jsMs } = timeJs(() => refLru(CAP, N), 3)
    const want = (BigInt(rJ.hit) << 32n) | BigInt(rJ.miss)
    const r = benchOne(s, wasmLru(12), [BigInt(CAP), BigInt(N)], [], 3)
    out.push({
      key: "lru",
      name: "lru",
      variant: "O(1) hash + DLL (linear mem)",
      params: `cap=${CAP}, n=${N}`,
      verified: r.value === want,
      jsRefMs: fmtMs(jsMs),
      craneliftMs: fmtMs(r.craneliftMs),
      v8WasmMs: fmtMs(r.v8Ms),
      wasmBytes: r.wasmBytes,
      speedupVsJs: +(jsMs / Math.max(r.craneliftMs, 0.0001)).toFixed(2),
    })
  }

  // 2. merkletrees (maxDepth=12 — exact PLB 2025 stretch + long-lived + depth loop!)
  {
    const D = 12
    const { value: want, ms: jsMs } = timeJs(() => refMerkleTrees(D), 3)
    const r = benchOne(s, wasmMerkleTrees(1 << 18), [BigInt(D)], [], 3)
    out.push({
      key: "merkletrees",
      name: "merkletrees",
      variant: "arena tree + hash + check",
      params: `maxDepth=${D}`,
      verified: r.value === want,
      jsRefMs: fmtMs(jsMs),
      craneliftMs: fmtMs(r.craneliftMs),
      v8WasmMs: fmtMs(r.v8Ms),
      wasmBytes: r.wasmBytes,
      speedupVsJs: +(jsMs / Math.max(r.craneliftMs, 0.0001)).toFixed(2),
    })
  }

  // 3. coro-prime-sieve (n=500 primes — McIlroy daisy-chained coroutine filter pipeline)
  {
    const N = 500
    const { value: want, ms: jsMs } = timeJs(() => refCoroPrimeSieve(N), 3)
    const r = benchOne(s, wasmCoroPrimeSieve(1024), [BigInt(N)], [], 3)
    out.push({
      key: "coro",
      name: "coro-prime-sieve",
      variant: "stackless coroutine chain (linear mem)",
      params: `n=${N} primes`,
      verified: r.value === want,
      jsRefMs: fmtMs(jsMs),
      craneliftMs: fmtMs(r.craneliftMs),
      v8WasmMs: fmtMs(r.v8Ms),
      wasmBytes: r.wasmBytes,
      speedupVsJs: +(jsMs / Math.max(r.craneliftMs, 0.0001)).toFixed(2),
    })
  }

  // 4. json-serde (180 GeoJSON features ~15 KiB × 10 parse+serialize+hash passes)
  {
    const buf = buildSampleGeoJson(180)
    const REPS = 10
    const { value: want, ms: jsMs } = timeJs(() => refJsonSerde(buf, REPS), 3)
    const mem = packBytesToWords(buf, 4, 4 + Math.ceil(buf.length / 8) + 2)
    const r = benchOne(s, wasmJsonSerde(65536), [BigInt(buf.length), BigInt(REPS)], mem, 3)
    out.push({
      key: "json_serde",
      name: "json-serde",
      variant: "byte parser -> AST -> serializer",
      params: `${buf.length}B × ${REPS}`,
      verified: r.value === want,
      jsRefMs: fmtMs(jsMs),
      craneliftMs: fmtMs(r.craneliftMs),
      v8WasmMs: fmtMs(r.v8Ms),
      wasmBytes: r.wasmBytes,
      speedupVsJs: +(jsMs / Math.max(r.craneliftMs, 0.0001)).toFixed(2),
    })
  }

  return out
}
