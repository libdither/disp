/// Content-addressed GraphStore (`src/graph/store.ts`).
///
/// Zero-dependency persistent storage for the unified Disp graph:
///   blobs/<aa>/<hash>.tern[.gz] | .wasm | .disp
///   nodes/<aa>/<hash>.json
///   edges/<aa>/<hash>.json
///   names.json          (mutable Unison namespace: human names & file paths -> immutable NodeId)
///   index.json          (derived lookup index; safely rebuildable from nodes/ + edges/)
///
/// Automatically imports legacy v1 RefinementStore directories (`objects/<viewHash>.json` +
/// v1 `index.json`) so existing `.disp-cache/refinements/` stores migrate seamlessly.

import { createHash } from "node:crypto"
import {
  existsSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  renameSync,
  unlinkSync,
  writeFileSync,
} from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { gunzipSync, gzipSync } from "node:zlib"
import type { Session } from "../eval/types.js"
import { dumpTreeDag, loadTreeDag, type TreeDagNode } from "../eval/wasm-ast.js"
import { findMainCheckoutRoot } from "../eval/worktree.js"
import {
  provenanceFromCertKind,
  trustTierOfCertKind,
  type CertKind,
  type ProvenanceRecord,
} from "../core/provenance.js"
import type {
  CheckerNode,
  CodecNode,
  CstNode,
  EdgeId,
  EdgeKind,
  EdgeStatus,
  GraphEdge,
  GraphIndex,
  GraphNode,
  MachineNode,
  NameSpace,
  NodeId,
  NodeKind,
  SourceNode,
  TargetId,
  TermNode,
  ViewCodeNode,
  ViewMetrics,
  ViewTier,
} from "./types.js"
import {
  computeCstExactHash,
  computeCstSemanticHash,
  decodeDispCst,
  encodeDispCst,
  lexDispToGreenCst,
  type CstGreenNode,
  type DispCstDecodeOptions,
} from "./cst_codec.js"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = join(HERE, "..", "..")

export const DEFAULT_STORE_DIR = join(REPO, ".disp-cache", "refinements")
export const DEFAULT_GRAPH_DIR = DEFAULT_STORE_DIR

/// Compress `.tern` blobs larger than this threshold when gzip actually saves bytes.
const GZIP_THRESHOLD_BYTES = 8 * 1024

// ---- BigInt-safe canonical JSON & hashing ----

export const jsonReplacer = (_k: string, v: unknown): unknown =>
  typeof v === "bigint" ? { __bigint: v.toString() } : v

export const jsonReviver = (_k: string, v: unknown): unknown => {
  if (v && typeof v === "object" && "__bigint" in v && typeof (v as { __bigint: unknown }).__bigint === "string") {
    return BigInt((v as { __bigint: string }).__bigint)
  }
  return v
}

export function canonicalJson(x: unknown): string {
  return JSON.stringify(x, jsonReplacer)
}

export function parseCanonicalJson<T>(text: string): T {
  return JSON.parse(text, jsonReviver) as T
}

export function sha256(data: string | Uint8Array): string {
  return createHash("sha256").update(data).digest("hex")
}

/// Deterministic, session-independent SHA-256 Merkle hash of any Disp tree handle.
/// Memoizes on session handles (numbers or interned `Tree` objects) so shared DAGs run in O(unique nodes).
export function hashTreeHandle<H>(
  session: Pick<Session<H>, "classify">,
  handle: H,
  memo: Map<H, string> = new Map(),
): string {
  if (!session.classify) throw new Error("hashTreeHandle: session does not implement classify")
  const stack: [H, boolean][] = [[handle, false]]
  while (stack.length > 0) {
    const [h, expanded] = stack.pop()!
    if (memo.has(h)) continue
    const c = session.classify(h)
    if (c.tag === "leaf") {
      memo.set(h, sha256("L"))
    } else if (c.tag === "stem") {
      if (!expanded) {
        stack.push([h, true], [c.child, false])
      } else {
        memo.set(h, sha256(`S:${memo.get(c.child)!}`))
      }
    } else {
      if (!expanded) {
        stack.push([h, true], [c.right, false], [c.left, false])
      } else {
        memo.set(h, sha256(`F:${memo.get(c.left)!}:${memo.get(c.right)!}`))
      }
    }
  }
  return memo.get(handle)!
}

/// Content hash of a view's target + code (deduplicates identical realizations).
export function hashViewCode(target: TargetId, code: unknown): string {
  return sha256(`${target}:${canonicalJson(code)}`).slice(0, 24)
}

/// Stable digest of the Disp verified core sources (`core/primitives.disp`, `core/eff.disp`, `core/sym_machine.disp`, `core/kernel.disp`).
export function computeKernelHash(repoRoot: string = REPO): string {
  const files = [
    join(repoRoot, "core", "primitives.disp"),
    join(repoRoot, "core", "eff.disp"),
    join(repoRoot, "core", "sym_machine.disp"),
    join(repoRoot, "core", "kernel.disp"),
  ]
  const hash = createHash("sha256")
  for (const f of files) {
    if (!existsSync(f)) continue
    hash.update(f).update("\0").update(readFileSync(f))
  }
  return hash.digest("hex").slice(0, 24)
}

/// Resolve the read-side store directory: explicit `storeDir` wins, then local
/// `.disp-cache/refinements`, then the main checkout's `.disp-cache/refinements` in a worktree.
export function resolveReadStoreDir(storeDir?: string): string {
  if (storeDir) return resolve(storeDir)
  if (existsSync(join(DEFAULT_STORE_DIR, "index.json"))) return DEFAULT_STORE_DIR
  const main = findMainCheckoutRoot(REPO)
  if (main) {
    const mainStore = join(main, ".disp-cache", "refinements")
    if (existsSync(join(mainStore, "index.json"))) return mainStore
  }
  return DEFAULT_STORE_DIR
}

/// Deterministic content ID for a non-term node.
export function computeNodeId(tag: string, payload: unknown): NodeId {
  return sha256(`node:${tag}:${canonicalJson(payload)}`)
}

/// Deterministic content ID for an edge (keyed by kind + endpoints + wiring, not mutable status).
export function computeEdgeId(spec: {
  kind: EdgeKind
  src: NodeId
  dst: NodeId
  srcMachineId?: NodeId
  dstMachineId?: NodeId
  codecId?: NodeId
  translatorId?: NodeId
}): EdgeId {
  return sha256(
    `edge:${canonicalJson([
      spec.kind,
      spec.src,
      spec.dst,
      spec.srcMachineId ?? null,
      spec.dstMachineId ?? null,
      spec.codecId ?? null,
      spec.translatorId ?? null,
    ])}`,
  )
}

/// Atomic file write (tmp file in same directory + rename) to prevent truncated JSON/blobs.
function atomicWrite(path: string, data: string | Uint8Array): void {
  const dir = dirname(path)
  mkdirSync(dir, { recursive: true })
  const tmp = `${path}.tmp.${process.pid}.${Math.random().toString(36).slice(2, 8)}`
  writeFileSync(tmp, data)
  renameSync(tmp, path)
}

function emptyIndex(kernelHash: string): GraphIndex {
  return {
    schemaVersion: 2,
    kernelHash,
    nodesByKind: {
      term: [],
      view_code: [],
      checker: [],
      machine: [],
      codec: [],
      source: [],
      cst: [],
      elab: [],
      rewrite_rule: [],
      library_entry: [],
      cpu_cost_model: [],
    },
    edgesBySrc: {},
    edgesByDst: {},
    edgesByKind: {
      elaborates_to: [],
      inhabits: [],
      refines: [],
      reduces: [],
      implies: [],
      simulates: [],
    },
    refinesBySpec: {},
  }
}

export interface EdgeFilter {
  kind?: EdgeKind
  status?: EdgeStatus["tag"]
  src?: NodeId
  dst?: NodeId
  srcMachineId?: NodeId
  dstMachineId?: NodeId
}

/// Legacy v1 RefinementStore view object shape (for transparent migration on load).
interface LegacyV1View {
  schemaVersion: 1
  viewHash: string
  specName: string
  specHash: string
  tier: ViewTier
  target: TargetId
  arity: number
  code: unknown
  proof: {
    kind: CertKind
    dispProof?: string
    certName?: string
    rulesUsed?: string[]
    verifiedByKernelHash?: string
    provenance?: ProvenanceRecord
  }
  metrics: ViewMetrics
  representation?: {
    fromType: string
    toType: string
    equivName: string
    equivHash?: string
    fused?: boolean
    guardedOverflow?: boolean
  }
  wasmBytesB64?: string
  createdAt: string
}

interface LegacyV1Index {
  schemaVersion: 1
  kernelHash: string
  rulesHash?: string
  entries: Record<string, { specName: string; views: string[] }>
}

// Per-session hydration memo: avoids re-loading identical NodeIds within one Session.
const hydratedBySession = new WeakMap<object, Map<NodeId, unknown>>()

export class GraphStore {
  readonly dir: string
  readonly blobsDir: string
  readonly nodesDir: string
  readonly edgesDir: string
  readonly namesPath: string
  readonly indexPath: string

  #index: GraphIndex
  #names: NameSpace
  #nodeMem = new Map<NodeId, GraphNode>()
  #edgeMem = new Map<EdgeId, GraphEdge>()

  constructor(dir: string = DEFAULT_GRAPH_DIR, kernelHash: string = computeKernelHash()) {
    this.dir = resolve(dir)
    this.blobsDir = join(this.dir, "blobs")
    this.nodesDir = join(this.dir, "nodes")
    this.edgesDir = join(this.dir, "edges")
    this.namesPath = join(this.dir, "names.json")
    this.indexPath = join(this.dir, "index.json")

    this.#names = this.#loadNames()
    this.#index = this.#loadOrMigrateIndex(kernelHash)
  }

  get kernelHash(): string { return this.#index.kernelHash }
  setKernelHash(hash: string): void {
    this.#index.kernelHash = hash
    this.#saveIndex()
  }

  // ---- Shard paths ----

  #shard(base: string, id: string, ext: string): string {
    const prefix = id.slice(0, 2) || "00"
    return join(base, prefix, `${id}${ext}`)
  }

  #nodePath(id: NodeId): string { return this.#shard(this.nodesDir, id, ".json") }
  #edgePath(id: EdgeId): string { return this.#shard(this.edgesDir, id, ".json") }

  #loadNames(): NameSpace {
    if (existsSync(this.namesPath)) {
      try {
        const parsed = parseCanonicalJson<NameSpace>(readFileSync(this.namesPath, "utf-8"))
        if (parsed && parsed.schemaVersion === 2) return parsed
      } catch { /* fall through */ }
    }
    return { schemaVersion: 2, names: {}, files: {} }
  }

  #saveNames(): void {
    atomicWrite(this.namesPath, JSON.stringify(this.#names, jsonReplacer, 2) + "\n")
  }

  #saveIndex(): void {
    atomicWrite(this.indexPath, JSON.stringify(this.#index, jsonReplacer, 2) + "\n")
  }

  #loadOrMigrateIndex(defaultKernelHash: string): GraphIndex {
    if (existsSync(this.indexPath)) {
      const raw = parseCanonicalJson<GraphIndex | LegacyV1Index>(readFileSync(this.indexPath, "utf-8"))
      if (raw && raw.schemaVersion === 2) {
        raw.nodesByKind.cpu_cost_model ??= []
        raw.nodesByKind.cst ??= []
        return raw
      }
      if (raw && raw.schemaVersion === 1) {
        return this.#migrateLegacyV1(raw)
      }
    }
    // If nodes/ or edges/ already exist without index.json, rebuild from disk.
    if (existsSync(this.nodesDir) || existsSync(this.edgesDir)) {
      this.#index = emptyIndex(defaultKernelHash)
      return this.rebuildIndex(defaultKernelHash)
    }
    return emptyIndex(defaultKernelHash)
  }

  /// Transparently migrate a legacy v1 RefinementStore (`objects/<viewHash>.json`) into GraphStore.
  #migrateLegacyV1(legacy: LegacyV1Index): GraphIndex {
    const idx = emptyIndex(legacy.kernelHash)
    this.#index = idx
    const legacyObjectsDir = join(this.dir, "objects")
    if (!existsSync(legacyObjectsDir)) return idx

    for (const [specHash, entry] of Object.entries(legacy.entries)) {
      // Ensure a stub spec TermNode metadata exists (blob may be absent for hash-only legacy specs).
      if (!this.hasNode(specHash)) {
        this.#putNodeInternal({
          kind: "term",
          id: specHash,
          blobRef: specHash,
          byteLen: 0,
          label: entry.specName,
        })
      }
      this.#names.names[entry.specName] = specHash

      for (const vh of entry.views) {
        const objPath = join(legacyObjectsDir, `${vh}.json`)
        if (!existsSync(objPath)) continue
        try {
          const v = parseCanonicalJson<LegacyV1View>(readFileSync(objPath, "utf-8"))
          this.importLegacyView(v)
        } catch {
          // Skip malformed legacy file
        }
      }
    }
    this.#saveNames()
    this.#saveIndex()
    return this.#index
  }

  /// Import one legacy v1 `StoredView` as a `ViewCodeNode` + optional `CodecNode` + `refines` `GraphEdge`.
  importLegacyView(v: LegacyV1View): GraphEdge {
    if (!this.hasNode(v.specHash)) {
      this.#putNodeInternal({
        kind: "term",
        id: v.specHash,
        blobRef: v.specHash,
        byteLen: 0,
        label: v.specName,
      })
    }
    this.#names.names[v.specName] = v.specHash

    let wasmBlobRef: NodeId | undefined
    if (v.wasmBytesB64) {
      const bytes = Buffer.from(v.wasmBytesB64, "base64")
      wasmBlobRef = this.putBlob(bytes, ".wasm")
    }

    const viewNodeId = v.viewHash
    const viewNode: ViewCodeNode = {
      kind: "view_code",
      id: viewNodeId,
      target: v.target,
      tier: v.tier,
      arity: v.arity,
      code: v.code,
      ...(wasmBlobRef ? { wasmBlobRef } : {}),
      label: `${v.specName}@${v.target}`,
    }
    this.#putNodeInternal(viewNode)

    let codecId: NodeId | undefined
    if (v.representation) {
      const cId = computeNodeId("codec", v.representation)
      const codec: CodecNode = {
        kind: "codec",
        id: cId,
        fromType: v.representation.fromType,
        toType: v.representation.toType,
        equivName: v.representation.equivName,
        ...(v.representation.equivHash ? { equivHash: v.representation.equivHash } : {}),
        ...(v.representation.fused !== undefined ? { fused: v.representation.fused } : {}),
        ...(v.representation.guardedOverflow !== undefined ? { guardedOverflow: v.representation.guardedOverflow } : {}),
      }
      this.#putNodeInternal(codec)
      codecId = cId
    }

    const srcMachineId = this.ensureExternalMachine(`target:${v.target}`, v.target).id
    const dstMachineId = this.ensureExternalMachine("target:disp", "disp").id
    const kernelCheckerId = this.ensureKernelChecker(v.proof.verifiedByKernelHash ?? this.#index.kernelHash).id

    const prov = v.proof.provenance ?? (
      v.proof.verifiedByKernelHash
        ? provenanceFromCertKind(v.proof.kind, v.viewHash, v.proof.verifiedByKernelHash)
        : { tier: trustTierOfCertKind(v.proof.kind, true), certChain: [] }
    )

    const status: EdgeStatus =
      v.proof.kind === "kernel-certified" && v.proof.verifiedByKernelHash
        ? {
            tag: "proved_by",
            metaCheckerId: kernelCheckerId,
            verifiedByKernelHash: v.proof.verifiedByKernelHash,
            certKind: v.proof.kind,
            ...(v.proof.certName ? { certName: v.proof.certName } : {}),
            ...(v.proof.dispProof ? { dispProof: v.proof.dispProof } : {}),
            ...(v.proof.rulesUsed ? { rulesUsed: v.proof.rulesUsed } : {}),
            provenance: prov,
            verifiedAt: v.createdAt,
          }
        : {
            tag: "open",
            testsPassed: v.proof.kind === "bounded-exhaustive" ? 1 : 0,
            certKind: v.proof.kind,
            ...(v.proof.certName ? { certName: v.proof.certName } : {}),
            ...(v.proof.dispProof ? { dispProof: v.proof.dispProof } : {}),
            ...(v.proof.rulesUsed ? { rulesUsed: v.proof.rulesUsed } : {}),
            ...(v.proof.verifiedByKernelHash ? { verifiedByKernelHash: v.proof.verifiedByKernelHash } : {}),
            provenance: prov,
            lastTestedAt: v.createdAt,
          }

    const edge: GraphEdge = {
      id: computeEdgeId({
        kind: "refines",
        src: viewNodeId,
        dst: v.specHash,
        srcMachineId,
        dstMachineId,
        codecId,
      }),
      kind: "refines",
      src: viewNodeId,
      dst: v.specHash,
      srcMachineId,
      dstMachineId,
      ...(codecId ? { codecId } : {}),
      status,
      metrics: { ...v.metrics },
      createdAt: v.createdAt,
      meta: {
        specName: v.specName,
        viewHash: v.viewHash,
      },
    }
    this.#putEdgeInternal(edge, v.specName)
    return edge
  }

  // ---- Blobs (.tern / .tern.gz / .wasm / .disp) ----

  /// Store raw bytes or UTF-8 string under SHA-256 content address; returns blobRef hash.
  putBlob(data: string | Uint8Array, ext: ".tern" | ".wasm" | ".disp" | ".bin" = ".bin"): NodeId {
    const buf = typeof data === "string" ? Buffer.from(data, "utf-8") : Buffer.from(data)
    const id = sha256(buf)
    const path = this.#shard(this.blobsDir, id, ext)
    if (!existsSync(path)) {
      atomicWrite(path, buf)
    }
    return id
  }

  /// Store a `.tern` tree string, transparently gzipping large trees when compression saves space.
  putTernaryBlob(ternary: string, explicitId?: NodeId): { blobRef: NodeId; byteLen: number; gzipped: boolean } {
    const raw = Buffer.from(ternary, "utf-8")
    const id = explicitId ?? sha256(raw)
    const plainPath = this.#shard(this.blobsDir, id, ".tern")
    const gzPath = this.#shard(this.blobsDir, id, ".tern.gz")
    if (existsSync(plainPath)) return { blobRef: id, byteLen: raw.length, gzipped: false }
    if (existsSync(gzPath)) return { blobRef: id, byteLen: raw.length, gzipped: true }

    if (raw.length >= GZIP_THRESHOLD_BYTES) {
      const gz = gzipSync(raw, { level: 6 })
      if (gz.length < raw.length) {
        atomicWrite(gzPath, gz)
        return { blobRef: id, byteLen: raw.length, gzipped: true }
      }
    }
    atomicWrite(plainPath, raw)
    return { blobRef: id, byteLen: raw.length, gzipped: false }
  }

  getTernaryBlob(blobRef: NodeId): string | null {
    const plainPath = this.#shard(this.blobsDir, blobRef, ".tern")
    if (existsSync(plainPath)) return readFileSync(plainPath, "utf-8")
    const gzPath = this.#shard(this.blobsDir, blobRef, ".tern.gz")
    if (existsSync(gzPath)) return gunzipSync(readFileSync(gzPath)).toString("utf-8")
    return null
  }

  /// Store a shared `TreeDagNode[]` blob (`.dag` / `.dag.gz`), avoiding exponential blowup on heavily shared DAGs.
  putDagBlob(dag: TreeDagNode[], explicitId?: NodeId): { blobRef: NodeId; byteLen: number; gzipped: boolean } {
    const raw = Buffer.from(JSON.stringify(dag), "utf-8")
    const id = explicitId ?? sha256(raw)
    const plainPath = this.#shard(this.blobsDir, id, ".dag")
    const gzPath = this.#shard(this.blobsDir, id, ".dag.gz")
    if (existsSync(plainPath)) return { blobRef: id, byteLen: raw.length, gzipped: false }
    if (existsSync(gzPath)) return { blobRef: id, byteLen: raw.length, gzipped: true }

    if (raw.length >= GZIP_THRESHOLD_BYTES) {
      const gz = gzipSync(raw, { level: 6 })
      if (gz.length < raw.length) {
        atomicWrite(gzPath, gz)
        return { blobRef: id, byteLen: raw.length, gzipped: true }
      }
    }
    atomicWrite(plainPath, raw)
    return { blobRef: id, byteLen: raw.length, gzipped: false }
  }

  getDagBlob(blobRef: NodeId): TreeDagNode[] | null {
    const plainPath = this.#shard(this.blobsDir, blobRef, ".dag")
    if (existsSync(plainPath)) return JSON.parse(readFileSync(plainPath, "utf-8")) as TreeDagNode[]
    const gzPath = this.#shard(this.blobsDir, blobRef, ".dag.gz")
    if (existsSync(gzPath)) return JSON.parse(gunzipSync(readFileSync(gzPath)).toString("utf-8")) as TreeDagNode[]
    return null
  }

  /// Store a `DISPCST1` binary blob (`.cst` / `.cst.gz`), transparently gzipping blobs above threshold when smaller.
  putCstBlob(
    bytes: Uint8Array,
    explicitId?: NodeId,
    opts?: { gzipThresholdBytes?: number },
  ): { blobRef: NodeId; byteLen: number; gzipped: boolean } {
    const raw = Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength)
    const id = explicitId ?? sha256(raw)
    const plainPath = this.#shard(this.blobsDir, id, ".cst")
    const gzPath = this.#shard(this.blobsDir, id, ".cst.gz")
    if (existsSync(plainPath)) return { blobRef: id, byteLen: raw.length, gzipped: false }
    if (existsSync(gzPath)) return { blobRef: id, byteLen: raw.length, gzipped: true }

    const threshold = opts?.gzipThresholdBytes ?? GZIP_THRESHOLD_BYTES
    if (raw.length >= threshold) {
      const gz = gzipSync(raw, { level: 6 })
      if (gz.length < raw.length) {
        atomicWrite(gzPath, gz)
        return { blobRef: id, byteLen: raw.length, gzipped: true }
      }
    }
    atomicWrite(plainPath, raw)
    return { blobRef: id, byteLen: raw.length, gzipped: false }
  }

  /// Read a stored `DISPCST1` binary blob (`.cst` or transparently decompressed `.cst.gz`).
  getCstBlob(blobRef: NodeId): Uint8Array | null {
    const plainPath = this.#shard(this.blobsDir, blobRef, ".cst")
    if (existsSync(plainPath)) return readFileSync(plainPath)
    const gzPath = this.#shard(this.blobsDir, blobRef, ".cst.gz")
    if (existsSync(gzPath)) return gunzipSync(readFileSync(gzPath))
    return null
  }

  getBlob(blobRef: NodeId, ext: ".tern" | ".wasm" | ".disp" | ".cst" | ".bin" = ".bin"): Buffer | null {
    if (ext === ".tern") {
      const s = this.getTernaryBlob(blobRef)
      return s !== null ? Buffer.from(s, "utf-8") : null
    }
    if (ext === ".cst") {
      const b = this.getCstBlob(blobRef)
      return b !== null ? Buffer.from(b.buffer, b.byteOffset, b.byteLength) : null
    }
    const p = this.#shard(this.blobsDir, blobRef, ext)
    if (!existsSync(p)) return null
    return readFileSync(p)
  }

  // ---- Nodes ----

  #putNodeInternal(node: GraphNode): GraphNode {
    const p = this.#nodePath(node.id)
    const existed = this.#nodeMem.has(node.id) || existsSync(p)
    this.#nodeMem.set(node.id, node)
    if (!existed || node.kind === "view_code" || node.kind === "term" || node.kind === "rewrite_rule" || node.kind === "library_entry" || node.kind === "cpu_cost_model") {
      atomicWrite(p, JSON.stringify(node, jsonReplacer, 2) + "\n")
    }
    const bucket = (this.#index.nodesByKind[node.kind] ??= [])
    if (!bucket.includes(node.id)) bucket.push(node.id)
    return node
  }

  putNode<T extends GraphNode>(node: T): T {
    this.#putNodeInternal(node)
    this.#saveIndex()
    return node
  }

  hasNode(id: NodeId): boolean {
    return this.#nodeMem.has(id) || existsSync(this.#nodePath(id))
  }

  getNode<T extends GraphNode = GraphNode>(id: NodeId): T | null {
    const mem = this.#nodeMem.get(id)
    if (mem) return mem as T
    const p = this.#nodePath(id)
    if (!existsSync(p)) return null
    const parsed = parseCanonicalJson<GraphNode>(readFileSync(p, "utf-8"))
    this.#nodeMem.set(id, parsed)
    return parsed as T
  }

  allNodes(kind?: NodeKind): GraphNode[] {
    const ids = kind
      ? (this.#index.nodesByKind[kind] ?? [])
      : Object.values(this.#index.nodesByKind).flat()
    const out: GraphNode[] = []
    for (const id of ids) {
      const n = this.getNode(id)
      if (n) out.push(n)
    }
    return out
  }

  /// Intern a live Disp tree handle into the graph as a content-addressed `TermNode` (keyed by Merkle SHA-256).
  /// Uses `dumpTreeDag` in O(|unique DAG nodes|) time: stores readable `.tern` for compact trees
  /// (<= 16 KB unshared) and deduplicated `.dag`/`.dag.gz` for large shared DAGs (like `lib/surface.disp`).
  putTerm<H>(
    session: Pick<Session<H>, "classify" | "dumpTernary">,
    handle: H,
    opts: { label?: string; memo?: Map<H, string>; maxTernaryChars?: number } = {},
  ): TermNode {
    const id = hashTreeHandle(session, handle, opts.memo)
    const existing = this.getNode<TermNode>(id)
    if (existing && existing.byteLen > 0) {
      let hm = hydratedBySession.get(session as unknown as object)
      if (!hm) { hm = new Map(); hydratedBySession.set(session as unknown as object, hm) }
      hm.set(id, handle)
      return existing
    }

    const payload = dumpTreeDag(session, handle, opts.maxTernaryChars ?? 16_384)
    let blobRef: NodeId
    let byteLen: number
    let gzipped: boolean
    let blobFormat: "tern" | "dag"

    if (payload.ternary !== undefined) {
      const saved = this.putTernaryBlob(payload.ternary, id)
      blobRef = saved.blobRef
      byteLen = saved.byteLen
      gzipped = saved.gzipped
      blobFormat = "tern"
    } else {
      const saved = this.putDagBlob(payload.dag!, id)
      blobRef = saved.blobRef
      byteLen = saved.byteLen
      gzipped = saved.gzipped
      blobFormat = "dag"
    }

    const node: TermNode = {
      kind: "term",
      id,
      blobRef,
      byteLen,
      ...(blobFormat === "dag" ? { blobFormat } : {}),
      ...(gzipped ? { gzipped: true } : {}),
      ...(opts.label ? { label: opts.label } : {}),
    }
    this.putNode(node)
    let hm = hydratedBySession.get(session as unknown as object)
    if (!hm) { hm = new Map(); hydratedBySession.set(session as unknown as object, hm) }
    hm.set(id, handle)
    return node
  }

  /// Hydrate a stored `TermNode` back into a live `Session` handle (memoized per `Session`).
  /// Transparently loads both `.tern`/`.tern.gz` and shared `.dag`/`.dag.gz` blobs.
  hydrateTerm<H>(session: Pick<Session<H>, "loadTernary" | "leaf" | "stem" | "fork">, id: NodeId): H | null {
    let hm = hydratedBySession.get(session as unknown as object)
    if (hm?.has(id)) return hm.get(id) as H
    const node = this.getNode<TermNode>(id)
    if (!node || node.kind !== "term") return null

    let h: H | null = null
    if (node.blobFormat === "dag") {
      const dag = this.getDagBlob(node.blobRef)
      if (dag === null) return null
      h = loadTreeDag(session as Session<H>, { dag })
    } else {
      const tern = this.getTernaryBlob(node.blobRef)
      if (tern !== null) {
        h = session.loadTernary(tern)
      } else {
        const dag = this.getDagBlob(node.blobRef)
        if (dag === null) return null
        h = loadTreeDag(session as Session<H>, { dag })
      }
    }

    if (!hm) { hm = new Map(); hydratedBySession.set(session as unknown as object, hm) }
    hm.set(id, h)
    return h
  }

  /// Convenience: create/fetch an external checker anchor node (e.g. Lean 4, Rocq 9).
  ensureExternalChecker(name: string, system: string, version: string, lockHash?: string, meta?: CheckerNode["meta"]): CheckerNode {
    const id = computeNodeId("checker:ext", { system, version, lockHash: lockHash ?? null })
    const existing = this.getNode<CheckerNode>(id)
    if (existing) return existing
    return this.putNode<CheckerNode>({
      kind: "checker",
      id,
      name,
      impl: { tag: "external", system, version, ...(lockHash ? { lockHash } : {}) },
      ...(meta ? { meta } : {}),
    })
  }

  /// Convenience: create/fetch a disp-kernel checker node identified by its digest or term hash.
  ensureKernelChecker(kernelDigest: string, name = `disp-kernel:${kernelDigest.slice(0, 12)}`): CheckerNode {
    const id = computeNodeId("checker:kernel", { kernelDigest })
    const existing = this.getNode<CheckerNode>(id)
    if (existing) return existing
    return this.putNode<CheckerNode>({
      kind: "checker",
      id,
      name,
      impl: { tag: "external", system: "disp-kernel", version: kernelDigest, lockHash: kernelDigest },
    })
  }

  /// Convenience: create/fetch a disp term-backed checker node (`H_PURE`, `H_FULL`, `stlc`, etc.).
  ensureTermChecker(name: string, termId: NodeId, meta?: CheckerNode["meta"]): CheckerNode {
    const id = computeNodeId("checker:term", { termId })
    const existing = this.getNode<CheckerNode>(id)
    if (existing) return existing
    return this.putNode<CheckerNode>({
      kind: "checker",
      id,
      name,
      impl: { tag: "term", termId },
      ...(meta ? { meta } : {}),
    })
  }

  /// Convenience: create/fetch an external machine/runner node (`ext:rust-eager`, `ext:wasm-cranelift`, etc.).
  ensureExternalMachine(name: string, runnerKey: string, abiHash?: string): MachineNode {
    const id = computeNodeId("machine:ext", { runnerKey, abiHash: abiHash ?? null })
    const existing = this.getNode<MachineNode>(id)
    if (existing) return existing
    return this.putNode<MachineNode>({
      kind: "machine",
      id,
      name,
      impl: { tag: "external", runnerKey, ...(abiHash ? { abiHash } : {}) },
    })
  }

  /// Convenience: create/fetch a disp term-backed reference machine node (`disp:Machine`, `disp:Wasm.exec`).
  ensureTermMachine(name: string, termId: NodeId): MachineNode {
    const id = computeNodeId("machine:term", { termId })
    const existing = this.getNode<MachineNode>(id)
    if (existing) return existing
    return this.putNode<MachineNode>({
      kind: "machine",
      id,
      name,
      impl: { tag: "term", termId },
    })
  }

  /// Convenience: store a `.disp` source file node + update Unison `files` namespace.
  putSource(text: string, pathHint?: string, imports: string[] = []): SourceNode {
    const textBlobRef = this.putBlob(text, ".disp")
    const id = computeNodeId("source", { textBlobRef, imports })
    const node: SourceNode = {
      kind: "source",
      id,
      textBlobRef,
      byteLen: Buffer.byteLength(text, "utf-8"),
      ...(pathHint ? { pathHint } : {}),
      imports,
    }
    this.putNode(node)
    if (pathHint) {
      this.#names.files[pathHint] = id
      this.#saveNames()
    }
    return node
  }

  /// Persist a lossless `CstGreenNode` (or raw `.disp` source string) as a content-addressed `CstNode`
  /// backed by a deduplicated `.cst`/`.cst.gz` `DISPCST1` binary blob.
  putCstNode(
    nodeOrSource: CstGreenNode | string,
    opts?: { sourcePath?: string; gzipThresholdBytes?: number },
  ): CstNode {
    const cst = typeof nodeOrSource === "string" ? lexDispToGreenCst(nodeOrSource) : nodeOrSource
    const exactHash = computeCstExactHash(cst)
    const existing = this.getNode<CstNode>(exactHash)
    if (existing && existing.kind === "cst" && this.getCstBlob(existing.blobRef) !== null) {
      return existing
    }
    const semanticHash = computeCstSemanticHash(cst)
    const encoded = encodeDispCst(cst)
    const saved = this.putCstBlob(encoded, undefined, opts)
    const cstNode: CstNode = {
      kind: "cst",
      id: exactHash,
      exactHash,
      semanticHash,
      blobRef: saved.blobRef,
      byteLen: saved.byteLen,
      gzipped: saved.gzipped,
      ...(opts?.sourcePath ? { sourcePath: opts.sourcePath } : {}),
    }
    return this.putNode(cstNode)
  }

  /// Load and decode a stored `CstNode` from disk (pass `{ skipTrivia: true }` for O(1) trivia skipping).
  getCstNode(id: NodeId, opts?: DispCstDecodeOptions): { node: CstNode; cst: CstGreenNode } | null {
    const node = this.getNode<CstNode>(id)
    if (!node || node.kind !== "cst") return null
    const bytes = this.getCstBlob(node.blobRef)
    if (bytes === null) return null
    return { node, cst: decodeDispCst(bytes, opts) }
  }

  // ---- Edges ----

  #putEdgeInternal(edge: GraphEdge, specNameHint?: string): GraphEdge {
    this.#edgeMem.set(edge.id, edge)
    atomicWrite(this.#edgePath(edge.id), JSON.stringify(edge, jsonReplacer, 2) + "\n")

    const srcList = this.#index.edgesBySrc[edge.src] ?? (this.#index.edgesBySrc[edge.src] = [])
    if (!srcList.includes(edge.id)) srcList.push(edge.id)

    const dstList = this.#index.edgesByDst[edge.dst] ?? (this.#index.edgesByDst[edge.dst] = [])
    if (!dstList.includes(edge.id)) dstList.push(edge.id)

    const kindList = this.#index.edgesByKind[edge.kind]
    if (!kindList.includes(edge.id)) kindList.push(edge.id)

    if (edge.kind === "refines") {
      const sName = specNameHint ?? (typeof edge.meta?.specName === "string" ? edge.meta.specName : edge.dst)
      const entry = this.#index.refinesBySpec[edge.dst] ?? { specName: sName, edgeIds: [] }
      if (specNameHint) entry.specName = specNameHint
      if (!entry.edgeIds.includes(edge.id)) entry.edgeIds.push(edge.id)
      this.#index.refinesBySpec[edge.dst] = entry
    }
    return edge
  }

  putEdge(
    input: Omit<GraphEdge, "id" | "createdAt"> & { id?: EdgeId; createdAt?: string },
    specNameHint?: string,
  ): GraphEdge {
    const id = input.id ?? computeEdgeId({
      kind: input.kind,
      src: input.src,
      dst: input.dst,
      srcMachineId: input.srcMachineId,
      dstMachineId: input.dstMachineId,
      codecId: input.codecId,
      translatorId: input.translatorId,
    })
    const edge: GraphEdge = {
      ...input,
      id,
      createdAt: input.createdAt ?? new Date().toISOString(),
    }
    this.#putEdgeInternal(edge, specNameHint)
    this.#saveIndex()
    return edge
  }

  getEdge(id: EdgeId): GraphEdge | null {
    const mem = this.#edgeMem.get(id)
    if (mem) return mem
    const p = this.#edgePath(id)
    if (!existsSync(p)) return null
    const parsed = parseCanonicalJson<GraphEdge>(readFileSync(p, "utf-8"))
    this.#edgeMem.set(id, parsed)
    return parsed
  }

  deleteEdge(id: EdgeId): boolean {
    const edge = this.getEdge(id)
    if (!edge) return false
    this.#edgeMem.delete(id)
    const p = this.#edgePath(id)
    if (existsSync(p)) unlinkSync(p)

    const strip = (arr?: string[]) => {
      if (!arr) return
      const i = arr.indexOf(id)
      if (i >= 0) arr.splice(i, 1)
    }
    strip(this.#index.edgesBySrc[edge.src])
    strip(this.#index.edgesByDst[edge.dst])
    strip(this.#index.edgesByKind[edge.kind])
    if (edge.kind === "refines") {
      strip(this.#index.refinesBySpec[edge.dst]?.edgeIds)
    }
    this.#saveIndex()
    return true
  }

  #matchEdge(e: GraphEdge, f?: EdgeFilter): boolean {
    if (!f) return true
    if (f.kind && e.kind !== f.kind) return false
    if (f.status && e.status.tag !== f.status) return false
    if (f.src && e.src !== f.src) return false
    if (f.dst && e.dst !== f.dst) return false
    if (f.srcMachineId && e.srcMachineId !== f.srcMachineId) return false
    if (f.dstMachineId && e.dstMachineId !== f.dstMachineId) return false
    return true
  }

  edgesFrom(src: NodeId, filter?: EdgeFilter): GraphEdge[] {
    const ids = this.#index.edgesBySrc[src] ?? []
    const out: GraphEdge[] = []
    for (const id of ids) {
      const e = this.getEdge(id)
      if (e && this.#matchEdge(e, filter)) out.push(e)
    }
    return out
  }

  edgesTo(dst: NodeId, filter?: EdgeFilter): GraphEdge[] {
    const ids = this.#index.edgesByDst[dst] ?? []
    const out: GraphEdge[] = []
    for (const id of ids) {
      const e = this.getEdge(id)
      if (e && this.#matchEdge(e, filter)) out.push(e)
    }
    return out
  }

  allEdges(filter?: EdgeFilter): GraphEdge[] {
    const ids = filter?.kind
      ? this.#index.edgesByKind[filter.kind]
      : Object.values(this.#index.edgesByKind).flat()
    const out: GraphEdge[] = []
    for (const id of ids) {
      const e = this.getEdge(id)
      if (e && this.#matchEdge(e, filter)) out.push(e)
    }
    return out
  }

  /// Record the outcome of an empirical / differential test on an edge:
  ///   - `agreed = true`: increments `Open.testsPassed` (leaves `ProvedBy` / `Anchor` intact, never resurrects `Refuted`)
  ///   - `agreed = false`: flips edge permanently to `Refuted(counterexampleId)`!
  recordTestOutcome(
    edgeId: EdgeId,
    outcome:
      | { agreed: true; testsDelta?: number }
      | { agreed: false; counterexampleId: NodeId; runOnMachineId?: NodeId; note?: string },
  ): GraphEdge | null {
    const edge = this.getEdge(edgeId)
    if (!edge) return null
    const now = new Date().toISOString()
    if (!outcome.agreed) {
      edge.status = {
        tag: "refuted",
        counterexampleId: outcome.counterexampleId,
        ...(outcome.runOnMachineId ? { runOnMachineId: outcome.runOnMachineId } : {}),
        ...(outcome.note ? { note: outcome.note } : {}),
        refutedAt: now,
      }
      return this.putEdge(edge)
    }
    if (edge.status.tag === "open") {
      edge.status = {
        ...edge.status,
        testsPassed: edge.status.testsPassed + (outcome.testsDelta ?? 1),
        lastTestedAt: now,
      }
      return this.putEdge(edge)
    }
    return edge
  }

  // ---- Mutable Unison Namespace ----

  setName(name: string, id: NodeId): void {
    this.#names.names[name] = id
    this.#saveNames()
  }

  getName(name: string): NodeId | null {
    return this.#names.names[name] ?? null
  }

  listNames(): Record<string, NodeId> {
    return { ...this.#names.names }
  }

  setFileSource(filePath: string, sourceId: NodeId): void {
    this.#names.files[filePath] = sourceId
    this.#saveNames()
  }

  getFileSource(filePath: string): NodeId | null {
    return this.#names.files[filePath] ?? null
  }

  listFiles(): Record<string, NodeId> {
    return { ...this.#names.files }
  }

  // ---- Derived index access & rebuild ----

  refinesBySpecMap(): Record<NodeId, { specName: string; edgeIds: EdgeId[] }> {
    return this.#index.refinesBySpec
  }

  /// Rebuild `index.json` deterministically from `nodes/` and `edges/` on disk.
  rebuildIndex(kernelHash: string = this.#index.kernelHash): GraphIndex {
    const idx = emptyIndex(kernelHash)
    this.#nodeMem.clear()
    this.#edgeMem.clear()

    const walkJson = (root: string, onFile: (full: string) => void) => {
      if (!existsSync(root)) return
      for (const shard of readdirSync(root)) {
        const sub = join(root, shard)
        for (const f of readdirSync(sub)) {
          if (f.endsWith(".json")) onFile(join(sub, f))
        }
      }
    }

    walkJson(this.nodesDir, full => {
      const n = parseCanonicalJson<GraphNode>(readFileSync(full, "utf-8"))
      this.#nodeMem.set(n.id, n)
      if (!idx.nodesByKind[n.kind].includes(n.id)) idx.nodesByKind[n.kind].push(n.id)
    })

    walkJson(this.edgesDir, full => {
      const e = parseCanonicalJson<GraphEdge>(readFileSync(full, "utf-8"))
      this.#edgeMem.set(e.id, e)
      const s = idx.edgesBySrc[e.src] ?? (idx.edgesBySrc[e.src] = [])
      if (!s.includes(e.id)) s.push(e.id)
      const d = idx.edgesByDst[e.dst] ?? (idx.edgesByDst[e.dst] = [])
      if (!d.includes(e.id)) d.push(e.id)
      if (!idx.edgesByKind[e.kind].includes(e.id)) idx.edgesByKind[e.kind].push(e.id)
      if (e.kind === "refines") {
        const sName = typeof e.meta?.specName === "string" ? e.meta.specName : e.dst
        const entry = idx.refinesBySpec[e.dst] ?? { specName: sName, edgeIds: [] }
        if (!entry.edgeIds.includes(e.id)) entry.edgeIds.push(e.id)
        idx.refinesBySpec[e.dst] = entry
      }
    })

    this.#index = idx
    this.#saveIndex()
    return idx
  }

  stats(): {
    nodes: number
    edges: number
    specs: number
    names: number
    files: number
    kernelHash: string
  } {
    const nodes = Object.values(this.#index.nodesByKind).reduce((n, a) => n + a.length, 0)
    const edges = Object.values(this.#index.edgesByKind).reduce((n, a) => n + a.length, 0)
    const specs = Object.keys(this.#index.refinesBySpec).length
    return {
      nodes,
      edges,
      specs,
      names: Object.keys(this.#names.names).length,
      files: Object.keys(this.#names.files).length,
      kernelHash: this.#index.kernelHash,
    }
  }
}
