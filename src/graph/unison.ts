/// Unison-style Content-Addressed Module & Elaborator Snapshot Layer (`src/graph/unison.ts`).
///
/// Modules in Disp elaborate to Church-encoded records (`ScopeEntry.tree` + per-field
/// metadata in `src/elab/state.ts`). This module serializes a module's `ScopeEntry` into an
/// immutable `ElabSnapshotNode` inside `GraphStore` by replacing every session-local `Tree`
/// handle with its content-addressed Merkle SHA-256 `NodeId` (stored as `.tern`/`.tern.gz`).
///
/// Unison property:
///   - Editing comments, whitespace, or local names creates a new `SourceNode` + `ElabSnapshotNode`,
///     but every unchanged exported definition hashes to the EXACT SAME `TermNode` Merkle SHA-256,
///     so all downstream `Refines`, `Inhabits`, and `Reduces` edges stay valid without re-checking.
///   - Reloading an unchanged module (same source + transitive import hashes + fills + frontend)
///     hydrates `ScopeEntry` directly from `GraphStore` without re-elaborating.

import { existsSync, readFileSync } from "node:fs"
import { dirname, relative, resolve as pathResolve } from "node:path"
import type { Session } from "../eval/types.js"
import type { Tree } from "../eval/eager.js"
import type { ScopeEntry, LicenseCert } from "../elab/state.js"
import type { BundleVariantMeta } from "../core/frontend.js"
import { computeNodeId, GraphStore, sha256 } from "./store.js"
import type {
  ElabSnapshotNode,
  NodeId,
  SerializedExport,
  SerializedVariantMeta,
  SourceNode,
} from "./types.js"

/// Bump whenever parser/elaborator semantics or `ScopeEntry` encoding changes.
export const PARSER_SNAPSHOT_VERSION = "disp-elab-v2"

/// Serialize a compiled module's `ScopeEntry` into content-addressed `TermNode`s + `SerializedExport[]`.
export function serializeScopeEntry(
  store: GraphStore,
  session: Session<Tree>,
  entry: ScopeEntry,
  opts: { moduleLabel?: string; memo?: Map<Tree, string> } = {},
): {
  moduleRecordId?: NodeId
  moduleTypeId?: NodeId | null
  exports: SerializedExport[]
} {
  const memo = opts.memo ?? new Map<Tree, string>()
  const putT = (h: Tree, label?: string): NodeId => store.putTerm(session, h, { label, memo }).id

  const moduleRecordId = entry.tree !== undefined ? putT(entry.tree, opts.moduleLabel) : undefined
  const moduleTypeId = entry.type != null ? putT(entry.type, opts.moduleLabel ? `${opts.moduleLabel}:type` : undefined) : (entry.type ?? null)

  const exports: SerializedExport[] = []
  const fields = entry.fields ?? []
  const fieldTrees = entry.fieldTrees ?? []
  for (let i = 0; i < fields.length; i++) {
    const name = fields[i]!
    const ft = fieldTrees[i]
    if (ft === undefined) continue
    const label = opts.moduleLabel ? `${opts.moduleLabel}.${name}` : name
    const treeId = putT(ft, label)

    const ty = entry.fieldTypes?.[i]
    const typeId = ty != null ? putT(ty, `${label}:type`) : (ty ?? null)

    const guard = entry.fieldGuards?.[i]
    const guardId = guard != null ? putT(guard, `${label}:guard`) : null

    const cert = entry.fieldCerts?.[i]
    const serCert = cert
      ? { oldId: putT(cert.old, `${label}:old`), payloadId: putT(cert.payload, `${label}:payload`) }
      : null

    const vm = entry.fieldVariants?.[i]
    const variantMeta: SerializedVariantMeta | null = vm
      ? {
          enumType: vm.enumType,
          tag: vm.tag,
          fieldTypes: vm.fieldTypes,
          ...(vm.tagTree !== undefined ? { tagId: putT(vm.tagTree, `${vm.enumType}.${vm.tag}:tag`) } : {}),
        }
      : null

    exports.push({
      name,
      treeId,
      typeId,
      typeExpr: entry.fieldTypeExprs?.[i] ?? null,
      verifiedBy: entry.fieldVerifiedBy?.[i] ?? null,
      guardId,
      cert: serCert,
      ...(entry.fieldParams?.[i] ? { params: entry.fieldParams[i] } : {}),
      methodMeta: entry.fieldMethods?.[i] ?? null,
      variantMeta,
    })
  }

  return { moduleRecordId, moduleTypeId, exports }
}

/// Hydrate an `ElabSnapshotNode` back into a live `ScopeEntry` bound to `session`.
/// Returns `null` if any referenced tree blob is missing from `store`.
export function hydrateScopeEntry(
  store: GraphStore,
  session: Session<Tree>,
  snap: ElabSnapshotNode,
): ScopeEntry | null {
  const load = (id: NodeId): Tree | null => store.hydrateTerm<Tree>(session, id)

  let tree: Tree | undefined
  if (snap.moduleRecordId !== undefined) {
    const h = load(snap.moduleRecordId)
    if (h === null) return null
    tree = h
  }

  let type: Tree | null | undefined = snap.moduleTypeId === null ? null : undefined
  if (snap.moduleTypeId) {
    const h = load(snap.moduleTypeId)
    if (h === null) return null
    type = h
  }

  const fields: string[] = []
  const fieldTrees: Tree[] = []
  const fieldTypes: (Tree | null)[] = []
  const fieldVerifiedBy: (string | null)[] = []
  const fieldTypeExprs: (SerializedExport["typeExpr"] & {})[] = []
  const fieldGuards: (Tree | null)[] = []
  const fieldCerts: (LicenseCert | null)[] = []
  const fieldParams: (SerializedExport["params"])[] = []
  const fieldMethods: (NonNullable<ScopeEntry["fieldMethods"]>[number])[] = []
  const fieldVariants: (BundleVariantMeta | null)[] = []

  for (const ex of snap.exports) {
    const ft = load(ex.treeId)
    if (ft === null) return null
    fields.push(ex.name)
    fieldTrees.push(ft)

    if (ex.typeId) {
      const t = load(ex.typeId)
      if (t === null) return null
      fieldTypes.push(t)
    } else {
      fieldTypes.push(null)
    }

    fieldVerifiedBy.push(ex.verifiedBy ?? null)
    fieldTypeExprs.push((ex.typeExpr ?? null) as any)

    if (ex.guardId) {
      const g = load(ex.guardId)
      if (g === null) return null
      fieldGuards.push(g)
    } else {
      fieldGuards.push(null)
    }

    if (ex.cert) {
      const old = load(ex.cert.oldId)
      const payload = load(ex.cert.payloadId)
      if (old === null || payload === null) return null
      fieldCerts.push({ old, payload })
    } else {
      fieldCerts.push(null)
    }

    fieldParams.push(ex.params)
    fieldMethods.push(ex.methodMeta ?? null)

    if (ex.variantMeta) {
      let tagTree: Tree | undefined
      if (ex.variantMeta.tagId) {
        const loaded = load(ex.variantMeta.tagId)
        if (loaded === null) return null
        tagTree = loaded
      }
      fieldVariants.push({
        enumType: ex.variantMeta.enumType,
        tag: ex.variantMeta.tag,
        fieldTypes: ex.variantMeta.fieldTypes,
        ...(tagTree !== undefined ? { tagTree } : {}),
      })
    } else {
      fieldVariants.push(null)
    }
  }

  return {
    ...(tree !== undefined ? { tree } : {}),
    ...(type !== undefined ? { type } : {}),
    fields,
    fieldTrees,
    fieldTypes,
    fieldVerifiedBy,
    fieldTypeExprs,
    fieldGuards,
    fieldCerts,
    fieldParams,
    fieldMethods,
    fieldVariants,
  }
}

/// Extract relative `use` / `open use` path literals from a `.disp` source string (fast lexical scan).
export function scanModuleImports(sourceText: string): string[] {
  const out: string[] = []
  const seen = new Set<string>()
  const re = /\buse\s+(?:raw\s+)?"([^"]+)"/g
  let m: RegExpExecArray | null
  while ((m = re.exec(sourceText)) !== null) {
    const spec = m[1]!
    if (!seen.has(spec)) {
      seen.add(spec)
      out.push(spec)
    }
  }
  return out
}

/// Compute a transitive content digest of every imported file reachable from `absPath`,
/// so modifying any dependency invalidates downstream `ElabSnapshotNode` lookups cleanly.
export function computeTransitiveImportHashes(
  absPath: string,
  sourceText: string,
  visited: Set<string> = new Set(),
): Record<string, NodeId> {
  const out: Record<string, NodeId> = {}
  const baseDir = dirname(absPath)
  for (const spec of scanModuleImports(sourceText)) {
    const childAbs = pathResolve(baseDir, spec)
    if (visited.has(childAbs) || !existsSync(childAbs)) continue
    visited.add(childAbs)
    const childText = readFileSync(childAbs, "utf-8")
    const nested = computeTransitiveImportHashes(childAbs, childText, visited)
    out[spec] = sha256(JSON.stringify([childText, nested]))
  }
  return out
}

export interface SaveModuleOpts {
  absPath: string
  sourceText: string
  frontendName: string
  raw: boolean
  fillSignature: string
  entry: ScopeEntry
  repoRoot?: string
  parserVersion?: string
  memo?: Map<Tree, string>
}

/// Compute the deterministic `ElabSnapshotNode` ID for a given source + compile context.
export function computeElabSnapshotId(params: {
  sourceId: NodeId
  frontendName: string
  parserVersion: string
  raw: boolean
  fillSignature: string
  importElabIds: Record<string, NodeId>
}): NodeId {
  return computeNodeId("elab", params)
}

/// Persist a module's source file, elaborated `ScopeEntry`, `elaborates_to` edges, and
/// Unison namespace entries into `GraphStore`.
export function saveModuleSnapshot(
  store: GraphStore,
  session: Session<Tree>,
  opts: SaveModuleOpts,
): { source: SourceNode; snapshot: ElabSnapshotNode } {
  const pathHint = opts.repoRoot ? relative(opts.repoRoot, opts.absPath) : opts.absPath
  const imports = scanModuleImports(opts.sourceText)
  const source = store.putSource(opts.sourceText, pathHint, imports)
  const importElabIds = computeTransitiveImportHashes(opts.absPath, opts.sourceText)
  const parserVersion = opts.parserVersion ?? PARSER_SNAPSHOT_VERSION

  const ser = serializeScopeEntry(store, session, opts.entry, {
    moduleLabel: pathHint,
    memo: opts.memo,
  })

  const snapId = computeElabSnapshotId({
    sourceId: source.id,
    frontendName: opts.frontendName,
    parserVersion,
    raw: opts.raw,
    fillSignature: opts.fillSignature,
    importElabIds,
  })

  const snapshot: ElabSnapshotNode = {
    kind: "elab",
    id: snapId,
    sourceId: source.id,
    frontendName: opts.frontendName,
    parserVersion,
    raw: opts.raw,
    fillSignature: opts.fillSignature,
    ...(ser.moduleRecordId ? { moduleRecordId: ser.moduleRecordId } : {}),
    moduleTypeId: ser.moduleTypeId,
    exports: ser.exports,
    importElabIds,
  }
  store.putNode(snapshot)

  // Source -> ElabSnapshot edge
  store.putEdge({
    kind: "elaborates_to",
    src: source.id,
    dst: snapshot.id,
    status: {
      tag: "anchor",
      trustAxis: "execution",
      note: `elaborated by ${opts.frontendName} (${parserVersion})`,
    },
  })

  // ElabSnapshot -> module record TermNode (modules are records storing defs)
  if (snapshot.moduleRecordId) {
    store.putEdge({
      kind: "elaborates_to",
      src: snapshot.id,
      dst: snapshot.moduleRecordId,
      status: {
        tag: "anchor",
        trustAxis: "execution",
        note: `module record for ${pathHint}`,
      },
    })
    store.setName(`mod:${pathHint}`, snapshot.moduleRecordId)
  }

  // Update Unison namespace for each exported definition (points to immutable TermNode Merkle hash)
  for (const ex of snapshot.exports) {
    store.setName(`${pathHint}#${ex.name}`, ex.treeId)
  }

  return { source, snapshot }
}

/// Look up an existing `ElabSnapshotNode` for `(absPath, sourceText, frontendName, raw, fillSignature)`
/// and hydrate it into `session` if present and all transitive imports still match.
export function loadModuleSnapshot(
  store: GraphStore,
  session: Session<Tree>,
  opts: {
    absPath: string
    sourceText: string
    frontendName: string
    raw: boolean
    fillSignature: string
    parserVersion?: string
  },
): { snapshot: ElabSnapshotNode; entry: ScopeEntry } | null {
  const imports = scanModuleImports(opts.sourceText)
  const textBlobRef = sha256(Buffer.from(opts.sourceText, "utf-8"))
  const sourceId = computeNodeId("source", { textBlobRef, imports })
  if (!store.hasNode(sourceId)) return null

  const importElabIds = computeTransitiveImportHashes(opts.absPath, opts.sourceText)
  const parserVersion = opts.parserVersion ?? PARSER_SNAPSHOT_VERSION
  const snapId = computeElabSnapshotId({
    sourceId,
    frontendName: opts.frontendName,
    parserVersion,
    raw: opts.raw,
    fillSignature: opts.fillSignature,
    importElabIds,
  })

  const snap = store.getNode<ElabSnapshotNode>(snapId)
  if (!snap || snap.kind !== "elab") return null
  const entry = hydrateScopeEntry(store, session, snap)
  if (!entry) return null
  return { snapshot: snap, entry }
}
