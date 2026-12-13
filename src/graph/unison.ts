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
import { registerVerifiedRoots, type ScopeEntry, type LicenseCert, type CheckedExport } from "../elab/state.js"
import type { BundleVariantMeta } from "../core/frontend.js"
import { isKernelTrusted, type ProvenanceRecord } from "../core/provenance.js"
import { computeNodeId, GraphStore, sha256 } from "./store.js"
import type {
  ElabSnapshotNode,
  NodeId,
  SerializedExport,
  SerializedVariantMeta,
  SourceNode,
} from "./types.js"

/// Bump whenever parser/elaborator semantics or `ScopeEntry` encoding changes.
export const PARSER_SNAPSHOT_VERSION = "disp-elab-v6"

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
  const modules = new Map<CheckedExport["certificate"], NodeId>()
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

    const field = entry.fieldExports?.[i]
    if (field && !modules.has(field.certificate)) modules.set(field.certificate, putT(field.certificate()))
    exports.push({
      ...(field ? { checked: { module: modules.get(field.certificate)!, index: field.index, uses: field.uses } } : {}),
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
  const fieldExports: (CheckedExport | undefined)[] = []
  const modules = new Map<NodeId, CheckedExport["certificate"]>()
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
    if (ex.checked) {
      const { module, index, uses } = ex.checked
      if (!modules.has(module)) {
        const cert = load(module)
        if (cert === null) return null
        registerVerifiedRoots(session, [cert])
        modules.set(module, () => cert)
      }
      fieldExports.push({ certificate: modules.get(module)!, index, uses })
    } else {
      fieldExports.push(undefined)
    }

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
    fieldExports,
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
  importElabIds?: Record<string, NodeId>
  frontendName: string
  raw: boolean
  fillSignature: string
  entry: ScopeEntry
  repoRoot?: string
  parserVersion?: string
  verifiedCheckerHash?: string | null
  provenance?: ProvenanceRecord | null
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
  const importElabIds = opts.importElabIds ?? computeTransitiveImportHashes(opts.absPath, opts.sourceText)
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

    // For checked (non-raw) modules with typed exports, record an explicit `inhabits` edge
    // ONLY when kernel-trusted (or carrying explicit provenance) so `--allow-unverified` runs
    // can never poison `GraphStore` for subsequent verified runs.
    const hasTypedExports = snapshot.exports.some(e => e.typeId != null)
    const provTrusted = opts.provenance ? isKernelTrusted(opts.provenance.tier) : false
    if (!opts.raw && hasTypedExports && opts.verifiedCheckerHash && (opts.provenance == null || provTrusted)) {
      const checkerNode = store.ensureKernelChecker(opts.verifiedCheckerHash)
      store.putEdge({
        kind: "inhabits",
        src: snapshot.moduleRecordId,
        dst: checkerNode.id,
        status: {
          tag: "proved_by",
          metaCheckerId: checkerNode.id,
          verifiedByKernelHash: store.kernelHash,
          certName: `module_check:${pathHint}`,
          ...(opts.provenance ? { provenance: opts.provenance } : {}),
          verifiedAt: new Date().toISOString(),
        },
      })
    }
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
    importElabIds?: Record<string, NodeId>
    frontendName: string
    raw: boolean
    fillSignature: string
    parserVersion?: string
    allowUnverified?: boolean
    expectedRootLockHash?: string | null
  },
): { snapshot: ElabSnapshotNode; entry: ScopeEntry } | null {
  const imports = scanModuleImports(opts.sourceText)
  const textBlobRef = sha256(Buffer.from(opts.sourceText, "utf-8"))
  const sourceId = computeNodeId("source", { textBlobRef, imports })
  if (!store.hasNode(sourceId)) return null

  const importElabIds = opts.importElabIds ?? computeTransitiveImportHashes(opts.absPath, opts.sourceText)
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

  // For checked (non-raw) modules with typed exports, verify a non-refuted, fresh,
  // kernel-trusted `inhabits` edge exists (refusing unverified snapshots unless opted out).
  if (!opts.raw && snap.exports.some(e => e.typeId != null)) {
    if (!snap.moduleRecordId) return null
    const inhabEdges = store.edgesFrom(snap.moduleRecordId, { kind: "inhabits" })
    const validInhab = inhabEdges.some(
      e => {
        if (e.status.tag !== "proved_by") return false
        if (e.status.verifiedByKernelHash && e.status.verifiedByKernelHash !== store.kernelHash) return false
        if (opts.allowUnverified) return true
        const prov = e.status.provenance
        if (!prov || !isKernelTrusted(prov.tier)) return false
        if (opts.expectedRootLockHash && prov.rootLockHash !== opts.expectedRootLockHash) return false
        return true
      },
    )
    if (!validInhab) return null
  }

  const entry = hydrateScopeEntry(store, session, snap)
  if (!entry) return null
  return { snapshot: snap, entry }
}

// ---- Store -> .disp File Recovery & DAG-Shared Materialization ----

/// Recover the exact `.disp` source text for a `SourceNode` ID or a Unison `files` path.
export function recoverSourceFromGraph(store: GraphStore, sourceIdOrPath: string): string | null {
  const direct = store.getNode<SourceNode>(sourceIdOrPath)
  const srcNode =
    direct && direct.kind === "source"
      ? direct
      : (() => {
          const byFile = store.getFileSource(sourceIdOrPath)
          if (!byFile) return null
          const n = store.getNode<SourceNode>(byFile)
          return n && n.kind === "source" ? n : null
        })()
  if (!srcNode) return null
  const buf = store.getBlob(srcNode.textBlobRef, ".disp")
  return buf ? buf.toString("utf-8") : null
}

/// Emit a valid, DAG-shared `.disp` module directly from graph `TermNode`s (or an `ElabSnapshotNode`),
/// preserving bit-identical Merkle hashes when re-parsed into a fresh `Session`.
/// Shared subtrees (refcount >= 2) are lifted into private `let _nK := ...` bindings so output
/// stays $O(|\text{unique nodes}|)$ instead of expanding exponentially.
export function materializeToDisp(
  store: GraphStore,
  session: Session<Tree>,
  opts: {
    /** Named bindings `(exportName -> TermNode ID)` to emit. */
    bindings: ReadonlyArray<{ name: string; termId: NodeId; comment?: string }>
    /** Optional ambient names already in scope (`name -> TermNode ID`) to reuse as readable identifiers. */
    knownNames?: Record<string, NodeId>
    /** Wrap in `raw { ... }` so the file is loadable via both `use` and `use raw` (default: true). */
    raw?: boolean
    /** Optional header comment. */
    header?: string
    /** Also emit certified Tier-1 `disp` refinement views as `<name>_opt` siblings when present. */
    includeDispRefinements?: boolean
  },
): string {
  if (!session.classify) throw new Error("materializeToDisp: session does not implement classify()")
  const classify = session.classify.bind(session)

  // Optional external handle -> human identifier map from `knownNames` (ambient scope bindings)
  const ambientNameByHandle = new Map<Tree, string>()
  if (opts.knownNames) {
    for (const [nm, id] of Object.entries(opts.knownNames)) {
      if (!/^[A-Za-z_][A-Za-z0-9_]*$/.test(nm)) continue
      const h = store.hydrateTerm<Tree>(session, id)
      if (h !== null && !ambientNameByHandle.has(h)) ambientNameByHandle.set(h, nm)
    }
  }

  // Hydrate all root handles (plus optional Tier-1 Disp refinements)
  const roots: { name: string; handle: Tree; comment?: string }[] = []
  for (const b of opts.bindings) {
    const h = store.hydrateTerm<Tree>(session, b.termId)
    if (h === null) throw new Error(`materializeToDisp: missing term blob for '${b.name}' (${b.termId})`)
    roots.push({ name: b.name, handle: h, comment: b.comment })

    if (opts.includeDispRefinements) {
      for (const e of store.edgesTo(b.termId, { kind: "refines", status: "proved_by" })) {
        const vn = store.getNode(e.src)
        if (vn && vn.kind === "view_code" && vn.target === "disp" && typeof vn.code === "string") {
          const optH = session.loadTernary(vn.code)
          roots.push({
            name: `${b.name}_opt`,
            handle: optH,
            comment: `certified refinement (${e.id.slice(0, 12)})`,
          })
          break
        }
      }
    }
  }

  // Pass 1: count parent references across the shared DAG (stopping at ambient named handles)
  const refCount = new Map<Tree, number>()
  const visited = new Set<Tree>()
  const topo: Tree[] = []

  for (const r of roots) {
    refCount.set(r.handle, (refCount.get(r.handle) ?? 0) + 1)
    if (visited.has(r.handle)) continue
    const stack: [Tree, boolean][] = [[r.handle, false]]
    while (stack.length > 0) {
      const [h, expanded] = stack.pop()!
      if (expanded) {
        topo.push(h)
        continue
      }
      if (visited.has(h)) continue
      visited.add(h)
      // Don't descend into subtrees already bound by an ambient name (unless `h` is itself a root being defined!)
      const isRootDef = roots.some(rt => rt.handle === h)
      if (!isRootDef && ambientNameByHandle.has(h)) continue
      const c = classify(h)
      stack.push([h, true])
      if (c.tag === "stem") {
        refCount.set(c.child, (refCount.get(c.child) ?? 0) + 1)
        if (!visited.has(c.child)) stack.push([c.child, false])
      } else if (c.tag === "fork") {
        refCount.set(c.left, (refCount.get(c.left) ?? 0) + 1)
        refCount.set(c.right, (refCount.get(c.right) ?? 0) + 1)
        if (!visited.has(c.right)) stack.push([c.right, false])
        if (!visited.has(c.left)) stack.push([c.left, false])
      }
    }
  }

  // Pass 2: assign `let _nK` bindings to non-leaf shared nodes (reusing ambient names when available)
  const letNames = new Map<Tree, string>()
  const letLines: string[] = []
  let nextId = 0

  const renderExpr = (h: Tree, allowRef: boolean): string => {
    if (allowRef) {
      const amb = ambientNameByHandle.get(h)
      if (amb) return amb
      const ln = letNames.get(h)
      if (ln) return ln
    }
    const c = classify(h)
    if (c.tag === "leaf") return "t"
    if (c.tag === "stem") return `t(${renderExpr(c.child, true)})`
    return `t(${renderExpr(c.left, true)}, ${renderExpr(c.right, true)})`
  }

  for (const h of topo) {
    const c = classify(h)
    if (c.tag === "leaf") continue
    if (ambientNameByHandle.has(h)) continue
    if ((refCount.get(h) ?? 0) >= 2) {
      const nm = `_n${nextId++}`
      const rhs = renderExpr(h, false)
      letNames.set(h, nm)
      letLines.push(`let ${nm} := ${rhs}`)
    }
  }

  const lines: string[] = []
  if (opts.header) lines.push(`// ${opts.header}`)
  else lines.push("// Materialized from Disp GraphStore (content-addressed DAG)")

  const bodyLines: string[] = [...letLines]
  const emittedByHandle = new Map<Tree, string>()
  for (const r of roots) {
    if (r.comment) bodyLines.push(`// ${r.comment}`)
    const prevSibling = emittedByHandle.get(r.handle)
    if (prevSibling) {
      bodyLines.push(`${r.name} := ${prevSibling}`)
    } else {
      bodyLines.push(`${r.name} := ${renderExpr(r.handle, !ambientNameByHandle.has(r.handle))}`)
      emittedByHandle.set(r.handle, r.name)
    }
  }

  if (opts.raw ?? true) {
    lines.push("raw {")
    for (const l of bodyLines) lines.push(`\t${l}`)
    lines.push("}")
  } else {
    lines.push(...bodyLines)
  }

  return lines.join("\n") + "\n"
}
