// Unified Bidirectional Projection API over the Semantic Store:
//   project(store, defId, syntaxConfig, namingScheme) -> text
//   parse(store, text, syntaxConfig, namingScheme) -> Core IR + Overlay
//   updateFromView(store, defId, text, syntaxConfig, namingScheme) -> layer-aware commit
//   verifyRoundTrip(...) -> proves exact Level 1 Core IR hash identity!

import {
  type CoreNode,
  type DefId,
  type Hash,
  type NamingScheme,
  type PresentationOverlay,
  type SemanticStore,
  type StoredDef,
  buildNameEnv,
  emptyOverlay,
  hashDef,
  mentionsBvar,
  putDef,
  serializeCore,
} from "./core_store.js"
import { checkSyntaxConfig, type SyntaxConfig } from "./syntax_config.js"
import { parseSexp, prettySexp, type ParsedDefResult } from "./engine_sexp.js"
import { parsePostfix, prettyPostfix } from "./engine_postfix.js"
import { parsePratt, prettyPratt } from "./engine_pratt.js"

export interface ProjectedView {
  defId: DefId
  defName: string
  hash: Hash
  treeHash: Hash
  treeSize: number
  text: string
  canonicalCore: string
  overlay: PresentationOverlay
}

export function projectStoredDef(
  store: SemanticStore,
  defId: DefId,
  def: StoredDef,
  cfg: SyntaxConfig,
  scheme: NamingScheme,
): ProjectedView {
  const env = buildNameEnv(store, scheme, cfg.allowHyphenIdent)
  const headHash = store.heads.get(defId)
  const defName =
    (headHash ? env.hashToName.get(headHash) : undefined) ??
    store.defaultNames.get(defId) ??
    defId
  const overlay = store.overlays.get(def.hash) ?? emptyOverlay()

  let text: string
  if (cfg.family === "sexp") {
    text = prettySexp(defName, def.body, def.type ?? null, overlay, env, cfg)
  } else if (cfg.family === "postfix") {
    text = prettyPostfix(defName, def.body, def.type ?? null, overlay, env, cfg, store)
  } else {
    text = prettyPratt(defName, def.body, def.type ?? null, overlay, env, cfg)
  }

  return {
    defId,
    defName,
    hash: def.hash,
    treeHash: def.treeHash,
    treeSize: def.treeSize,
    text,
    canonicalCore: serializeCore(def.body),
    overlay,
  }
}

export function projectDef(
  store: SemanticStore,
  defId: DefId,
  cfg: SyntaxConfig,
  scheme: NamingScheme,
  versionHash?: Hash,
): ProjectedView {
  const h = versionHash ?? store.heads.get(defId)
  if (!h) throw new Error(`Unknown definition '${defId}'`)
  const def = store.defs.get(h)
  if (!def) throw new Error(`Missing stored hash ${h}`)
  return projectStoredDef(store, defId, def, cfg, scheme)
}

export function parseFromView(
  store: SemanticStore,
  text: string,
  cfg: SyntaxConfig,
  scheme: NamingScheme,
): ParsedDefResult {
  const env = buildNameEnv(store, scheme, cfg.allowHyphenIdent)
  if (cfg.family === "sexp") return parseSexp(text, env, cfg)
  if (cfg.family === "postfix") return parsePostfix(text, env, cfg, store)
  return parsePratt(text, env, cfg)
}

export interface UpdateOutcome {
  ok: true
  /// 0 = formatting/whitespace only (L5), 1 = semantic change (L1), 2 = presentation only (L2), 3 = renamed in naming scheme (L3)
  layer: 0 | 1 | 2 | 3
  oldHash: Hash
  newHash: Hash
  renamedFrom?: string
  renamedTo?: string
  message: string
}

/// Strip redundant `ty.*` binder names on non-dependent arrows so Level 2 overlays
/// stay invariant across syntaxes that print `def f(x: Nat)` vs `f :: Nat -> Nat`.
function canonicalizeOverlay(type: CoreNode | null, ov: PresentationOverlay): PresentationOverlay {
  const depTyPaths = new Set<string>()
  const walkTy = (node: CoreNode | null, path: string) => {
    if (!node || node.tag !== "pi") return
    if (mentionsBvar(node.codomain, 0)) depTyPaths.add(path)
    walkTy(node.codomain, `${path}.1`)
  }
  walkTy(type, "ty")

  const binderNames: Record<string, string> = {}
  for (const [k, v] of Object.entries(ov.binderNames)) {
    if ((k === "ty" || k.startsWith("ty.")) && !depTyPaths.has(k)) continue
    binderNames[k] = v
  }
  return { ...ov, binderNames }
}

export function updateFromView(
  store: SemanticStore,
  defId: DefId,
  text: string,
  cfg: SyntaxConfig,
  scheme: NamingScheme,
): UpdateOutcome {
  const check = checkSyntaxConfig(cfg)
  if (!check.ok) {
    const first = check.issues.find(i => i.severity === "error")!
    throw new Error(`Invalid syntax config (${first.code}): ${first.message}`)
  }

  const oldHash = store.heads.get(defId)
  if (!oldHash) throw new Error(`Unknown definition '${defId}'`)
  const env = buildNameEnv(store, scheme, cfg.allowHyphenIdent)
  const oldDisplayName = env.hashToName.get(oldHash) ?? store.defaultNames.get(defId) ?? defId

  const parsed = parseFromView(store, text, cfg, scheme)
  const cleanOverlay = canonicalizeOverlay(parsed.type, parsed.overlay)
  const defaultName = store.defaultNames.get(defId) ?? defId

  // If the user renamed the definition header in this view, record it in Level 3 (NamingScheme)!
  let renamedFrom: string | undefined
  let renamedTo: string | undefined
  if (parsed.name !== oldDisplayName) {
    renamedFrom = oldDisplayName
    renamedTo = parsed.name
    scheme.overrides[defId] = parsed.name
  }

  const res = putDef(store, defId, defaultName, parsed.body, parsed.type, cleanOverlay, cfg.id)

  if (res.layer === 1) {
    return {
      ok: true,
      layer: 1,
      oldHash,
      newHash: res.hash,
      renamedFrom,
      renamedTo,
      message: `L1 Semantic Commit: minted ${res.hash} (parent ${oldHash})`,
    }
  }
  if (res.layer === 2) {
    return {
      ok: true,
      layer: 2,
      oldHash,
      newHash: res.hash,
      renamedFrom,
      renamedTo,
      message: `L2 Presentation Update: doc/param names updated, Core IR hash ${res.hash} unchanged`,
    }
  }
  if (renamedTo) {
    store.history.unshift({
      id: store.nextCommitId++,
      defId,
      layer: 3,
      coreHash: res.hash,
      parentCoreHash: res.hash,
      summary: `Renamed ${renamedFrom} -> ${renamedTo} in '${scheme.label}' (hash unchanged)`,
      syntaxId: cfg.id,
      timestamp: Date.now(),
    })
    return {
      ok: true,
      layer: 3,
      oldHash,
      newHash: res.hash,
      renamedFrom,
      renamedTo,
      message: `L3 Naming Update: '${renamedFrom}' -> '${renamedTo}' in ${scheme.label}, Core IR hash ${res.hash} unchanged`,
    }
  }
  return {
    ok: true,
    layer: 0,
    oldHash,
    newHash: res.hash,
    message: `L5 Formatting Only: no semantic or overlay change (${res.hash})`,
  }
}

export interface RoundTripCell {
  defId: DefId
  syntaxId: string
  namingId: string
  ok: boolean
  originalHash: Hash
  roundTripHash?: Hash
  error?: string
}

export function verifyRoundTrip(
  store: SemanticStore,
  defId: DefId,
  cfg: SyntaxConfig,
  scheme: NamingScheme,
): RoundTripCell {
  const originalHash = store.heads.get(defId)!
  try {
    const projected = projectDef(store, defId, cfg, scheme)
    const reparsed = parseFromView(store, projected.text, cfg, scheme)
    const roundTripHash = hashDef(reparsed.body, reparsed.type)
    const ok = roundTripHash === originalHash
    return {
      defId,
      syntaxId: cfg.id,
      namingId: scheme.id,
      ok,
      originalHash,
      roundTripHash,
      error: ok
        ? undefined
        : `Hash mismatch: expected ${originalHash}, got ${roundTripHash}\n--- Projected ---\n${projected.text}\n--- Orig Core ---\n${projected.canonicalCore}\n--- Parsed Core ---\n${serializeCore(reparsed.body)}`,
    }
  } catch (err) {
    return {
      defId,
      syntaxId: cfg.id,
      namingId: scheme.id,
      ok: false,
      originalHash,
      error: err instanceof Error ? err.message : String(err),
    }
  }
}
