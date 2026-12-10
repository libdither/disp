/// Thin website bridge over `src/graph/canopy.ts` binding static `graph-data.json` & `POWER_STRATA`.
import type { CredenceModelKey } from './credence'
import { POWER_STRATA } from './power-bounds'
import rawGraphData from './graph-data.json'
import {
  buildCanopyCatalog as buildCatalogCore,
  buildCanopyEdges as buildEdgesCore,
  deriveGraphEdges as deriveGraphEdgesCore,
  type CanopyEdge,
  type CanopyNodeMeta,
  type RawGraphSnapshot,
} from '../../../../src/graph/canopy'

export {
  ARROW_TYPES,
  ARROW_TYPE_BY_KIND,
  CANOPY_DISP_CODE,
  CANOPY_INCOMPS,
  CANOPY_PROVERS,
  CANOPY_REFUTED,
  CANOPY_TIERS,
  GRAPH_LABEL_TO_CANOPY_ID,
  MODEL_CONFIGS,
  MODEL_LANDMARKS,
  QUICK_JUMP_IDS,
  TIER_BANDS,
  computeSoundnessAssumptions,
  getNodeConnections,
  kindLabel,
  tierCredenceInfo,
  type ArrowTypeMeta,
  type CanopyEdge,
  type CanopyEdgeKind,
  type CanopyEdgeSource,
  type CanopyKind,
  type CanopyLayerKey,
  type CanopyNodeMeta,
  type CanopyStratumSummary,
  type CanopyTierBand,
  type CanopyTierDef,
  type CodeLandmarkDef,
  type HunterDef,
  type IncompDef,
  type MathLandmarkDef,
  type ModelConfig,
  type NodeConnection,
  type ProverDef,
  type RawGraphEdge,
  type RawGraphNode,
  type RawGraphSnapshot,
  type RefutedDef,
  type TierBandMeta,
} from '../../../../src/graph/canopy'

const GRAPH_SNAPSHOT = rawGraphData as unknown as RawGraphSnapshot

export function deriveGraphEdges(): CanopyEdge[] {
  return deriveGraphEdgesCore(GRAPH_SNAPSHOT)
}

export function buildCanopyCatalog(model: CredenceModelKey): Map<string, CanopyNodeMeta> {
  return buildCatalogCore(model, POWER_STRATA)
}

export function buildCanopyEdges(model: CredenceModelKey): CanopyEdge[] {
  return buildEdgesCore(model, GRAPH_SNAPSHOT)
}
