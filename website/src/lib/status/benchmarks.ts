/// Shared types and declarative metadata for `/status` and `/status/numbers`.

export type FamilyId = 'disp' | 'verified' | 'systems' | 'functional' | 'compiled-gc' | 'jit' | 'scripting'
export type DomainId = 'd1' | 'd2' | 'd3' | 'd4' | 'd5' | 'd6'
export type QualityId = 'balance' | 'speed' | 'memory' | 'conciseness' | 'compile' | 'locality' | 'web' | 'startup' | 'trust'
export type FrontierPlotId = 'overall' | 'speed-all' | 'd1-ss' | 'd1-sm' | 'd3-sm' | 'd2-web' | 'd4-start' | 'd5-ver' | 'speed-compile' | 'd6-loc'

export type EvidenceRef =
  | {
      kind: 'external'
      label: string
      url: string
      taskUrl?: string
    }
  | {
      kind: 'local'
      label: string
      cellId?: string
      sourceFile?: string
    }

export interface MeasurementScope {
  id: string
  label: string
  domains: DomainId[]
  note: string
}

export interface QualityDef {
  id: QualityId
  label: string
  short: string
  question: string
  why: string
  measures: string
  coMeasured: string
  unitHint: string
  explainer: string
  defaultPlot: FrontierPlotId
  feeds: string
  scopes?: MeasurementScope[]
}

export interface QualityScore {
  score: number | null
  rawValue: number | null
  headline: string
  subline?: string
  tasksCount: number
  lowerBetter?: boolean
}

export interface DomainMeta {
  id: string
  short: string
  label: string
  status: 'active' | 'deferred'
  dims: number | null
  axes: string
  plain: string
  source: string
  sourceUrl?: string
}

export interface BenchmarkWinner {
  category: string
  langId: string
  langLabel: string
  valueDisplay: string
  variant?: string
}

export type AssuranceEvidenceClass =
  | 'formal-proof'
  | 'ai-audited'
  | 'sanitizer-audited'
  | 'oracle-verified'
  | 'prior-only'
  | 'sanitizer-failed'

export interface AssuranceBreakdown {
  lang: number
  compiler: number
  verification: number
  aiAudit: number | null
  raterAgreement: number | null
}

export interface AssuranceCalibrationModelSummary {
  brierRaw?: number | null
  brierCal?: number | null
  eceCal?: number | null
  rocAuc?: number | null
  accuracy?: number | null
}

export interface AssuranceMeta {
  modelVersion: string
  calibrationPresent: boolean
  nCellsScored: number
  nAiReviewedCells: number
  calibration?: {
    nCases: number
    panelBrierCal?: number | null
    panelEceCal?: number | null
    panelRocAuc?: number | null
    panelAccuracy?: number | null
    agreementRate?: number | null
    meanAbsDisagreement?: number | null
    models?: Record<string, AssuranceCalibrationModelSummary>
  } | null
}

export const ASSURANCE_THRESHOLDS = [0, 50, 60, 70, 90] as const
export type AssuranceThreshold = (typeof ASSURANCE_THRESHOLDS)[number]

export const ASSURANCE_THRESHOLD_LABELS: Record<AssuranceThreshold, string> = {
  0: 'Any (0+)',
  50: '50+',
  60: '60+',
  70: '70+',
  90: '90+',
}

export interface BenchmarkVariantRow {
  id: string
  langId: string
  langLabel: string
  family: FamilyId
  assurance: number
  assuranceLo?: number
  assuranceHi?: number
  assuranceClass?: AssuranceEvidenceClass
  isDisp?: boolean
  isBestForLang?: boolean
  variant: string
  track?: string
  badges?: string[]
  safe?: boolean
  calibrated?: boolean
  elapsedSec?: number
  timeMs?: number
  memMb?: number
  gzBytes?: number
  compileMs?: number
  coldMs?: number
  incrLeafMs?: number
  binaryBytes?: number
  rps?: number
  latAvgMs?: number
  latMaxMs?: number
  passPct?: number
  tcbLoc?: number
  verifSpeed?: number
  speedRatio?: number
  jitSteadyMs?: number
  jitClass?: string
  warmElapsedSec?: number
  warmTimeMs?: number
  warmSpeedRatio?: number
  insRatio?: number
  compileRssMb?: number
  hv: number | null
  codeUrl?: string
  sourceFile?: string
  provenance: EvidenceRef
}

export interface BenchmarkVariantsPayload {
  generatedAt: string
  byBenchmark: Record<string, BenchmarkVariantRow[]>
}

export interface FrontierTaskPick {
  task: string
  variantId: string
  backendLabel: string
  variant: string
  track: string
  elapsedSec: number
  speedRatio: number
  warmMeasured?: boolean
  memMb: number
  gzBytes: number
  compileMs: number | null
  startupMs: number | null
  assurance: number
  assuranceLo?: number
  assuranceHi?: number
  assuranceClass?: AssuranceEvidenceClass
  perfScore: number
  speedScore: number
  ramScore: number
  startupScore: number | null
  compileScore: number
  sourceFile?: string
}

export interface FrontierDotDetail {
  x: number
  y: number
  lambda?: number
  perf?: number
  speedScore?: number
  ramScore?: number
  startupScore?: number | null
  compileScore?: number
  sizeScore?: number
  speedRatio?: number
  memMb?: number
  gzBytes?: number
  startupMs?: number | null
  compileMs?: number | null
  assurance?: number
  assuranceLo?: number
  assuranceHi?: number
  rps?: number
  rpsScore?: number
  latAvgMs?: number
  latAvgScore?: number
  latMaxMs?: number
  latMaxScore?: number
  hv?: number | null
  framework?: string
  codeUrl?: string
  backend?: string
  backendLabel?: string
  mode?: 'opt' | 'dev'
  nTasks?: number
  verifiedTasks?: number
  pickIdx?: number[]
  tasks?: FrontierTaskPick[]
}

export type FrontierKey = 'ps' | 'psWarm' | 'pa' | 'paWarm' | 'ss' | 'ssWarm' | 'sm' | 'smWarm' | 'sc' | 'web'

export interface LangMetricPicks {
  speed?: number[]
  speedSafe?: number[]
  speedWarm?: number[]
  speedWarmSafe?: number[]
  memory?: number[]
  memorySafe?: number[]
  size?: number[]
  compile?: number[]
  startup?: number[]
}

export interface LangWebPicks {
  rps?: FrontierDotDetail
  tail?: FrontierDotDetail
}

export interface LangFrontierDetails {
  picks: FrontierTaskPick[]
  metricPicks?: LangMetricPicks
  webPicks?: LangWebPicks
  frontiers: Partial<Record<FrontierKey, FrontierDotDetail[]>>
}

export interface FrontierDetailsPayload {
  generatedAt: string
  byLang: Record<string, LangFrontierDetails>
}

export interface BenchmarkTaskMeta {
  id: string
  domain: DomainId
  key: string
  name: string
  summary: string
  qualities: QualityId[]
  measuredDims: string[]
  externalUrl: string
  baselineLabel: string
  primaryMetric: {
    key: string
    label: string
    unit: string
    lowerBetter: boolean
  }
  winners?: BenchmarkWinner[]
  variantCount?: number
  langCount?: number
}

export interface TaskEntry {
  benchmarkId: string
  hv: number | null
  primaryVal: number | null
  primaryDisplay: string
  secondaryDisplay?: string
  speedRatio?: number
  memMb?: number
  gzBytes?: number
  compileMs?: number
  coldMs?: number
  incrLeafMs?: number
  latAvgMs?: number
  latMaxMs?: number
  tcbLoc?: number
  variant?: string
  safe?: boolean
  calibrated?: boolean
  provenance: EvidenceRef
  compactProvenance?: EvidenceRef
  compactGzBytes?: number
}

export interface D1Stats {
  hv: number
  hv1pt: number
  subs: number
  fastestSpeed: number
  compactGz: number
  fastestGz: number
  leanestMemMb: number
  geoMemMb: number
  frontierSS: [number, number][]
  frontierSM: [number, number][]
  frontierPS?: [number, number][]
  frontierPSWarm?: [number, number][]
  frontierPA?: [number, number][]
  frontierPAWarm?: [number, number][]
  bestPerf?: number
  bestPerfWarm?: number
  warmFastestSpeed?: number
  warmHv?: number
  frontierSSWarm?: [number, number][]
  frontierSMWarm?: [number, number][]
}

export interface D2Stats {
  hv: number
  tasksCovered: number
  fws: number
  bestFortuneFw: string | null
  fortuneRps: number
  fortuneBestTailMs: number | null
  frontierWeb: [number, number][]
}

export interface D3Stats {
  hv: number
  tasksCovered: number
  unsafePresent: boolean
  geoMemMb?: number
}

export interface D4Stats {
  hv: number
  startupMs: number
  minRamMb: number
  code?: string
  url?: string
}

export interface D5Stats {
  hv: number | null
  passPct: number | null
  tcbLoc: number | null
  verifSpeed: number | null
  pilotPassed?: number
  pilotTotal?: number
  pilotFile?: string
  src: string
}

export interface D6Stats {
  hv: number
  suitesCovered: number
  coldMs: number
  incrLeafMs: number
  localityRatio: number
  metric: 'cpu_ms' | 'wall_ms'
  minTrials: number | null
  noisy: boolean
  frontierCL: [number, number][]
}

export interface HvLangRow {
  id: string
  label: string
  family: FamilyId
  assurance: number
  assuranceLo: number
  assuranceHi: number
  assuranceRangeLo?: number
  assuranceRangeHi?: number
  assuranceClass: AssuranceEvidenceClass
  assuranceNote: string
  assuranceBreakdown: AssuranceBreakdown
  hasFormalVerifier?: boolean
  isDisp: boolean
  isIdeal: boolean
  localMeasured?: boolean
  compileMs?: number | null
  compileRssMb?: number | null
  insRatio?: number | null
  jitOverheadMs?: number | null
  frontierSC?: [number, number][]
  execDomsCount: number
  execHv: number | null
  execSafeHv: number | null
  univHv: number | null
  univSafeHv: number | null
  qualities: Record<QualityId, QualityScore>
  qualitiesSafe?: Partial<Record<QualityId, QualityScore>>
  warmSpeed?: QualityScore
  jitMeasured?: boolean
  d1: D1Stats | null
  d2: D2Stats | null
  d3: D3Stats | null
  d3Safe: D3Stats | null
  d4: D4Stats | null
  d5: D5Stats
  d6?: D6Stats | null
  tasks: Record<string, TaskEntry>
  tasksSafe?: Record<string, TaskEntry>
}

export interface DispClbgRun {
  key: string
  name: string
  params: string
  jsRefMs: number
  craneliftScalarMs: number
  craneliftSimdMs: number
  v8WasmMs: number
  scalarWasmBytes: number
  simdWasmBytes: number
  hasSimd: boolean
  simdSpeedup: number | null
  speedupVsJs: number
  sourceFile?: string
}

export interface DispD3Run {
  key: 'lru' | 'merkletrees' | 'coro' | 'json_serde'
  name: string
  variant: string
  params: string
  verified: boolean
  jsRefMs: number
  craneliftMs: number
  v8WasmMs: number
  wasmBytes: number
  speedupVsJs: number
  dispSpecFile: string
  dispSpecGzBytes: number
  sourceFile?: string
}

export interface DispD4Run {
  key: string
  mode: string
  startupMs: number
  minRamMb: number
  elfBytes?: number
  dispGzBytes?: number
  note: string
  sourceFile: string
}

export interface DispNativeElfRun {
  key: string
  name: string
  category: string
  isClbg: boolean
  sourceFile: string
  medianMs: number
  cMedianMs: number | null
  ratioVsC: number | null
  ratio95: [number, number] | null
  compileMs: number | null
  maxRssMb: number | null
  dispGzBytes: number | null
  elfBytes: number | null
  track: string
}

export interface DispNativeSummary {
  recordedAt: string
  revision: string
  machine: string
  cpuModel: string
  workload: string
  totalTrials: number
  totalCount: number
  clbgCount: number
  clbgGeoRatioVsC: number | null
  clbgGeoGzBytes: number
  startupMs: number | null
  startupRssMb: number | null
  rows: DispNativeElfRun[]
}

export interface DispD5Theorem {
  id: number
  name: string
  category: string
  statement: string
  file: string
}

export interface StatusSummaryPayload {
  generatedAt: string
  metric: {
    name: string
    symbol: string
    properties: string[]
  }
  qualities: QualityDef[]
  domains: DomainMeta[]
  benchmarks: BenchmarkTaskMeta[]
  bounds: {
    d1: { memFloorMb: number; memMaxMb: number; gzMinB: number; gzMaxB: number; timeSpanX: number; taskBestSec: Record<string, number> }
    d2: { rpsFloorFrac: number; latAvgMs: [number, number]; latMaxMs: [number, number]; taskBestRps: Record<string, number> }
    d3: { memFloorMb: number; memMaxMb: number; timeSpanX: number; taskBestMs: Record<string, number>; plbNodeMs: Record<string, number> }
    d4: { startupMs: [number, number]; minRamMb: [number, number] }
    d5: { passPct: [number, number]; tcbLoc: [number, number]; verifSpeed: [number, number] }
    d6?: { coldMs: [number, number]; incrLeafMs: [number, number] }
  }
  suiteMeta?: {
    primaryMachine: string
    workload: string
    totalTrials: number
    nMachines: number
    noiseVerdict: string
    recordedAt: string
    localLangCount: number
  }
  assuranceMeta?: AssuranceMeta
  sources: { domain: string; name: string; url: string }[]
  languages: HvLangRow[]
  selfRunCounts: {
    dispClbg: number
    dispD3: number
    dispD4: number
    dispD5Pilot: number
    dispNativeElf?: number
  }
  dispNativeSummary?: DispNativeSummary
}

export interface ExternalClbgSnapshotRow {
  task: string
  langId: string
  langLabel: string
  clbgLang: string
  fastestId: string
  fastestSec: number
  fastestMemMb: number
  fastestGzBytes: number
  fastestUrl: string
  compactId: string
  compactSec: number
  compactGzBytes: number
  compactUrl: string
  subsCount: number
}

export interface ExternalTfbSnapshotRow {
  task: string
  langId: string
  langLabel: string
  framework: string
  rps: number
  latAvgMs: number
  latMaxMs: number
  taskUrl: string
}

export interface ExternalPlbSnapshotRow {
  domain: 'd3' | 'd4'
  task: string
  langId: string
  langLabel: string
  code: string
  timeMs: number
  memMb: number
  safe: boolean
  url: string
}

export interface ExternalD5SnapshotRow {
  langId: string
  langLabel: string
  passPct: number | null
  tcbLoc: number | null
  verifSpeed: number | null
  hv: number | null
  src: string
  url: string
}

export interface StatusNumbersPayload {
  generatedAt: string
  calibrationNote: string
  bounds: StatusSummaryPayload['bounds']
  dispClbg: DispClbgRun[]
  dispD3: DispD3Run[]
  dispD4: DispD4Run[]
  dispNativeElf?: DispNativeElfRun[]
  dispD5Pilot: DispD5Theorem[]
  dispD5Summary: {
    tcbLoc: number
    verifSpeed: number | null
    pilotPassed: number
    pilotTotal: number
    pilotFile: string
    kernelFile: string
  }
  external: {
    clbg: ExternalClbgSnapshotRow[]
    tfb: ExternalTfbSnapshotRow[]
    plb: ExternalPlbSnapshotRow[]
    d5: ExternalD5SnapshotRow[]
  }
}

/// Canonical URL hash helper for linking directly to the integrated Disp ledger on `/status`.
export function numbersCellHref(base: string, cellId: string): string {
  return `${base}/status/#cell=${encodeURIComponent(cellId)}`
}
