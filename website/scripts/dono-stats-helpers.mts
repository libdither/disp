/// Pure helpers for `build-dono-stats.mts` (kept separate from the monero-ts CLI entrypoint so unit tests run directly in Node).

export interface XmrTx {
  hash: string
  xmr: number
  ts: string // ISO; block time, estimated from height when the block is unavailable
  height: number
}

export const MIN_XMR_SYNC_TIMEOUT_MS = 5_000
export const DEFAULT_XMR_SYNC_TIMEOUT_MS = 90_000
export const XMR_STOP_GRACE_MS = 25_000
/// Max safe 32-bit signed Node timer delay minus the stop-grace window so `syncMs + grace` never overflows to 1 ms.
export const MAX_XMR_SYNC_TIMEOUT_MS = 2_147_483_647 - XMR_STOP_GRACE_MS

export function parseXmrSyncTimeoutMs(raw: string | undefined): number {
  if (raw == null || raw.trim() === '') return DEFAULT_XMR_SYNC_TIMEOUT_MS
  const parsed = Number(raw)
  if (!Number.isFinite(parsed)) return DEFAULT_XMR_SYNC_TIMEOUT_MS
  return Math.max(MIN_XMR_SYNC_TIMEOUT_MS, Math.min(MAX_XMR_SYNC_TIMEOUT_MS, Math.round(parsed)))
}

export interface ScannedXmrTransfer {
  hash: string
  xmr: number
  ts: string
  height: number
}

/// Merge newly scanned incoming transfers with previously persisted transactions without
/// double-counting donations when the reorg-margin rescan overlaps an already-recorded block.
export function mergeScannedXmrTxs(prevTxs: readonly XmrTx[], scanned: readonly ScannedXmrTransfer[]): XmrTx[] {
  // Aggregate outputs within THIS scan first (one tx can carry multiple outputs for our subaddress).
  const currentByHash = new Map<string, XmrTx>()
  for (const tr of scanned) {
    const existing = currentByHash.get(tr.hash)
    if (existing && existing.height === tr.height) {
      currentByHash.set(tr.hash, { ...existing, xmr: existing.xmr + tr.xmr })
    } else {
      currentByHash.set(tr.hash, { hash: tr.hash, xmr: tr.xmr, ts: tr.ts, height: tr.height })
    }
  }
  // Overwrite matching historical entries by hash instead of adding on top of them.
  const merged = new Map<string, XmrTx>(prevTxs.map((t) => [t.hash, t]))
  for (const [hash, tx] of currentByHash) {
    merged.set(hash, tx)
  }
  return [...merged.values()].sort((a, b) => a.height - b.height || a.hash.localeCompare(b.hash))
}

export interface LedgerCommitSnapshot {
  xmr: { scannedToHeight: number; partial?: boolean; txs: XmrTx[] }
  github: { sponsorCount: number; monthlyUsd: number }
}

/// Mirror the commit predicate in `.github/workflows/dono-ledger.yml`: always persist an
/// advancing partial checkpoint (even within the same height bucket), and otherwise commit
/// on new donations, sponsor changes, or crossing a `bucketSize`-block boundary.
export function shouldCommitDonationLedger(
  oldSnap: LedgerCommitSnapshot,
  newSnap: LedgerCommitSnapshot,
  bucketSize = 1000
): boolean {
  const oldH = oldSnap.xmr.scannedToHeight ?? 0
  const newH = newSnap.xmr.scannedToHeight ?? 0
  if (newSnap.xmr.partial === true && newH > oldH) return true
  const norm = (s: LedgerCommitSnapshot) =>
    JSON.stringify({
      txs: s.xmr.txs,
      gh: [s.github.sponsorCount, s.github.monthlyUsd],
      hbucket: Math.floor((s.xmr.scannedToHeight ?? 0) / bucketSize)
    })
  return norm(oldSnap) !== norm(newSnap)
}
