import assert from 'node:assert/strict'
import { describe, it } from 'node:test'
import {
  DEFAULT_XMR_SYNC_TIMEOUT_MS,
  MAX_XMR_SYNC_TIMEOUT_MS,
  MIN_XMR_SYNC_TIMEOUT_MS,
  XMR_STOP_GRACE_MS,
  mergeScannedXmrTxs,
  parseXmrSyncTimeoutMs,
  shouldCommitDonationLedger,
  type LedgerCommitSnapshot
} from './dono-stats-helpers.mts'

describe('dono-stats helpers', () => {
  it('clamps XMR_SYNC_TIMEOUT_MS safely to [5s, 2^31-1 - grace] without 32-bit timer overflow', () => {
    assert.equal(parseXmrSyncTimeoutMs(undefined), DEFAULT_XMR_SYNC_TIMEOUT_MS)
    assert.equal(parseXmrSyncTimeoutMs(''), DEFAULT_XMR_SYNC_TIMEOUT_MS)
    assert.equal(parseXmrSyncTimeoutMs('not-a-number'), DEFAULT_XMR_SYNC_TIMEOUT_MS)
    assert.equal(parseXmrSyncTimeoutMs('3000'), MIN_XMR_SYNC_TIMEOUT_MS)
    assert.equal(parseXmrSyncTimeoutMs('25000'), 25_000)
    const clamped = parseXmrSyncTimeoutMs('2147483647')
    assert.equal(clamped, MAX_XMR_SYNC_TIMEOUT_MS)
    assert.ok(clamped + XMR_STOP_GRACE_MS <= 2_147_483_647)
  })

  it('merges overlapping rescans idempotently while still summing multiple outputs within one tx', () => {
    const prev = [
      { hash: 'tx-old', xmr: 0.5, ts: '2026-07-11T08:17:12.000Z', height: 3715387 },
      { hash: 'tx-overlap', xmr: 1.0, ts: '2026-12-30T10:00:00.000Z', height: 3841300 }
    ]
    // Rescan overlaps tx-overlap (which has two 0.5 XMR outputs in the same tx) and adds tx-new
    const merged = mergeScannedXmrTxs(prev, [
      { hash: 'tx-overlap', xmr: 0.5, ts: '2026-12-30T10:00:00.000Z', height: 3841300 },
      { hash: 'tx-overlap', xmr: 0.5, ts: '2026-12-30T10:00:00.000Z', height: 3841300 },
      { hash: 'tx-new', xmr: 0.25, ts: '2027-01-02T01:00:00.000Z', height: 3841335 }
    ])
    assert.deepEqual(merged, [
      { hash: 'tx-old', xmr: 0.5, ts: '2026-07-11T08:17:12.000Z', height: 3715387 },
      { hash: 'tx-overlap', xmr: 1.0, ts: '2026-12-30T10:00:00.000Z', height: 3841300 },
      { hash: 'tx-new', xmr: 0.25, ts: '2027-01-02T01:00:00.000Z', height: 3841335 }
    ])
    // Repeating the same rescan again must never double-count
    const again = mergeScannedXmrTxs(merged, [
      { hash: 'tx-overlap', xmr: 1.0, ts: '2026-12-30T10:00:00.000Z', height: 3841300 },
      { hash: 'tx-new', xmr: 0.25, ts: '2027-01-02T01:00:00.000Z', height: 3841335 }
    ])
    assert.deepEqual(again, merged)
  })

  it('commits advancing partial checkpoints even within the same 1,000-block bucket', () => {
    const base: LedgerCommitSnapshot = {
      xmr: { scannedToHeight: 3815100, txs: [] },
      github: { sponsorCount: 0, monthlyUsd: 0 }
    }
    // Same 1,000-block bucket (3815) with partial=true and higher height MUST commit
    assert.equal(
      shouldCommitDonationLedger(base, {
        ...base,
        xmr: { scannedToHeight: 3815950, partial: true, txs: [] }
      }),
      true
    )
    // Non-advancing partial checkpoint in same bucket must NOT commit
    assert.equal(
      shouldCommitDonationLedger(base, {
        ...base,
        xmr: { scannedToHeight: 3815100, partial: true, txs: [] }
      }),
      false
    )
    // Caught-up scan within same 1,000-block bucket with unchanged donations/sponsors skips daily churn
    assert.equal(
      shouldCommitDonationLedger(base, {
        ...base,
        xmr: { scannedToHeight: 3815800, txs: [] }
      }),
      false
    )
    // Caught-up scan crossing a 1,000-block bucket commits
    assert.equal(
      shouldCommitDonationLedger(base, {
        ...base,
        xmr: { scannedToHeight: 3816001, txs: [] }
      }),
      true
    )
  })
})
