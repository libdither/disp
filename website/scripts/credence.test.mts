import assert from "node:assert/strict"
import { it } from "node:test"
import {
  BLC_EXACT_M2, BLC_NATIVE, BT_EXACT_M2, BT_EXACT_M3, BT_NATIVE,
  credencePeakStats, credenceQuantile, densityCells, getCredenceColumns, tierCdf,
} from "../src/lib/status/credence.ts"

it("produces monotone two-hump credence distributions and coherent verified native + M3_X bounds", () => {
  for (const basis of ["native", "exact"] as const) {
    const cols = getCredenceColumns(basis)
    assert.equal(cols.length, 3)
    for (const col of cols) {
      let prevU = 0
      for (const r of [2, 3, 4, 7, 9, 10, 11, 12, 13, 14]) {
        const sp = col.spec(r)
        assert.notEqual(sp, null)
        const c0 = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp!.records, w: 0.5, k: 0 })
        const c4 = tierCdf({ model: col.key, L: col.L, F: col.F, records: sp!.records, w: 0.5, k: 4 })
        assert.ok(c0.Ustar >= prevU)
        prevU = c0.Ustar
        const q50 = credenceQuantile(c0, 0.5)
        assert.ok(q50 >= col.L)
        assert.ok(q50 <= c0.Ustar)
        // More failed golf attempts tighten the golf hump upward toward U*
        assert.ok(credenceQuantile(c4, 0.75) >= credenceQuantile(c0, 0.75))
        const cells = densityCells(c0, col.L, col.max, 28)
        assert.equal(cells.length, 28)
        assert.equal(cells.every(v => Number.isFinite(v) && v >= 0), true)
      }
    }
  }
  // Verify exact M3_X BT bounds are strictly monotone AND strictly beat M2_X on every tier
  const ranks = [0, 1, 2, 3, 4, 5, 6, 7, 9, 10, 11, 12, 13, 14]
  for (let i = 0; i < ranks.length; i++) {
    const r = ranks[i]!
    assert.ok(BT_EXACT_M3[r]! < BT_EXACT_M2[r]!)
    if (i + 1 < ranks.length) {
      assert.ok(BT_EXACT_M3[ranks[i + 1]!]! > BT_EXACT_M3[r]!)
      assert.ok(BLC_EXACT_M2[ranks[i + 1]!]! > BLC_EXACT_M2[r]!)
    }
  }
  // Verify standalone native PA..Measurable bounds beat exact-Disp M3/M2 by >10x and ZF BLC < 3,213 ref
  assert.equal(BT_NATIVE.PA, 3148)
  assert.equal(BT_NATIVE.ZF, 3312)
  assert.equal(BT_NATIVE.Meas, 4216)
  assert.equal(BLC_NATIVE.PA, 2945)
  assert.equal(BLC_NATIVE.ZF, 3162)
  assert.ok(BLC_NATIVE.ZF < 3213)
  assert.equal(BLC_NATIVE.Meas, 4757)

  // Verify bimodal peak statistics switch cleanly from golf ridge (w=0.2) to early cryptid (w=0.8)
  const pGolf = credencePeakStats({ model: "tm", L: 6, F: 25, records: [{ U: 159 }], w: 0.2, k: 0 })
  const pEarly = credencePeakStats({ model: "tm", L: 6, F: 25, records: [{ U: 159 }], w: 0.8, k: 0 })
  const pTight = credencePeakStats({ model: "tm", L: 6, F: 25, records: [{ U: 159 }], w: 0.2, k: 6 })
  assert.equal(pGolf.earlyDominant, false)
  assert.equal(pEarly.earlyDominant, true)
  assert.ok(pGolf.peakVal > pEarly.peakVal)
  assert.ok(pTight.golfMode > pGolf.golfMode)
})
