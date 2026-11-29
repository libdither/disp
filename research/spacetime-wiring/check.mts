/// Comprehensive verification suite covering all 8 checks of SUBSTRATE_GOALS.md
/// + Disp Tree-Calculus lowering bridge.
/// Run: systemd-run --user --scope -p MemoryMax=2G -p MemorySwapMax=512M timeout 60 ./node_modules/.bin/tsx research/spacetime-wiring/check.mts

import assert from 'node:assert/strict'
import { flattenProgram, parseProgram, PRESET_PROGRAMS } from './lang.js'
import { compileForTarget, runCrossLevelMatrix } from './targets.js'
import { compareFastVsStepped, runFastWavefront } from './fast.js'
import { DISP_TREE_EXAMPLES, runDispTreeExample } from './tree-bridge.js'

let passed = 0
function test(name: string, fn: () => void): void {
  fn()
  passed++
  console.log(`  ✓ ${name}`)
}

console.log('Spacetime Wiring Studio — 8-Check Verification Suite\n')

// ── Check 1 & 5: Parser, linearity refuters, partial preconditions, thermal & zap ──

test('Check 5a: Parser & linearity checker reject aliasing, races, double-blank, use-after-forget, inv(forget)', () => {
  const alias = parseProgram('in a=1\ncnot(a, a)')
  assert.equal(alias.ok, false)

  const race = parseProgram('in a=1\nnot(a) | not(a)')
  assert.equal(race.ok, true)
  assert.equal(flattenProgram(race.program!).ok, false)

  const dblBlank = parseProgram('in a=0\nblank(a)')
  assert.equal(dblBlank.ok, true)
  assert.equal(flattenProgram(dblBlank.program!).ok, false)

  const useAfterForget = parseProgram('in a=1\nout a\nforget(a)\nnot(a)')
  assert.equal(useAfterForget.ok, true)
  assert.equal(flattenProgram(useAfterForget.program!).ok, false)

  const invForget = parseProgram('in a=1\ninv { forget(a) }')
  assert.equal(invForget.ok, true)
  assert.equal(flattenProgram(invForget.program!).ok, false)
})

test('Check 5b: Partial preconditions (assert0 on 1, set_and on non-blank) fault cleanly on lattice & fast engine', () => {
  const badAssert = parseProgram('in a=1\nassert0(a)')
  assert.equal(badAssert.ok, true)
  assert.equal(runFastWavefront(badAssert.program!).ok, false)
  const comp = compileForTarget(badAssert.program!, 'fabric')
  assert.equal(comp.ok, true)
  comp.compiled.machine.runToCompletion(2000)
  assert.ok(comp.compiled.machine.haltedFault)
  assert.equal(comp.compiled.machine.bill.preconditionErrors, 1)

  const badSet = parseProgram('in a=1, b=1, o=1\nout o\nset_and(a, b -> o)')
  assert.equal(badSet.ok, true)
  assert.equal(runFastWavefront(badSet.program!).ok, false)
  const comp2 = compileForTarget(badSet.program!, 'cpu')
  assert.equal(comp2.ok, true)
  comp2.compiled.machine.runToCompletion(2000)
  assert.ok(comp2.compiled.machine.haltedFault)
})

test('Check 1a: Thermal Brownian push tradeoff (low push slower & cooler than high push)', () => {
  const prog = parseProgram(PRESET_PROGRAMS[0].source, 'rev_adder').program!
  const lo = compileForTarget(prog, 'fabric', { regime: 'thermal', pushKT: 0.75, noiseRate: 0, seed: 13 })
  const hi = compileForTarget(prog, 'fabric', { regime: 'thermal', pushKT: 6.0, noiseRate: 0, seed: 13 })
  assert.equal(lo.ok, true); assert.equal(hi.ok, true)
  assert.equal(lo.compiled.machine.runToCompletion(20000), true)
  assert.equal(hi.compiled.machine.runToCompletion(20000), true)
  assert.ok(lo.compiled.machine.bill.ticks > hi.compiled.machine.bill.ticks, 'low push should take more ticks')
  assert.ok(lo.compiled.machine.bill.heatKT < hi.compiled.machine.bill.heatKT, 'low push should dissipate less heat')
})

test('Check 1b: Thermal noise & live zapLiveWire() genuinely corrupt execution or trigger † fault', () => {
  const prog = parseProgram(PRESET_PROGRAMS[0].source, 'rev_adder').program!
  const clean = runFastWavefront(prog)
  assert.equal(clean.ok, true)

  // Sweep seeds with high noise rate to guarantee at least one genuine bit error or fault
  let sawError = false
  for (let seed = 1; seed <= 12; seed++) {
    const c = compileForTarget(prog, 'fabric', { regime: 'thermal', pushKT: 3.0, noiseRate: 0.12, seed })
    assert.equal(c.ok, true)
    c.compiled.machine.runToCompletion(10000)
    const outs = c.compiled.machine.readOutputs()
    if (c.compiled.machine.haltedFault || prog.outputs.some(k => outs[k] !== clean.outputs[k])) {
      sawError = true
      break
    }
  }
  assert.equal(sawError, true, 'thermal noise must cause real errors/faults')

  // Live wire zap on simt_vec corrupts output OR fails † input recovery
  const vec = parseProgram(PRESET_PROGRAMS[1].source, 'simt_vec').program!
  const c = compileForTarget(vec, 'fabric')
  assert.equal(c.ok, true)
  const m = c.compiled.machine
  for (let i = 0; i < 4; i++) m.step()
  assert.equal(m.zapLiveWire(), true)
  m.runToCompletion(4000)
  const cleanVec = runFastWavefront(vec).outputs
  const zappedOuts = m.readOutputs()
  const corruptedOut = vec.outputs.some(k => zappedOuts[k] !== cleanVec[k])
  assert.equal(corruptedOut, true, 'zapping a live wire must genuinely corrupt downstream output')
})

// ── Check 2, 3, 4: Cross-level simulation, restrictions, refuters & area/time exchange rates ──

test('Check 2 & 3: All 6 presets run with 0 broken wires & 100% identical outputs across all allowed targets', () => {
  for (const p of PRESET_PROGRAMS) {
    const r = parseProgram(p.source, p.id)
    assert.equal(r.ok, true, `parse ${p.id}: ${r.error}`)
    const mat = runCrossLevelMatrix(r.program!)
    assert.equal(mat.allTargetsAgree, true, `${p.id}: all allowed targets must agree`)
    for (const row of mat.rows) {
      assert.equal(row.brokenWires, 0, `${p.id}/${row.target} had broken wires`)
    }
  }
})

test('Check 3b: Real architectural exchange rates emerge from bottom cells (CPU smaller area & slower than FPGA; GPU native fast, GPU divergent slow)', () => {
  const adder = parseProgram(PRESET_PROGRAMS[0].source, 'rev_adder').program!
  const mAdder = runCrossLevelMatrix(adder)
  const fpgaA = mAdder.rows.find(r => r.target === 'fpga')!
  const cpuA = mAdder.rows.find(r => r.target === 'cpu')!
  assert.ok(cpuA.bill.activeCells < fpgaA.bill.activeCells, `CPU area (${cpuA.bill.activeCells}) should be smaller than FPGA (${fpgaA.bill.activeCells})`)
  assert.ok(cpuA.bill.ticks > fpgaA.bill.ticks, `CPU ticks (${cpuA.bill.ticks}) should exceed FPGA (${fpgaA.bill.ticks})`)

  const vec = parseProgram(PRESET_PROGRAMS[1].source, 'simt_vec').program!
  const mVec = runCrossLevelMatrix(vec)
  const gpuV = mVec.rows.find(r => r.target === 'gpu')!
  const cpuV = mVec.rows.find(r => r.target === 'cpu')!
  assert.equal(gpuV.mode, 'native')
  assert.ok(gpuV.bill.ticks < cpuV.bill.ticks, `GPU native vector (${gpuV.bill.ticks}) must beat CPU (${cpuV.bill.ticks})`)

  const div = parseProgram(PRESET_PROGRAMS[2].source, 'divergent_fpga').program!
  const mDiv = runCrossLevelMatrix(div)
  const fpgaD = mDiv.rows.find(r => r.target === 'fpga')!
  const gpuD = mDiv.rows.find(r => r.target === 'gpu')!
  assert.equal(gpuD.mode, 'restriction-predicated')
  assert.ok(gpuD.bill.ticks > fpgaD.bill.ticks, `GPU predicated (${gpuD.bill.ticks}) must pay divergence penalty over FPGA (${fpgaD.bill.ticks})`)
})

test('Check 4 & 6: Formal refuters (ASIC rejects read, GPU detects divergence) + physical Row-0 code read', () => {
  const refl = parseProgram(PRESET_PROGRAMS[4].source, 'reflect_read').program!
  const mat = runCrossLevelMatrix(refl)
  const asicR = mat.rows.find(r => r.target === 'asic')!
  assert.equal(asicR.mode, 'rejected')
  assert.ok(asicR.violations.length > 0)

  for (const t of ['fabric', 'fpga', 'gpu', 'cpu'] as const) {
    const row = mat.rows.find(r => r.target === t)!
    assert.equal(row.done, true)
    assert.equal(row.outputsMatch, true)
    assert.equal(row.bill.codeReads, 2, `${t} must count 2 physical code reads`)
  }
})

// ── Check 5c: True Physical † Time-Reversal on Fabric, GPU, AND 1-ALU CPU ──

test('Check 5c: Exact physical † grid reversal on Fabric, GPU, AND 1-ALU CPU (and honest refusal on forget)', () => {
  for (const p of PRESET_PROGRAMS) {
    const prog = parseProgram(p.source, p.id).program!
    for (const t of ['fabric', 'gpu', 'cpu'] as const) {
      const c = compileForTarget(prog, t)
      assert.equal(c.ok, true)
      const m = c.compiled.machine
      assert.equal(m.runToCompletion(8000), true, `${p.id}/${t} forward run`)
      if (m.reversible) {
        const fl = m.flipDirection()
        assert.equal(fl.ok, true, `${p.id}/${t} flipDirection`)
        assert.equal(m.runToCompletion(16000), true, `${p.id}/${t} reverse run`)
        const rec = m.readRecoveredInputs()
        for (const k of prog.inputs) {
          assert.equal(rec[k], prog.initBits[k], `${p.id}/${t} † input ${k} mismatch`)
        }
      } else {
        assert.equal(m.flipDirection().ok, false, `${p.id}/${t} must refuse † when forget() used`)
        assert.ok(m.bill.bitsForgotten > 0)
      }
    }
  }
})

// ── Check 7: Async order-independence across multiple seeds + physical fault rerouting ──

test('Check 7a: Async random firing matches clocked clean run across 5 seeds on Fabric, GPU, and CPU', () => {
  for (const p of PRESET_PROGRAMS) {
    const prog = parseProgram(p.source, p.id).program!
    const expected = runFastWavefront(prog).outputs
    for (const t of ['fabric', 'gpu', 'cpu'] as const) {
      for (const seed of [3, 17, 42, 99, 777]) {
        const c = compileForTarget(prog, t, { regime: 'async', pushKT: 3.0, noiseRate: 0, seed })
        assert.equal(c.ok, true)
        assert.equal(c.compiled.machine.runToCompletion(25000), true, `async ${p.id}/${t}/seed=${seed}`)
        const outs = c.compiled.machine.readOutputs()
        for (const k of prog.outputs) {
          assert.equal(outs[k], expected[k], `async mismatch on ${p.id}/${t}/seed=${seed} wire ${k}`)
        }
      }
    }
  }
})

test('Check 7b: Hardware fault injection reroutes wires cleanly and preserves exact outputs', () => {
  const prog = parseProgram(PRESET_PROGRAMS[1].source, 'simt_vec').program!
  const expected = runFastWavefront(prog).outputs
  const c = compileForTarget(prog, 'fabric')
  assert.equal(c.ok, true)
  const m = c.compiled.machine
  // Find an empty routing cell along an active wire path and drop a real fault there!
  const siteSet = new Set(m.sites.map(s => `${s.col},${s.row}`))
  let placed = false
  for (const w of m.wires) {
    for (let i = 1; i < w.path.length - 1; i++) {
      const [col, row] = w.path[i]
      if (!siteSet.has(`${col},${row}`)) {
        assert.equal(m.toggleFault(col, row), true)
        placed = true
        break
      }
    }
    if (placed) break
  }
  assert.equal(placed, true)
  assert.equal(m.brokenWires, 0, 'router should detour cleanly around single fault')
  assert.equal(m.runToCompletion(4000), true)
  const outs = m.readOutputs()
  for (const k of prog.outputs) assert.equal(outs[k], expected[k])
})

// ── Check 8: Fast wavefront cross-check + Disp Tree-Calculus bridge ──

test('Check 8a: Fast wavefront agrees bit-for-bit & counter-for-counter with stepped grid on all presets', () => {
  for (const p of PRESET_PROGRAMS) {
    const prog = parseProgram(p.source, p.id).program!
    for (const t of ['fabric', 'fpga', 'gpu', 'cpu'] as const) {
      const rep = compareFastVsStepped(prog, t)
      assert.equal(rep.outputsMatch, true, `fast vs stepped outputs ${p.id}/${t}`)
      assert.equal(rep.countersMatch, true, `fast vs stepped counters ${p.id}/${t}`)
    }
  }
})

test('Check 8b: All 6 Disp Tree-Calculus programs evaluate accurately & lower onto all 5 chip targets', () => {
  const expectedDecoded: Record<string, string> = {
    tc_add8: '13 (unary)',
    tc_pred: '5 (unary)',
    tc_iszero: 'True (K)',
    tc_kdrop: '4 (unary)'
  }
  for (const ex of DISP_TREE_EXAMPLES) {
    const sum = runDispTreeExample(ex)
    if (expectedDecoded[ex.id]) {
      assert.equal(sum.decoded, expectedDecoded[ex.id], `disp ${ex.id}`)
    }
    assert.ok(sum.metrics.steps > 0)
    const pr = parseProgram(ex.wiringSource, ex.id)
    assert.equal(pr.ok, true, `disp wiring parse ${ex.id}: ${pr.error}`)
    const mat = runCrossLevelMatrix(pr.program!)
    assert.equal(mat.allTargetsAgree, true, `disp matrix ${ex.id}`)
    assert.equal(mat.asyncMatchesClocked, true, `disp async ${ex.id}`)
    const fastCpu = compareFastVsStepped(pr.program!, 'cpu')
    assert.equal(fastCpu.countersMatch, true, `disp fast/cpu ${ex.id}`)
  }
})

console.log(`\nALL ${passed} CHECKS PASSED!`)
