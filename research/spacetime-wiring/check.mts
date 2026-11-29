// Comprehensive headless verification suite for the Spacetime Wiring Calculus simulator.
// Checks: type & linearity laws, † exact round-trip reversibility, exhaustive 4-bit adder
// correctness, seal calibration, chip type-restrictions, fault self-repair routing invariants,
// autonomous optimizer amortization, L0 noise suppression, and disp tree-calculus examples.

import {
  analyzeReversibility,
  boxToTree,
  dagger,
  specializeStatic,
  ternaryToTree,
  treeToTernary,
  typecheckBox,
  vBit,
  wBit,
  wQubit
} from './calculus.js'
import { checkChipRestriction } from './chips.js'
import { AutoOptimizer, evalBox, SpacetimeSimulator, valsEqual } from './engine.js'
import { buildShowcaseLibrary } from './library.js'
import { DEFAULT_PHYSICS, thickErrorRate } from './physics.js'
import { compileToSpatialGraph, routeSpatialGraph } from './spatial.js'
import { DISP_TREE_EXAMPLES, formatDecodedTree, SpacetimeTreeMachine } from './tree-bridge.js'

let passed = 0
let failed = 0

function check(name: string, cond: boolean, detail = ''): void {
  if (cond) {
    passed++
    console.log(`  ✓ ${name}`)
  } else {
    failed++
    console.error(`  ✗ ${name}${detail ? ' — ' + detail : ''}`)
  }
}

const t0 = performance.now()
const showcases = buildShowcaseLibrary()
const byId = (id: string) => showcases.find(s => s.id === id)!

console.log('1. Type, linearity & tree-codec checks')
for (const sc of showcases) {
  const errs = typecheckBox(sc.rootBox)
  check(`typecheck ${sc.id}`, errs.length === 0, errs.map(e => e.message).join('; '))
  const tern = treeToTernary(boxToTree(sc.rootBox))
  check(`tree codec round-trip ${sc.id}`, treeToTernary(ternaryToTree(tern)) === tern)
}

// Negative linearity check: DUP on a linear qubit MUST be rejected
const illegalDup = {
  tag: 'prim' as const, id: 'bad_dup', label: 'bad', op: 'DUP' as const,
  ins: [wQubit('q')], outs: [wQubit('q1'), wQubit('q2')], reversible: false
}
check('linearity rejects DUP on lin qubit', typecheckBox(illegalDup).length > 0)

// Staging specialization law: run(⌈M⌉_sta, a) ≡ (⌈M⌉_sta, M(a))
const staM = { tag: 'prim' as const, id: 'm1', label: 'NOT', op: 'NOT' as const, ins: [wBit('x')], outs: [wBit('y')], reversible: true }
const staDiagram = {
  tag: 'seq' as const, id: 'st1',
  a: {
    tag: 'par' as const, id: 'st2',
    a: { tag: 'quote' as const, id: 'stq', box: staM, kind: 'sta' as const },
    b: { tag: 'prim' as const, id: 'stid', label: 'id', op: 'ID' as const, ins: [wBit('x')], outs: [wBit('x')], reversible: true }
  },
  b: { tag: 'run' as const, id: 'strun', label: 'sock', inWires: [wBit('x')], outWires: [wBit('y')], configKind: 'sta' as const }
}
const spec = specializeStatic(staDiagram)
check('staging law eliminates static run socket', spec.eliminatedSockets === 1)

console.log('2. Reversibility (†) exact bijection check')
const revSc = byId('reversible')
check('reversible showcase has 0 drops', analyzeReversibility(revSc.rootBox).reversible)
const revInv = dagger(revSc.rootBox)
check('dagger(rev_add_swap) constructed', revInv !== null)
if (revInv) {
  let allMatch = true
  for (let mask = 0; mask < 8; mask++) {
    const inp = [vBit((mask & 1) as 0 | 1), vBit(((mask >> 1) & 1) as 0 | 1), vBit(((mask >> 2) & 1) as 0 | 1), vBit(0)]
    const fwd = evalBox(revSc.rootBox, inp, { ...DEFAULT_PHYSICS, physNoise: 0 })
    const bwd = evalBox(revInv, fwd.outs, { ...DEFAULT_PHYSICS, physNoise: 0 })
    if (!valsEqual(bwd.outs, inp)) allMatch = false
  }
  check('M†(M(x)) == x on all 8 inputs (exact round-trip)', allMatch)
}
check('dagger returns null on irreversible add4', dagger(byId('add4').rootBox) === null)

console.log('3. Exhaustive 4-bit sealed adder correctness (256/256 pairs)')
const add4 = byId('add4')
let addWrong = 0
for (let a = 0; a < 16; a++) {
  for (let b = 0; b < 16; b++) {
    const ins = []
    for (let i = 0; i < 4; i++) ins.push(vBit(((a >> i) & 1) as 0 | 1), vBit(((b >> i) & 1) as 0 | 1))
    const tr = evalBox(add4.rootBox, ins, { ...DEFAULT_PHYSICS, physNoise: 0 })
    const got = tr.outs.reduce((acc, v, i) => acc | ((v.tag === 'bit' ? v.v : 0) << i), 0)
    if (got !== a + b) addWrong++
  }
}
check('add4 agrees with a + b on all 256 pairs', addWrong === 0, `${addWrong} wrong`)

console.log('4. Chip architecture type-restriction checks')
check('reconfig_alu passes fabric', checkChipRestriction(byId('reconfig_alu').rootBox, 'fabric').ok)
check('reconfig_alu rejected by ASIC (static-only)', !checkChipRestriction(byId('reconfig_alu').rootBox, 'asic').ok)
check('reconfig_alu rejected by FPGA (no-inner-reconfig)', !checkChipRestriction(byId('reconfig_alu').rootBox, 'fpga').ok)
check('reversible passes Reversible/Adiabatic chip', checkChipRestriction(revSc.rootBox, 'reversible').ok)
check('add4 rejected by Reversible chip (has drops)', !checkChipRestriction(add4.rootBox, 'reversible').ok)
check('quantum_qec passes Quantum QEC chip', checkChipRestriction(byId('quantum_qec').rootBox, 'qec').ok)
check('gpu_warp passes SIMT GPU chip', checkChipRestriction(byId('gpu_warp').rootBox, 'gpu').ok)

console.log('5. Spatial 2D fault-aware router invariants')
const g = compileToSpatialGraph(add4.rootBox, true)
const faults = new Set<string>(['6,4', '10,4', '10,6'])
const rtRes = routeSpatialGraph(g, faults)
check('routed add4 with 3 faults has 0 broken wires', rtRes.brokenCount === 0)
let contiguous = true
let avoidedFaults = true
for (const w of g.wires) {
  for (let i = 1; i < w.path.length; i++) {
    const dist = Math.abs(w.path[i][0] - w.path[i - 1][0]) + Math.abs(w.path[i][1] - w.path[i - 1][1])
    if (dist !== 1) contiguous = false
    if (i < w.path.length - 1 && faults.has(`${w.path[i][0]},${w.path[i][1]}`)) avoidedFaults = false
  }
}
check('every routed path is 1-cell Manhattan contiguous', contiguous)
check('no routed path passes through a faulty cell', avoidedFaults)

// Cut an entire vertical column of faults to verify honest UNROUTABLE detection
const wall = new Set<string>()
for (let r = 0; r < g.rows; r++) wall.add(`4,${r}`)
const cutRes = routeSpatialGraph(g, wall)
check('complete fault cut honestly reports broken wires', cutRes.brokenCount > 0)

console.log('6. Autonomous config-rail optimizer & L0 error suppression')
const opt = new AutoOptimizer()
const aluSc = byId('reconfig_alu')
const decFabric = opt.evaluate(10, aluSc.candidates[0], aluSc.candidates, DEFAULT_PHYSICS, 'fabric', 'const-b')
check('auto-optimizer triggers reconfig under const-b on fabric', decFabric !== null && decFabric.decision.action === 'reconfig')
const decAsic = opt.evaluate(20, aluSc.candidates[0], aluSc.candidates, DEFAULT_PHYSICS, 'asic', 'const-b')
check('auto-optimizer refuses reconfig on ASIC', decAsic === null)

const e1 = thickErrorRate(0.1, 1), e3 = thickErrorRate(0.1, 3), e5 = thickErrorRate(0.1, 5), e7 = thickErrorRate(0.1, 7)
check('L0 error rate drops monotonically with thickness N=1,3,5,7', e1 > e3 && e3 > e5 && e5 > e7, `${e1} > ${e3} > ${e5} > ${e7}`)

console.log('7. Multi-scale SpacetimeSimulator live loop & zoom stack')
const live = new SpacetimeSimulator(add4.rootBox, add4.inputGen, add4.candidates)
for (let i = 0; i < 20; i++) live.step()
check('live simulator advances ticks & completes transactions', live.totalRuns >= 2 && live.cumCost.logicFJ > 0)
const revLive = new SpacetimeSimulator(revSc.rootBox, revSc.inputGen)
for (let i = 0; i < 18; i++) revLive.step()
const flipRes = revLive.toggleDirection()
check('reversible live simulator performs physical † flip with 0 mismatch', flipRes.physicalInverse && !revLive.lastFlipMismatch)

console.log('8. Disp tree-calculus examples on SpacetimeTreeMachine')
const expectedTree: Record<string, string> = {
  tc_add8: '13 (unary)',
  tc_pred: '5 (unary)',
  tc_iszero: 'True (K)',
  tc_kdrop: '4 (unary)',
  tc_swap: '2111111101110',
  tc_id: '21101110'
}
for (const ex of DISP_TREE_EXAMPLES) {
  const vm = new SpacetimeTreeMachine(DEFAULT_PHYSICS, true)
  let acc = vm.loadTernary(ex.terms[0])
  for (let i = 1; i < ex.terms.length; i++) acc = vm.apply(acc, vm.loadTernary(ex.terms[i]))
  const got = formatDecodedTree(vm.dumpTernary(acc), ex.decodeAs)
  check(`tree example ${ex.id} -> ${expectedTree[ex.id]}`, got === expectedTree[ex.id], `got '${got}'`)
  check(`tree example ${ex.id} reports honest hops > 0`, vm.metrics.wireHops > 0)
}

const ms = (performance.now() - t0).toFixed(0)
console.log(`\n${passed} passed, ${failed} failed (${ms} ms)`)
process.exit(failed ? 1 : 0)
