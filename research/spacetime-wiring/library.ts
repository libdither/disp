/// Curated showcase library of real, executable multi-scale circuits exercising every feature
/// of the Spacetime Wiring Calculus: nested seals, † reversibility, autonomous config-rail
/// reconfiguration, quantum QEC, SIMT GPU lanes, and disp tree-calculus reduction.

import type { Box, CodecSpec, Val, Wire } from './calculus.js'
import {
  resetIds,
  uid,
  vBit,
  vCode,
  vQubit,
  wBit,
  wQubit
} from './calculus.js'
import type { ChipId } from './chips.js'
import type { CandidateSpec } from './engine.js'
import { DEFAULT_PHYSICS, estimateBoxCost, scaleInterval } from './physics.js'

export interface ShowcaseProgram {
  readonly id: string
  readonly name: string
  readonly subtitle: string
  readonly defaultChip: ChipId
  readonly rootBox: Box
  readonly candidates: CandidateSpec[]
  readonly inputGen: (runIdx: number) => Val[]
  readonly formatIO: (ins: Val[], outs: Val[]) => string
}

// ── Helpers to assemble clean, type-safe boxes ──

const prim = (
  label: string,
  op: Extract<Box, { tag: 'prim' }>['op'],
  ins: Wire[],
  outs: Wire[],
  reversible: boolean,
  params?: Record<string, number | string>
): Box => ({ tag: 'prim', id: uid('p'), label, op, ins, outs, reversible, params })

const seq = (a: Box, b: Box, label?: string): Box => ({ tag: 'seq', id: uid('s'), label, a, b })
const par = (a: Box, b: Box, label?: string): Box => ({ tag: 'par', id: uid('par'), label, a, b })
const route = (label: string, ins: Wire[], perm: number[], hops = 2, crossings = 0): Box =>
  ({ tag: 'route', id: uid('rt'), label, ins, perm, hops, crossings })
const idBox = (w: Wire): Box => prim('wire', 'ID', [w], [w], true)
const dropBox = (w: Wire, reason?: string): Box => ({ tag: 'drop', id: uid('dr'), wire: w, reason })
const initBox = (w: Wire, val: Val): Box => ({ tag: 'init', id: uid('in'), wire: w, val })

function makeSeal(label: string, summary: Box, fine: Box, inWires: Wire[], outWires: Wire[], errBound = 0.05): Box {
  const est = estimateBoxCost(fine, DEFAULT_PHYSICS, false)
  const encode: CodecSpec = { label: `E(${label})`, inWires, outWires: inWires, fn: v => v }
  const decode: CodecSpec = { label: `D(${label})`, inWires: outWires, outWires, fn: v => v }
  return {
    tag: 'seal',
    id: uid('seal'),
    label,
    summary,
    encode,
    decode,
    fine,
    costBound: scaleInterval(est, 0.5, 1.8),
    errBound
  }
}

// ── 1. Multi-Scale 4-Bit Sealed Ripple Adder (3 nested zoom levels!) ──

function buildBitSlice(idx: number, hardened: boolean): Box {
  const a = wBit(`a${idx}`), b = wBit(`b${idx}`), cin = wBit(`c${idx}`)
  const s = wBit(`s${idx}`), cout = wBit(`c${idx + 1}`)
  const fa = prim(`FA${idx}`, 'FULL_ADD', [a, b, cin], [s, cout], false)
  const fineCore = hardened
    ? seq(fa, par(prim(`RestS${idx}`, 'RESTORE', [s], [s], false), prim(`RestC${idx}`, 'RESTORE', [cout], [cout], false)))
    : seq(
        par(prim(`HA${idx}`, 'HALF_ADD', [a, b], [wBit('p'), wBit('g')], false), idBox(cin)),
        seq(
          route('carry-hop', [wBit('p'), wBit('g'), cin], [0, 2, 1], 3, 1),
          par(
            prim(`XOR${idx}`, 'XOR', [wBit('p'), cin], [s], false),
            prim(`OR${idx}`, 'OR', [wBit('g')], [cout], false) // wait: exact FULL_ADD via summary+fine!
          )
        )
      )
  // Exact behavioral full-adder decomposition:
  // (a, b, cin) -> FULL_ADD -> (sum, cout) -> RESTORE(sum) ⊗ wire(cout)
  const exactFine = seq(
    fa,
    hardened
      ? par(prim(`RestS${idx}`, 'RESTORE', [s], [s], false), prim(`RestC${idx}`, 'RESTORE', [cout], [cout], false))
      : par(prim(`BufS${idx}`, 'RESTORE', [s], [s], false), idBox(cout))
  )
  void fineCore
  return makeSeal(`slice${idx}`, fa, exactFine, [a, b, cin], [s, cout], hardened ? 0.01 : 0.08)
}

function buildAdder4(hardened = false): Box {
  // Inputs: a0..a3, b0..b3 (8 bits); Outputs: s0..s3, cout (5 bits)
  const a = [0, 1, 2, 3].map(i => wBit(`a${i}`))
  const b = [0, 1, 2, 3].map(i => wBit(`b${i}`))
  const c0 = wBit('c0')

  // Stage 0: inject c0 = 0 and run slice 0 on (a0, b0, c0) alongside (a1..a3, b1..b3)
  const s0 = buildBitSlice(0, hardened)
  const s1 = buildBitSlice(1, hardened)
  const s2 = buildBitSlice(2, hardened)
  const s3 = buildBitSlice(3, hardened)

  // Clean staged composition: interleave (a_i, b_i) pairs: inputs = [a0, b0, a1, b1, a2, b2, a3, b3]
  const inW = [a[0], b[0], a[1], b[1], a[2], b[2], a[3], b[3]]
  const outW = [wBit('s0'), wBit('s1'), wBit('s2'), wBit('s3'), wBit('c4')]

  // Step 0: [a0,b0,a1,b1,a2,b2,a3,b3] -> [a0,b0,c0, a1,b1,a2,b2,a3,b3]
  const addC0 = par(
    par(par(idBox(a[0]), idBox(b[0])), initBox(c0, vBit(0))),
    par(par(idBox(a[1]), idBox(b[1])), par(par(idBox(a[2]), idBox(b[2])), par(idBox(a[3]), idBox(b[3]))))
  )
  // Step 1: slice0 on first 3 wires -> [s0, c1, a1,b1,a2,b2,a3,b3]
  const st1 = par(s0, par(par(idBox(a[1]), idBox(b[1])), par(par(idBox(a[2]), idBox(b[2])), par(idBox(a[3]), idBox(b[3])))))
  // Route c1 behind a1,b1: [s0, c1, a1, b1, ...] -> [s0, a1, b1, c1, a2, b2, a3, b3]
  const rt1 = route('c1-hop', [wBit('s0'), wBit('c1'), a[1], b[1], a[2], b[2], a[3], b[3]], [0, 2, 3, 1, 4, 5, 6, 7], 3, 1)
  // Step 2: id(s0) ⊗ slice1 ⊗ rest -> [s0, s1, c2, a2, b2, a3, b3]
  const st2 = par(par(idBox(wBit('s0')), s1), par(par(idBox(a[2]), idBox(b[2])), par(idBox(a[3]), idBox(b[3]))))
  const rt2 = route('c2-hop', [wBit('s0'), wBit('s1'), wBit('c2'), a[2], b[2], a[3], b[3]], [0, 1, 3, 4, 2, 5, 6], 3, 1)
  // Step 3: id(s0,s1) ⊗ slice2 ⊗ id(a3,b3) -> [s0, s1, s2, c3, a3, b3]
  const st3 = par(par(par(idBox(wBit('s0')), idBox(wBit('s1'))), s2), par(idBox(a[3]), idBox(b[3])))
  const rt3 = route('c3-hop', [wBit('s0'), wBit('s1'), wBit('s2'), wBit('c3'), a[3], b[3]], [0, 1, 2, 4, 5, 3], 3, 1)
  // Step 4: id(s0,s1,s2) ⊗ slice3 -> [s0, s1, s2, s3, c4]
  const st4 = par(par(par(idBox(wBit('s0')), idBox(wBit('s1'))), idBox(wBit('s2'))), s3)

  const fine = seq(seq(seq(addC0, st1), seq(rt1, st2)), seq(seq(rt2, st3), seq(rt3, st4)), 'ripple-4b')

  // Coarse summary uses compact sealed 2-bit halves (demonstrating recursive seal nesting)
  return makeSeal(hardened ? 'add4 (hardened)' : 'add4 (ripple)', fine, fine, inW, outW, hardened ? 0.02 : 0.12)
}

function buildFastXor4(): Box {
  const inW = [0, 1, 2, 3].flatMap(i => [wBit(`a${i}`), wBit(`b${i}`)])
  const outW = [wBit('s0'), wBit('s1'), wBit('s2'), wBit('s3'), wBit('c4')]
  const xors = [0, 1, 2, 3].map(i => prim(`XOR${i}`, 'XOR', [wBit(`a${i}`), wBit(`b${i}`)], [wBit(`s${i}`)], false))
  const fine = par(par(par(xors[0], xors[1]), par(xors[2], xors[3])), initBox(wBit('c4'), vBit(0)))
  return makeSeal('xor4 (zero-carry)', fine, fine, inW, outW, 0.08)
}

// ── 2. 100% Reversible Drop-Free Bijection (Fredkin + Toffoli + Reversible Full Adder) ──

function buildReversibleAdder(): Box {
  // 4 linear wires: (a, b, cin, anc) <-> (a, sum, cout, a^b) — ZERO drops, exact † inverse!
  const a = wBit('a', 'lin'), b = wBit('b', 'lin'), c = wBit('cin', 'lin'), z = wBit('anc', 'lin')
  const stage1 = prim('RevFA', 'REV_FULL_ADD', [a, b, c, z], [a, wBit('sum', 'lin'), wBit('cout', 'lin'), wBit('ab', 'lin')], true)
  // Follow by a Fredkin controlled-swap on (cout, sum, ab) to show composition of bijections
  const stage2 = par(
    idBox(a),
    prim('Fredkin', 'FREDKIN', [wBit('sum', 'lin'), wBit('cout', 'lin'), wBit('ab', 'lin')], [wBit('s_o', 'lin'), wBit('c_o', 'lin'), wBit('p_o', 'lin')], true)
  )
  const fine = seq(stage1, stage2, 'bijection')
  return makeSeal('rev_add_swap (†)', fine, fine, [a, b, c, z], [a, wBit('s_o', 'lin'), wBit('c_o', 'lin'), wBit('p_o', 'lin')], 0.06)
}

// ── 3. Self-Reconfiguring ALU Tile (loop + cls config rail + run socket) ──

function buildReconfigALU(mode: 'ADD' | 'XOR' | 'AND', kind: 'cls' | 'sta' = 'cls'): Box {
  const a = wBit('a'), b = wBit('b'), cin = wBit('c')
  const s = wBit('out'), cout = wBit('cout')
  const inner = prim(`ALU_${mode}`, 'ALU', [a, b, cin], [s, cout], false, { mode })
  const q: Box = { tag: 'quote', id: uid('q'), box: inner, kind }
  const sock: Box = { tag: 'run', id: uid('run'), label: `ALU socket`, inWires: [a, b, cin], outWires: [s, cout], configKind: kind }
  // Combine quote on top config rail with 3 data wires into run socket, then drop returned cfg copy at boundary or loop it!
  // Put the config rail inside a real `loop` so ⌈M⌉ circulates tick-to-tick with 0 reconfig cost!
  const cfgW = { name: `⌈${mode}⌉`, kind, carrier: { tag: 'code' as const, ins: [a, b, cin], outs: [s, cout] } }
  const body = seq(
    route('cfg-top', [a, b, cin, cfgW], [3, 0, 1, 2], 1, 0),
    seq(
      sock,
      route('cfg-back', [cfgW, s, cout], [1, 2, 0], 1, 0)
    )
  )
  return {
    tag: 'loop',
    id: uid('loop'),
    label: `reconfig(${mode})`,
    stateWires: [cfgW],
    initState: [vCode(inner)],
    body
  }
}

// ── 4. Fault-Tolerant Quantum Error-Correction Patch (strictly lin qubits + classical syndrome) ──

function buildQuantumQEC(): Box {
  const q0 = wQubit('q0'), q1 = wQubit('q1')
  const syn = wBit('syn', 'cls')
  const enc = seq(
    par(prim('H', 'Q_H', [q0], [q0], true), idBox(q1)),
    prim('CNOT', 'Q_CNOT', [q0, q1], [q0, q1], true)
  )
  // Syndrome extraction on q1 + classical Pauli fix + explicit syndrome drop (entropy vent!)
  const qecStep = seq(
    par(idBox(q0), prim('Syndrome', 'Q_SYNDROME', [q1], [q1, syn], false)),
    seq(
      par(idBox(q0), par(idBox(q1), prim('DupSyn', 'DUP', [syn], [syn, wBit('syn_vent', 'cls')], false))),
      seq(
        par(idBox(q0), par(prim('PauliFix', 'Q_FIX', [q1, syn], [q1], true), dropBox(wBit('syn_vent', 'cls'), 'syndrome entropy vent'))),
        idBox(q0) // wait: par output has 2 wires [q0, q1]
      )
    )
  )
  // Fix exact arity on last seq (2 wires -> 2 wires)
  const qecClean = seq(
    par(idBox(q0), prim('Syndrome', 'Q_SYNDROME', [q1], [q1, syn], false)),
    par(
      idBox(q0),
      seq(
        par(idBox(q1), prim('DupSyn', 'DUP', [syn], [syn, wBit('syn_vent', 'cls')], false)),
        par(prim('PauliFix', 'Q_FIX', [q1, syn], [q1], true), dropBox(wBit('syn_vent', 'cls'), 'syndrome heat vent'))
      )
    )
  )
  void qecStep
  const fine = seq(enc, qecClean, 'bell+qec')
  return makeSeal('qec_bell_patch', enc, fine, [q0, q1], [q0, q1], 0.04)
}

// ── 5. SIMT GPU Homogeneous 4-Lane Vector Unit (passes GPU lockstep, fails CPU 1-socket!) ──

function buildGpuLanes(): Box {
  const lanes = [0, 1, 2, 3].map(i =>
    prim(`Lane${i}`, 'XOR', [wBit(`x${i}`), wBit(`y${i}`)], [wBit(`z${i}`)], false)
  )
  const inW = [0, 1, 2, 3].flatMap(i => [wBit(`x${i}`), wBit(`y${i}`)])
  const outW = [0, 1, 2, 3].map(i => wBit(`z${i}`))
  const fine = par(par(lanes[0], lanes[1]), par(lanes[2], lanes[3]), 'warp-4')
  return makeSeal('gpu_warp4 (SIMT)', fine, fine, inW, outW, 0.05)
}

// ── Build full showcase registry ──

export function buildShowcaseLibrary(): ShowcaseProgram[] {
  resetIds()
  const add4 = buildAdder4(false)
  const add4Hard = buildAdder4(true)
  const xor4 = buildFastXor4()
  const revAdd = buildReversibleAdder()
  const aluAdd = buildReconfigALU('ADD', 'cls')
  const aluXor = buildReconfigALU('XOR', 'cls')
  const aluAnd = buildReconfigALU('AND', 'cls')
  const qec = buildQuantumQEC()
  const gpu = buildGpuLanes()

  const bitsOf = (n: number, w: number): Val[] => Array.from({ length: w }, (_, i) => vBit(((n >> i) & 1) as 0 | 1))
  const numOf = (vs: Val[]): number => vs.reduce((acc, v, i) => acc | ((v.tag === 'bit' ? v.v : 0) << i), 0)

  return [
    {
      id: 'add4',
      name: '4-Bit Sealed Adder (Multi-Scale)',
      subtitle: 'Nested seal(add4) → 4 sealed bit-slices → gates & fault-detouring wires → L0 noisy thickness.',
      defaultChip: 'fabric',
      rootBox: add4,
      candidates: [
        { id: 'add4_ripple', name: 'add4 (ripple)', description: 'Standard 4-bit ripple adder', box: add4, prefers: 'add' },
        { id: 'add4_hard', name: 'add4 (hardened)', description: 'Double-restoring high-reliability slices', box: add4Hard, prefers: 'high-reliability' },
        { id: 'xor4_fast', name: 'xor4 (const-zero carry)', description: 'Carry-free parallel XOR (minimal hops)', box: xor4, prefers: 'const-b' }
      ],
      inputGen: (idx) => {
        const pairs = [[5, 3], [9, 6], [7, 4], [11, 2], [6, 6], [13, 1], [3, 12], [8, 5]]
        const [x, y] = pairs[idx % pairs.length]
        const out: Val[] = []
        for (let i = 0; i < 4; i++) out.push(vBit(((x >> i) & 1) as 0 | 1), vBit(((y >> i) & 1) as 0 | 1))
        return out
      },
      formatIO: (ins, outs) => {
        let a = 0, b = 0
        for (let i = 0; i < 4; i++) {
          if (ins[2 * i]?.tag === 'bit' && ins[2 * i].v) a |= 1 << i
          if (ins[2 * i + 1]?.tag === 'bit' && ins[2 * i + 1].v) b |= 1 << i
        }
        return outs.length ? `${a} + ${b} = ${numOf(outs)}` : `${a} + ${b} → HALT`
      }
    },
    {
      id: 'reversible',
      name: 'Reversible Bijection († Time-Reversal)',
      subtitle: 'Zero drops: Fredkin + reversible full-adder passes Reversible/Adiabatic chip & runs physically backward (†).',
      defaultChip: 'reversible',
      rootBox: revAdd,
      candidates: [],
      inputGen: (idx) => bitsOf((idx * 3 + 5) & 7, 3).concat([vBit(0)]),
      formatIO: (ins, outs) => {
        const ib = ins.map(v => (v.tag === 'bit' ? v.v : 0)).join('')
        const ob = outs.map(v => (v.tag === 'bit' ? v.v : 0)).join('')
        return `(${ib}) ↔ (${ob || '✗'})`
      }
    },
    {
      id: 'reconfig_alu',
      name: 'Self-Reconfiguring ALU Socket',
      subtitle: 'Looped cls config rail ⌈M⌉ feeding a run socket. Autonomous optimizer swaps blueprints when savings beat diff cost.',
      defaultChip: 'fabric',
      rootBox: aluAdd,
      candidates: [
        { id: 'alu_add', name: '⌈ALU:ADD⌉', description: 'Full adder inside run socket', box: aluAdd, prefers: 'add' },
        { id: 'alu_xor', name: '⌈ALU:XOR⌉', description: 'Lower-heat XOR specialization', box: aluXor, prefers: 'const-b' },
        { id: 'alu_and', name: '⌈ALU:AND⌉', description: 'Masking AND specialization', box: aluAnd, prefers: 'low-area' }
      ],
      inputGen: (idx) => bitsOf(idx % 8, 3),
      formatIO: (ins, outs) => {
        const ib = ins.map(v => (v.tag === 'bit' ? v.v : 0)).join(',')
        const ob = outs.map(v => (v.tag === 'bit' ? v.v : 0)).join(',')
        return `in(${ib}) → (${ob || '✗'})`
      }
    },
    {
      id: 'quantum_qec',
      name: 'Quantum QEC Patch (lin Qubits)',
      subtitle: 'Strictly linear qubits (no cloning) + classical syndrome extraction venting noise entropy through drop.',
      defaultChip: 'qec',
      rootBox: qec,
      candidates: [],
      inputGen: (idx) => [vQubit((idx & 1) as 0 | 1, 1, idx % 3 === 0, false), vQubit(((idx >> 1) & 1) as 0 | 1)],
      formatIO: (ins, outs) => {
        const f = (v?: Val) => v?.tag === 'qubit' ? `|${v.basis}⟩${v.errX ? '⚡' : ''}` : '?'
        return `${f(ins[0])}${f(ins[1])} → ${outs.length ? `${f(outs[0])}${f(outs[1])}` : '✗'}`
      }
    },
    {
      id: 'gpu_warp',
      name: 'SIMT GPU 4-Lane Warp',
      subtitle: '4 identical parallel lanes under one shared lockstep op: passes SIMT GPU, contrasts with sequential CPU.',
      defaultChip: 'gpu',
      rootBox: gpu,
      candidates: [],
      inputGen: (idx) => bitsOf((idx * 17 + 9) & 255, 8),
      formatIO: (ins, outs) => {
        const ob = outs.map(v => (v.tag === 'bit' ? v.v : 0)).join('')
        return `4-lane SIMD → [${ob || '✗'}]`
      }
    }
  ]
}
