// Probe 3: (a) local time marks make random firing reproduce the clean run, even for the two-ball gate;
//          (b) timing spread and slips for one particle under slope vs clocked wells.
const fs = require('fs');
const src = fs.readFileSync(__dirname + '/model.js', 'utf8');
const {rule, mod, EXAMPLES} = new Function(src + '; return {rule, mod, EXAMPLES};')();
function rng(seed) { let a = seed >>> 0; return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
const R = rng(5);

// ---- (a) each cell carries a local time. A block may fire forward only if its four cells agree on a time of the
// block's own parity; it may un-fire only if they agree on a time of the other parity. Blocks are picked at random.
{
  const ex = EXAMPLES.find(e => e.id === 'gate'), {W, H} = ex, T = ex.T;
  const idxOf = (bx, by) => [0, 1, 2, 3].map(i => mod(by + (i >> 1), H) * W + mod(bx + (i & 1), W));
  const apply = (g, ix) => { let b = 0; ix.forEach((i, n) => { if (g[i]) b |= 1 << n; }); const a = rule(b); ix.forEach((i, n) => { g[i] = a >> n & 1; }); return b !== 0; };
  for (const on of [{A: 1, B: 1}, {A: 1, B: 0}, {A: 0, B: 1}]) {
    // clean space-time history
    const g0 = new Uint8Array(W * H); for (const [x, y] of ex.cells(on)) g0[mod(y, H) * W + mod(x, W)] = 1;
    const hist = [g0.slice()]; { const g = g0.slice(); for (let k = 0; k < T; k++) { for (let by = k % 2; by < H + k % 2; by += 2) for (let bx = k % 2; bx < W + k % 2; bx += 2) apply(g, idxOf(bx, by)); hist.push(g.slice()); } }
    for (const f of [0, 1, 3, 6]) {
      const trials = f === 0 ? 3 : 20; let mismatch = 0, sumAtt = 0, done = 0, sumFwd = 0, sumBack = 0, sumBusy = 0;
      for (let n = 0; n < trials; n++) {
        const g = g0.slice(), t = new Int16Array(W * H); let att = 0, fwd = 0, back = 0, busy = 0; const cap = 3e6;
        const pBack = Math.exp(-f);
        while (att < cap) {
          att++;
          const p = R() < 0.5 ? 0 : 1, ix = idxOf(p + 2 * Math.floor(R() * W / 2), p + 2 * Math.floor(R() * H / 2));
          const t0 = t[ix[0]]; if (t[ix[1]] !== t0 || t[ix[2]] !== t0 || t[ix[3]] !== t0) continue;
          let nt;
          if (mod(t0, 2) === p) { if (t0 >= T) continue; nt = t0 + 1; fwd++; }
          else { if (t0 <= 0 || R() >= pBack) continue; nt = t0 - 1; back++; }
          if (apply(g, ix)) busy++;
          for (const i of ix) { t[i] = nt; if (g[i] !== hist[nt][i]) mismatch++; }
          if (fwd - back === (W * H / 4) * T) { done++; break; }
        }
        sumAtt += att; sumFwd += fwd; sumBack += back; sumBusy += busy;
      }
      console.log(`gate ${JSON.stringify(on)} push f=${f}: cells that ever disagreed with the clean history: ${mismatch}; finished ${done}/${trials}; mean block attempts ${Math.round(sumAtt / trials)}; forward ${Math.round(sumFwd / trials)}, backward ${Math.round(sumBack / trials)}; firings with a particle in the block ${Math.round(sumBusy / trials)}`);
    }
  }
  console.log(`blocks per layer: ${W * H / 4}; net firings needed for ${T} steps: ${W * H / 4 * T}`);
}

// ---- (b) one particle: arrival time spread at site L, and slips, for three ways of moving it
function arrive(mode, L, trials, o) {
  const times = []; let slips = 0, heat = 0;
  for (let n = 0; n < trials; n++) {
    let k = 0, d = 1, t = 0, well = 0, Q = 0;
    if (mode === 'slope') {
      while (k < L) { t++; if (R() < o.eta) { d = -d; continue; } const dE = -o.f * d; if (dE <= 0 || R() < Math.exp(-dE)) { k += d; Q -= dE; } else d = -d; }
    } else {
      const P = 8, E = (k, x) => -(o.D / 2) * (1 + Math.cos(2 * Math.PI * (k - x) / P));
      while (k < L) { t++; const x = o.c * t; if (R() < o.eta) { d = -d; continue; } const dE = E(k + d, x) - E(k, x); if (dE <= 0 || R() < Math.exp(-dE)) { k += d; Q -= dE; } else d = -d;
        const w = Math.round((k - x) / P); if (w !== well) { slips++; well = w; } }
    }
    times.push(t); heat += Q;
  }
  const m = times.reduce((a, b) => a + b, 0) / trials, sd = Math.sqrt(times.reduce((a, b) => a + (b - m) * (b - m), 0) / trials);
  return {mean: Math.round(m), sd: sd.toFixed(1), slipsPerRun: (slips / trials).toFixed(3), heatPerSite: (heat / trials / L).toFixed(4)};
}
console.log('\narrival at site 200 (ticks): mean, spread, well slips per run, heat per site');
console.log('ballistic, no noise, no push:', JSON.stringify({mean: 200, sd: '0.0', heatPerSite: '0.0000'}));
console.log('slope, noise 0.5, f=0.0204 :', JSON.stringify(arrive('slope', 200, 400, {eta: 0.5, f: 0.0204})));
console.log('slope, noise 0.5, f=0.25   :', JSON.stringify(arrive('slope', 200, 2000, {eta: 0.5, f: 0.25})));
console.log('slope, noise 0.5, f=3      :', JSON.stringify(arrive('slope', 200, 2000, {eta: 0.5, f: 3})));
console.log('slope, noise 0.01, f=0.0022:', JSON.stringify(arrive('slope', 200, 2000, {eta: 0.01, f: 0.0022})));
for (const D of [8, 12, 16]) for (const c of [0.1, 0.01]) console.log(`clocked, noise 0.5, D=${D}, c=${c}:`, JSON.stringify(arrive('clock', 200, c === 0.1 ? 2000 : 400, {eta: 0.5, D, c})));
