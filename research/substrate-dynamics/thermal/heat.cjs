// Probe 3+4: one particle on its track (the clean run is a chain of states, so a 1D walk is exact for one particle).
// Energies in units of kT. Each tick the particle tries one move in its current direction.
//   skip (chance eta): no move, direction flips, no heat      (elastic kick from the bath)
//   else Metropolis: accept with min(1, exp(-dE)); accepted move gives heat -dE to the bath; refused move flips direction
function rng(seed) { let a = seed >>> 0; return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
const R = rng(11);

// ---- P3: static slope f per site
function slope(eta, f, ticks) {
  let k = 0, d = 1, Q = 0;
  for (let t = 0; t < ticks; t++) {
    if (R() < eta) { d = -d; continue; }
    const dE = -f * d;
    if (dE <= 0 || R() < Math.exp(-dE)) { k += d; Q -= dE; } else d = -d;
  }
  return {v: k / ticks, perStep: Q / k};
}
console.log('STATIC SLOPE: speed (sites per tick) and heat per net site, against theory v=(a-b)/(2-a-b)');
console.log('eta\tf\tv_sim\tv_theory\theat/site');
for (const eta of [0, 0.01, 0.1, 0.5]) for (const f of [0.01, 0.03, 0.1, 0.3, 1, 3]) {
  const a = 1 - eta, b = (1 - eta) * Math.exp(-f), vt = (a - b) / (2 - a - b);
  const r = slope(eta, f, 4e6);
  console.log([eta, f, r.v.toFixed(4), vt.toFixed(4), r.perStep.toFixed(3)].join('\t'));
}
console.log('\nheat per site needed for a given speed, by noise level: E(v) = -ln[(a(1+v)-2v)/(a(1-v))], top speed (1-eta)/(1+eta)');
console.log('eta\tv=0.01\tv=0.03\tv=0.1\tv=0.3\tv=0.6\tvmax');
for (const eta of [0, 0.001, 0.01, 0.1, 0.5]) {
  const a = 1 - eta, E = v => { const x = (a * (1 + v) - 2 * v) / (a * (1 - v)); return x > 0 ? (-Math.log(x)).toFixed(4) : 'none'; };
  console.log([eta, E(0.01), E(0.03), E(0.1), E(0.3), E(0.6), ((1 - eta) / (1 + eta)).toFixed(3)].join('\t'));
}

// ---- P4: clocked wells. E(k,t) = -(D/2)(1+cos(2 pi (k - x(t))/P)); x(t) is where the clock has moved the wells.
function clocked({eta, D, c, P = 8, sites = 20000, stair = false, maxTicks = 4e7}) {
  const E = (k, x) => -(D / 2) * (1 + Math.cos(2 * Math.PI * (k - x) / P));
  let k = 0, d = 1, Q = 0, Wk = 0, t = 0; const ticks = Math.min(maxTicks, Math.round(sites / c));
  const xOf = t => stair ? Math.floor(c * t) : c * t;
  for (t = 0; t < ticks; t++) {
    const x0 = xOf(t), x1 = xOf(t + 1);
    Wk += E(k, x1) - E(k, x0);           // work done by the clock on the particle
    if (R() < eta) { d = -d; continue; }
    const dE = E(k + d, x1) - E(k, x1);
    if (dE <= 0 || R() < Math.exp(-dE)) { k += d; Q -= dE; } else d = -d;
  }
  const adv = xOf(ticks);
  return {heat: Q / adv, work: Wk / adv, lost: (adv - k) / adv};
}
console.log('\nCLOCKED WELLS (smooth clock): heat per site, and share of sites lost (particle fell behind its well)');
console.log('eta\tD\tc\theat/site\twork/site\tlost');
for (const eta of [0.5, 0.1]) for (const D of [4, 8, 16]) for (const c of [0.3, 0.1, 0.03, 0.01, 0.003]) {
  const r = clocked({eta, D, c});
  console.log([eta, D, c, r.heat.toFixed(4), r.work.toFixed(4), r.lost.toFixed(4)].join('\t'));
}
console.log('\nCLOCKED WELLS (stair clock: the well jumps one site at a time), eta=0.5');
console.log('D\tc\theat/site\tlost');
for (const D of [8, 16]) for (const c of [0.1, 0.03, 0.01, 0.003]) {
  const r = clocked({eta: 0.5, D, c, stair: true});
  console.log([D, c, r.heat.toFixed(4), r.lost.toFixed(4)].join('\t'));
}
// ---- held bit: wells not moving. How often does the particle hop to a neighbouring well?
console.log('\nHELD (wells at rest, eta=0.5): well changes per tick against exp(-D)');
for (const D of [2, 4, 6, 8, 10]) {
  const P = 8, E = k => -(D / 2) * (1 + Math.cos(2 * Math.PI * k / P));
  let k = 0, d = 1, hops = 0, well = 0; const ticks = 2e7;
  for (let t = 0; t < ticks; t++) {
    if (R() < 0.5) { d = -d; continue; }
    const dE = E(k + d) - E(k);
    if (dE <= 0 || R() < Math.exp(-dE)) k += d; else d = -d;
    const w = Math.round(k / P); if (w !== well && k % P === 0) { hops++; well = w; }
  }
  console.log(`D=${D}\thops/tick=${(hops / ticks).toExponential(2)}\texp(-D)=${Math.exp(-D).toExponential(2)}`);
}
