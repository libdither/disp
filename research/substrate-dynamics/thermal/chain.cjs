// Probe 1+2+5: the billiard-ball block rule under noisy / random firing, plus a toggle switch cell.
const fs = require('fs');
const src = fs.readFileSync(__dirname + '/model.js', 'utf8');
const M = new Function(src + '; return {rule, mod, EXAMPLES, COUNT};')();
const {rule, mod, EXAMPLES} = M;

function rng(seed) { let a = seed >>> 0; return () => { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }

// ---- extended block rule: cell values 0 empty, 1 particle, 2 switch-a, 3 switch-b
const OPP = [3, 2, 1, 0], CW = [1, 3, 0, 2], CCW = [2, 0, 3, 1];
function ruleX(c) { // c: array of 4 cell values (TL, TR, BL, BR) -> new array
  const sw = [0, 1, 2, 3].filter(i => c[i] >= 2), pa = [0, 1, 2, 3].filter(i => c[i] === 1);
  if (sw.length === 0) { let b = 0; c.forEach((v, i) => { if (v) b |= 1 << i; }); const a = rule(b); return [0, 1, 2, 3].map(i => a >> i & 1); }
  if (sw.length === 1 && pa.length === 1) {
    const s = sw[0], p = pa[0], st = c[s], out = c.slice();
    let q = -1;
    if (s === OPP[p]) q = st === 2 ? CW[p] : CCW[p];
    else if (s === CW[p] && st === 3) q = CCW[p];
    else if (s === CCW[p] && st === 2) q = CW[p];
    if (q < 0) return out;
    out[p] = 0; out[q] = 1; out[s] = st === 2 ? 3 : 2; return out;
  }
  return c.slice();
}
// exhaustive check: involution on all 256 block states
{
  let bad = 0;
  for (let n = 0; n < 256; n++) { const c = [n & 3, n >> 2 & 3, n >> 4 & 3, n >> 6 & 3]; const d = ruleX(ruleX(c)); if (d.some((v, i) => v !== c[i])) bad++; }
  console.log('switch rule: block states not undone by a second application:', bad, 'of 256');
}

const cellAt = (g, W, H, x, y) => g[mod(y, H) * W + mod(x, W)];
// fire(bx,by) on g in place
function fire(g, W, H, bx, by) {
  const idx = [0, 1, 2, 3].map(i => mod(by + (i >> 1), H) * W + mod(bx + (i & 1), W));
  const c = idx.map(i => g[i]), d = ruleX(c);
  let ch = false; idx.forEach((i, n) => { if (g[i] !== d[n]) ch = true; g[i] = d[n]; });
  return ch;
}
// one synchronous tick; each block is skipped with probability eta
function tick(g, W, H, phase, eta, R) {
  for (let by = phase; by < H + phase; by += 2) for (let bx = phase; bx < W + phase; bx += 2) {
    if (eta > 0 && R() < eta) continue;
    fire(g, W, H, bx, by);
  }
}
const key = g => Array.from(g).join('');
function grid(W, H, cells, sw = []) { const g = new Uint8Array(W * H); for (const [x, y] of cells) g[mod(y, H) * W + mod(x, W)] = 1; for (const [x, y, s] of sw) g[mod(y, H) * W + mod(x, W)] = s; return g; }

// ---- P1a: a skipped block turns a lone particle around
{
  const W = 20, H = 20, g = grid(W, H, [[4, 4]]);
  const pos = () => { const i = g.indexOf(1); return [i % W, (i / W) | 0]; };
  const tr = [pos().join(',')];
  for (let k = 0; k < 6; k++) { tick(g, W, H, k % 2, k === 3 ? 1 : 0, () => 0); tr.push(pos().join(',')); }
  console.log('lone particle, block skipped at tick 3:', tr.join(' -> '));
}

// ---- chain test: every state reached under noise is a state of the clean run (forward or backward)
function orbit(g0, W, H, n) { // clean run: states at times -n..n
  const set = new Map(); let g = g0.slice();
  for (let k = 0; k <= n; k++) { set.set(key(g), k); tick(g, W, H, mod(k, 2), 0); }
  g = g0.slice();
  for (let k = -1; k >= -n; k--) { tick(g, W, H, mod(k, 2), 0); set.set(key(g), k); }
  return set;
}
function chainTest(name, g0, W, H, R, mode, eta, ticks) {
  const orb = orbit(g0, W, H, 4000);
  const g = g0.slice(); let off = 0, lo = 0, hi = 0;
  for (let k = 0; k < ticks; k++) {
    if (mode === 'skip') tick(g, W, H, k % 2, eta, R);
    else { const ph = R() < 0.5 ? 0 : 1; const bx = ph + 2 * Math.floor(R() * W / 2), by = ph + 2 * Math.floor(R() * H / 2); fire(g, W, H, bx, by); }
    const t = orb.get(key(g));
    if (t === undefined) { off++; } else { lo = Math.min(lo, t); hi = Math.max(hi, t); }
  }
  console.log(`${name} [${mode}${mode === 'skip' ? ' eta=' + eta : ''}]: ${ticks} ticks, states off the clean run: ${off}; clean-run times visited: ${lo}..${hi}; distinct clean states: ${orb.size}`);
}
{
  const R = rng(1);
  const back = EXAMPLES.find(e => e.id === 'back'), trap = EXAMPLES.find(e => e.id === 'trap');
  for (const ex of [back, trap]) {
    const g0 = grid(ex.W, ex.H, ex.cells({}));
    chainTest('one particle + mirrors (' + ex.id + ')', g0, ex.W, ex.H, R, 'skip', 0.1, 20000);
    chainTest('one particle + mirrors (' + ex.id + ')', g0, ex.W, ex.H, R, 'random', 0, 400000);
  }
}

// ---- P5: toggle switch. What does a particle do when it meets the switch head on?
{
  for (const st of [2, 3]) {
    const W = 16, H = 16, g = grid(W, H, [[4, 4]], [[7, 7, st]]);
    const tr = [];
    for (let k = 0; k < 6; k++) { const i = g.indexOf(1); tr.push(`${i % W},${(i / W) | 0}`); tick(g, W, H, k % 2, 0); }
    const s = cellAt(g, W, H, 7, 7);
    console.log(`switch at 7,7 in state ${st === 2 ? 'a' : 'b'}: particle path ${tr.join(' -> ')}; switch ends in state ${s === 2 ? 'a' : 'b'}`);
  }
  // closed world: one particle, two switches, torus. Clean orbit vs noisy runs.
  const R = rng(7);
  const W = 12, H = 12, g0 = grid(W, H, [[4, 4]], [[7, 7, 2], [2, 9, 2]]);
  // how often does the particle meet a switch in the clean run?
  { const g = g0.slice(); let flips = 0, prev = key(g).replace(/1/g, '0'); const seen = new Set(); let period = -1;
    for (let k = 0; k < 20000; k++) { if (k % 2 === 0) { const kk = key(g); if (seen.has(kk)) { period = k; break; } seen.add(kk); } tick(g, W, H, k % 2, 0); const cur = key(g).replace(/1/g, '0'); if (cur !== prev) flips++; prev = cur; }
    console.log(`two switches on a 12x12 torus: switch flips in clean run before repeat: ${flips}; repeat after ${period} ticks`); }
  chainTest('one particle + two switches', g0, W, H, R, 'skip', 0.1, 50000);
  chainTest('one particle + two switches', g0, W, H, R, 'random', 0, 1000000);
}

// ---- P2: the collision gate under skip noise, and under random firing
{
  const ex = EXAMPLES.find(e => e.id === 'gate');
  const R = rng(3);
  const clean = on => { const g = grid(ex.W, ex.H, ex.cells(on)); for (let k = 0; k < ex.T; k++) tick(g, ex.W, ex.H, k % 2, 0); return key(g); };
  console.log('collision gate, both balls sent, 8 ticks: share of runs whose end state differs from the clean run');
  for (const eta of [0.001, 0.003, 0.01, 0.03, 0.1]) {
    const res = {};
    for (const [name, on] of [['A and B', {A: 1, B: 1}], ['A only', {A: 1, B: 0}]]) {
      const want = clean(on); let wrong = 0; const N = 20000;
      for (let n = 0; n < N; n++) { const g = grid(ex.W, ex.H, ex.cells(on)); for (let k = 0; k < ex.T; k++) tick(g, ex.W, ex.H, k % 2, eta, R); if (key(g) !== want) wrong++; }
      res[name] = (wrong / N).toFixed(4);
    }
    console.log(`  skip chance ${eta}: `, JSON.stringify(res), ' (1-(1-eta)^32 =', (1 - Math.pow(1 - eta, 32)).toFixed(4) + ')');
  }
  // random firing: does the two-ball system leave the clean run?
  const g0 = grid(ex.W, ex.H, ex.cells({A: 1, B: 1}));
  chainTest('collision gate, both balls', g0, ex.W, ex.H, R, 'random', 0, 200000);
}
