
// Margolus billiard-ball block automaton. Pure model: no DOM.
// A block holds 4 bits: bit 0 = (0,0), bit 1 = (1,0), bit 2 = (0,1), bit 3 = (1,1).
const COUNT = b => (b & 1) + (b >> 1 & 1) + (b >> 2 & 1) + (b >> 3 & 1);
function rule(b) {
  if (COUNT(b) === 1) return b === 1 ? 8 : b === 2 ? 4 : b === 4 ? 2 : 1;   // lone particle: opposite corner
  if (b === 9 || b === 6) return 15 ^ b;                                    // diagonal pair: other diagonal
  return b;                                                                 // everything else stays
}
const CASES = [
  {id: 'empty', name: 'Empty', text: 'An empty block stays empty.', cap: 'Empty: stays empty', eg: 0},
  {id: 'one', name: 'One particle', text: 'A lone particle jumps to the opposite corner.', cap: 'One: to the opposite corner', eg: 1},
  {id: 'diag', name: 'Two on a diagonal', text: 'Two particles on a diagonal swap to the other diagonal.', cap: 'Two on a diagonal: to the other diagonal', eg: 9},
  {id: 'side', name: 'Two side by side', text: 'Two particles side by side stay put.', cap: 'Two side by side: stay', eg: 3},
  {id: 'three', name: 'Three', text: 'Three particles stay put.', cap: 'Three: stay', eg: 7},
  {id: 'four', name: 'Four', text: 'A full block stays put.', cap: 'Four: stay', eg: 15},
];
const caseOf = b => { const n = COUNT(b); return n === 0 ? 'empty' : n === 1 ? 'one' : n === 2 ? (b === 9 || b === 6 ? 'diag' : 'side') : n === 3 ? 'three' : 'four'; };

const mod = (a, n) => ((a % n) + n) % n;
// The block that holds cell (x, y) in a step of the given phase (0: blocks start on even cells, 1: on odd cells).
const blockOf = (x, y, phase) => [x - mod(x - phase, 2), y - mod(y - phase, 2)];
function blockBits(g, W, H, bx, by) {
  let b = 0;
  for (let i = 0; i < 4; i++) if (g[mod(by + (i >> 1), H) * W + mod(bx + (i & 1), W)]) b |= 1 << i;
  return b;
}
// One step on a W x H torus (both even). Returns the new grid and the blocks that changed.
function stepGrid(g, W, H, phase) {
  const out = new Uint8Array(W * H), moved = [];
  for (let by = phase; by < H + phase; by += 2) for (let bx = phase; bx < W + phase; bx += 2) {
    const b = blockBits(g, W, H, bx, by), a = rule(b);
    for (let i = 0; i < 4; i++) if (a >> i & 1) out[mod(by + (i >> 1), H) * W + mod(bx + (i & 1), W)] = 1;
    if (a !== b) moved.push({bx, by, b, a});
  }
  return {g: out, moved};
}

const rect = (x0, y0, x1, y1) => { const s = []; for (let y = y0; y <= y1; y++) for (let x = x0; x <= x1; x++) s.push([x, y]); return s; };
// A ball is two particles in line along its direction of travel, one empty cell apart.
const ball = (x, y, dx, dy) => [[x, y], [x + 2 * dx, y + 2 * dy]];

const EXAMPLES = [
  { id: 'fly', name: 'One particle', W: 12, H: 12, T: 8, inputs: [],
    blurb: 'A lone particle jumps to the opposite corner of its block. The blocks then shift by one cell, so it is in the near corner again and jumps the same way. That makes a straight diagonal flight, one cell per step.',
    cells: () => [[2, 2]] },
  { id: 'meet', name: 'Two particles meet', W: 12, H: 12, T: 8, inputs: [],
    blurb: 'Two particles fly at each other. When they share a block they sit on its diagonal, so the rule swaps them to the other diagonal, and each leaves at a right angle.',
    cells: () => [[2, 2], [9, 9]] },
  { id: 'back', name: 'Particle and mirror', W: 16, H: 12, T: 12, inputs: [],
    blurb: 'A bar of particles two cells thick never moves: in every block it shows two side by side or four. That is a mirror. A lone particle that reaches it waits one step and then goes straight back the way it came.',
    cells: () => [...rect(3, 2, 12, 3), [2, 9]] },
  { id: 'ball', name: 'Ball and mirror', W: 18, H: 14, T: 12, inputs: [],
    blurb: 'Two particles in line, one empty cell apart, act as one ball. Against a mirror the front particle waits for the back one, they swap around each other, and the pair leaves like a ball bouncing off a wall.',
    cells: () => [...rect(3, 2, 14, 3), ...ball(2, 9, 1, -1)] },
  { id: 'gate', name: 'Two balls collide (a logic gate)', W: 14, H: 16, T: 8, inputs: ['A', 'B'],
    blurb: 'Ball A flies up, ball B flies down. Alone, each goes straight on. Together they bounce, and each leaves on a path shifted by two cells. So where a ball ends up tells you A and B, A and not B, or B and not A. This gate plus mirrors can build any reversible circuit.',
    starts: [{id: 'A', at: [3, 5]}, {id: 'B', at: [3, 10]}],
    cells: on => [...(on.A ? ball(2, 4, 1, 1) : []), ...(on.B ? ball(2, 11, 1, -1) : [])] },
  { id: 'trap', name: 'Particle between two mirrors', W: 16, H: 14, T: 32, inputs: [],
    blurb: 'A lone particle bounces straight back off a mirror, so two facing mirrors keep it going to and fro forever. In the stack it draws a zigzag: a bit that is stored by staying in motion.',
    cells: () => [...rect(3, 2, 12, 3), ...rect(3, 10, 12, 11), [6, 7]] },
  { id: 'gas', name: 'Scramble and unscramble', W: 16, H: 16, T: 36, inputs: [],
    blurb: 'A tidy square of particles breaks up into what looks like noise. The edges wrap around. Run it backward and every particle returns: nothing was lost, it was only spread out.',
    cells: () => rect(5, 5, 10, 10).filter(([x, y]) => (x + y) % 3 !== 0) },
];

// Run an example. frames[k] is the grid before step k; moved[k] lists the blocks step k changes;
// segs[k] lists each particle's move in step k as {from, to, via?}; fixed marks cells that are never empty.
function run(ex, on = {}) {
  const {W, H, T} = ex, g0 = new Uint8Array(W * H);
  for (const [x, y] of ex.cells(on)) g0[mod(y, H) * W + mod(x, W)] = 1;
  const frames = [g0], moved = [], segs = [];
  for (let k = 0; k < T; k++) {
    const r = stepGrid(frames[k], W, H, k % 2);
    frames.push(r.g); moved.push(r.moved);
  }
  const fixed = new Uint8Array(W * H).fill(1);
  for (const f of frames) for (let i = 0; i < W * H; i++) if (!f[i]) fixed[i] = 0;
  for (let k = 0; k < T; k++) {
    const s = [], hit = new Set();
    for (const m of moved[k]) {
      const at = i => [m.bx + (i & 1), m.by + (i >> 1)];
      for (let i = 0; i < 4; i++) hit.add(mod(m.by + (i >> 1), H) * W + mod(m.bx + (i & 1), W));
      if (COUNT(m.b) === 1) { const i = Math.log2(m.b), j = Math.log2(m.a); s.push({from: at(i), to: at(j)}); }
      else { const via = [m.bx + 0.5, m.by + 0.5]; const src = [0, 1, 2, 3].filter(i => m.b >> i & 1), dst = [0, 1, 2, 3].filter(i => m.a >> i & 1);
        src.forEach((i, n) => s.push({from: at(i), to: at(dst[n]), via})); }
    }
    for (let i = 0; i < W * H; i++) if (frames[k][i] && !hit.has(i) && !fixed[i]) s.push({from: [i % W, (i / W) | 0], to: [i % W, (i / W) | 0]});
    segs.push(s);
  }
  return {frames, moved, segs, fixed};
}
const cellsOf = (g, W, skip) => { const s = []; g.forEach((v, i) => { if (v && !(skip && skip[i])) s.push(`${i % W},${(i / W) | 0}`); }); return s; };

// Checks: the rule is one-to-one, the run reverses exactly, and no particle appears or vanishes.
function verify(ex) {
  const combos = 1 << ex.inputs.length, res = {ok: true, notes: [], table: []};
  for (let n = 0; n < combos; n++) {
    const on = {}; ex.inputs.forEach((id, i) => on[id] = n >> i & 1);
    const r = run(ex, on), {W, H, T} = ex;
    let g = r.frames[T];
    for (let k = T - 1; k >= 0; k--) g = stepGrid(g, W, H, k % 2).g;
    if (g.join('') !== r.frames[0].join('')) { res.ok = false; res.notes.push('does not reverse'); }
    const count = f => f.reduce((a, b) => a + b, 0);
    if (r.frames.some(f => count(f) !== count(r.frames[0]))) { res.ok = false; res.notes.push('particle count changed'); }
    res.count = count(r.frames[0]);
    res.table.push({on, end: cellsOf(r.frames[T], W, r.fixed)});
  }
  return res;
}
// For the gate: where each answer shows up at the end, read off from the four runs. One entry per ball.
function outputs(ex) {
  if (ex.id !== 'gate') return [];
  const t = verify(ex).table, end = (a, b) => t.find(r => r.on.A === a && r.on.B === b).end.map(c => c.split(',').map(Number)).sort((p, q) => p[1] - q[1]);
  const both = end(1, 1);
  return [{cells: end(1, 0), text: 'A and not B'}, {cells: end(0, 1), text: 'B and not A'}, {cells: both.slice(2), text: 'A and B'}, {cells: both.slice(0, 2), text: 'A and B'}];
}
const ruleIsOneToOne = new Set([...Array(16).keys()].map(rule)).size === 16 && [...Array(16).keys()].every(b => rule(rule(b)) === b);

