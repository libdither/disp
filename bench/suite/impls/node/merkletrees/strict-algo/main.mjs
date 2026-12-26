const LEAF_SALT_HI = 0x9e3779b9;
const LEAF_SALT_LO = 0x7f4a7c15;
const NODE_SALT_HI = 0xd1b54a32;
const NODE_SALT_LO = 0xd192ed03;

const M1_HI = 0xbf58476d;
const M1_LO = 0x1ce4e5b9;
const M1_LO1 = 0x1ce4;
const M1_LO0 = 0xe5b9;

const M2_HI = 0x94d049bb;
const M2_LO = 0x133111eb;
const M2_LO1 = 0x1331;
const M2_LO0 = 0x11eb;

let resHi = 0;
let resLo = 0;

function mix64(hi, lo) {
  // x ^= x >> 30
  lo = (lo ^ (hi << 2) ^ (lo >>> 30)) >>> 0;
  hi = (hi ^ (hi >>> 30)) >>> 0;

  // x *= 0xBF58476D1CE4E5B9
  let x0 = lo & 0xffff;
  let x1 = lo >>> 16;
  let p00 = x0 * M1_LO0;
  let p01 = x0 * M1_LO1;
  let p10 = x1 * M1_LO0;
  let p11 = x1 * M1_LO1;
  let mid = (p00 >>> 16) + (p01 & 0xffff) + (p10 & 0xffff);
  let nextLo = ((p00 & 0xffff) | (mid << 16)) >>> 0;
  let nextHi =
    (p11 +
      (p01 >>> 16) +
      (p10 >>> 16) +
      (mid >>> 16) +
      Math.imul(hi, M1_LO) +
      Math.imul(lo, M1_HI)) >>>
    0;

  // x ^= x >> 27
  lo = (nextLo ^ (nextHi << 5) ^ (nextLo >>> 27)) >>> 0;
  hi = (nextHi ^ (nextHi >>> 27)) >>> 0;

  // x *= 0x94D049BB133111EB
  x0 = lo & 0xffff;
  x1 = lo >>> 16;
  p00 = x0 * M2_LO0;
  p01 = x0 * M2_LO1;
  p10 = x1 * M2_LO0;
  p11 = x1 * M2_LO1;
  mid = (p00 >>> 16) + (p01 & 0xffff) + (p10 & 0xffff);
  nextLo = ((p00 & 0xffff) | (mid << 16)) >>> 0;
  nextHi =
    (p11 +
      (p01 >>> 16) +
      (p10 >>> 16) +
      (mid >>> 16) +
      Math.imul(hi, M2_LO) +
      Math.imul(lo, M2_HI)) >>>
    0;

  // x ^= x >> 31
  resLo = (nextLo ^ (nextHi << 1) ^ (nextLo >>> 31)) >>> 0;
  resHi = (nextHi ^ (nextHi >>> 31)) >>> 0;
}

function nodeHash(lHi, lLo, rHi, rLo) {
  const rotLo = ((rLo << 17) | (rHi >>> 15)) >>> 0;
  const rotHi = ((rHi << 17) | (rLo >>> 15)) >>> 0;
  mix64((lHi ^ rotHi ^ NODE_SALT_HI) >>> 0, (lLo ^ rotLo ^ NODE_SALT_LO) >>> 0);
}

class MerkleNode {
  constructor(hi, lo, left, right) {
    this.hi = hi;
    this.lo = lo;
    this.left = left;
    this.right = right;
  }
}

function buildTree(depth, idxHi, idxLo) {
  if (depth === 0) {
    mix64((idxHi ^ LEAF_SALT_HI) >>> 0, (idxLo ^ LEAF_SALT_LO) >>> 0);
    return new MerkleNode(resHi, resLo, null, null);
  }
  const nextHi = ((idxHi << 1) | (idxLo >>> 31)) >>> 0;
  const leftLo = (idxLo << 1) >>> 0;
  const left = buildTree(depth - 1, nextHi, leftLo);
  const right = buildTree(depth - 1, nextHi, (leftLo | 1) >>> 0);
  nodeHash(left.hi, left.lo, right.hi, right.lo);
  return new MerkleNode(resHi, resLo, left, right);
}

function verifyTree(node) {
  if (node.left === null || node.right === null) {
    return 1;
  }
  const lc = verifyTree(node.left);
  const rc = verifyTree(node.right);
  if (lc === 0 || rc === 0) return 0;
  nodeHash(node.left.hi, node.left.lo, node.right.hi, node.right.lo);
  if (node.hi !== resHi || node.lo !== resLo) return 0;
  return 1 + lc + rc;
}

function solve(depth) {
  const root = buildTree(depth, 0, 0);
  const verified = verifyTree(root);
  const hex = `${root.hi.toString(16).padStart(8, "0")}${root.lo.toString(16).padStart(8, "0")}`;
  return `${hex} ${verified}\n`;
}

const arg = process.argv[2];
const depth = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 10;
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(depth);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(depth));
}
